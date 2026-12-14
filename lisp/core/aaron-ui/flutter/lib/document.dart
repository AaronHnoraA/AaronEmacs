import 'dart:async';
import 'dart:convert';

import 'package:emacs_host/emacs_host.dart';
import 'package:flutter/material.dart';
import 'package:flutter_markdown_plus/flutter_markdown_plus.dart';
import 'package:markdown/markdown.dart' as md;

class DocumentPanel extends StatefulWidget {
  const DocumentPanel({super.key});

  @override
  State<DocumentPanel> createState() => _DocumentPanelState();
}

class _DocumentPanelState extends State<DocumentPanel> {
  final _scroll = ScrollController();
  final _anchors = <String, GlobalKey>{};
  late final EmacsHost _host;
  Map<String, dynamic> _state = const {};
  List<md.Element> _headings = const [];
  String? _text;
  String? _error;
  bool _showContents = false;
  int _requestedRevision = -1;

  @override
  void initState() {
    super.initState();
    _host = EmacsHost(methods: {
      'document/update': (value) {
        unawaited(_load(value));
        return null;
      },
    });
    unawaited(_initial());
  }

  Future<void> _initial() async {
    try {
      await _load(await _host.call('document/state'));
    } catch (error) {
      if (mounted) setState(() => _error = error.toString());
    }
  }

  Future<void> _load(Object? value) async {
    if (value is! Map<String, dynamic>) return;
    final revision = value['revision'] as int;
    if (revision <= _requestedRevision) return;
    _requestedRevision = revision;
    try {
      final source = StringBuffer();
      final length = value['size'] as int;
      var offset = 0;
      final sameSource = _text != null && _state['contentKey'] == value['contentKey'];
      while (!sameSource && offset < length) {
        final chunk = await _host.call('document/chunk', {'revision': revision, 'offset': offset}) as Map;
        if (!mounted || revision != _requestedRevision) return;
        final next = chunk['next'] as int;
        if (next <= offset || next > length) throw StateError('Invalid document chunk');
        source.write(chunk['text'] as String);
        offset = next;
      }
      if (!mounted || revision != _requestedRevision) return;
      final text = sameSource ? _text! : source.toString();
      if (text != _text) {
        final document = md.Document(extensionSet: md.ExtensionSet.gitHubWeb);
        _headings = document.parseLines(const LineSplitter().convert(text))
            .whereType<md.Element>()
            .where((element) => element.attributes.containsKey('id') && RegExp(r'^h[1-6]$').hasMatch(element.tag))
            .toList();
        _anchors.clear();
        for (final heading in _headings) {
          _anchors.putIfAbsent(heading.attributes['id']!, GlobalKey.new);
        }
      }
      setState(() {
        _state = value;
        _text = text;
        _error = null;
      });
      WidgetsBinding.instance.addPostFrameCallback((_) {
        if (!mounted || revision != _requestedRevision || !_scroll.hasClients) return;
        final anchor = _state['anchor'] as String?;
        if (anchor == null || anchor.isEmpty) {
          _scroll.jumpTo(0);
        } else {
          _jump(anchor);
        }
      });
    } catch (error) {
      if (mounted && revision == _requestedRevision) setState(() => _error = error.toString());
    }
  }

  void _jump(String anchor) {
    final context = _anchors[anchor]?.currentContext;
    if (context == null) {
      setState(() => _error = '文档里没有这个标题：$anchor');
      return;
    }
    Scrollable.ensureVisible(context, alignment: 0.04);
  }

  Future<void> _action(String id, int? revision, [Object? value]) async {
    try {
      await _host.call('document/action', {'id': id, 'revision': revision, 'value': value},
          const Duration(minutes: 5));
    } catch (error) {
      if (mounted) setState(() => _error = error.toString());
    }
  }

  Color _color(String key, int fallback) {
    final input = (_state['colors'] as Map?)?[key];
    final rgb = input is String ? int.tryParse(input.replaceFirst('#', ''), radix: 16) : null;
    return Color(rgb == null ? fallback : 0xff000000 | rgb);
  }

  @override
  Widget build(BuildContext context) {
    final background = _color('background', 0xff171b28);
    final panel = _color('panel', 0xff212a3b);
    final foreground = _color('text', 0xffe6eef9);
    final accent = _color('accent', 0xffa9cbff);
    final revision = _state['revision'] as int?;
    final actions = _state['actions'] as List? ?? const [];
    final typography = TextStyle(color: foreground, fontSize: 15, height: 1.6);
    return MaterialApp(
      debugShowCheckedModeBanner: false,
      theme: ThemeData(scaffoldBackgroundColor: background,
          colorScheme: ColorScheme.dark(surface: background, primary: accent, onSurface: foreground)),
      home: Scaffold(
        body: LayoutBuilder(builder: (context, constraints) {
          final wide = constraints.maxWidth > 720;
          final outline = ListView(
            padding: const EdgeInsets.symmetric(horizontal: 8, vertical: 12),
            children: [
              for (final heading in _headings)
                Align(
                  alignment: Alignment.centerLeft,
                  child: Padding(
                    padding: EdgeInsets.only(left: 8.0 * (int.parse(heading.tag[1]) - 1)),
                    child: TextButton(
                      onPressed: () {
                        _jump(heading.attributes['id']!);
                        if (!wide) setState(() => _showContents = false);
                      },
                      style: TextButton.styleFrom(alignment: Alignment.centerLeft),
                      child: Text(heading.textContent, maxLines: 2, overflow: TextOverflow.ellipsis),
                    ),
                  ),
                ),
            ],
          );
          return Column(
            crossAxisAlignment: CrossAxisAlignment.stretch,
            children: [
              Padding(
                padding: const EdgeInsets.fromLTRB(10, 4, 10, 0),
                child: Wrap(
                  spacing: 4,
                  children: [
                    TextButton(onPressed: _state['canBack'] == true ? () => _action('back', revision) : null,
                        child: const Text('上一页')),
                    TextButton(onPressed: _state['canNext'] == true ? () => _action('next', revision) : null,
                        child: const Text('下一页')),
                    if (!wide && _headings.isNotEmpty)
                      TextButton(onPressed: () => setState(() => _showContents = !_showContents),
                          child: const Text('目录')),
                    for (var index = 0; index < actions.length; index++)
                      _actionButton(actions[index] as String, revision, index),
                    TextButton(onPressed: revision == null ? null : () => _action('open', revision),
                        child: const Text('打开原文')),
                    TextButton(onPressed: () => _action('close', revision), child: const Text('关闭')),
                  ],
                ),
              ),
              if (_error != null)
                Padding(padding: const EdgeInsets.symmetric(horizontal: 16), child: Text(_error!)),
              Expanded(
                child: Row(
                  crossAxisAlignment: CrossAxisAlignment.stretch,
                  children: [
                    if (wide && _headings.isNotEmpty)
                      SizedBox(width: 210, child: ColoredBox(color: panel, child: outline)),
                    Expanded(
                      child: Stack(
                        fit: StackFit.expand,
                        children: [
                          SingleChildScrollView(
                            controller: _scroll,
                            padding: const EdgeInsets.symmetric(horizontal: 22, vertical: 14),
                            child: Center(
                              child: ConstrainedBox(
                                constraints: const BoxConstraints(maxWidth: 860),
                                child: _text == null
                                    ? const Text('正在打开文档…')
                                    : MarkdownBody(
                                        data: _text!,
                                        selectable: true,
                                        extensionSet: md.ExtensionSet.gitHubWeb,
                                        onTapLink: (_, href, _) {
                                          if (href != null) _action('link', revision, href);
                                        },
                                        styleSheet: MarkdownStyleSheet.fromTheme(Theme.of(context)).copyWith(
                                          p: typography, a: TextStyle(color: accent),
                                          code: typography.copyWith(fontFamily: 'monospace', fontSize: 13),
                                          codeblockDecoration: BoxDecoration(color: panel, borderRadius: BorderRadius.circular(6)),
                                        ),
                                        builders: {
                                          for (final tag in ['h1', 'h2', 'h3', 'h4', 'h5', 'h6'])
                                            tag: _HeadingBuilder(_anchors, foreground),
                                        },
                                      ),
                              ),
                            ),
                          ),
                          if (!wide && _showContents)
                            ColoredBox(color: background, child: outline),
                        ],
                      ),
                    ),
                  ],
                ),
              ),
            ],
          );
        }),
      ),
    );
  }

  Widget _actionButton(String label, int? revision, int index) =>
      TextButton(onPressed: () => _action('action', revision, index), child: Text(label));

  @override
  void dispose() {
    _scroll.dispose();
    _host.close();
    super.dispose();
  }
}

class _HeadingBuilder extends MarkdownElementBuilder {
  _HeadingBuilder(this.anchors, this.color);

  final Map<String, GlobalKey> anchors;
  final Color color;

  @override
  bool isBlockElement() => true;

  @override
  Widget? visitElementAfterWithContext(BuildContext context, md.Element element,
      TextStyle? preferredStyle, TextStyle? parentStyle) {
    final depth = int.parse(element.tag[1]);
    return Padding(
      key: anchors[element.attributes['id']],
      padding: const EdgeInsets.only(top: 8, bottom: 4),
      child: SelectableText(element.textContent,
          style: (preferredStyle ?? const TextStyle()).copyWith(
            color: color, fontSize: 28.0 - 2 * (depth - 1), fontWeight: FontWeight.w600)),
    );
  }
}
