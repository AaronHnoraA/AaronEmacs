import 'dart:async';
import 'dart:io';

import 'package:collection/collection.dart';
import 'package:emacs_host/emacs_host.dart';
import 'package:flutter/foundation.dart';
import 'package:flutter/material.dart';
import 'package:flutter/rendering.dart' show ScrollDirection;
import 'package:flutter_markdown_plus/flutter_markdown_plus.dart';

class AgentChat extends StatefulWidget {
  const AgentChat({super.key});

  @override
  State<AgentChat> createState() => _AgentChatState();
}

class _RunningStatus extends StatefulWidget {
  const _RunningStatus({required this.startedAt, required this.color});

  final int? startedAt;
  final Color color;

  @override
  State<_RunningStatus> createState() => _RunningStatusState();
}

class _RunningStatusState extends State<_RunningStatus> {
  late final AppLifecycleListener _lifecycle;
  Timer? _clock;

  @override
  void initState() {
    super.initState();
    _lifecycle = AppLifecycleListener(onStateChange: _updateClock);
    _updateClock(WidgetsBinding.instance.lifecycleState);
  }

  void _updateClock(AppLifecycleState? state) {
    final visible = state == AppLifecycleState.resumed ||
        state == AppLifecycleState.inactive || state == null;
    if (visible) {
      _clock ??= Timer.periodic(const Duration(seconds: 1), (_) => setState(() {}));
      setState(() {});
    } else {
      _clock?.cancel();
      _clock = null;
    }
  }

  @override
  void dispose() {
    _lifecycle.dispose();
    _clock?.cancel();
    super.dispose();
  }

  @override
  Widget build(BuildContext context) {
    final now = DateTime.now().millisecondsSinceEpoch;
    final elapsed = ((now - (widget.startedAt ?? now)) ~/ 1000).clamp(0, 999999);
    final dot = const ['●', '◕', '◑', '◕'][(widget.startedAt == null ? now ~/ 1000 : elapsed) % 4];
    final duration = "${elapsed ~/ 60}:${(elapsed % 60).toString().padLeft(2, '0')}";
    return Tooltip(
      message: 'Running · C-c C-c to stop',
      child: Text(
        widget.startedAt == null ? '$dot Running' : '$dot Running $duration',
        maxLines: 1,
        overflow: TextOverflow.ellipsis,
        style: TextStyle(color: widget.color),
      ),
    );
  }
}

class _TranscriptScrollPhysics extends ScrollPhysics {
  const _TranscriptScrollPhysics(this.follow, {super.parent});

  final bool Function() follow;

  @override
  _TranscriptScrollPhysics applyTo(ScrollPhysics? ancestor) =>
      _TranscriptScrollPhysics(follow, parent: buildParent(ancestor));

  @override
  double adjustPositionForNewDimensions({
    required ScrollMetrics oldPosition,
    required ScrollMetrics newPosition,
    required bool isScrolling,
    required double velocity,
  }) {
    if (follow() && !isScrolling) return newPosition.maxScrollExtent;
    return super.adjustPositionForNewDimensions(
      oldPosition: oldPosition,
      newPosition: newPosition,
      isScrolling: isScrolling,
      velocity: velocity,
    );
  }
}

class _AgentChatState extends State<AgentChat> {
  final _scroll = ScrollController();
  final _transcriptRevision = ValueNotifier(0);
  final _follow = ValueNotifier(true);
  final _rows = <int, Map<String, dynamic>>{};
  final _details = <int, Map>{};
  final _cells = <int, Widget>{};
  final _center = GlobalKey();
  final _older = <String>[];
  late final EmacsHost _host;
  Map<String, dynamic> _state = const {};
  List<int> _ids = const [];
  bool _jumpPending = false;
  bool _programmaticScroll = false;
  bool _scrollingTowardTail = false;
  bool _missedRows = false;
  bool _loadingState = false;
  bool _showApprovals = false;
  bool _answering = false;
  bool _loadingOlder = false;
  bool _showWelcome = false;
  bool? _moreOlder;
  String? _selectedText;
  String? _error;
  ThemeData? _theme;
  EmacsAppearance? _appearance;

  @override
  void initState() {
    super.initState();
    _host = EmacsHost(onAppearance: (appearance) {
      if (!mounted) return;
      setState(() {
        _appearance = appearance;
        _cells.clear();
        _theme = null;
      });
    }, methods: {
      'chat/update': (value) async {
        if (_apply(value)) await WidgetsBinding.instance.endOfFrame;
        return null;
      },
      'chat/selection': (_) => _selectedText,
      'chat/scroll': (params) {
        if (_scroll.hasClients) {
          final page = params is Map ? params['page'] : null;
          final item = params is Map ? params['item'] : null;
          if (page is int || item is int) {
            final position = _scroll.position;
            final offset = page is int ? page * position.viewportDimension * .88 : (item as int) * 50.0;
            _follow.value = false;
            _jumpTo((_scroll.offset + offset).clamp(position.minScrollExtent, position.maxScrollExtent).toDouble());
            if (offset < 0 && _scroll.offset <= position.minScrollExtent) unawaited(_loadOlder());
          } else {
            _followLatest();
          }
        }
        return null;
      },
    });
    unawaited(_load());
  }

  Future<void> _load() async {
    if (_loadingState) return;
    _loadingState = true;
    try {
      final state = await _host.call('chat/state');
      if (mounted && state is Map<String, dynamic> &&
          (state['revision'] as int) >= (_state['revision'] as int? ?? -1)) {
        _missedRows = false;
        _apply(state);
      }
    } catch (error) {
      if (mounted) setState(() => _error = error is EmacsHostError ? error.message : error.toString());
    } finally {
      _loadingState = false;
    }
  }

  bool _apply(Object? value) {
    if (!mounted || value is! Map<String, dynamic>) return false;
    final revision = value['revision'] as int;
    if (revision < (_state['revision'] as int? ?? -1)) return false;
    final first = value['first'] as int;
    const equality = DeepCollectionEquality();
    final chromeChanged = value.entries.any((entry) =>
      !const {'rows', 'first', 'revision', 'snapshot'}.contains(entry.key) &&
      !equality.equals(_state[entry.key], entry.value));
    final changed = (value['rows'] as List).whereType<Map<String, dynamic>>();
    var moveToTail = false;
    var reload = false;
    {
      if (!mapEquals(_state['colors'] as Map?, value['colors'] as Map?)) {
        _cells.clear();
        _theme = null;
      }
      if (_follow.value && _ids.isNotEmpty && _ids.first < first) {
        _rows.removeWhere((id, _) => id < first);
        moveToTail = true;
      }
      var keysChanged = moveToTail;
      for (final incoming in changed) {
        final id = incoming['id'] as int;
        final old = _rows[id];
        var row = incoming;
        if (incoming['append'] case final String suffix) {
          if (old?['revision'] == incoming['revision']) continue;
          if (old?['revision'] != incoming['baseRevision']) {
            if (_follow.value || old != null) {
              reload = true;
            } else {
              _missedRows = true;
            }
            continue;
          }
          row = {...incoming, 'body': (old!['body'] as String) + suffix}
            ..remove('append')
            ..remove('baseRevision');
        }
        if (!_follow.value && _rows.length >= 120 && old == null) {
          _missedRows = true;
          continue;
        }
        if (!mapEquals(old, row)) {
          keysChanged |= !_rows.containsKey(id);
          moveToTail = true;
          _rows[id] = row;
          _cells.remove(id);
        }
      }
      if (keysChanged) {
        _ids = _rows.keys.toList()..sort();
        _details.removeWhere((id, _) => !_rows.containsKey(id));
        _cells.removeWhere((id, _) => !_rows.containsKey(id));
      }
      _state = value;
    }
    if (chromeChanged) {
      setState(() {});
    } else if (moveToTail) {
      _transcriptRevision.value++;
    }
    if (reload) unawaited(_load());
    if (_follow.value && moveToTail) _latest();
    return chromeChanged || moveToTail;
  }

  void _latest() {
    if (_jumpPending) return;
    _jumpPending = true;
    WidgetsBinding.instance.addPostFrameCallback((_) {
      _jumpPending = false;
      if (mounted && _follow.value && _scroll.hasClients) {
        final latest = _scroll.position.maxScrollExtent;
        if ((_scroll.offset - latest).abs() > .5) _jumpTo(latest);
      }
    });
  }

  void _jumpTo(double offset) {
    _programmaticScroll = true;
    try {
      _scroll.jumpTo(offset);
    } finally {
      _programmaticScroll = false;
    }
  }


  Future<Object?> _action(String name, [Map<String, Object?> params = const {}]) async {
    try {
      final result = await _host.call(
        'chat/action', {'action': name, ...params},
        const Duration(minutes: 5),
      );
      if (mounted && _error != null) setState(() => _error = null);
      return result;
    } catch (error) {
      if (mounted && (error is! EmacsHostError || error.code != 'cancelled')) {
        setState(() => _error = error is EmacsHostError ? error.message : error.toString());
      }
      return null;
    }
  }

  Future<Object?> _command(String name) => _action('command', {'name': name});
  Future<Object?> _popup(String name) => _action('popup', {'name': name});

  void _followLatest() {
    _follow.value = true;
    if (_missedRows) unawaited(_load());
    _latest();
  }

  Future<String?> _resolveImage(String url) async {
    final path = await _action('image', {'url': url});
    return path is String ? path : null;
  }

  Future<void> _previewImage(String url, String label) async {
    final path = await _resolveImage(url);
    if (!mounted) return;
    if (path == null) {
      await _action('link', {'url': url});
      return;
    }
    await showDialog<void>(
      context: _dialogContext!,
      builder: (context) => Dialog(
        insetPadding: const EdgeInsets.all(20),
        child: Column(mainAxisSize: MainAxisSize.min, children: [
          ListTile(
            dense: true,
            title: Text(label, maxLines: 1, overflow: TextOverflow.ellipsis),
            trailing: IconButton(
              tooltip: 'Close image preview',
              onPressed: () => Navigator.of(context).pop(),
              icon: const Text('×'),
            ),
          ),
          Flexible(
            child: InteractiveViewer(
              maxScale: 5,
              child: Image.file(File(path), fit: BoxFit.contain, semanticLabel: label,
                errorBuilder: (context, error, stack) => TextButton(
                  onPressed: () => _action('link', {'url': url}), child: const Text('Open original')),
              ),
            ),
          ),
        ]),
      ),
    );
  }

  BuildContext? _dialogContext;

  Widget _image(Uri uri, String? title, String? alt) {
    final url = uri.toString();
    final label = alt ?? title ?? uri.pathSegments.lastOrNull ?? 'Image';
    return _ChatImage(
      key: ValueKey(url),
      label: label,
      resolve: () => _resolveImage(url),
      preview: () => _previewImage(url, label),
    );
  }

  Future<void> _loadOlder() async {
    if (_loadingOlder) return;
    setState(() => _loadingOlder = true);
    final result = await _action('history');
    if (!mounted) return;
    setState(() {
      _loadingOlder = false;
      if (result is Map) {
        _moreOlder = result['earlier'] == true;
        final body = result['body'];
        if (body is String && body.isNotEmpty) _older.add(body);
      }
    });
  }

  Color _color(String name, int fallback) {
    final value = (_state['colors'] as Map?)?[name];
    final rgb = value is String ? int.tryParse(value.replaceFirst('#', ''), radix: 16) : null;
    return Color(rgb == null ? fallback : (0xff000000 | rgb));
  }

  Color _legible(Color color, Color surface) {
    final surfaceLuminance = surface.computeLuminance();
    final neutral = surfaceLuminance > .179 ? Colors.black : Colors.white;
    for (var steps = 0; steps < 10; steps++) {
      final mix = Color.lerp(color, neutral, steps / 10)!;
      final luminance = mix.computeLuminance();
      final contrast = luminance > surfaceLuminance
          ? (luminance + .05) / (surfaceLuminance + .05)
          : (surfaceLuminance + .05) / (luminance + .05);
      if (contrast >= 4.5) return mix;
    }
    return neutral;
  }

  MarkdownStyleSheet _markdownStyle(BuildContext context) {
    final style = MarkdownStyleSheet.fromTheme(Theme.of(context));
    return style.copyWith(code: style.code?.copyWith(
      fontFamily: _appearance?.fontFamily,
      fontFamilyFallback: _appearance?.fontFamilyFallback,
    ));
  }

  Widget _cell(BuildContext context, int id, Color ink, Color accent, Color muted, Color panel) {
    final row = _rows[id]!;
    final body = row['body'] as String;
    final kind = row['kind'] as String;
    final title = row['title'] as String;
    final status = row['status'] as String?;
    final detail = _details[id];
    final user = kind == 'user';
    final activity = kind == 'tool' || kind == 'thought';
    final style = TextStyle(
      color: ink, fontSize: _appearance?.fontSize ?? 13,
      fontFamily: _appearance?.fontFamily,
      fontFamilyFallback: _appearance?.fontFamilyFallback,
      height: _appearance?.lineHeight ?? 1.45,
    );
    final canvas = _color('background', 0xff171b28);
    final promptTint = Color.lerp(
      _color('selection', 0xff35435c), accent, canvas.computeLuminance() < .35 ? .09 : .04,
    )!;
    final markerColor = switch (status) {
      'completed' => _color('success', 0xffa7d7a7),
      'failed' => _color('error', 0xffe4b3b3),
      'pending' || 'in_progress' => _color('warning', 0xffe8c879),
      _ => muted,
    };
    final statusLabel = switch (status) {
      'in_progress' => 'running',
      'completed' => null,
      _ => status,
    };
    if (activity) {
      return Padding(
        key: ValueKey(id),
        padding: const EdgeInsets.only(bottom: 2),
        child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
          Material(
            type: MaterialType.transparency,
            child: InkWell(
              mouseCursor: SystemMouseCursors.click,
              onTap: () async {
                if (detail != null) {
                  setState(() {
                    _details.remove(id);
                    _cells.remove(id);
                  });
                  return;
                }
                final result = kind == 'tool'
                    ? await _action('tool', {'id': id})
                    : {'output': body};
                if (mounted && _rows.containsKey(id)) {
                  setState(() {
                    _details[id] = result is Map ? result : const {};
                    _cells.remove(id);
                  });
                }
              },
              child: Padding(
                padding: const EdgeInsets.symmetric(vertical: 2),
                child: Row(children: [
                  SizedBox(width: 19, child: Text('•', style: style.copyWith(color: _legible(markerColor, canvas)))),
                  Expanded(
                    child: Text('${detail == null ? '▸' : '▾'} ${title.isEmpty ? 'Thinking' : title}'
                        '${statusLabel == null ? '' : ' · $statusLabel'}',
                        maxLines: detail == null ? 1 : 3,
                        overflow: TextOverflow.ellipsis,
                        style: style.copyWith(color: muted)),
                  ),
                ]),
              ),
            ),
          ),
          if (detail != null)
            Container(
              width: double.infinity,
              margin: const EdgeInsets.only(left: 19, top: 5, bottom: 6),
              padding: const EdgeInsets.symmetric(horizontal: 9, vertical: 7),
              decoration: BoxDecoration(color: panel, borderRadius: BorderRadius.circular(4)),
              child: _toolDetail(
                kind == 'thought' ? {'output': body} : detail,
                style.copyWith(color: _legible(ink, panel)),
              ),
            ),
        ]),
      );
    }
    final afterActivity = const {'tool', 'thought'}.contains(_rows[id - 1]?['kind']);
    return Padding(
      key: ValueKey(id),
      padding: EdgeInsets.only(top: afterActivity ? 8 : 0, bottom: 15),
      child: DecoratedBox(
        decoration: BoxDecoration(
          color: user ? promptTint : Colors.transparent,
          border: user ? Border(left: BorderSide(color: accent, width: 2)) : null,
          borderRadius: BorderRadius.circular(4),
        ),
        child: Padding(
          padding: EdgeInsets.symmetric(horizontal: user ? 10 : 0, vertical: user ? 9 : 0),
          child: Row(crossAxisAlignment: CrossAxisAlignment.start, children: [
            SizedBox(
              width: 19,
              child: Text(user ? '›' : kind == 'reply' ? '•' : '', style: style.copyWith(color: accent)),
            ),
            Expanded(
              child: user
                  ? Text(body, style: style.copyWith(color: _legible(ink, promptTint)))
                  : MarkdownBody(
                      data: title.isEmpty ? body : '**$title**\n\n$body',
                      styleSheet: _markdownStyle(context).copyWith(
                        p: style,
                        a: style.copyWith(color: accent),
                        codeblockDecoration: BoxDecoration(color: panel),
                      ),
                      onTapLink: (_, url, _) {
                        if (url != null) unawaited(_action('link', {'url': url}));
                      },
                      imageBuilder: _image,
                    ),
            ),
          ]),
        ),
      ),
    );
  }

  Widget _toolDetail(Map detail, TextStyle style) {
    final command = detail['command'] as String?;
    final output = detail['output'] as String?;
    final diff = detail['diff'] as String?;
    final paths = (detail['paths'] as List? ?? const []).whereType<String>();
    return Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
      if (command != null || output != null)
        ConstrainedBox(
          constraints: const BoxConstraints(maxHeight: 240),
          child: SingleChildScrollView(
            child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
              if (command != null) Text(r'$ ' + command, style: style.copyWith(fontWeight: FontWeight.w600)),
              if (command != null && output != null) const Divider(),
              if (output != null)
                MarkdownBody(
                  data: output, styleSheet: MarkdownStyleSheet(p: style, code: style),
                  imageBuilder: _image,
                  onTapLink: (_, url, _) {
                    if (url != null) unawaited(_action('link', {'url': url}));
                  },
                ),
            ]),
          ),
        ),
      if (diff != null)
        _ChatDiff(
          diff: diff, style: style,
          additions: _color('success', 0xffa7d7a7), deletions: _color('error', 0xffe4b3b3),
          copy: () => _action('copy', {'text': diff}),
        ),
      for (final path in paths)
        TextButton(
          onPressed: () {
            if (RegExp(r'\.(png|jpe?g|gif|webp|avif)$', caseSensitive: false).hasMatch(path)) {
              unawaited(_previewImage(path, path.split('/').last));
            } else {
              unawaited(_action('link', {'url': path}));
            }
          },
          child: Text(path, maxLines: 1, overflow: TextOverflow.ellipsis),
        ),
      if (command == null && output == null && diff == null && paths.isEmpty)
        const Text('No output recorded'),
    ]);
  }

  @override
  Widget build(BuildContext context) {
    final bg = _color('background', 0xff171b28);
    final ink = _legible(_color('text', 0xffe4ecff), bg);
    final muted = _legible(_color('muted', 0xff9ba8bf), bg);
    final accent = _legible(_color('accent', 0xffa9cbff), bg);
    final panel = _color('panel', 0xff252e41);
    final warning = _legible(_color('warning', 0xffe8c879), bg);
    final success = _legible(_color('success', 0xffa7d7a7), bg);
    final border = _color('border', 0xff414b61);
    final approvals = (_state['permissions'] as List? ?? const []).whereType<Map>().toList();
    final questions = (_state['questions'] as List? ?? const []).whereType<Map>().toList();
    final queued = _state['queued'] as int? ?? 0;
    final rawStatus = _state['status'] as String? ?? 'Connecting';
    final running = rawStatus == 'Running';
    final editable = _state['editable'] != false;
    final status = approvals.isNotEmpty ? 'Waiting for approval'
        : questions.isNotEmpty ? 'Waiting for an answer' : rawStatus;
    final name = _state['name'] as String? ?? 'Agent Shell';
    final logo = _state['logo'] as String?;
    final controls = _state['controls'] as Map? ?? const {};
    final attachments = (_state['attachments'] as List? ?? const []).whereType<Map>();
    final scaledSize = _appearance?.fontSize ?? 13.0;
    TextStyle? textSize(TextStyle? style) => style?.copyWith(fontSize: scaledSize);
    final dark = bg.computeLuminance() < .35;
    if (_theme == null) {
      final base = ThemeData(
        fontFamily: _appearance?.fontFamily,
        fontFamilyFallback: _appearance?.fontFamilyFallback,
        scaffoldBackgroundColor: bg,
        brightness: dark ? Brightness.dark : Brightness.light,
        colorSchemeSeed: accent,
        dividerColor: border,
      );
      _theme = base.copyWith(
        textTheme: base.textTheme.copyWith(
          bodyLarge: textSize(base.textTheme.bodyLarge),
          bodyMedium: textSize(base.textTheme.bodyMedium),
          bodySmall: textSize(base.textTheme.bodySmall),
          labelLarge: textSize(base.textTheme.labelLarge),
        ),
        textButtonTheme: TextButtonThemeData(
          style: TextButton.styleFrom(
            foregroundColor: accent,
            padding: const EdgeInsets.symmetric(horizontal: 8),
            minimumSize: const Size(0, 34),
            tapTargetSize: MaterialTapTargetSize.shrinkWrap,
          ),
        ),
      );
    }
    return MaterialApp(
      debugShowCheckedModeBanner: false,
      builder: (context, child) => MediaQuery(
        data: MediaQuery.of(context).copyWith(textScaler: TextScaler.linear(_appearance?.textScale ?? 1)),
        child: child!,
      ),
      theme: _theme,
      home: Scaffold(
        body: Builder(builder: (context) {
          _dialogContext = context;
          return Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
          Padding(
            padding: const EdgeInsets.fromLTRB(8, 3, 12, 3),
            child: LayoutBuilder(builder: (context, constraints) {
              final compact = constraints.maxWidth < (MediaQuery.textScalerOf(context).scale(scaledSize) * 30).clamp(510, 850);
              final model = _state['model'] as String?;
              final effort = _state['effort'] as String?;
              final mode = _state['mode'] as String?;
              Widget separator() => Text('›', style: TextStyle(color: muted));
              return Row(children: [
                Expanded(
                  child: LayoutBuilder(builder: (context, header) {
                    Widget primary(Widget child, double share) => compact
                        ? ConstrainedBox(constraints: BoxConstraints(maxWidth: header.maxWidth * share), child: child)
                        : Flexible(child: child);
                    return Row(children: [
                    primary(
                      TextButton(
                        onPressed: () => _popup('session'),
                        style: TextButton.styleFrom(foregroundColor: ink),
                        child: Row(mainAxisSize: MainAxisSize.min, children: [
                          Flexible(
                            child: Text(name, maxLines: 1, overflow: TextOverflow.ellipsis,
                              style: const TextStyle(fontWeight: FontWeight.w600)),
                          ),
                          const SizedBox(width: 5),
                          const Text('▾'),
                        ]),
                      ), .53,
                    ),
                    if (model != null && header.maxWidth >= 160) ...[
                      separator(),
                      Flexible(flex: 2, child: _metadata(model, accent,
                        controls['model'] == true ? 'model' : null, 'Change model', nativeMenu: true)),
                    ],
                    if (effort != null && !compact) ...[
                      separator(),
                      Flexible(flex: 3, child: _metadata(effort, warning,
                        controls['effort'] == true ? 'effort' : null, 'Reasoning effort', nativeMenu: true)),
                    ],
                    if (mode != null) ...[
                      separator(),
                      primary(_metadata(mode, _legible(_color('success', 0xffa7d7a7), bg),
                        controls['mode'] == true ? 'mode' : null, 'Change mode', nativeMenu: true), .31),
                    ],
                  ]);
                  }),
                ),
                const SizedBox(width: 8),
                Tooltip(
                  message: 'Read full transcript',
                  child: TextButton(
                    onPressed: () => _action('native'),
                    child: Text(constraints.maxWidth < 420 ? 'Log' : 'Transcript'),
                  ),
                ),
              ]);
            }),
          ),
          const Divider(height: 1),
          Expanded(
            child: ValueListenableBuilder(
              valueListenable: _transcriptRevision,
              builder: (context, _, child) => NotificationListener<ScrollNotification>(
              onNotification: (event) {
                if (event.depth != 0 || _programmaticScroll) return false;
                if (event is UserScrollNotification) {
                  if (event.direction == ScrollDirection.forward) {
                    _follow.value = false;
                  }
                  if (event.direction != ScrollDirection.idle) {
                    _scrollingTowardTail = event.direction == ScrollDirection.reverse;
                  }
                }
                if ((event is ScrollUpdateNotification || event is ScrollEndNotification) &&
                    _scrollingTowardTail && event.metrics.extentAfter <= 18) {
                  _scrollingTowardTail = false;
                  _followLatest();
                }
                if (event is ScrollEndNotification) _scrollingTowardTail = false;
                return false;
              },
              child: SelectionArea(
                onSelectionChanged: (selection) => _selectedText = selection?.plainText,
                contextMenuBuilder: (context, selection) => AdaptiveTextSelectionToolbar.buttonItems(
                  anchors: selection.contextMenuAnchors,
                  buttonItems: [
                    ContextMenuButtonItem(
                      type: ContextMenuButtonType.copy,
                      onPressed: () {
                        final text = _selectedText;
                        ContextMenuController.removeAny();
                        if (text != null && text.isNotEmpty) {
                          unawaited(_action('copy', {'text': text}));
                        }
                      },
                    ),
                    if (_state['editable'] != false)
                      ContextMenuButtonItem(
                        label: 'Quote in prompt',
                        onPressed: () {
                          final text = _selectedText;
                          ContextMenuController.removeAny();
                          if (text != null && text.isNotEmpty) {
                            unawaited(_action('quote', {'text': text}));
                          }
                        },
                      ),
                  ],
                ),
                child: CustomScrollView(
                  controller: _scroll,
                  physics: _TranscriptScrollPhysics(() => _follow.value),
                  center: _center,
                  slivers: [
                    SliverPadding(
                      padding: const EdgeInsets.symmetric(horizontal: 16),
                      sliver: SliverList.builder(
                        itemCount: _older.length + ((_moreOlder ?? _state['earlier'] == true) ? 1 : 0),
                        itemBuilder: (context, index) => index == _older.length
                            ? TextButton(
                                onPressed: _loadingOlder ? null : _loadOlder,
                                child: Text(_loadingOlder ? 'Loading…' : '↑ Earlier messages'),
                              )
                            : Padding(
                                padding: const EdgeInsets.only(bottom: 12),
                                child: MarkdownBody(data: _older[index], imageBuilder: _image,
                                  styleSheet: _markdownStyle(context),
                                  onTapLink: (_, url, _) {
                                    if (url != null) unawaited(_action('link', {'url': url}));
                                  },
                                ),
                              ),
                      ),
                    ),
                    SliverPadding(
                      key: _center,
                      padding: const EdgeInsets.fromLTRB(16, 12, 16, 8),
                      sliver: _ids.isEmpty && logo != null && logo.isNotEmpty
                          ? SliverToBoxAdapter(
                              child: Align(
                                alignment: Alignment.topLeft,
                                child: Column(
                                  crossAxisAlignment: CrossAxisAlignment.start,
                                  children: [
                                    TextButton(
                                      onPressed: () => setState(() => _showWelcome = !_showWelcome),
                                      child: Text(_showWelcome ? '▾  $name' : '▸  $name'),
                                    ),
                                    if (_showWelcome)
                                      FittedBox(
                                        alignment: Alignment.topLeft,
                                        fit: BoxFit.scaleDown,
                                        child: Text(logo, style: TextStyle(color: muted, height: 1.15)),
                                      ),
                                  ],
                                ),
                              ),
                            )
                          : SliverList.builder(
                        itemCount: _ids.length,
                        findChildIndexCallback: (key) {
                          final index = _ids.indexOf((key as ValueKey<int>).value);
                          return index < 0 ? null : index;
                        },
                        itemBuilder: (context, index) {
                          final id = _ids[index];
                          return _cells.putIfAbsent(id, () => _cell(context, id, ink, accent, muted, panel));
                        },
                      ),
                    ),
                  ],
                ),
              ),
            )),
          ),
          if (approvals.isNotEmpty)
            ConstrainedBox(
              constraints: const BoxConstraints(maxHeight: 130),
              child: SingleChildScrollView(
                padding: const EdgeInsets.symmetric(horizontal: 12),
                child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
                  TextButton(
                    onPressed: () => setState(() => _showApprovals = !_showApprovals),
                    child: Text('Pending approval · ${approvals.length} · C-c C-a',
                        style: TextStyle(color: warning)),
                  ),
                  if (_showApprovals)
                    for (final request in approvals) ...[
                      Text(request['title'] as String, maxLines: 2, overflow: TextOverflow.ellipsis),
                      Wrap(spacing: 6, children: [
                        for (final option in request['options'] as List)
                          OutlinedButton(
                            onPressed: _answering ? null : () async {
                              setState(() => _answering = true);
                              await _action('permission', {'id': request['id'], 'option': option['id']});
                              if (mounted) setState(() => _answering = false);
                            },
                            child: Text(option['label'] as String),
                          ),
                      ]),
                    ],
                ]),
              ),
            ),
          if (questions.isNotEmpty)
            Align(
              alignment: Alignment.centerLeft,
              child: TextButton(
                onPressed: () => _action('question', {'id': questions.first['id']}),
                child: Text('Pending questions · ${questions.length}', style: TextStyle(color: warning)),
              ),
            ),
          if (_error != null)
            Padding(
              padding: const EdgeInsets.symmetric(horizontal: 20, vertical: 4),
              child: Text(_error!, maxLines: 2, overflow: TextOverflow.ellipsis,
                style: TextStyle(color: _legible(_color('error', 0xffe4b3b3), bg))),
            ),
          Container(
            decoration: BoxDecoration(color: bg, border: Border(top: BorderSide(color: border))),
            padding: const EdgeInsets.fromLTRB(8, 3, 12, 3),
            child: LayoutBuilder(builder: (context, constraints) {
              final compact = constraints.maxWidth < (MediaQuery.textScalerOf(context).scale(scaledSize) * 30).clamp(490, 850);
              final directory = _state['directory'] as String?;
              final usage = _state['context'] as String?;
              final cost = _state['cost'] as String?;
              final id = _state['sessionId'] as String?;
              final sendLabel = running ? switch (_state['busySubmit']) {
                'queue' => 'Queue',
                'steer' => 'Steer',
                _ => 'Send',
              } : 'Send';
              final metadata = Row(children: [
                TextButton(onPressed: () => _action('focus'), child: const Text('❯')),
                if (status == 'Running')
                  Flexible(flex: 4, child: Padding(
                    padding: const EdgeInsets.only(right: 12),
                    child: _RunningStatus(startedAt: _state['activityStart'] as int?, color: success),
                  ))
                else if (status != 'Ready')
                  Flexible(flex: 4, child: Padding(
                    padding: const EdgeInsets.only(right: 12),
                    child: Text(status, maxLines: 1, overflow: TextOverflow.ellipsis,
                      style: TextStyle(color: running ? warning : muted)),
                  )),
                if (directory != null)
                  Flexible(flex: 3, child: _metadata(directory, success,
                    'directory', 'Open $directory in Dired')),
                if (usage != null) Flexible(flex: 3, child: _metadata(usage, warning, null, '')),
                if (!compact && cost != null) Flexible(child: _metadata(cost, muted, null, '')),
                if (!compact && id != null) Flexible(child: _metadata(id, muted, 'sessionId', 'Copy session ID')),
                if (queued > 0) Flexible(child: _metadata('$queued queued', warning, 'queue', 'Prompt queue')),
                if (!editable && running) TextButton(onPressed: () => _command('stop'), child: const Text('Stop')),
                ValueListenableBuilder<bool>(
                  valueListenable: _follow,
                  builder: (context, following, child) => following ? const SizedBox.shrink() : child!,
                  child: Tooltip(
                    message: 'Jump to latest message',
                    child: TextButton(onPressed: _followLatest, child: Text(compact ? '↓' : '↓ Latest')),
                  ),
                ),
              ]);
              final actions = Wrap(spacing: 4, crossAxisAlignment: WrapCrossAlignment.center,
                alignment: WrapAlignment.end, children: [
                  if (running) TextButton(onPressed: () => _command('stop'), child: const Text('Stop')),
                  TextButton(onPressed: () => _popup('prompt'), child: const Text('Attach')),
                  Tooltip(
                    message: 'Paste text or image',
                    child: TextButton(onPressed: () => _command('paste'), child: const Text('Paste')),
                  ),
                  Tooltip(
                    message: running ? 'Submit while running'
                        : (_state['codexKeys'] == true ? 'Send · ↩' : 'Send · ⌘↩'),
                    child: FilledButton(
                      onPressed: () => _command('send'),
                      style: FilledButton.styleFrom(
                        backgroundColor: accent, foregroundColor: _legible(bg, accent),
                        minimumSize: const Size(0, 32),
                        padding: const EdgeInsets.symmetric(horizontal: 10),
                        tapTargetSize: MaterialTapTargetSize.shrinkWrap,
                        shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(7)),
                      ),
                      child: Text(running ? '↪ $sendLabel' : '↑ Send'),
                    ),
                  ),
                ],
              );
              final toolbar = !editable ? metadata : compact
                  ? Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [metadata, actions])
                  : Row(children: [Expanded(child: metadata), const SizedBox(width: 8), actions]);
              if (attachments.isEmpty) return toolbar;
              return Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
                SingleChildScrollView(
                  scrollDirection: Axis.horizontal,
                  child: Row(children: [
                    for (final attachment in attachments)
                      TextButton(
                        onPressed: () => _previewImage(attachment['path'] as String, attachment['label'] as String),
                        child: Text(attachment['label'] as String, maxLines: 1, overflow: TextOverflow.ellipsis),
                      ),
                  ]),
                ),
                toolbar,
              ]);
            }),
          ),
        ]);
        }),
      ),
    );
  }

  Widget _metadata(String label, Color color, String? command, String tooltip, {bool nativeMenu = false}) {
    if (command == null) {
      return Padding(
        padding: const EdgeInsets.symmetric(horizontal: 8),
        child: Text(label, maxLines: 1, overflow: TextOverflow.ellipsis, style: TextStyle(color: color)),
      );
    }
    return Tooltip(
      message: tooltip,
      child: TextButton(
        onPressed: () => nativeMenu ? _popup(command) : _command(command),
        style: TextButton.styleFrom(foregroundColor: color),
        child: Text(label, maxLines: 1, overflow: TextOverflow.ellipsis),
      ),
    );
  }

  @override
  void dispose() {
    _host.close();
    _scroll.dispose();
    _transcriptRevision.dispose();
    _follow.dispose();
    super.dispose();
  }
}

class _ChatImage extends StatefulWidget {
  const _ChatImage({super.key, required this.label, required this.resolve, required this.preview});

  final String label;
  final Future<String?> Function() resolve;
  final VoidCallback preview;

  @override
  State<_ChatImage> createState() => _ChatImageState();
}

class _ChatImageState extends State<_ChatImage> {
  late final _path = widget.resolve();

  @override
  Widget build(BuildContext context) => FutureBuilder<String?>(
    future: _path,
    builder: (context, snapshot) {
      final path = snapshot.data;
      final open = TextButton(onPressed: widget.preview, child: Text(widget.label));
      if (path == null) return open;
      return Tooltip(
        message: 'Preview ${widget.label}',
        child: InkWell(
          mouseCursor: SystemMouseCursors.click,
          onTap: widget.preview,
          child: ConstrainedBox(
            constraints: const BoxConstraints(maxWidth: 360, maxHeight: 200),
            child: Image.file(
              File(path), fit: BoxFit.contain, cacheWidth: 720,
              semanticLabel: widget.label,
              errorBuilder: (_, error, stack) => open,
            ),
          ),
        ),
      );
    },
  );
}

class _ChatDiff extends StatelessWidget {
  const _ChatDiff({
    required this.diff, required this.style, required this.additions, required this.deletions,
    required this.copy,
  });

  final String diff;
  final TextStyle style;
  final Color additions;
  final Color deletions;
  final VoidCallback copy;

  @override
  Widget build(BuildContext context) {
    final lines = diff.split('\n');
    Widget rows(Iterable<String> source) => Text.rich(TextSpan(
      children: source.map((line) {
        final color = line.startsWith('+') ? additions : line.startsWith('-') ? deletions : null;
        return TextSpan(text: '$line\n', style: style.copyWith(color: color));
      }).toList(),
    ), style: style);
    return ExpansionTile(
      tilePadding: const EdgeInsets.symmetric(horizontal: 4),
      title: const Text('Changes'),
      subtitle: rows(lines.take(3)),
      children: [
        ConstrainedBox(
          constraints: const BoxConstraints(maxHeight: 280),
          child: SingleChildScrollView(child: rows(lines)),
        ),
        Align(
          alignment: Alignment.centerRight,
          child: TextButton(onPressed: copy, child: const Text('Copy changes')),
        ),
      ],
    );
  }
}

