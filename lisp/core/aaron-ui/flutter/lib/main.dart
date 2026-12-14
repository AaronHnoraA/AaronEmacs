import 'dart:async';

import 'package:emacs_host/emacs_host.dart';
import 'package:flutter/widgets.dart';

import 'chat.dart';
import 'document.dart';
import 'manager.dart';

Future<void> main() async {
  WidgetsFlutterBinding.ensureInitialized();
  final probe = EmacsHost();
  final capabilities = await probe.capabilities();
  probe.close();
  if (capabilities.contains('chat/state')) {
    runApp(const AgentChat());
  } else if (capabilities.contains('manager/state')) {
    runApp(const AgentManager());
  } else if (capabilities.contains('document/state')) {
    runApp(const DocumentPanel());
  } else {
    runApp(const QueuePanel());
  }
}

class QueuePanel extends StatefulWidget {
  const QueuePanel({super.key});

  @override
  State<QueuePanel> createState() => _QueuePanelState();
}

class _QueuePanelState extends State<QueuePanel> {
  static const double rowHeight = 68;
  final _scroll = ScrollController();
  late final EmacsHost _host;
  Map<String, dynamic> _model = const {};
  String? _error;
  bool _actionPending = false;

  @override
  void initState() {
    super.initState();
    _host = EmacsHost(methods: {
      'queue/update': (value) {
        _apply(value);
        return null;
      },
    });
    unawaited(_load());
  }

  Future<void> _load() async {
    try {
      _apply(await _host.call('queue/state'));
    } catch (error) {
      if (mounted) setState(() => _error = error.toString());
    }
  }

  void _apply(Object? model) {
    if (!mounted || model is! Map<String, dynamic>) return;
    final revision = model['revision'] as int? ?? 0;
    if (revision < (_model['revision'] as int? ?? 0)) return;
    final previous = _model['selected'];
    setState(() {
      _model = model;
      _error = null;
    });
    if (_model['selected'] != previous) {
      WidgetsBinding.instance.addPostFrameCallback((_) {
        if (!_scroll.hasClients) return;
        final row = ((_model['selected'] as int? ?? 0) - (_model['start'] as int? ?? 0)) * rowHeight;
        final viewport = _scroll.position.viewportDimension;
        if (row < _scroll.offset || row + rowHeight > _scroll.offset + viewport) {
          _scroll.jumpTo(row.clamp(0.0, _scroll.position.maxScrollExtent).toDouble());
        }
      });
    }
  }

  Future<void> _action(String id, int? revision, int index) async {
    if (_actionPending || revision == null) return;
    setState(() => _actionPending = true);
    try {
      await _host.call('queue/action', {
        'id': id,
        'revision': revision,
        'index': index,
      }, const Duration(minutes: 5));
    } catch (error) {
      if (mounted) setState(() => _error = error.toString());
    } finally {
      if (mounted) setState(() => _actionPending = false);
    }
  }

  Color _color(String key, int fallback) {
    final value = (_model['colors'] as Map?)?[key];
    final rgb = value is String ? int.tryParse(value.replaceFirst('#', ''), radix: 16) : null;
    return Color(rgb == null ? fallback : (0xff000000 | rgb));
  }

  Widget _button(String label, String action, {bool enabled = true}) {
    final revision = _model['revision'] as int?;
    final selected = _model['selected'] as int? ?? 0;
    enabled = enabled && !_actionPending && revision != null;
    final foreground = _color('text', 0xffdce5f3);
    return Semantics(
      button: true,
      enabled: enabled,
      child: GestureDetector(
        behavior: HitTestBehavior.opaque,
        onTap: enabled ? () => _action(action, revision, selected) : null,
        child: DecoratedBox(
          decoration: BoxDecoration(
            color: _color('panel', 0xff1f2739),
            borderRadius: BorderRadius.circular(6),
          ),
          child: Padding(
            padding: const EdgeInsets.symmetric(horizontal: 10, vertical: 8),
            child: Text(label, style: TextStyle(color: enabled ? foreground : _color('muted', 0xff919eb4))),
          ),
        ),
      ),
    );
  }

  @override
  Widget build(BuildContext context) {
    final items = _model['items'] as List? ?? const [];
    final selected = _model['selected'] as int? ?? 0;
    final held = _model['held'] as int? ?? 0;
    final start = _model['start'] as int? ?? 0;
    final count = _model['count'] as int? ?? 0;
    final revision = _model['revision'] as int?;
    final foreground = _color('text', 0xffdce5f3);
    final muted = _color('muted', 0xff919eb4);
    final accent = _color('accent', 0xffa9cbff);
    return Directionality(
      textDirection: TextDirection.ltr,
      child: ColoredBox(
        color: _color('background', 0xff171b28),
        child: DefaultTextStyle(
          style: TextStyle(color: foreground, fontSize: 14),
          child: Padding(
            padding: const EdgeInsets.fromLTRB(20, 16, 20, 12),
            child: Column(
              crossAxisAlignment: CrossAxisAlignment.stretch,
              children: [
                Row(
                  children: [
                    const Expanded(
                      child: Text('Message queue', style: TextStyle(fontSize: 22, fontWeight: FontWeight.w600)),
                    ),
                    Text(held == 0 ? '$count pending' : '$count pending · $held held',
                        style: TextStyle(color: accent, fontWeight: FontWeight.w600)),
                  ],
                ),
                const SizedBox(height: 5),
                Text(_model['title'] as String? ?? 'Agent', maxLines: 1, overflow: TextOverflow.ellipsis),
                Text(_error ?? _model['state'] as String? ?? 'Loading queue…',
                    maxLines: 2, overflow: TextOverflow.ellipsis, style: TextStyle(color: muted)),
                const SizedBox(height: 14),
                Expanded(
                  child: items.isEmpty
                      ? Center(child: Text('Nothing queued', style: TextStyle(color: muted)))
                      : ListView.builder(
                          controller: _scroll,
                          itemExtent: rowHeight,
                          itemCount: items.length,
                          itemBuilder: (context, row) => Padding(
                            padding: const EdgeInsets.only(bottom: 6),
                            child: GestureDetector(
                              behavior: HitTestBehavior.opaque,
                              onTap: () => _action('select', revision, start + row),
                              child: DecoratedBox(
                                decoration: BoxDecoration(
                                  color: start + row == selected ? _color('selection', 0xff323c58) : _color('panel', 0xff1f2739),
                                  borderRadius: BorderRadius.circular(7),
                                ),
                                child: Padding(
                                  padding: const EdgeInsets.symmetric(horizontal: 10, vertical: 7),
                                  child: Column(
                                    crossAxisAlignment: CrossAxisAlignment.start,
                                    children: [
                                      Text('${start + row + 1}  ${start + row < held ? 'Held for review' : 'After this turn'}',
                                          style: TextStyle(fontSize: 12, color: start + row < held ? _color('warning', 0xffffce80) : muted)),
                                      const SizedBox(height: 3),
                                      Text(items[row] as String, maxLines: 2, overflow: TextOverflow.ellipsis),
                                    ],
                                  ),
                                ),
                              ),
                            ),
                          ),
                        ),
                ),
                const SizedBox(height: 8),
                if (count > items.length)
                  Row(
                    children: [
                      _button('Previous page', 'previous-page', enabled: start > 0),
                      const SizedBox(width: 8),
                      Text('${start + 1}–${start + items.length} of $count'),
                      const SizedBox(width: 8),
                      _button('Next page', 'next-page', enabled: start + items.length < count),
                    ],
                  ),
                Wrap(
                  spacing: 6,
                  runSpacing: 6,
                  children: [
                    _button('Edit', 'edit', enabled: items.isNotEmpty),
                    _button('Remove', 'remove', enabled: items.isNotEmpty),
                    _button('Move up', 'up', enabled: selected > 0),
                    _button('Move down', 'down', enabled: selected + 1 < count),
                    _button('Send now', 'send', enabled: items.isNotEmpty),
                    _button('Hold', 'hold', enabled: held < count),
                    _button('Resume', 'resume', enabled: items.isNotEmpty),
                    _button('Remove all', 'clear', enabled: items.isNotEmpty),
                    _button('Close', 'close'),
                  ],
                ),
              ],
            ),
          ),
        ),
      ),
    );
  }

  @override
  void dispose() {
    _scroll.dispose();
    _host.close();
    super.dispose();
  }
}
