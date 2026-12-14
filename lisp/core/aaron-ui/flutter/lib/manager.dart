import 'dart:async';

import 'package:emacs_host/emacs_host.dart';
import 'package:flutter/widgets.dart';

class AgentManager extends StatefulWidget {
  const AgentManager({super.key});

  @override
  State<AgentManager> createState() => _AgentManagerState();
}

class _AgentManagerState extends State<AgentManager> {
  static const rowHeight = 76.0;
  final _list = ScrollController();
  late final EmacsHost _host;
  Map<String, dynamic> _state = const {};
  bool _pending = false;
  String? _error;

  @override
  void initState() {
    super.initState();
    _host = EmacsHost(methods: {
      'manager/update': (value) {
        _apply(value);
        return null;
      },
    });
    unawaited(_load());
  }

  Future<void> _load() async {
    try {
      _apply(await _host.call('manager/state'));
    } catch (error) {
      if (mounted) setState(() => _error = error.toString());
    }
  }

  void _apply(Object? value) {
    if (!mounted || value is! Map<String, dynamic>) return;
    final scrollToSelection = _state['selected'] != value['selected'] ||
        _state['pageStart'] != value['pageStart'];
    setState(() {
      _state = value;
      _error = null;
    });
    if (scrollToSelection) {
      WidgetsBinding.instance.addPostFrameCallback((_) {
        if (!_list.hasClients) return;
        final rows = _state['rows'] as List? ?? const [];
        final index = rows.indexWhere((entry) => entry['id'] != null && entry['id'] == _state['selected']);
        if (index < 0) return;
        final offset = index * rowHeight;
        if (offset < _list.offset || offset + rowHeight > _list.offset + _list.position.viewportDimension) {
          _list.jumpTo(offset.clamp(0.0, _list.position.maxScrollExtent).toDouble());
        }
      });
    }
  }

  Future<void> _action(String id, [Object? value]) async {
    if (_pending) return;
    setState(() => _pending = true);
    try {
      await _host.call('manager/action', {'id': id, 'value': value}, const Duration(minutes: 5));
    } catch (error) {
      if (mounted) setState(() => _error = error.toString());
    } finally {
      if (mounted) setState(() => _pending = false);
    }
  }

  Color _color(String key, int fallback) =>
      _hex((_state['colors'] as Map?)?[key], fallback);

  Color _hex(Object? rgb, int fallback) {
    final value = rgb is String ? int.tryParse(rgb.replaceFirst('#', ''), radix: 16) : null;
    return Color(value == null ? fallback : 0xff000000 | value);
  }

  Widget _button(String text, String action, {Object? value, bool active = false, bool enabled = true}) {
    final canPress = enabled && !_pending;
    return Semantics(
      button: true,
      selected: active,
      enabled: canPress,
      child: GestureDetector(
        behavior: HitTestBehavior.opaque,
        onTap: canPress ? () => _action(action, value) : null,
        child: DecoratedBox(
          decoration: BoxDecoration(
            color: active ? _color('selection', 0xff323c58) : _color('panel', 0xff232b3f),
            borderRadius: BorderRadius.circular(6),
          ),
          child: Padding(
            padding: const EdgeInsets.symmetric(horizontal: 10, vertical: 7),
            child: Text(text, style: TextStyle(color: canPress
                ? _color('text', 0xffe6eef9) : _color('muted', 0xff96a3ba))),
          ),
        ),
      ),
    );
  }

  Widget _line(Object? text, {Color? color, bool bold = false}) => Text(
        text?.toString() ?? '',
        maxLines: 1,
        overflow: TextOverflow.ellipsis,
        style: TextStyle(color: color, fontWeight: bold ? FontWeight.w600 : null),
      );

  Widget _row(Map item, Color muted) {
    final group = item['group'];
    final id = item['id'];
    final status = _hex(item['color'], 0xff96a3ba);
    final selected = id != null && id == _state['selected'];
    return Semantics(
      button: true,
      selected: selected,
      child: GestureDetector(
        behavior: HitTestBehavior.opaque,
        onTap: () => group == null ? _action('select', id) : _action('group', group),
        child: ColoredBox(
          color: selected ? _color('selection', 0xff323c58) : const Color(0x00000000),
          child: Padding(
            padding: EdgeInsets.fromLTRB(group == null ? 16 : 6, 6, 8, 4),
            child: Column(
              crossAxisAlignment: CrossAxisAlignment.stretch,
              children: [
                _line(group == null ? item['name']
                    : '${item['collapsed'] == true ? '▸' : '▾'} ${item['name']}  ·  ${item['count']}',
                    bold: true),
                _line(item['status'], color: group == null ? status : muted),
                if (group == null && item['activity'] != null) _line(item['activity']),
                if (group == null) _line(item['meta'], color: muted),
              ],
            ),
          ),
        ),
      ),
    );
  }

  Widget _usage(Color accent, Color muted) {
    final usage = _state['usage'] as Map?;
    if (usage == null) return Center(child: Text('No usage to display', style: TextStyle(color: muted)));
    final fraction = (usage['fraction'] as num?)?.toDouble();
    final metrics = usage['metrics'] as List? ?? const [];
    return ListView(
      primary: false,
      padding: const EdgeInsets.all(14),
      children: [
        _line(usage['name'], bold: true),
        _line(usage['model'], color: muted),
        const SizedBox(height: 12),
        _line(usage['context'], color: muted),
        if (fraction != null) ...[
          const SizedBox(height: 6),
          FractionallySizedBox(
            alignment: Alignment.centerLeft,
            widthFactor: fraction,
            child: ColoredBox(color: accent, child: const SizedBox(height: 5)),
          ),
          _line('${(fraction * 100).round()}%', color: accent),
        ],
        const SizedBox(height: 12),
        for (final metric in metrics)
          Padding(
            padding: const EdgeInsets.symmetric(vertical: 4),
            child: Row(
              children: [
                Expanded(child: _line(metric[0], color: muted)),
                _line(metric[1], bold: true),
              ],
            ),
          ),
        const SizedBox(height: 14),
        _line(usage['status']),
        _line(usage['workspace'], color: muted),
      ],
    );
  }

  @override
  Widget build(BuildContext context) {
    final rows = _state['rows'] as List? ?? const [];
    final view = _state['view'];
    final query = _state['query'] as String? ?? '';
    final start = _state['pageStart'] as int? ?? 0;
    final totalRows = _state['entryCount'] as int? ?? 0;
    final muted = _color('muted', 0xff96a3ba);
    final accent = _color('accent', 0xffa9cbff);
    final selected = _state['selected'];
    final list = rows.isNotEmpty
        ? ListView.builder(
            controller: _list,
            itemCount: rows.length,
            itemExtent: rowHeight,
            itemBuilder: (_, index) => _row(rows[index] as Map, muted),
          )
        : Center(child: Text(view == 'attention' ? 'All caught up' : 'No sessions here',
                            style: TextStyle(color: muted)));
    return Directionality(
      textDirection: TextDirection.ltr,
      child: ColoredBox(
        color: _color('background', 0xff171b28),
        child: DefaultTextStyle(
          style: TextStyle(color: _color('text', 0xffe6eef9), fontSize: 13),
          child: Padding(
            padding: const EdgeInsets.all(12),
            child: Column(
              crossAxisAlignment: CrossAxisAlignment.stretch,
              children: [
                Wrap(
                  spacing: 6,
                  runSpacing: 6,
                  children: [
                    _button('All ${_state['total'] ?? 0}', 'view', value: 'sessions', active: view == 'sessions'),
                    _button('Inbox ${_state['attention'] ?? 0}', 'view', value: 'attention', active: view == 'attention'),
                    _button('Usage', 'view', value: 'usage', active: view == 'usage'),
                    _button('+ New', 'new'),
                  ],
                ),
                const SizedBox(height: 8),
                Wrap(
                  spacing: 6,
                  runSpacing: 6,
                  children: [
                    _button(query.isEmpty ? 'Filter sessions…' : 'Filter: $query', 'filter'),
                    _button(_state['scope'] == 'project' ? 'This project' : 'All projects', 'scope',
                        active: _state['scope'] == 'project'),
                  ],
                ),
                const SizedBox(height: 8),
                Expanded(
                  child: view == 'usage'
                      ? Row(children: [
                          Expanded(child: list),
                          const SizedBox(width: 8),
                          Expanded(child: _usage(accent, muted)),
                        ])
                      : list,
                ),
                if (totalRows > rows.length)
                  Wrap(
                    spacing: 6,
                    children: [
                      _button('Previous page', 'page', value: 'previous', enabled: start > 0),
                      _button('Next page', 'page', value: 'next', enabled: start + rows.length < totalRows),
                    ],
                  ),
                if (_error != null || _state['detail'] != null || _state['status'] != null)
                  Padding(
                    padding: const EdgeInsets.symmetric(vertical: 7),
                    child: _line(_error ?? _state['detail'] ?? _state['status'], color: muted),
                  ),
                Wrap(
                  spacing: 6,
                  runSpacing: 6,
                  children: [
                    _button('Open', 'open', value: selected, enabled: selected != null),
                    if (_state['review'] == true) _button('Review request', 'review', value: selected),
                    _button('Actions', 'actions', value: selected, enabled: selected != null),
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
    _list.dispose();
    _host.close();
    super.dispose();
  }
}
