(() => {
  'use strict';
  const scroll = document.querySelector('#scroll');
  const transcript = document.querySelector('#transcript');
  const more = document.querySelector('#more');
  const history = document.querySelector('#history');
  const newer = document.querySelector('#newer');
  const latestButton = document.querySelector('#latest');
  const markdown = window.markdownit({html: false, linkify: false});
  const streamPreviewLimit = 16 * 1024;
  const rows = new Map();
  const activities = new Map();
  const pending = new Map();
  const imageSources = new Map();
  const preview = document.querySelector('#preview');
  let next = 0;
  let state = {revision: -1};
  let follow = true;
  let readingEarlier = false;
  let historyCursor = null;
  let nextHistoryCursor = null;
  const newerHistory = [];
  let missedRows = false;
  let loadingState = false;
  let activityClock;
  let hostVisible = true;
  let error = '';
  const chromeSignatures = new Map();
  let selected = '';

  function send(packet) {
    return window.__egfxBridge?.send(JSON.stringify(packet));
  }

  function request(method, params) {
    return new Promise((resolve, reject) => {
      const id = ++next;
      const timer = setTimeout(() => {
        pending.delete(id);
        reject(new Error('Emacs did not respond'));
      }, 300000);
      pending.set(id, {resolve, reject, timer});
      if (!send({id, method, params})) {
        pending.delete(id);
        clearTimeout(timer);
        reject(new Error('The Emacs bridge is unavailable'));
      }
    });
  }

  async function action(action, params = {}) {
    try {
      error = '';
      return await request('chat/action', {action, ...params});
    } catch (failure) {
      error = failure.message;
      renderChrome();
      return null;
    }
  }

  function button(label, callback, title) {
    const node = document.createElement('button');
    node.type = 'button';
    node.textContent = label;
    if (title) node.title = title;
    node.addEventListener('click', callback);
    return node;
  }

  function command(label, name) {
    return button(label, () => action('command', {name}));
  }

  function popupPosition(event) {
    if (event.detail !== 0 || event.type === 'contextmenu') {
      return {x: event.clientX, y: event.clientY};
    }
    const rect = event.currentTarget.getBoundingClientRect();
    return {x: rect.left, y: rect.bottom};
  }

  function menu(label, name, title) {
    const control = button(label, async event => {
      const node = event.currentTarget;
      node.setAttribute('aria-expanded', 'true');
      await action('popup', {name, ...popupPosition(event)});
      node.setAttribute('aria-expanded', 'false');
    }, title);
    control.className = name;
    control.setAttribute('aria-haspopup', 'menu');
    control.setAttribute('aria-expanded', 'false');
    return control;
  }

  function imageSource(url) {
    if (!imageSources.has(url)) {
      if (imageSources.size >= 12) imageSources.delete(imageSources.keys().next().value);
      imageSources.set(url, action('image', {url}));
    }
    return imageSources.get(url);
  }

  async function previewImage(url, label) {
    const source = await imageSource(url);
    if (!source?.startsWith('data:image/')) return action('link', {url});
    const image = preview.querySelector('img');
    image.src = source;
    image.alt = label;
    preview.querySelector('#preview-label').textContent = label;
    if (!preview.open) preview.showModal();
  }

  preview.querySelector('button').addEventListener('click', () => preview.close());

  function setAppearance(value) {
    const anchor = readingAnchor();
    const style = document.documentElement.style;
    const set = (property, val) => {
      if (val) style.setProperty(property, val);
      else style.removeProperty(property);
    };
    const families = names => [...(names || []).map(name => JSON.stringify(name)), 'monospace'].join(', ');
    const pixels = number => Number.isFinite(number) && number > 0 ? `${number}px` : null;
    const color = val => typeof val === 'string' && CSS.supports('color', val) ? val : null;
    set('--font-family', families(value.fontFamilies));
    set('--code-family', families(value.codeFamilies));
    set('--font-size', pixels(value.fontSize));
    set('--code-size', pixels(value.codeSize));
    set('--line-height', pixels(value.lineHeight));
    set('--font-weight', value.fontWeight);
    set('--font-style', value.fontStyle);
    set('--emacs-background', color(value.background));
    set('--emacs-foreground', color(value.foreground));
    set('--emacs-selection-background', color(value.selectionBackground));
    set('--emacs-selection-foreground', color(value.selectionForeground));
    set('color-scheme', value.colorScheme === 'light' ? 'light' : 'dark');
    restoreReadingAnchor(anchor);
  }

  function readingAnchor() {
    if (follow) return null;
    const edge = scroll.getBoundingClientRect().top;
    const children = transcript.children;
    let low = 0;
    let high = children.length;
    while (low < high) {
      const middle = (low + high) >>> 1;
      if (children[middle].getBoundingClientRect().bottom <= edge) low = middle + 1;
      else high = middle;
    }
    const node = !history.hidden && history.getBoundingClientRect().bottom > edge ? history : children[low];
    return node ? {node, offset: node.getBoundingClientRect().top - edge} : null;
  }

  function restoreReadingAnchor(anchor) {
    if (follow) scroll.scrollTop = scroll.scrollHeight;
    else if (anchor?.node.isConnected) {
      scroll.scrollTop += anchor.node.getBoundingClientRect().top - scroll.getBoundingClientRect().top - anchor.offset;
    }
  }

  function prepareImages(node) {
    for (const image of node.querySelectorAll('img[src]')) {
      const url = image.getAttribute('src');
      image.removeAttribute('src');
      const label = image.alt || image.title || 'Image';
      const control = button(label, () => previewImage(url, label), 'Preview image');
      control.className = 'image-preview';
      image.replaceWith(control);
    }
  }

  function renderMarkdown(node, body) {
    node.innerHTML = markdown.render(body ?? '');
    prepareImages(node);
  }

  function renderProse(node, row, previous, delta) {
    if (!row.streaming) {
      renderMarkdown(node, row.body);
      return;
    }
    let stream = previous?.stream;
    if (!stream || delta === undefined) {
      const tail = document.createElement('div');
      tail.className = 'stream-tail';
      const text = document.createTextNode('');
      tail.append(text);
      node.replaceChildren(tail);
      stream = {tail, text, committed: 0, checked: 0};
      delta = row.body;
    }
    row.stream = stream;
    stream.text.appendData(delta);

    // Reparse only the mutable suffix at block boundaries. Very long open
    // blocks remain text until completion, when a full parse resolves links,
    // lists and other Markdown constructs across all provisional boundaries.
    const length = row.body.length - stream.committed;
    if (length > streamPreviewLimit) return;
    const source = row.body.slice(stream.committed);
    const from = Math.max(0, stream.checked - 2);
    if (source.indexOf('\n\n', from) < 0) return;
    stream.checked = source.length;
    const lines = source.split('\n');
    const env = {};
    const tokens = markdown.parse(source, env);
    let boundary = 0;
    let end = 0;
    for (const [index, token] of tokens.entries()) {
      const line = token.map?.[0];
      if (token.level === 0 && token.nesting >= 0 && line > 0 && !lines[line - 1].trim()) {
        boundary = line;
        end = index;
      }
    }
    if (!end) return;
    const html = document.createElement('template');
    html.innerHTML = markdown.renderer.render(tokens.slice(0, end), markdown.options, env);
    prepareImages(html.content);
    stream.tail.before(html.content);
    stream.committed += lines.slice(0, boundary).join('\n').length + 1;
    stream.checked = 0;
    stream.text.data = row.body.slice(stream.committed);
  }

  function changed(section, value) {
    const signature = JSON.stringify(value);
    if (chromeSignatures.get(section) === signature) return false;
    chromeSignatures.set(section, signature);
    return true;
  }

  function spacer() {
    const node = document.createElement('span');
    node.className = 'spacer';
    return node;
  }

  function activityText() {
    if (state.permissions?.length) return 'Waiting for approval';
    if (state.questions?.length) return 'Waiting for an answer';
    if (state.status !== 'Running') return state.status || 'Connecting…';
    if (!state.activityStart) return '● Running';
    const seconds = Math.max(0, Math.floor((Date.now() - state.activityStart) / 1000));
    return `● Running ${Math.floor(seconds / 60)}:${String(seconds % 60).padStart(2, '0')}`;
  }

  function updateActivityClock() {
    const node = document.querySelector('#status');
    const visible = hostVisible && !document.hidden;
    if (node && visible) {
      const text = activityText();
      if (node.textContent !== text) node.textContent = text;
    }
    const running = node && visible && state.status === 'Running' && state.activityStart &&
      !state.permissions?.length && !state.questions?.length;
    if (running && activityClock === undefined) {
      activityClock = setInterval(() => {
        const status = document.querySelector('#status');
        if (status) status.textContent = activityText();
      }, 1000);
    } else if (!running && activityClock !== undefined) {
      clearInterval(activityClock);
      activityClock = undefined;
    }
  }

  function renderHeader() {
    if (!changed('header', [state.name, state.model, state.effort, state.mode, state.directory, state.controls])) return;
    const header = document.querySelector('header');
    header.replaceChildren(menu(state.name || 'Agent Shell', 'session', 'Session settings and actions'));
    for (const [key, description] of [['model', 'Change model'], ['effort', 'Change reasoning effort'], ['mode', 'Change session mode']]) {
      if (!state[key]) continue;
      if (state.controls?.[key]) header.append(menu(state[key], key, description));
      else {
        const node = document.createElement('span');
        node.className = key;
        node.textContent = state[key];
        header.append(node);
      }
    }
    if (state.directory) header.append(menu(state.directory, 'directory', 'Working directory'));
    const showTranscript = button('Transcript', () => action('native'));
    showTranscript.className = 'transcript';
    header.append(spacer(), showTranscript);
  }

  function renderWelcome() {
    if (!changed('welcome', [state.name, state.logo])) return;
    const welcome = document.querySelector('#welcome');
    if (!state.logo) welcome.replaceChildren();
    else {
      const open = welcome.firstChild?.open ?? true;
      const details = document.createElement('details');
      const summary = document.createElement('summary');
      const logo = document.createElement('pre');
      summary.textContent = state.name || 'Agent Shell';
      logo.id = 'logo';
      logo.textContent = state.logo;
      details.append(summary, logo);
      details.open = open;
      welcome.replaceChildren(details);
    }
  }

  function renderRequests() {
    if (!changed('requests', [state.permissions, state.questions])) return;
    const requests = document.querySelector('#requests');
    const approvalsOpen = requests.querySelector('.approval-group')?.open ?? true;
    requests.replaceChildren();
    if (state.permissions?.length) {
      const group = document.createElement('details');
      const summary = document.createElement('summary');
      group.className = 'approval-group';
      group.open = approvalsOpen;
      summary.textContent = `Pending approval · ${state.permissions.length} · C-c C-a`;
      group.append(summary);
      requests.append(group);
    }
    for (const entry of state.permissions ?? []) {
      const line = document.createElement('div');
      const title = document.createElement('span');
      line.className = 'request';
      title.textContent = entry.title || 'Approval requested';
      line.append(title);
      for (const option of entry.options ?? []) {
        line.append(button(option.label, async () => {
          line.querySelectorAll('button').forEach(node => { node.disabled = true; });
          await action('permission', {id: entry.id, option: option.id});
          line.querySelectorAll('button').forEach(node => { node.disabled = false; });
        }));
      }
      requests.querySelector('.approval-group').append(line);
    }
    for (const entry of state.questions ?? []) {
      const line = document.createElement('div');
      const title = document.createElement('span');
      line.className = 'request';
      title.textContent = entry.title || 'Input requested';
      line.append(title, button('Answer…', () => action('question', {id: entry.id})));
      requests.append(line);
    }
  }

  function renderFooter() {
    const running = state.status === 'Running';
    if (!changed('footer', [state.editable, state.status, state.sessionId,
      state.attachments, state.queued, state.busySubmit, state.codexKeys, error])) return;
    const footer = document.querySelector('footer');
    const status = document.createElement('span');
    status.id = 'status';
    status.className = running ? 'running' : '';
    status.textContent = activityText();
    const metadata = document.createElement('div');
    metadata.className = 'metadata';
    if (state.editable) metadata.append(button('❯', () => action('focus'), 'Focus Emacs prompt'));
    metadata.append(status);
    const usage = document.createElement('span');
    usage.id = 'usage';
    usage.className = 'muted';
    setUsage(usage);
    metadata.append(usage);
    if (state.sessionId) metadata.append(command(state.sessionId, 'sessionId'));
    footer.replaceChildren();
    const attachments = state.attachments ?? [];
    if (attachments.length) {
      const list = document.createElement('div');
      list.className = 'attachments';
      for (const item of attachments) {
        const control = button(item.label || item.path, () => previewImage(item.path, item.label || item.path), item.label || item.path);
        control.className = 'attachment';
        list.append(control);
      }
      footer.append(list);
    }
    footer.append(metadata);
    if (error) {
      const message = document.createElement('span');
      message.id = 'error';
      message.setAttribute('role', 'alert');
      message.textContent = error;
      metadata.append(message);
    }
    const controls = document.createElement('div');
    controls.className = 'controls';
    if (state.queued) metadata.append(command(`Queue (${state.queued})`, 'queue'));
    if (running) controls.append(command('Stop', 'stop'));
    if (state.editable) {
      const sendLabel = running ? ({queue: 'Queue', steer: 'Steer'}[state.busySubmit] || 'Send') : 'Send';
      const submit = button(sendLabel, () => action('command', {name: 'send'}), state.codexKeys ? `${sendLabel} · ↩` : `${sendLabel} · ⌘↩`);
      submit.className = 'send';
      controls.append(menu('Attach', 'prompt', 'Attach, paste or recall a prompt'), submit);
    }
    footer.append(controls);
  }

  function setUsage(node) {
    const parts = [];
    let title = '';
    if (state.context) {
      const {used, size} = state.context;
      const left = Math.max(0, 100 - Math.ceil(100 * used / size));
      parts.push(`${left}% context left`);
      title = `${used.toLocaleString()} / ${size.toLocaleString()} tokens used`;
    }
    if (state.cost) parts.push(state.cost);
    node.textContent = parts.join(' · ');
    node.title = title;
    node.hidden = parts.length === 0;
  }

  function renderChrome() {
    if (changed('palette', state.colors ?? {})) {
      for (const [key, color] of Object.entries(state.colors ?? {})) {
        if (color && CSS.supports('color', color)) document.documentElement.style.setProperty(`--${key}`, color);
      }
    }
    renderHeader();
    renderWelcome();
    renderRequests();
    renderFooter();
    if (changed('usage', [state.context, state.cost])) setUsage(document.querySelector('#usage'));
    updateActivityClock();
  }

  function renderToolOutput(output, data) {
    const content = document.createDocumentFragment();
    if (data.command) {
      const commandLine = document.createElement('pre');
      commandLine.textContent = `$ ${data.command}`;
      content.append(commandLine);
    }
    if (data.output) {
      const body = document.createElement('div');
      renderMarkdown(body, data.output);
      content.append(body);
    }
    if (data.diff) {
      const diff = document.createElement('pre');
      diff.className = 'tool-diff';
      for (const text of data.diff.split('\n')) {
        const line = document.createElement('span');
        if (text.startsWith('+') && !text.startsWith('+++')) line.className = 'addition';
        if (text.startsWith('-') && !text.startsWith('---')) line.className = 'deletion';
        line.textContent = `${text}\n`;
        diff.append(line);
      }
      content.append(button('Copy diff', () => action('copy', {text: data.diff})), diff);
    }
    for (const path of data.paths ?? []) {
      if (/\.(png|jpe?g|gif|webp|avif)$/i.test(path)) {
        content.append(button(path, () => previewImage(path, path.split('/').at(-1))), document.createElement('br'));
        continue;
      }
      const link = document.createElement('a');
      link.textContent = path;
      link.href = path;
      content.append(link, document.createElement('br'));
    }
    const top = output.scrollTop;
    output.replaceChildren(content.firstChild ? content : 'No output recorded');
    output.scrollTop = top;
  }

  async function loadTool(id) {
    const row = rows.get(id);
    const tool = row?.disclosure;
    if (!tool?.details.open || tool.loading || tool.revision === row.revision) return;
    tool.loading = true;
    const data = await action('tool', {id});
    tool.loading = false;
    if (rows.get(id)?.disclosure !== tool || !tool.details.open) return;
    tool.revision = row.revision;
    if (data) {
      const signature = JSON.stringify(data);
      if (signature !== tool.signature) renderToolOutput(tool.body, data);
      tool.signature = signature;
    } else if (!tool.body.firstChild) tool.body.textContent = 'Output available in the transcript';
    if (rows.get(id).revision !== row.revision) loadTool(id);
  }

  function disclosure(row, old) {
    if (old?.disclosure) return old.disclosure;
    const details = document.createElement('details');
    const summary = document.createElement('summary');
    const body = document.createElement('div');
    const id = row.id;
    details.append(summary, body);
    row.node.replaceChildren(details);
    if (row.kind === 'tool') {
      body.className = 'tool-output';
      details.addEventListener('toggle', () => loadTool(id));
    } else {
      details.addEventListener('toggle', () => {
        const current = rows.get(id);
        if (!current) return;
        if (details.open && !body.firstChild) renderProse(body, current);
        if (!details.open) {
          body.replaceChildren();
          delete current.stream;
        }
      });
    }
    return {details, summary, body};
  }

  function insertRow(container, node, id) {
    node.dataset.rowId = id;
    const last = container.lastElementChild;
    if (!last || Number(last.dataset.rowId) < id) container.append(node);
    else container.insertBefore(node, [...container.children].find(child => Number(child.dataset.rowId) > id) ?? null);
  }

  function activity(id) {
    if (!activities.has(id)) {
      const details = document.createElement('details');
      const summary = document.createElement('summary');
      const body = document.createElement('div');
      details.className = 'activity';
      details.append(summary, body);
      insertRow(transcript, details, id);
      activities.set(id, {details, summary, body, members: new Map()});
    }
    return activities.get(id);
  }

  function updateActivity(id, group) {
    if (!group.members.size) {
      group.details.remove();
      activities.delete(id);
      return;
    }
    let reads = 0;
    let searches = 0;
    let failed = 0;
    let running = false;
    for (const tool of group.members.values()) {
      if (tool.toolKind === 'read') reads++;
      if (tool.toolKind === 'search') searches++;
      if (tool.status === 'failed') failed++;
      if (tool.status === 'in_progress' || tool.status === 'pending') running = true;
    }
    const label = [running ? 'Exploring' : 'Explored', reads && `${reads} ${reads === 1 ? 'read' : 'reads'}`,
      searches && `${searches} ${searches === 1 ? 'search' : 'searches'}`, failed && `${failed} failed`]
      .filter(Boolean).join(' · ');
    if (group.summary.textContent !== label) group.summary.textContent = label;
    group.summary.className = failed ? 'failed' : running ? 'in_progress' : '';
  }

  function removeRow(id, row) {
    row.node.remove();
    rows.delete(id);
    if (row.activityGroup) {
      const group = activities.get(row.activityGroup);
      group.members.delete(id);
      updateActivity(row.activityGroup, group);
    }
  }

  function renderRow(row, old, delta) {
    const node = row.node = old?.node ?? document.createElement('article');
    node.className = row.kind;
    if (row.kind === 'tool') {
      const tool = row.disclosure = disclosure(row, old);
      const progress = row.status === 'in_progress' ? 'Running' : row.status === 'failed' ? 'Failed' :
        row.status === 'pending' ? 'Pending' : '';
      const kind = {read: 'Read', search: 'Search', execute: 'Run', edit: 'Edit', fetch: 'Fetch'}[row.toolKind];
      const label = [progress, kind, row.title || 'Tool'].filter(Boolean).join(' · ');
      if (tool.summary.textContent !== label) {
        tool.summary.textContent = label;
        tool.summary.title = label;
      }
      tool.summary.className = row.status || '';
    } else if (row.kind === 'thought') {
      const thought = row.disclosure = disclosure(row, old);
      const label = row.streaming ? 'Thinking…' : (row.title || 'Reasoning');
      if (thought.summary.textContent !== label) thought.summary.textContent = label;
      if (thought.details.open) renderProse(thought.body, row, old, delta);
    } else if (row.kind === 'user' || row.kind === 'notice') {
      node.textContent = row.body ?? '';
    } else if (row.kind === 'reply') {
      renderProse(node, row, old, delta);
    } else {
      renderMarkdown(node, row.body);
      if (row.title) {
        const heading = document.createElement('strong');
        heading.textContent = row.title;
        node.prepend(heading);
      }
    }
    if (row.activityGroup) {
      const group = activity(row.activityGroup);
      group.members.set(row.id, row);
      if (!old) insertRow(group.body, node, row.id);
      updateActivity(row.activityGroup, group);
    } else if (!old) insertRow(transcript, node, row.id);
  }

  async function requestState() {
    if (loadingState) return;
    loadingState = true;
    try {
      const packet = await request('chat/state', null);
      if (packet && packet.revision >= state.revision) {
        missedRows = false;
        apply(packet);
      }
    } catch (failure) {
      error = failure.message;
      renderChrome();
    } finally {
      loadingState = false;
    }
  }

  function latest() {
    follow = true;
    updateHistoryControls();
    if (missedRows) { requestState(); return; }
    pinTail();
  }

  function pinTail() {
    for (const [id, row] of rows) {
      if (id < state.first) removeRow(id, row);
    }
    scroll.scrollTop = scroll.scrollHeight;
  }

  function updateHistoryControls() {
    more.hidden = historyCursor ? !nextHistoryCursor : !state.earlier;
    newer.hidden = !historyCursor;
    newer.textContent = newerHistory.length ? 'Newer history' : 'Current transcript';
    more.disabled = newer.disabled = readingEarlier;
    latestButton.hidden = follow;
  }

  function resetHistory() {
    historyCursor = nextHistoryCursor = null;
    newerHistory.length = 0;
    history.replaceChildren();
    history.hidden = true;
  }

  async function loadHistory(direction) {
    if (readingEarlier || (direction < 0 && more.hidden) || (direction > 0 && newer.hidden)) return;
    if (direction > 0 && !newerHistory.length) {
      resetHistory();
      updateHistoryControls();
      return;
    }
    const epoch = state.historyEpoch;
    const cursor = direction < 0 ? nextHistoryCursor : newerHistory.at(-1);
    readingEarlier = true;
    updateHistoryControls();
    const page = await action('history', {cursor});
    if (page && state.historyEpoch === epoch) {
      if (direction < 0 && historyCursor) newerHistory.push(historyCursor);
      if (direction > 0) newerHistory.pop();
      historyCursor = page.cursor;
      nextHistoryCursor = page.next;
      renderMarkdown(history, page.body);
      history.hidden = !page.body;
      follow = false;
      scroll.scrollTop = 0;
    }
    readingEarlier = false;
    updateHistoryControls();
  }

  function apply(packet) {
    if (!packet || packet.revision < state.revision) return true;
    const anchor = readingAnchor();
    if (packet.historyEpoch !== state.historyEpoch) {
      resetHistory();
      transcript.replaceChildren();
      rows.clear();
      activities.clear();
      missedRows = false;
      follow = true;
    }
    state = packet.retainMetadata ? {...state, ...packet} : packet;
    let complete = true;
    for (const input of packet.rows ?? []) {
      const old = rows.get(input.id);
      if (old?.revision === input.revision) continue;
      if (!follow && !old && rows.size >= 120) { missedRows = true; continue; }
      if ('append' in input && old?.revision !== input.baseRevision) {
        if (!follow && !old) missedRows = true;
        else complete = false;
        continue;
      }
      const body = 'append' in input ? old.body + input.append : (input.body ?? '');
      const row = {...input, body};
      renderRow(row, old, input.append);
      rows.set(row.id, row);
      if (row.kind === 'tool' && old?.status !== row.status && row.disclosure.details.open) loadTool(row.id);
    }
    if (!follow) {
      for (const [id, row] of rows) {
        if (rows.size <= 120) break;
        if (id < packet.first && row.node.getBoundingClientRect().bottom < scroll.getBoundingClientRect().top) {
          removeRow(id, row);
        }
      }
    }
    if (!packet.retainMetadata) renderChrome();
    updateHistoryControls();
    if (follow) pinTail();
    else restoreReadingAnchor(anchor);
    return complete;
  }

  more.addEventListener('click', () => loadHistory(-1));
  newer.addEventListener('click', () => loadHistory(1));
  latestButton.addEventListener('click', () => {
    resetHistory();
    latest();
    scroll.focus({preventScroll: true});
  });
  scroll.addEventListener('scroll', () => {
    const nearBottom = scroll.scrollHeight - scroll.scrollTop - scroll.clientHeight < 12;
    if (follow === nearBottom) return;
    if (nearBottom) { latest(); return; }
    follow = nearBottom;
    updateHistoryControls();
  }, {passive: true});
  document.addEventListener('visibilitychange', updateActivityClock);
  document.addEventListener('selectionchange', () => {
    const value = window.getSelection()?.toString();
    if (value || document.hasFocus()) selected = value || '';
  });
  document.addEventListener('copy', () => {
    const text = window.getSelection()?.toString();
    if (text) action('copy', {text});
  });
  scroll.addEventListener('contextmenu', event => {
    const text = window.getSelection()?.toString();
    if (!text) return;
    event.preventDefault();
    action('popup', {name: 'selection', text, ...popupPosition(event)});
  });
  document.addEventListener('keydown', event => {
    if (event.key !== 'Enter' || !event.metaKey || event.ctrlKey || event.altKey || event.isComposing ||
        preview.open || !state.editable) return;
    event.preventDefault();
    action('command', {name: event.shiftKey ? 'queuePrompt' : 'send'});
  });
  document.addEventListener('click', event => {
    const link = event.target.closest('a[href]');
    if (!link) return;
    event.preventDefault();
    action('link', {url: link.getAttribute('href')});
  });

  window.webviewCanvas = {
    receive(method, value) {
      if (method === 'chat/update') return apply(value);
      if (method === 'chat/selection') return window.getSelection()?.toString() || selected;
      if (method === 'chat/appearance') setAppearance(value);
      if (method === 'chat/visibility') { hostVisible = value; updateActivityClock(); }
      if (method === 'chat/scroll') {
        if (Number.isInteger(value?.page) || Number.isInteger(value?.item)) {
          follow = false;
          scroll.scrollTop += Number.isInteger(value.page) ? value.page * scroll.clientHeight * .88 : value.item * 50;
          if (scroll.scrollTop < 1) loadHistory(-1);
        } else latest();
      }
      return null;
    },
    reply(id, value, failure) {
      const entry = pending.get(id);
      if (!entry) return;
      pending.delete(id);
      clearTimeout(entry.timer);
      if (failure) entry.reject(new Error(failure));
      else entry.resolve(value);
    }
  };

  renderChrome();
  send({method: 'ready'});
})();
