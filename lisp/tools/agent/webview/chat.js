(() => {
  'use strict';
  const scroll = document.querySelector('#scroll');
  const transcript = document.querySelector('#transcript');
  const more = document.querySelector('#more');
  const markdown = window.markdownit({html: false, linkify: false});
  const rows = new Map();
  const pending = new Map();
  const imageSources = new Map();
  const preview = document.querySelector('#preview');
  let next = 0;
  let state = {revision: -1};
  let follow = true;
  let readingEarlier = false;
  let exhausted = false;
  let missedRows = false;
  let loadingState = false;
  let activityClock;
  let hostVisible = true;
  let error = '';
  let chromeSignature = '';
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
    const node = [...scroll.querySelectorAll('article')].find(row => row.getBoundingClientRect().bottom > edge);
    return node ? {node, offset: node.getBoundingClientRect().top - edge} : null;
  }

  function restoreReadingAnchor(anchor) {
    if (follow) scroll.scrollTop = scroll.scrollHeight;
    else if (anchor?.node.isConnected) {
      scroll.scrollTop += anchor.node.getBoundingClientRect().top - scroll.getBoundingClientRect().top - anchor.offset;
    }
  }

  function renderMarkdown(node, body) {
    node.innerHTML = markdown.render(body ?? '');
    for (const image of node.querySelectorAll('img[src]')) {
      const url = image.getAttribute('src');
      image.removeAttribute('src');
      const label = image.alt || image.title || 'Image';
      const control = button(label, () => previewImage(url, label), 'Preview image');
      control.className = 'image-preview';
      image.replaceWith(control);
      imageSource(url).then(source => {
        if (source?.startsWith('data:image/') && control.isConnected) {
          image.src = source;
          control.replaceChildren(image);
        }
      });
    }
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
    clearInterval(activityClock);
    const node = document.querySelector('#status');
    if (node && hostVisible && !document.hidden) node.textContent = activityText();
    if (node && hostVisible && !document.hidden && state.status === 'Running' && state.activityStart &&
        !state.permissions?.length && !state.questions?.length) {
      activityClock = setInterval(() => {
        node.textContent = activityText();
      }, 1000);
    }
  }

  function renderChrome() {
    const {rows: _, revision: __, first: ___, snapshot: ____, ...chrome} = state;
    const signature = JSON.stringify([chrome, error, follow]);
    if (signature === chromeSignature) return;
    chromeSignature = signature;
    for (const [key, color] of Object.entries(state.colors ?? {})) {
      if (color && CSS.supports('color', color)) document.documentElement.style.setProperty(`--${key}`, color);
    }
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
    const welcome = document.querySelector('#welcome');
    if (!state.logo) welcome.replaceChildren();
    else if (!welcome.firstChild) {
      const details = document.createElement('details');
      const summary = document.createElement('summary');
      const logo = document.createElement('pre');
      summary.textContent = state.name || 'Agent Shell';
      logo.id = 'logo';
      logo.textContent = state.logo;
      details.append(summary, logo);
      welcome.append(details);
    }
    const requests = document.querySelector('#requests');
    const approvalsOpen = requests.querySelector('.approval-group')?.open ?? false;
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
    const footer = document.querySelector('footer');
    const status = document.createElement('span');
    const running = state.status === 'Running';
    status.id = 'status';
    status.className = running ? 'running' : '';
    status.textContent = activityText();
    const metadata = document.createElement('div');
    metadata.className = 'metadata';
    if (state.editable) metadata.append(button('❯', () => action('focus'), 'Focus Emacs prompt'));
    metadata.append(status);
    if (state.context || state.cost) {
      const usage = document.createElement('span');
      usage.className = 'muted';
      usage.textContent = [state.context, state.cost].filter(Boolean).join(' · ');
      metadata.append(usage);
    }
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
    if (!follow) metadata.append(button('↓ Latest', latest, 'Jump to latest message'));
    if (state.queued) metadata.append(command(`Queue (${state.queued})`, 'queue'));
    if (running) controls.append(command('Stop', 'stop'));
    if (state.editable) {
      const sendLabel = running ? ({queue: 'Queue', steer: 'Steer'}[state.busySubmit] || 'Send') : 'Send';
      const submit = button(sendLabel, () => action('command', {name: 'send'}), state.codexKeys ? `${sendLabel} · ↩` : `${sendLabel} · ⌘↩`);
      submit.className = 'send';
      controls.append(menu('Attach', 'prompt', 'Prompt actions'), command('Paste', 'paste'), submit);
    }
    footer.append(controls);
    updateActivityClock();
  }

  function renderRow(row, old) {
    const node = old?.node ?? document.createElement('article');
    const open = node.querySelector('details')?.open ?? false;
    node.className = row.kind;
    if (row.kind === 'tool') {
      const details = document.createElement('details');
      const summary = document.createElement('summary');
      const status = document.createElement('span');
      status.className = row.status || '';
      const label = row.status === 'in_progress' ? 'running' : row.status;
      status.textContent = label && label !== 'completed' ? `● ${label} · ` : '● ';
      summary.append(status, document.createTextNode(row.title || 'Tool'));
      const body = document.createElement('div');
      renderMarkdown(body, row.body);
      details.append(summary, body);
      const output = document.createElement('div');
      output.className = 'tool-output';
      details.append(output);
      let loaded = false;
      details.addEventListener('toggle', async () => {
        if (!details.open || loaded) return;
        loaded = true;
        const data = await action('tool', {id: row.id});
        if (!data) { loaded = false; return; }
        if (data.command) {
          const commandLine = document.createElement('pre');
          commandLine.textContent = `$ ${data.command}`;
          output.append(commandLine);
        }
        if (data.output) {
          const content = document.createElement('div');
          renderMarkdown(content, data.output);
          output.append(content);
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
          output.append(button('Copy diff', () => action('copy', {text: data.diff})), diff);
        }
        for (const path of data.paths ?? []) {
          if (/\.(png|jpe?g|gif|webp|avif)$/i.test(path)) {
            output.append(button(path, () => previewImage(path, path.split('/').at(-1))), document.createElement('br'));
            continue;
          }
          const link = document.createElement('a');
          link.textContent = path;
          link.href = path;
          output.append(link, document.createElement('br'));
        }
        if (!output.firstChild) output.textContent = 'No output recorded';
      });
      details.open = open;
      node.replaceChildren(details);
    } else if (row.kind === 'thought') {
      const details = document.createElement('details');
      const summary = document.createElement('summary');
      const body = document.createElement('div');
      summary.textContent = row.title || 'Thinking';
      renderMarkdown(body, row.body);
      details.append(summary, body);
      details.open = open;
      node.replaceChildren(details);
    } else if (row.kind === 'user' || row.kind === 'notice') {
      node.textContent = row.body ?? '';
    } else {
      renderMarkdown(node, row.body);
      if (row.title) {
        const heading = document.createElement('strong');
        heading.textContent = row.title;
        node.prepend(heading);
      }
    }
    if (!old) {
      const next = [...rows.values()].find(candidate => candidate.id > row.id);
      transcript.insertBefore(node, next?.node ?? null);
    }
    return node;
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
    if (missedRows) { requestState(); return; }
    for (const [id, row] of rows) {
      if (id < state.first) { row.node.remove(); rows.delete(id); }
    }
    scroll.scrollTop = scroll.scrollHeight;
    renderChrome();
  }

  async function loadEarlier() {
    if (readingEarlier || exhausted || !state.earlier) return;
    readingEarlier = true;
    more.disabled = true;
    const page = await action('history');
    if (page) {
      const height = scroll.scrollHeight;
      const body = document.createElement('article');
      renderMarkdown(body, page.body);
      if (page.body) more.after(body);
      scroll.scrollTop += scroll.scrollHeight - height;
      exhausted = !page.earlier;
    }
    more.hidden = exhausted;
    more.disabled = false;
    readingEarlier = false;
  }

  function apply(packet) {
    if (!packet || packet.revision < state.revision) return true;
    const anchor = readingAnchor();
    state = packet;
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
      const body = 'append' in input ? old.body + input.append : input.body;
      const row = {...input, body};
      row.node = renderRow(row, old);
      rows.set(row.id, row);
    }
    if (!follow) {
      for (const [id, row] of rows) {
        if (rows.size <= 120) break;
        if (id < packet.first && row.node.getBoundingClientRect().bottom < scroll.getBoundingClientRect().top) {
          row.node.remove(); rows.delete(id);
        }
      }
    }
    renderChrome();
    more.hidden = !packet.earlier || exhausted;
    if (follow) latest();
    else restoreReadingAnchor(anchor);
    return complete;
  }

  more.addEventListener('click', loadEarlier);
  scroll.addEventListener('scroll', () => {
    const nearBottom = scroll.scrollHeight - scroll.scrollTop - scroll.clientHeight < 12;
    if (!follow && nearBottom && missedRows) latest();
    follow = nearBottom;
    renderChrome();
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
          if (scroll.scrollTop < 1) loadEarlier();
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
