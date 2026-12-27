/* Linked views selection library. Indices always refer to the full canonical cell order. */
(function () {
  'use strict';
  const schema = 'cerebronexus-linked-selections-v1';
  const byId = id => document.getElementById(id);
  const pause = () => new Promise(resolve => setTimeout(resolve, 0));
  const pending = new Map();
  let api, state, serial = 0, bound = false, epoch = 0;
  const fmt = n => n.toLocaleString('en-US');
  const idKey = id => JSON.stringify([id.cells, id.order, id.pack, id.n]);
  const contextKey = () => JSON.stringify(api.context());
  function reset() {
    ++epoch;
    state?.dialog.remove();
    state = null;
    const host = byId('cv-saved');
    if (host) { host.replaceChildren(); host.hidden = true; }
    for (const finish of pending.values()) finish({error:'Dataset changed.'});
  }
  function ensure(ok, text) { if (!ok) throw new Error(text); }
  function live(s) {
    ensure(s === state && s.key === contextKey(), 'The dataset changed. Reopen Linked views.');
  }
  function request(s, action, rule) {
    live(s);
    if (!bound) {
      Shiny.addCustomMessageHandler('cv_selection_reply', message => {
        const finish = pending.get(message.id);
        if (finish) finish(message.result);
      });
      bound = true;
    }
    return new Promise((resolve, reject) => {
      const id = ++serial;
      const timer = setTimeout(() => {
        pending.delete(id);
        reject(new Error('Selection timed out. Please retry.'));
      }, 120000);
      pending.set(id, answer => {
        clearTimeout(timer);
        pending.delete(id);
        if (answer.error) reject(new Error(answer.error));
        else resolve(answer);
      });
      Shiny.setInputValue('cv_selection_request', {
        id, action, dataset_context: api.context(),
        prefix: action === 'genes' ? rule : undefined,
        rule: action === 'evaluate' ? JSON.stringify(rule) : undefined
      }, {priority: 'event'});
    });
  }

  // Local snapshots are isolated by both content and cell order. No barcodes
  // or expression vectors are copied into browser storage.
  function storage(s, write) {
    return new Promise((resolve, reject) => {
      const open = indexedDB.open(schema, 1);
      open.onupgradeneeded = () => open.result.createObjectStore('libraries');
      open.onerror = () => reject(open.error);
      open.onsuccess = () => {
        const db = open.result;
        const tx = db.transaction('libraries', write ? 'readwrite' : 'readonly');
        const store = tx.objectStore('libraries'), key = idKey(s.identity);
        const op = write ? store.put(s.saved, key) : store.get(key);
        tx.oncomplete = () => { db.close(); resolve(op.result); };
        tx.onabort = () => { db.close(); reject(tx.error); };
      };
    });
  }
  function encode(bytes) {
    let str = '';
    for (let i = 0; i < bytes.length; i += 32768) {
      str += String.fromCharCode.apply(null, bytes.subarray(i, i + 32768));
    }
    return btoa(str);
  }
  function decode(text, n) {
    const size = Math.ceil(n / 8);
    ensure(typeof text === 'string' && text.length === 4 * Math.ceil(size / 3), 'Invalid selection size.');
    const str = atob(text);
    ensure(str.length === size && (!(n % 8) || str.charCodeAt(size - 1) < (1 << (n % 8))),
      'Selection outside the dataset.');
    const bytes = new Uint8Array(size);
    for (let i = 0; i < size; i++) bytes[i] = str.charCodeAt(i);
    return bytes;
  }
  function combine(a, b, op, n) {
    const out = new Uint8Array(a.length);
    for (let i = 0; i < a.length; i++) {
      if (op === 'Intersection') out[i] = a[i] & b[i];
      else if (op === 'Union') out[i] = a[i] | b[i];
      else if (op === 'Difference') out[i] = a[i] & ~b[i];
      else if (op === 'Complement') out[i] = ~a[i];
      else throw new Error('Unknown set operation.');
    }
    if (n % 8) out[out.length - 1] &= (1 << (n % 8)) - 1;
    return out;
  }
  async function snapshot(s) {
    const selected = api.current();
    ensure(selected && selected.size, 'First select cells in a linked panel.');
    const bytes = new Uint8Array(Math.ceil(s.identity.n / 8));
    let count = 0, start = performance.now();
    for (const i of selected) {
      bytes[i >> 3] |= 1 << (i & 7);
      if (++count % 8192 === 0 && performance.now() - start > 5) {
        await pause(); live(s); start = performance.now();
      }
    }
    ensure(api.current() === selected, 'Selection changed. Try again.');
    return bytes;
  }
  async function resolveBits(s, item) {
    if (!item) return snapshot(s);
    if (!item.bits) {
      const answer = await request(s, 'evaluate', item.rule);
      live(s);
      item.bits = answer.bits;
      item.count = answer.count;
    }
    return decode(item.bits, s.identity.n);
  }
  async function materialize(bytes, check) {
    const selected = new Set();
    let start = performance.now();
    for (let i = 0; i < bytes.length; i++) {
      let mask = bytes[i];
      while (mask) {
        selected.add(8 * i + 31 - Math.clz32(mask & -mask));
        mask &= mask - 1;
      }
      if (i % 1024 === 0 && performance.now() - start > 5) {
        await pause(); check(); start = performance.now();
      }
    }
    return selected;
  }

  function node(tag, text, cls) {
    const el = document.createElement(tag);
    if (text != null) el.textContent = text;
    if (cls) el.className = cls;
    return el;
  }
  function button(text, fn, cls) {
    const el = node('button', text, cls);
    el.type = 'button';
    el.onclick = () => run(fn);
    return el;
  }
  function select(label, options) {
    const el = node('select');
    el.setAttribute('aria-label', label);
    options.forEach(x => el.add(new Option(x, x)));
    return el;
  }
  function input(label, value) {
    const el = node('input');
    el.placeholder = label;
    el.setAttribute('aria-label', label);
    el.value = value || '';
    return el;
  }
  function message(text) {
    const el = state.dialog.open ? state.info : state.notice;
    el.textContent = text;
    el.title = text;
  }
  async function run(fn) {
    const s = state;
    if (!s) return;
    const action = ++serial;
    s.action = action;
    try {
      live(s);
      message('');
      await fn();
    } catch (e) {
      if (s === state && action === s.action) message(e.message);
    }
  }
  function all(s) { return s.presets.concat(s.saved); }
  function validName(name) {
    ensure(typeof name === 'string' && name.trim() && name.length <= 80, 'Enter a name of 1–80 characters.');
    return name.trim();
  }
  async function save(s, items) {
    live(s);
    const names = new Set(all(s).map(x => x.name));
    for (const item of items) {
      item.name = validName(item.name);
      ensure(!names.has(item.name), 'Name already in use: ' + item.name);
      names.add(item.name);
    }
    await replaceSaved(s, s.saved.concat(items));
  }

  async function replaceSaved(s, next) {
    live(s);
    const previous = s.saved;
    s.saved = next;
    render(s);
    if (s.sessionOnly) return;
    try { await storage(s, true); }
    catch (error) {
      if (s.saved === next) {
        s.saved = previous;
        render(s);
      }
      throw new Error('Could not update browser storage. Check site permissions or storage space.');
    }
  }

  // Removing a shortcut leaves the plotted cohort intact. Presets belong to
  // the dataset and never enter this path.
  async function removeSaved(s, item) {
    const index = s.saved.indexOf(item);
    if (index < 0) return;
    ++epoch;
    await replaceSaved(s, s.saved.filter(x => x !== item));
    if (s !== state) return;
    if (s.dialog.open) openBuilder(s, 'Saved selections');
    const undo = button('Undo', async () => {
      ensure(!all(s).some(x => x.name === item.name), 'Name already in use.');
      const restored = s.saved.slice();
      restored.splice(index, 0, item);
      await replaceSaved(s, restored);
      if (s.dialog.open) openBuilder(s, 'Saved selections');
      toast.remove();
    });
    const toast = node('div', null, 'cv-library-toast');
    toast.setAttribute('role','status');
    toast.append(node('span', 'Deleted “' + item.name + '”'), undo);
    const parent = s.dialog.open ? s.dialog : s.undo;
    parent.append(toast);
    setTimeout(() => toast.remove(), 9000);
  }
  async function apply(s, item, saveName, operands) {
    const ticket = ++epoch, original = api.current();
    function check() {
      live(s);
      ensure(ticket === epoch && original === api.current(), 'Selection changed. Try again.');
    }
    message('Calculating…');
    let bytes;
    if (operands) {
      const a = await resolveBits(s, operands.a);
      const b = operands.op === 'Complement' ? null : await resolveBits(s, operands.b);
      bytes = combine(a, b, operands.op, s.identity.n);
    } else bytes = await resolveBits(s, item);
    check();
    const selected = await materialize(bytes, check);
    check();
    item.count = selected.size;
    if (!selected.size) {
      render(s);
      message('0 matches. Current selection unchanged.');
      return;
    }
    if (saveName != null) {
      await save(s, [{name: saveName, bits: encode(bytes), count: selected.size,
        rule: item.rule, operation: item.operation}]);
      check();
    }
    s.dialog.close();
    message('');
    s.active = selected;
    s.activeName = saveName ? saveName.trim() : item.name;
    api.apply(selected, s.activeName);
    render(s);
  }

  function render(s) {
    if (s !== state) return;
    const chips = s.chips;
    const scroll = chips.scrollLeft;
    const focused = document.activeElement;
    let activeButton;
    chips.replaceChildren();
    for (const item of all(s)) {
      const author = s.presets.includes(item);
      const wrapper = node('div', null, 'cv-chip-wrap');
      const el = button('',
        () => apply(s, item), 'cv-library-chip');
      el.append(node('span', item.name, 'cv-chip-name'));
      if (item.count != null) el.append(node('span', fmt(item.count), 'cv-chip-count'));
      el.title = (author ? 'Author preset' : 'Saved selection') + ' · ' + item.name;
      const active = api.current() === s.active && item.name === s.activeName;
      el.setAttribute('aria-pressed', String(active));
      if (active) activeButton = el;
      wrapper.append(el);
      if (!author) {
        const remove = button('×', () => removeSaved(s,item), 'cv-chip-remove');
        remove.title = 'Delete ' + item.name;
        remove.setAttribute('aria-label',remove.title);
        wrapper.append(remove);
      }
      chips.append(wrapper);
    }
    chips.scrollLeft = scroll;
    if (activeButton) {
      if (focused?.classList.contains('cv-library-chip')) activeButton.focus({preventScroll:true});
      const left = activeButton.parentElement.offsetLeft;
      const end = left + activeButton.parentElement.offsetWidth;
      if (left < scroll) chips.scrollLeft = left;
      else if (end > scroll + chips.clientWidth) chips.scrollLeft = end - chips.clientWidth;
    }
    s.save.disabled = !api.current()?.size;
  }

  function exportFile(s) {
    ensure(s.saved.length, 'Save a selection first.');
    const data = JSON.stringify({schema, identity:s.identity, selections:s.saved});
    const link = node('a');
    link.download = 'linked-selections.json';
    link.href = URL.createObjectURL(new Blob([data], {type:'application/json'}));
    link.click();
    setTimeout(() => URL.revokeObjectURL(link.href), 5000);
  }
  async function importFile(s, file) {
    ensure(file.size <= 64 * 1024 * 1024, 'File exceeds 64 MB.');
    const data = JSON.parse(await file.text());
    ensure(data?.schema === schema && data.identity && idKey(data.identity) === idKey(s.identity),
      'This file belongs to a different dataset or cell order.');
    ensure(Array.isArray(data.selections) && data.selections.length, 'No selections in file.');
    const items = [];
    for (const raw of data.selections) {
      live(s);
      const bytes = decode(raw.bits, s.identity.n);
      let count = 0;
      for (let v of bytes) while (v) { count++; v &= v - 1; }
      ensure(count && count === raw.count, 'Membership count mismatch.');
      if (raw.rule) {
        ensure(['all','any'].includes(raw.rule.mode) && Array.isArray(raw.rule.terms) &&
          raw.rule.terms.length && raw.rule.terms.length <= 32 &&
          raw.rule.terms.every(t => ['meta','gene'].includes(t.kind) &&
            ['==','!=','>','>=','<','<='].includes(t.op) &&
            typeof t.field === 'string' && typeof t.value === 'string'), 'Invalid rule.');
      }
      items.push({name:raw.name, bits:raw.bits, count, rule:raw.rule,
        operation: typeof raw.operation === 'string' ? raw.operation : undefined});
      await pause();
    }
    await save(s, items);
    openBuilder(s, 'Saved selections');
  }

  function buildRules(s, body, name, rule) {
    const mode = select('Match', ['All conditions','Any condition']);
    mode.selectedIndex = rule?.mode === 'any' ? 1 : 0;
    const rows = node('div'), fields = node('datalist');
    let uid = 0;
    fields.id = 'cv-rule-fields';
    function add(term) {
      ensure(rows.children.length < 32, 'Maximum 32 conditions.');
      const row = node('div', null, 'cv-rule-row');
      const kind = select('Source', ['Metadata','Gene']);
      const field = input('Field', term?.field);
      const op = select('Operator', ['==','!=','>','>=','<','<=']);
      const value = input('Value', term?.value);
      const suggestions = node('datalist'), symbols = node('datalist');
      symbols.id = 'cv-symbols-' + (++uid);
      suggestions.id = 'cv-values-' + uid;
      value.setAttribute('list', suggestions.id);
      let delay;
      function suggest() {
        clearTimeout(delay);
        suggestions.replaceChildren();
        if (!kind.selectedIndex) {
          const options = s.choices?.[field.value];
          if (Array.isArray(options)) options.forEach(x => suggestions.append(new Option(x,x)));
          return;
        }
        const prefix = field.value.trim();
        if (!prefix) return;
        delay = setTimeout(async () => {
          if (!row.isConnected) return;
          try {
            const result = await request(s,'genes',prefix);
            if (field.value.trim() === prefix && kind.selectedIndex) {
              symbols.replaceChildren(...result.genes.map(x => new Option(x,x)));
            }
          } catch (_) { /* Exact free-text symbols remain usable. */ }
        }, 240);
      }
      field.oninput = suggest;
      value.onfocus = suggest;
      if (term) { kind.selectedIndex = term.kind === 'gene' ? 1 : 0; op.value = term.op; }
      function setSource() {
        field.placeholder = kind.selectedIndex ? 'Gene symbol' : 'Metadata column';
        field.setAttribute('list', kind.selectedIndex ? symbols.id : fields.id);
        suggestions.replaceChildren();
      }
      kind.onchange = () => { field.value = ''; setSource(); };
      setSource();
      row.read = () => ({kind:kind.selectedIndex ? 'gene' : 'meta', field:field.value.trim(),
        op:op.value, value:value.value});
      const remove = button('×', () => row.remove());
      remove.setAttribute('aria-label','Remove condition');
      row.append(kind, field, op, value, remove, suggestions, symbols);
      rows.append(row);
    }
    (rule?.terms || [null]).forEach(add);
    function submit(saveIt) {
      const terms = Array.from(rows.children, row => row.read());
      ensure(terms.length && terms.every(t => t.field && t.value !== ''), 'Complete each condition.');
      return apply(s, {name:'Conditions', rule:{mode:mode.selectedIndex ? 'any' : 'all', terms}},
        saveIt ? validName(name.value) : null);
    }
    body.append(mode, fields, rows, button('+ Condition', () => add()),
      node('p','Rules use all cells, including hidden cells. Gene values come from the expression matrix before display scaling.'),
      name, button('Apply', () => submit(false)), button('Save & apply', () => submit(true),'primary'));
    if (!s.fields) s.fields = request(s,'fields').then(x => {
      s.choices = x.choices;
      return x.fields;
    }).catch(e => { s.fields = null; throw e; });
    s.fields.then(list => list.forEach(f => fields.append(new Option(f,f)))).catch(e => {
      if (s === state) message(e.message);
    });
  }

  function openBuilder(s, tab, copy) {
    const dlg = s.dialog;
    dlg.replaceChildren();
    const head = node('div', null, 'cv-library-head');
    const close = button('Close', () => dlg.close());
    head.append(node('strong','Selection Builder'), close);
    const tabs = node('div', null, 'cv-library-tabs');
    for (const title of ['Conditions','Set operations','Manual','Saved selections']) {
      const el = button(title, () => openBuilder(s,title));
      el.setAttribute('aria-pressed',String(tab === title));
      tabs.append(el);
    }
    const body = node('div',null,'cv-library-body');
    const name = input('Selection name', copy ? copy.name + ' copy' : '');
    name.maxLength = 80;
    s.info.textContent = '';
    dlg.append(head,tabs,body,s.info);
    if (tab === 'Conditions') buildRules(s,body,name,copy?.rule);
    if (tab === 'Manual') {
      body.append(node('p',fmt(api.current()?.size || 0) + ' selected cells. Save the current selection as a fixed snapshot.'),
        name, button('Save selection',async () => {
          const label = validName(name.value), selected = api.current();
          const bits = encode(await snapshot(s));
          await save(s,[{name:label,bits,count:selected.size}]);
          s.active = selected; s.activeName = label;
          render(s); dlg.close();
        },'primary'));
    }
    if (tab === 'Set operations') {
      const list = [null,...all(s)];
      const options = list.map(x => x ? x.name : 'Current selection');
      const a = select('Set A',options), b = select('Set B',options);
      b.selectedIndex = Math.min(1,options.length-1);
      const op = select('Operation',['Intersection','Union','Difference','Complement']);
      op.onchange = () => { b.disabled = op.value === 'Complement'; };
      function submit(saveIt) {
        const description = op.value + '(' + a.value + (b.disabled ? '' : ', ' + b.value) + ')';
        return apply(s,{name:op.value,operation:description},saveIt ? validName(name.value) : null,
          {a:list[a.selectedIndex], b:list[b.selectedIndex], op:op.value});
      }
      body.append(a,op,b,node('p','Difference removes B from A. Complement includes every cell outside A, even if hidden.'),
        name,button('Apply',()=>submit(false)),button('Save & apply',()=>submit(true),'primary'));
    }
    if (tab === 'Saved selections') {
      body.append(node('p','Saved in this browser for this site and dataset. Export your snapshots and rules to share them or move to another server. Author presets travel with the dataset.'));
      const file = node('input');
      file.type = 'file'; file.accept = '.json'; file.hidden = true;
      file.onchange = () => {
        const selected = file.files[0]; file.value = '';
        if (selected) run(() => importFile(s,selected));
      };
      body.append(button('Export JSON',()=>exportFile(s)),button('Import JSON',()=>file.click()),file);
      const list = node('div', null, 'cv-library-list');
      for (const item of all(s)) {
        const author = s.presets.includes(item);
        const row = node('div',null,'cv-library-item');
        const label = node('span',item.name + (author ? ' · Preset' : ' · ' + fmt(item.count)));
        label.title = item.operation || item.name;
        row.append(label,button('Apply',()=>apply(s,item)));
        if (item.rule) row.append(button('View rule',()=>openBuilder(s,'Conditions',item)));
        if (!author) {
          const remove = button('Delete', () => removeSaved(s, item));
          row.append(remove);
        }
        list.append(row);
      }
      body.append(list);
    }
    if (!dlg.open) dlg.showModal();
  }

  async function start(detail) {
    if (!detail.complete || !detail.painted || !api?.context()) return;
    const key = contextKey();
    if (state?.key === key) return;
    const host = byId('cv-saved');
    if (!host) return;
    reset();
    const s = state = {key, dialog:node('dialog',null,'cv-library-dialog'), saved:[],
      chips:node('div',null,'cv-library-chips'), notice:node('span',null,'cv-library-notice'),
      info:node('div',null,'cv-library-info')};
    try {
      const catalog = await request(s,'catalog');
      live(s);
      s.identity = catalog.identity;
      s.presets = Array.isArray(catalog.presets) ? catalog.presets : [];
      try { s.saved = (await storage(s,false)) || []; }
      catch (_) { s.sessionOnly = true; }
      live(s);
      document.body.append(s.dialog);
      s.dialog.setAttribute('aria-label','Selection Builder');
      s.dialog.onclose = () => { epoch++; };
      s.info.setAttribute('role','status');
      s.save = button('Save current',()=>openBuilder(s,'Manual'));
      s.undo = node('div', null, 'cv-library-undo');
      if (s.sessionOnly) host.append(node('span', 'Session only', 'cv-library-notice'));
      host.append(s.undo, button('＋ Selection Builder',()=>openBuilder(s,'Conditions'),'cv-library-launch'),
        s.chips,s.notice,s.save,button('Saved selections',()=>openBuilder(s,'Saved selections')));
      host.hidden = false;
      render(s);
    } catch (e) {
      if (state !== s) return;
      state = null;
      host.hidden = false;
      const retry = node('button','Retry selections');
      retry.type = 'button'; retry.title = e.message;
      retry.onclick = () => start(detail);
      host.replaceChildren(retry);
    }
  }
  window.CBSelections = {
    reset,
    connect(bridge) {
      api = bridge;
      window.addEventListener('cerebro:linkedviews-ready', e => start(e.detail));
    },
    changed(selection) {
      if (!state?.save) return;
      state.save.disabled = !selection?.size;
      if (selection !== state.active) {
        state.active = null;
        state.activeName = null;
        state.chips.querySelectorAll('[aria-pressed=true]').forEach(el => el.setAttribute('aria-pressed','false'));
      }
    }
  };
})();
