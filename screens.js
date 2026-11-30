'use strict';
/* ==========================================================================
   CASIO fx-991ES PLUS C — 2D Natural-V.P.A.M. MathEditor & Screen Widgets
   Supports 14 interactive 2D templates (frac, mixed, sqrt, cbrt, xroot, pow,
   exp10, expe, logab, abs, ddx, integ, sigma, prod) + LineIO fallback +
   Menu, DigitAsk, ContrastScreen, CodeList, Message, Prompt, ResultList, Grid.
   ========================================================================== */

const esc = s => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;');
const curHTML = ins => `<span class="cur${ins ? '' : ' ow'}"></span>`;
const isTpl = x => typeof x === 'object' && x !== null && !!x.tpl;

const TPL_SPEC = {
  frac:  { n: 2, grab: true,  vert: { d0: 1, u1: 0 } },
  mixed: { n: 3, grab: false, vert: { d1: 2, u2: 1 } },
  sqrt:  { n: 1, grab: false },
  cbrt:  { n: 1, grab: false },
  xroot: { n: 2, grab: true,  vert: { d0: 1, u1: 0 } },
  pow:   { n: 1, grab: false },
  exp10: { n: 1, grab: false },
  expe:  { n: 1, grab: false },
  logab: { n: 2, grab: false, vert: { u0: 1, d1: 0 } },
  abs:   { n: 1, grab: false },
  ddx:   { n: 2, grab: false },
  integ: { n: 3, grab: false, vert: { u1: 2, d2: 1, u0: 2, d0: 1 } },
  sigma: { n: 3, grab: false, vert: { u1: 2, d2: 1, u0: 2, d0: 1 } },
  prod:  { n: 3, grab: false, vert: { u1: 2, d2: 1, u0: 2, d0: 1 } },
};

const ACT_TO_TPL = {
  '@frac': 'frac', '@mixed': 'mixed', '√(': 'sqrt', '∛(': 'cbrt', 'ˣ√(': 'xroot',
  '^(': 'pow', '10^(': 'exp10', 'e^(': 'expe', '@logab': 'logab', 'Abs(': 'abs',
  'd/dx(': 'ddx', '∫(': 'integ', 'Σ(': 'sigma', 'Π(': 'prod',
};

const LINE_FALLBACK = { '@frac': '⌟', '@mixed': '⌟', '@logab': 'log(' };

function grabTerm(list, idx) {
  let j = idx;
  while (j > 0) {
    const it = list[j - 1];
    if (isTpl(it)) { j--; continue; }
    const k = T[it] && T[it].k;
    if (it === ')') {
      let d = 1, p = j - 2;
      while (p >= 0 && d > 0) {
        const x = list[p];
        if (!isTpl(x)) {
          if (x === ')') d++;
          else if (x === '(' || (T[x] && T[x].k === 'f')) d--;
        }
        p--;
      }
      j = p + 1;
      continue;
    }
    if ((it === 'neg' || it === '−' || it === '+') && j >= 2 && list[j - 2] === 'E') { j -= 2; continue; }
    if (k === 'd' || k === 'h' || k === 'v' || k === 'p' || k === 'c' || (typeof it === 'string' && (it.startsWith('k') || it.startsWith('cv')))) {
      j--;
      continue;
    }
    break;
  }
  return j;
}

function renderTok(tok) {
  if (tok === 'E') return '<span class="e10">×10</span>';
  if (tok === 'neg') return '<span class="neg">−</span>';
  return esc(tokText(tok));
}

function flattenSlot(slot) {
  const out = [];
  for (const it of slot) {
    if (!isTpl(it)) {
      if (typeof it === 'string' && !it.startsWith('→')) out.push(it);
      continue;
    }
    const s = it.slots.map(sl => {
      const f = flattenSlot(sl);
      if (!f.length) cerr(ERR.SYN);
      return f;
    });
    switch (it.tpl) {
      case 'frac':  out.push('(', '(', ...s[0], ')', '÷', '(', ...s[1], ')', ')'); break;
      case 'mixed': out.push('(', '(', ...s[0], ')', '⌟', '(', ...s[1], ')', '⌟', '(', ...s[2], ')', ')'); break;
      case 'sqrt':  out.push('√(', ...s[0], ')'); break;
      case 'cbrt':  out.push('∛(', ...s[0], ')'); break;
      case 'xroot': out.push('(', '(', ...s[0], ')', 'ˣ√(', ...s[1], ')', ')'); break;
      case 'pow':   out.push('^(', ...s[0], ')'); break;
      case 'exp10': out.push('10^(', ...s[0], ')'); break;
      case 'expe':  out.push('e^(', ...s[0], ')'); break;
      case 'logab': out.push('log(', ...s[0], ',', ...s[1], ')'); break;
      case 'abs':   out.push('Abs(', ...s[0], ')'); break;
      case 'ddx':   out.push('d/dx(', ...s[0], ',', ...s[1], ')'); break;
      case 'integ': out.push('∫(', ...s[0], ',', ...s[1], ',', ...s[2], ')'); break;
      case 'sigma': out.push('Σ(', ...s[0], ',', ...s[1], ',', ...s[2], ')'); break;
      case 'prod':  out.push('Π(', ...s[0], ',', ...s[1], ',', ...s[2], ')'); break;
    }
  }
  return out;
}

function countItems(slot) {
  let n = 0;
  for (const it of slot) n += isTpl(it) ? 1 + it.slots.reduce((s, a) => s + countItems(a), 0) : 1;
  return n;
}

const slotEmpty = node => node.slots.every(sl => sl.length === 0);

class MathEditor {
  constructor(root = []) {
    this.root = JSON.parse(JSON.stringify(root));
    this.path = [{ list: this.root, idx: this.root.length }];
    this.ins = true;
  }
  get cur() { return this.path[this.path.length - 1]; }
  isEmpty() { return this.root.length === 0; }
  clone() { return new MathEditor(this.root); }
  clear() { this.root = []; this.path = [{ list: this.root, idx: 0 }]; }
  toStart() { this.path = [{ list: this.root, idx: 0 }]; }
  toEnd() { this.path = [{ list: this.root, idx: this.root.length }]; }
  stripStore() {
    while (this.root.length && typeof this.root[this.root.length - 1] === 'string' && this.root[this.root.length - 1].startsWith('→')) {
      this.root.pop();
    }
    this.toEnd();
  }
  appendStore(lbl) { this.stripStore(); this.root.push('→' + lbl); this.toEnd(); }
  toTokens() { return flattenSlot(this.root); }

  put(a, mathIO = true) {
    if (countItems(this.root) >= 199) return;
    const tpl = mathIO ? ACT_TO_TPL[a] : null;
    if (tpl) {
      const spec = TPL_SPEC[tpl], cur = this.cur;
      const slots = Array.from({ length: spec.n }, () => []);
      let startSlot = 0;
      if (spec.grab && cur.idx > 0) {
        const j = grabTerm(cur.list, cur.idx);
        if (j < cur.idx) {
          slots[0] = cur.list.splice(j, cur.idx - j);
          cur.idx = j;
          startSlot = 1;
        }
      }
      const node = { tpl, slots };
      cur.list.splice(cur.idx, 0, node);
      cur.idx++;
      this.path.push({ list: node.slots[startSlot], idx: 0, node, slot: startSlot });
      return;
    }
    const tok = LINE_FALLBACK[a] || a;
    const cur = this.cur;
    if (this.ins || cur.idx >= cur.list.length) cur.list.splice(cur.idx, 0, tok);
    else cur.list[cur.idx] = tok;
    cur.idx++;
  }

  del() {
    const cur = this.cur;
    if (!this.ins && cur.idx < cur.list.length && !isTpl(cur.list[cur.idx])) {
      cur.list.splice(cur.idx, 1);
      return;
    }
    if (cur.idx > 0) {
      const prev = cur.list[cur.idx - 1];
      if (!isTpl(prev)) { cur.list.splice(--cur.idx, 1); return; }
      if (slotEmpty(prev)) { cur.list.splice(--cur.idx, 1); return; }
      let s = prev.slots.length - 1;
      while (s > 0 && prev.slots[s].length === 0) s--;
      this.path.push({ list: prev.slots[s], idx: prev.slots[s].length, node: prev, slot: s });
      this.del();
      return;
    }
    if (this.path.length > 1) {
      if (slotEmpty(cur.node)) {
        this.path.pop();
        const p = this.cur;
        p.list.splice(--p.idx, 1);
        return;
      }
      if (cur.slot > 0) {
        cur.slot--;
        cur.list = cur.node.slots[cur.slot];
        cur.idx = cur.list.length;
        return;
      }
      const kept = cur.node.slots[0];
      this.path.pop();
      const p = this.cur;
      p.list.splice(p.idx - 1, 1, ...kept);
      p.idx = p.idx - 1;
    }
  }

  left() {
    const cur = this.cur;
    if (cur.idx > 0) {
      const prev = cur.list[cur.idx - 1];
      if (isTpl(prev)) {
        const s = prev.slots.length - 1;
        this.path.push({ list: prev.slots[s], idx: prev.slots[s].length, node: prev, slot: s });
      } else cur.idx--;
      return;
    }
    if (this.path.length > 1) {
      if (cur.slot > 0) { cur.slot--; cur.list = cur.node.slots[cur.slot]; cur.idx = cur.list.length; }
      else { this.path.pop(); this.cur.idx--; }
    } else {
      cur.idx = cur.list.length;
    }
  }

  right() {
    const cur = this.cur;
    if (cur.idx < cur.list.length) {
      const next = cur.list[cur.idx];
      if (isTpl(next)) {
        cur.idx++;
        this.path.push({ list: next.slots[0], idx: 0, node: next, slot: 0 });
      } else cur.idx++;
      return;
    }
    if (this.path.length > 1) {
      if (cur.slot + 1 < cur.node.slots.length) { cur.slot++; cur.list = cur.node.slots[cur.slot]; cur.idx = 0; }
      else this.path.pop();
    } else {
      cur.idx = 0;
    }
  }

  vert(dir) {
    for (let d = this.path.length - 1; d >= 1; d--) {
      const fr = this.path[d], v = TPL_SPEC[fr.node.tpl].vert;
      if (v && (dir + fr.slot) in v) {
        const ns = v[dir + fr.slot];
        this.path.length = d + 1;
        fr.slot = ns;
        fr.list = fr.node.slots[ns];
        fr.idx = fr.list.length;
        return true;
      }
    }
    return false;
  }
  up() { return this.vert('u'); }
  down() { return this.vert('d'); }

  html(cursor = true) {
    const active = cursor ? this.cur : null;
    const renderSlot = (slot, isRoot) => {
      const isAct = active && active.list === slot;
      if (!slot.length) {
        if (isAct) return isRoot ? curHTML(true) : `<span class="m-box act">${curHTML(true)}</span>`;
        return isRoot ? '' : '<span class="m-box">▫</span>';
      }
      let out = '';
      slot.forEach((it, i) => {
        if (isAct && i === active.idx) out += curHTML(this.ins);
        out += isTpl(it) ? renderTpl(it) : renderTok(it);
      });
      if (isAct && active.idx === slot.length) out += curHTML(true);
      return out;
    };
    const renderTpl = n => {
      const s = n.slots.map(sl => renderSlot(sl, false));
      switch (n.tpl) {
        case 'frac':  return `<span class="m-fr"><span class="m-num">${s[0]}</span><span class="m-den">${s[1]}</span></span>`;
        case 'mixed': return `<span class="m-mix"><span class="m-wh">${s[0]}</span><span class="m-fr"><span class="m-num">${s[1]}</span><span class="m-den">${s[2]}</span></span></span>`;
        case 'sqrt':  return `<span class="m-rt"><span class="m-rad">√</span><span class="m-radb">${s[0]}</span></span>`;
        case 'cbrt':  return `<span class="m-rt"><sup class="m-ridx">3</sup><span class="m-rad">√</span><span class="m-radb">${s[0]}</span></span>`;
        case 'xroot': return `<span class="m-rt"><sup class="m-ridx">${s[0]}</sup><span class="m-rad">√</span><span class="m-radb">${s[1]}</span></span>`;
        case 'pow':   return `<sup class="m-pow">${s[0]}</sup>`;
        case 'exp10': return `<span class="m-exp">10<sup class="m-pow">${s[0]}</sup></span>`;
        case 'expe':  return `<span class="m-exp"><i>e</i><sup class="m-pow">${s[0]}</sup></span>`;
        case 'logab': return `<span class="m-log">log<sub class="m-sub">${s[0]}</sub>(${s[1]})</span>`;
        case 'abs':   return `<span class="m-abs"><span class="m-bar">|</span>${s[0]}<span class="m-bar">|</span></span>`;
        case 'ddx':   return `<span class="m-ddx"><span class="m-fr"><span class="m-num">d</span><span class="m-den">dx</span></span>(${s[0]})<span class="m-at"><sub>x=${s[1]}</sub></span></span>`;
        case 'integ': return `<span class="m-int"><span class="m-intsym">∫</span><span class="m-lim"><span class="m-hi">${s[2]}</span><span class="m-lo">${s[1]}</span></span>(${s[0]})<span class="m-dx">dx</span></span>`;
        case 'sigma': return `<span class="m-sig"><span class="m-sigcol"><span class="m-hi">${s[2]}</span><span class="m-sigsym">Σ</span><span class="m-lo">x=${s[1]}</span></span>(${s[0]})</span>`;
        case 'prod':  return `<span class="m-sig"><span class="m-sigcol"><span class="m-hi">${s[2]}</span><span class="m-sigsym">Π</span><span class="m-lo">x=${s[1]}</span></span>(${s[0]})</span>`;
      }
      return '';
    };
    return renderSlot(this.root, true);
  }
}

function editKey(ed, a) {
  if (a == null) return true;
  const mathIO = S.setup.io === 'Math' && S.mode !== 'BASE';
  if (!a.startsWith('@') || a === '@frac' || a === '@mixed' || a === '@logab') {
    ed.put(a, mathIO);
    return true;
  }
  switch (a) {
    case '@del': ed.del(); return true;
    case '@ins': ed.ins = !ed.ins; return true;
    case '@left': ed.left(); return true;
    case '@right': ed.right(); return true;
    case '@up': return ed.up();
    case '@down': return ed.down();
    case '@dms': ed.put('°', false); return true;
  }
  return false;
}

function scrollCursor(root) {
  root.querySelectorAll('.in, .gbot').forEach(line => {
    const cur = line.querySelector('.cur');
    if (!cur) { line.scrollLeft = 0; return; }
    const lr = line.getBoundingClientRect ? line.getBoundingClientRect() : null;
    const cr = cur.getBoundingClientRect ? cur.getBoundingClientRect() : null;
    if (lr && cr && lr.width) {
      const x = cr.left - lr.left + line.scrollLeft;
      if (x > line.scrollLeft + line.clientWidth - 14) line.scrollLeft = x - line.clientWidth + 14;
      else if (x < line.scrollLeft + 10) line.scrollLeft = Math.max(0, x - 10);
    }
  });
}

/* ---------- Numbered Multi-Page Menu ---------- */
class Menu {
  constructor(pages, opt = {}) {
    this.pages = Array.isArray(pages[0][0]) ? pages : [pages];
    this.p = 0;
    this.opt = opt;
  }
  render() {
    const it = this.pages[this.p], o = this.opt;
    return (
      (o.title ? `<div class="title">${o.title}</div>` : '') +
      `<div class="menu ${o.cols === 1 ? 'c1' : ''}">${it.map((x, i) => `<div data-mnum="${i + 1}">${i + 1}:${x[0]}</div>`).join('')}</div>`
    );
  }
  ind() { return { up: this.p > 0, down: this.p < this.pages.length - 1 }; }
  key(a) {
    if (a === '@ac') return pop();
    if (a === '@down' && this.p < this.pages.length - 1) return void this.p++;
    if (a === '@up' && this.p > 0) return void this.p--;
    if (/^[1-9]$/.test(a)) {
      const it = this.pages[this.p][+a - 1];
      if (it) { pop(); it[1](); }
    }
  }
}

/* ---------- Single-Digit Chooser ("Fix 0~9?") ---------- */
class DigitAsk {
  constructor(label, lo, hi, done) { Object.assign(this, { label, lo, hi, done }); }
  render() { return `<div class="msg">${this.label} ${this.lo}~${this.hi}?</div>`; }
  key(a) {
    if (a === '@ac') return pop();
    if (/^\d$/.test(a) && +a >= this.lo && +a <= this.hi) { pop(); this.done(+a); }
  }
}

/* ---------- Live LCD Contrast Adjuster ---------- */
class ContrastScreen {
  render() {
    const c = S.setup.cont;
    const bar = '▮'.repeat(c) + '▯'.repeat(10 - c);
    return `<div class="msg">CONTRAST<br><small>◀ LIGHT [${bar}] DARK ▶</small></div>`;
  }
  key(a) {
    if (a === '@left' && S.setup.cont > 1) S.setup.cont--;
    else if (a === '@right' && S.setup.cont < 10) S.setup.cont++;
    else if (a === '@ac' || a === '@exe') pop();
  }
}

/* ---------- 2-Digit Code Picker for 40 Constants / 40 Conversions ---------- */
class CodeList {
  constructor(title, items, pick) { Object.assign(this, { title, items, pick, sel: 0, code: '' }); }
  render() {
    const s = Math.min(Math.max(0, this.sel - 1), this.items.length - 3);
    const rows = this.items.slice(s, s + 3).map((x, i) =>
      `<div class="${s + i === this.sel ? 'sel' : ''}" data-cidx="${s + i + 1}">${String(s + i + 1).padStart(2, '0')}: ${x}</div>`
    ).join('');
    return `<div class="title">${this.title} &nbsp; 01~${this.items.length}: <b>${this.code}${curHTML(true)}</b></div><div class="list">${rows}</div>`;
  }
  ind() { return { up: this.sel > 0, down: this.sel < this.items.length - 1 }; }
  key(a) {
    if (a === '@ac') return pop();
    if (a === '@up') this.sel = (this.sel + this.items.length - 1) % this.items.length;
    else if (a === '@down') this.sel = (this.sel + 1) % this.items.length;
    else if (a === '@exe') { pop(); this.pick(this.sel + 1); }
    else if (a === '@del') this.code = this.code.slice(0, -1);
    else if (/^\d$/.test(a)) {
      this.code += a;
      if (this.code.length === 2) {
        const n = +this.code;
        this.code = '';
        if (n >= 1 && n <= this.items.length) { pop(); this.pick(n); }
      }
    }
  }
}

/* ---------- Casio Error / Confirm Message Box ---------- */
class Message {
  constructor(html, after) { this.html = html; this.after = after; }
  render() { return `<div class="msg">${this.html}</div>`; }
  key(a) {
    if (['@ac', '@exe', '@left', '@right'].includes(a)) {
      pop();
      if (this.after) this.after(a);
    }
  }
}

/* ---------- Interactive Variable / Parameter Prompt ("X?") ---------- */
class Prompt {
  constructor(label, cur, done, cancel) {
    Object.assign(this, { label, cur, done, cancel, ed: new MathEditor() });
  }
  render() {
    return (
      `<div class="in">${this.label} ${this.ed.html()}</div>` +
      `<div class="out">${this.cur === undefined ? '' : fmtValue(this.cur, { exact: S.setup.io === 'Math' })}</div>`
    );
  }
  key(a) {
    if (a === '@exe' || a === '@approx') {
      let v;
      try {
        v = !this.ed.isEmpty() ? evalTokens(this.ed.toTokens()) : this.cur;
        if (v === undefined) cerr(ERR.SYN);
      } catch (e) {
        return showError(e);
      }
      pop();
      this.done(v);
      return;
    }
    if (a === '@ac') {
      if (!this.ed.isEmpty()) return this.ed.clear();
      pop();
      if (this.cancel) this.cancel();
      return;
    }
    editKey(this.ed, a);
  }
}

/* ---------- Multi-Item Result Viewer (EQN Roots with S⇔D, ENG, DMS, FACT) ---------- */
class ResultList {
  constructor(items, opt = {}) {
    this.items = items;
    this.i = 0;
    this.opt = opt;
    this.view = { exact: S.setup.io === 'Math', eng: null, dms: false, fact: false };
  }
  resetView() { this.view = { exact: S.setup.io === 'Math', eng: null, dms: false, fact: false }; }
  render() {
    const [lbl, raw] = this.items[this.i];
    return `<div class="in">${this.opt.head || ''}${lbl}</div><div class="out">${fmtValue(raw, this.view)}</div>`;
  }
  ind() { return { up: this.i > 0, down: this.i < this.items.length - 1 }; }
  key(a) {
    const raw = this.items[this.i][1], isReal = isNum(raw);
    if (a === '@down' && this.i < this.items.length - 1) { this.i++; this.resetView(); }
    else if (a === '@up' && this.i > 0) { this.i--; this.resetView(); }
    else if (a === '@sd') { this.view.exact = !this.view.exact; this.view.eng = null; this.view.dms = false; this.view.fact = false; }
    else if (a === '@abc') { S.setup.frac = S.setup.frac === 'ab/c' ? 'd/c' : 'ab/c'; this.view.exact = true; this.view.fact = false; }
    else if (a === '@eng' && isReal) { this.view.eng = this.view.eng == null ? 0 : this.view.eng - 1; this.view.fact = false; }
    else if (a === '@seng' && isReal) { this.view.eng = this.view.eng == null ? 1 : this.view.eng + 1; this.view.fact = false; }
    else if (a === '@dms' && isReal) { this.view.dms = !this.view.dms; this.view.fact = false; }
    else if (a === '@fact' && isReal && fmtFact(raw)) { this.view.fact = !this.view.fact; }
    else if (a === '@exe') {
      if (this.opt.onExe) this.opt.onExe();
      else if (this.i < this.items.length - 1) { this.i++; this.resetView(); }
      else pop();
    } else if (a === '@ac' || a === '@left' || a === '@right') pop();
  }
}

/* ---------- Spreadsheet Data Grid (STAT, EQN, MATRIX, VECTOR, TABLE) ---------- */
class Grid {
  constructor(o) {
    this.o = Object.assign({ visRows: 3, after: 'down' }, o);
    this.r = 0; this.c = 0; this.top = 0; this.ed = null; this.exact = false;
  }
  nRows() { return this.o.rows(); }
  advance() {
    const n = this.nRows(), C = this.o.cols.length;
    if (this.o.after === 'right') {
      if (this.c < C - 1) this.c++;
      else if (this.r < n - 1) { this.r++; this.c = 0; }
    } else if (this.r < n - 1) this.r++;
  }
  render() {
    const o = this.o, n = this.nRows(), C = o.cols.length, vis = o.visRows;
    if (this.r < this.top) this.top = this.r;
    if (this.r >= this.top + vis) this.top = this.r - vis + 1;
    const c0 = Math.min(Math.max(0, this.c - 2), Math.max(0, C - 3)), cols = o.cols.slice(c0, c0 + 3);
    let h = (o.title ? `<div class="title">${o.title}</div>` : '') +
      '<table class="grid"><tr><th></th>' + cols.map(c => `<th>${c}</th>`).join('') + '</tr>';
    for (let r = this.top; r < Math.min(n, this.top + vis); r++) {
      h += `<tr><td class="rn">${o.rowLabel ? o.rowLabel(r) : r + 1}</td>` +
        cols.map((_, k) => {
          const c = c0 + k, v = o.get(r, c);
          return `<td class="${r === this.r && c === this.c ? 'sel' : ''}">${v === undefined || v === null ? '' : typeof v === 'string' ? v : fmtShort(v, S.setup)}</td>`;
        }).join('') + '</tr>';
    }
    h += '</table>';
    const cur = o.get(this.r, this.c);
    h += this.ed
      ? `<div class="gbot edit">${this.ed.html()}</div>`
      : `<div class="gbot">${cur === undefined || cur === null ? '' : fmtValue(cur, { exact: this.exact })}</div>`;
    return h;
  }
  ind() { return { up: this.r > 0, down: this.r < this.nRows() - 1 }; }
  key(a) {
    const o = this.o;
    if (this.ed) {
      if (a === '@exe' || a === '@approx') {
        let v;
        try { v = evalTokens(this.ed.toTokens()); } catch (e) { return showError(e); }
        try { o.set(this.r, this.c, v); } catch (e) { return showError(e); }
        this.ed = null;
        this.advance();
        return;
      }
      if (a === '@ac') { this.ed = null; return; }
      editKey(this.ed, a);
      return;
    }
    const n = this.nRows(), C = o.cols.length;
    switch (a) {
      case '@up':    this.r = this.r > 0 ? this.r - 1 : n - 1; this.exact = false; return;
      case '@down':  this.r = this.r < n - 1 ? this.r + 1 : 0; this.exact = false; return;
      case '@left':  this.c = this.c > 0 ? this.c - 1 : C - 1; this.exact = false; return;
      case '@right': this.c = this.c < C - 1 ? this.c + 1 : 0; this.exact = false; return;
      case '@sd':    this.exact = !this.exact; return;
      case '@exe':   if (o.onExe) o.onExe(); return;
      case '@ac':    if (o.onAC) o.onAC(); else pop(); return;
      case '@del':   if (o.onDel) { o.onDel(this.r); this.r = Math.min(this.r, this.nRows() - 1); } return;
    }
    if (a && (!a.startsWith('@') || a === '@frac' || a === '@mixed' || a === '@logab') && !o.readonly) {
      this.ed = new MathEditor();
      editKey(this.ed, a);
    } else if (a && o.onKey) {
      o.onKey(a);
    }
  }
}
