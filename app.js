'use strict';
/* ==========================================================================
   CASIO fx-991ES PLUS C — Main Controller, 8 Modes + VERIFY, 50-Key Matrix,
   Hardware SVG LCD Annunciators, Keyboard Shortcuts & Reference Card
   ========================================================================== */

const S = {
  mode: 'COMP',
  verify: false,
  setup: null,
  shift: false,
  alpha: false,
  sto: false,
  rcl: false,
  off: false,
  vars: null,
  ans: 0,
  preAns: 0,
  base: 10,
  mats: {},
  vecs: {},
  hist: [],
  lastPolar: null,
  stat: { type: '1VAR', data: [] },
  eqn: { coef: {} },
  table: { f: [], start: 1, end: 5, step: 1 },
  stack: [],
  main: null,
};

const defSetup = () => ({
  io: 'Math', angle: 'D', disp: 'Norm', dn: 1, frac: 'd/c',
  cfmt: 'a+bi', freq: false, dec: '.', cont: 7,
});
const defVars = () => ({ A: 0, B: 0, C: 0, D: 0, E_: 0, F: 0, X: 0, Y: 0, M: 0 });
S.setup = defSetup();
S.vars = defVars();

const topScr = () => S.stack[S.stack.length - 1] || S.main;
const push = s => S.stack.push(s);
const pop = () => S.stack.pop();
const insertTok = tok => () => topScr().key(tok);

function makeCtx() {
  return {
    angle: S.setup.angle,
    cplx: S.mode === 'CMPLX',
    base: S.mode === 'BASE' ? S.base : 0,
    verify: S.verify,
    vars: S.vars,
    ans: S.ans,
    preAns: S.preAns,
    mats: S.mats,
    vecs: S.vecs,
    setup: S.setup,
    polar: null,
    stat: name => {
      if (S.mode !== 'STAT') cerr(ERR.SYN);
      const v = statResults()[name];
      if (v === undefined || !Number.isFinite(v)) cerr(ERR.MATH);
      return v;
    },
    statEst: (op, v) => {
      if (S.mode !== 'STAT') cerr(ERR.SYN);
      return statEst(S.stat.type, statResults(), op, v);
    },
    statT: x => {
      if (S.mode !== 'STAT' || S.stat.type !== '1VAR') cerr(ERR.SYN);
      const r = statResults();
      if (!r['σx']) cerr(ERR.MATH);
      return (x - r['x̄']) / r['σx'];
    },
  };
}

function statResults() {
  return statCalc(
    S.stat.data.map(d => ({ x: d.x, y: d.y, f: S.setup.freq ? d.f : 1 })),
    S.stat.type
  );
}

function evalTokens(t) {
  const ctx = makeCtx(), v = evaluate(t, ctx);
  S.lastPolar = ctx.polar;
  return v;
}

function evalSingleStmt(t) {
  const ctx = makeCtx(), v = evaluateStmt(t, ctx);
  S.lastPolar = ctx.polar;
  return v;
}

function fmtValue(v, o = {}) {
  const st = S.setup;
  if (typeof v === 'string') return v;
  if (S.mode === 'BASE' && isNum(v)) return fmtBase(v, S.base);
  if (v instanceof Pair) {
    return v.lbl.map((l, i) => `${l}=${fmtNum(v.vals[i], st, o.exact)}`).join(', ');
  }
  if (isM(v)) {
    return `<table class="mx">${v.m.map(r => '<tr>' + r.map(x => `<td>${fmtShort(x, st, o.exact)}</td>`).join('') + '</tr>').join('')}</table>`;
  }
  if (isV(v)) {
    return `<table class="mx"><tr>${v.v.map(x => `<td>${fmtShort(x, st, o.exact)}</td>`).join('')}</tr></table>`;
  }
  if (isC(v)) return fmtCx(v, st, o.exact, o.polar ?? st.cfmt === 'polar');
  if (o.fact) { const pf = fmtFact(v); if (pf) return pf; }
  if (o.dms)  { const d = fmtDMS(v, st); if (d) return d; }
  if (o.eng != null) return fmtEng(v, o.eng, st);
  return fmtNum(v, st, o.exact);
}

function showError(e) {
  if (!e || !e.casio) { console.error(e); e = { casio: ERR.MATH }; }
  const owner = topScr();
  push(new Message(`${e.casio}<br><small>[AC] :Cancel &nbsp; [◀][▶] :Goto</small>`, a => owner.onErr && owner.onErr(a)));
}

/* ---------- Main Calculation Screen (COMP / CMPLX / BASE / STAT / MATRIX / VECTOR / VERIFY) ---------- */
class Comp {
  constructor() {
    this.ed = new MathEditor();
    this.res = undefined;
    this.show = false;
    this.view = {};
    this.hi = -1;
    this.calcRun = false;
    this.multi = null;
  }
  render() {
    let h = `<div class="in">${this.ed.html(!this.show)}</div>`;
    if (this.show) {
      const sm = this.res instanceof Pair || isM(this.res) || isV(this.res);
      h += `<div class="out${sm ? ' sm' : ''}">${fmtValue(this.res, this.view)}</div>`;
    }
    if (S.mode === 'BASE') h += `<div class="basetag">${BASE_NAME[S.base]}</div>`;
    else if (S.verify) h += `<div class="basetag">VERIFY</div>`;
    return h;
  }
  ind() {
    return {
      up: S.hist.length > 0 && (this.show || this.ed.isEmpty()) && this.hi !== 0,
      down: this.hi >= 0,
      disp: !!this.multi,
    };
  }
  onErr(a) {
    this.show = false;
    this.multi = null;
    if (a === '@left' || a === '@right') this.ed.toEnd();
    else this.ed.clear();
  }
  commit(v, exact, saveHist = true) {
    if (S.mode === 'BASE' && isNum(v)) fmtBase(v, S.base);
    if (typeof v !== 'string') {
      S.preAns = S.ans;
      if (v instanceof Pair) {
        if (v.lbl[0] === 'Q') {
          S.vars.E_ = v.vals[0];
          S.vars.F  = v.vals[1];
        } else {
          S.vars.X = v.vals[0];
          S.vars.Y = v.vals[1];
        }
        S.ans = v.vals[0];
      } else {
        S.ans = v;
        if (isM(v)) S.mats.Ans = v;
        if (isV(v)) S.vecs.Ans = v;
      }
    }
    if (saveHist) {
      S.hist.push({ r: JSON.parse(JSON.stringify(this.ed.root)), v });
      if (S.hist.length > 30) S.hist.shift();
    }
    this.hi = -1;
    this.res = v;
    this.show = true;
    this.view = { exact: exact ?? (S.setup.io === 'Math'), eng: null, dms: false, fact: false, polar: S.lastPolar };
  }
  exe(forceDecimal = false) {
    if (this.multi) {
      try {
        this.multi.idx++;
        const v = evalSingleStmt(this.multi.stmts[this.multi.idx]);
        if (this.multi.idx >= this.multi.stmts.length - 1) this.multi = null;
        this.commit(v, forceDecimal ? false : undefined, false);
      } catch (e) { this.multi = null; showError(e); }
      return;
    }
    if (this.ed.isEmpty()) return;
    try {
      const toks = this.ed.toTokens();
      const stmts = splitStmts(toks);
      if (stmts.length > 1) {
        const v = evalSingleStmt(stmts[0]);
        this.multi = { stmts, idx: 0 };
        this.commit(v, forceDecimal ? false : undefined, true);
      } else {
        this.commit(evalSingleStmt(stmts[0]), forceDecimal ? false : undefined, true);
      }
    } catch (e) { this.multi = null; showError(e); }
  }
  value() {
    if (this.show) return this.res;
    if (this.ed.isEmpty()) return undefined;
    this.commit(evalTokens(this.ed.toTokens()));
    return this.res;
  }
  mem(plus) {
    try {
      const v = this.value();
      if (v === undefined || typeof v === 'string') return;
      S.vars.M = chk(plus ? add(S.vars.M, v) : sub(S.vars.M, v));
      if (isArr(S.vars.M)) { S.vars.M = 0; cerr(ERR.SYN); }
    } catch (e) { showError(e); }
  }
  store(vn) {
    try {
      const v = this.value();
      if (v === undefined || typeof v === 'string') return;
      if (isArr(v) || v instanceof Pair) cerr(ERR.SYN);
      S.vars[vn] = v;
      this.ed.appendStore(tokText(vn));
    } catch (e) { showError(e); }
  }
  recall(vn) {
    this.ed = new MathEditor([vn]);
    this.multi = null;
    this.exe();
  }
  replay(a) {
    if (!S.hist.length || (!this.show && !this.ed.isEmpty() && this.hi < 0)) return;
    if (a === '@up') {
      if (this.hi < 0) this.hi = S.hist.length - (this.show ? 2 : 1);
      else this.hi--;
      if (this.hi < 0) { this.hi = 0; if (!this.show) return; }
    } else {
      if (this.hi < 0) return;
      if (++this.hi >= S.hist.length) { this.hi = -1; this.ed.clear(); this.show = false; return; }
    }
    const h = S.hist[this.hi];
    this.ed = new MathEditor(h.r);
    this.res = h.v;
    this.show = true;
    this.multi = null;
    this.view = { exact: S.setup.io === 'Math', eng: null, dms: false, fact: false, polar: null };
  }
  key(a) {
    if (a == null) return;
    if (a === '@exe') return this.calcRun && this.show && !this.multi ? startCalc(this) : this.exe(false);
    if (a === '@approx') return this.exe(true);
    if (a === '@ac') {
      this.ed.clear();
      this.show = false;
      this.calcRun = false;
      this.multi = null;
      this.hi = -1;
      return;
    }
    if (a === '@calc') return startCalc(this);
    if (a === '@solve') return startSolve(this);
    if (a === '@mplus' || a === '@mminus') return this.mem(a === '@mplus');

    if (this.show) {
      const v = this.view, realRes = isNum(this.res) && S.mode !== 'BASE';
      switch (a) {
        case '@up': case '@down': return this.replay(a);
        case '@sd':   v.exact = !v.exact; v.eng = null; v.dms = false; v.fact = false; return;
        case '@abc':  S.setup.frac = S.setup.frac === 'ab/c' ? 'd/c' : 'ab/c'; v.exact = true; v.fact = false; return;
        case '@eng':  if (realRes) { v.eng = v.eng == null ? 0 : v.eng - 1; v.fact = false; } return;
        case '@seng': if (realRes) { v.eng = v.eng == null ? 1 : v.eng + 1; v.fact = false; } return;
        case '@dms':  if (realRes) { v.dms = !v.dms; v.fact = false; } return;
        case '@fact': if (realRes && fmtFact(this.res)) v.fact = !v.fact; return;
        case '@del': case '@left':
          this.show = false; this.multi = null; this.ed.stripStore(); this.ed.toEnd(); return;
        case '@right':
          this.show = false; this.multi = null; this.ed.stripStore(); this.ed.toStart(); return;
      }
      if (!a.startsWith('@') || a === '@frac' || a === '@mixed' || a === '@logab') {
        const k = T[a] && T[a].k;
        const ansTok = isM(this.res) ? 'MatAns' : isV(this.res) ? 'VctAns' : 'Ans';
        const cont =
          typeof this.res !== 'string' &&
          ((['b', 'p', 'c'].includes(k) && !REL_OPS.has(a) && a !== ':' && a !== 'ˣ√(') ||
            a === '@frac' ||
            a.startsWith('cv'));
        this.show = false; this.calcRun = false; this.multi = null; this.hi = -1;
        this.ed = new MathEditor(cont ? [ansTok] : []);
        editKey(this.ed, a);
        return;
      }
    }

    if (a === '@up' || a === '@down') {
      if (!editKey(this.ed, a)) this.replay(a);
      return;
    }
    if (a === '@sd') {
      this.exe(false);
      if (this.show) this.view.exact = !this.view.exact;
      return;
    }
    if (['@eng', '@seng', '@abc', '@fact'].includes(a)) return;
    if (editKey(this.ed, a)) {
      this.calcRun = false; this.multi = null; this.hi = -1;
    }
  }
}

/* ---------- Interactive CALC & SOLVE ---------- */
const exprVars = t => [...new Set(t.filter(x => VARS.includes(x)))];

function startCalc(c) {
  c.ed.stripStore();
  if (c.ed.isEmpty()) return;
  let t;
  try { t = c.ed.toTokens(); } catch (e) { return showError(e); }
  let vars = exprVars(t);
  if (t[1] === '=' && VARS.includes(t[0])) vars = vars.filter(v => v !== t[0] || t.slice(2).includes(v));
  c.show = false; c.multi = null; c.calcRun = true;
  const ask = k => {
    if (k >= vars.length) { c.exe(false); c.calcRun = true; return; }
    const v = vars[k];
    push(new Prompt(tokText(v) + '?', S.vars[v], val => { S.vars[v] = val; ask(k + 1); }, () => { c.calcRun = false; }));
  };
  ask(0);
}

function startSolve(c) {
  c.ed.stripStore();
  if (c.ed.isEmpty()) return;
  let t, ast;
  try { t = c.ed.toTokens(); ast = parseTokens(t, { ...makeCtx(), verify: false }); } catch (e) { return showError(e); }
  const vars = exprVars(t);
  if (!vars.length) return showError({ casio: ERR.SYN });
  const sv = vars.includes('X') ? 'X' : vars[0], others = vars.filter(v => v !== sv);
  const run = x0 => {
    const ctx = { ...makeCtx(), verify: false };
    NUM.angle = ctx.angle; NUM.cplx = false;
    const f = x => { ctx.vars[sv] = x; return real(ast.t === 'eq' ? sub(ev(ast.a, ctx), ev(ast.b, ctx)) : ev(ast, ctx)); };
    let r;
    try { r = solveEq(f, real(x0)); } catch (e) { S.vars[sv] = x0; return showError(e); }
    S.vars[sv] = r.x;
    const exprHTML = c.ed.html(false), fx = v => fmtValue(v, { exact: false });
    push({
      render: () =>
        `<div class="in">${exprHTML}</div>` +
        `<div class="ln"><span>${tokText(sv)}=</span><span>${fx(r.x)}</span></div>` +
        `<div class="ln"><span>L−R=</span><span>${fx(r.lr)}</span></div>`,
      key: a => {
        if (a === '@exe') { pop(); startSolve(c); }
        else if (a === '@ac') { pop(); c.ed.clear(); c.show = false; }
        else if (['@left', '@right', '@del'].includes(a)) { pop(); c.show = false; }
      },
    });
  };
  const ask = k => {
    if (k < others.length) {
      const v = others[k];
      return push(new Prompt(tokText(v) + '?', S.vars[v], val => { S.vars[v] = val; ask(k + 1); }));
    }
    push(new Prompt(`Solve for ${tokText(sv)}`, S.vars[sv], run));
  };
  ask(0);
}

/* ---------- Menus: MODE, 2-Page SETUP, CLR, HYP, DRG, CONST, CONV, CMPLX, BASE, VERIFY ---------- */
const MODES = [
  ['COMP', 'COMP'], ['CMPLX', 'CMPLX'], ['STAT', 'STAT'], ['BASE', 'BASE-N'],
  ['EQN', 'EQN'], ['MATRIX', 'MATRIX'], ['TABLE', 'TABLE'], ['VECTOR', 'VECTOR'],
];
const modeMenu = () => push(new Menu(MODES.map(([m, l]) => [l, () => setMode(m)])));

function setupMenu() {
  const st = S.setup, set = (k, v) => () => { st[k] = v; };
  push(new Menu([
    [
      ['MthIO', set('io', 'Math')],
      ['LineIO', set('io', 'Line')],
      ['Deg', set('angle', 'D')],
      ['Rad', set('angle', 'R')],
      ['Gra', set('angle', 'G')],
      ['Fix', () => push(new DigitAsk('Fix', 0, 9, n => { st.disp = 'Fix'; st.dn = n; }))],
      ['Sci', () => push(new DigitAsk('Sci', 0, 9, n => { st.disp = 'Sci'; st.dn = n; }))],
      ['Norm', () => push(new DigitAsk('Norm', 1, 2, n => { st.disp = 'Norm'; st.dn = n; }))],
    ],
    [
      ['ab/c', set('frac', 'ab/c')],
      ['d/c', set('frac', 'd/c')],
      ['CMPLX', () => push(new Menu([['a+b<i>i</i>', set('cfmt', 'a+bi')], ['r∠θ', set('cfmt', 'polar')]]))],
      ['STAT', () => push(new Menu([['ON', set('freq', true)], ['OFF', set('freq', false)]], { title: 'Frequency?' }))],
      ['Disp', () => push(new Menu([['Dot', set('dec', '.')], ['Comma', set('dec', ',')]]))],
      ['CONT', () => push(new ContrastScreen())],
    ],
  ]));
}

function askConfirm(text, fn) {
  push(new Message(`${text}<br><small>[=] :Yes &nbsp; [AC] :Cancel</small>`, a => {
    if (a === '@exe') { fn(); push(new Message('Complete!<br><small>Press [AC]</small>')); }
  }));
}

function clrMenu() {
  push(new Menu([
    ['Setup', () => askConfirm('Reset Setup?', () => { S.setup = defSetup(); })],
    ['Memory', () => askConfirm('Clear Memory?', () => { S.vars = defVars(); S.ans = 0; S.preAns = 0; })],
    ['All', () => askConfirm('Reset All?', () => {
      S.setup = defSetup(); S.vars = defVars(); S.ans = 0; S.preAns = 0;
      S.mats = {}; S.vecs = {}; S.hist = []; S.stat.data = []; S.eqn.coef = {};
      S.verify = false; setMode('COMP');
    })],
  ], { title: 'Clear?' }));
}

const HYP_ITEMS = [
  ['sinh', 'sinh('], ['cosh', 'cosh('], ['tanh', 'tanh('],
  ['sinh⁻¹', 'asinh('], ['cosh⁻¹', 'acosh('], ['tanh⁻¹', 'atanh('],
];
const hypMenu   = () => push(new Menu(HYP_ITEMS.map(([l, t]) => [l, insertTok(t)])));
const drgMenu   = () => push(new Menu([['°', insertTok('drgD')], ['ʳ', insertTok('drgR')], ['ᵍ', insertTok('drgG')]]));
const constList = () => push(new CodeList('CONST', CONSTS.map(c => `${c[0]} ${c[1]}`), n => topScr().key('k' + n)));
const convList  = () => push(new CodeList('CONV', CONVS.map(c => c[0]), n => topScr().key('cv' + n)));
const cplxMenu  = () => push(new Menu([['arg', insertTok('arg(')], ['Conjg', insertTok('Conjg(')], ['▶r∠θ', insertTok('▶r∠θ')], ['▶a+b<i>i</i>', insertTok('▶a+bi')]]));
const baseMenu  = () => push(new Menu([
  [['and', insertTok('and')], ['or', insertTok('or')], ['xor', insertTok('xor')], ['xnor', insertTok('xnor')], ['Not', insertTok('Not(')], ['Neg', insertTok('Neg(')]],
  [['d', insertTok('pd')], ['h', insertTok('ph')], ['b', insertTok('pb')], ['o', insertTok('po')]],
]));
const verifyMenu = () => {
  if (!S.verify) {
    S.verify = true;
    setMode('COMP', true);
    return;
  }
  push(new Menu([
    ['=', insertTok('=')], ['≠', insertTok('≠')], ['>', insertTok('>')],
    ['<', insertTok('<')], ['≥', insertTok('≥')], ['≤', insertTok('≤')],
  ], { title: 'VERIFY Relation' }));
};

/* ---------- STAT Mode ---------- */
function statTypeMenu() {
  push(new Menu(STAT_TYPES.map(([id, l]) => [l, () => { S.stat.type = id; S.stat.data = []; openStatEditor(); }])));
}
function statCols() {
  const c = ['X'];
  if (S.stat.type !== '1VAR') c.push('Y');
  if (S.setup.freq) c.push('FREQ');
  return c;
}
function openStatEditor() {
  const D = S.stat.data, cols = statCols(), key = c => ({ X: 'x', Y: 'y', FREQ: 'f' })[cols[c]];
  const maxRows = S.stat.type === '1VAR' && !S.setup.freq ? 80 : 40;
  const g = new Grid({
    cols, rows: () => Math.min(D.length + 1, maxRows),
    get: (r, c) => (D[r] ? D[r][key(c)] : undefined),
    set: (r, c, v) => { v = real(v); if (!D[r]) D[r] = { x: 0, y: 0, f: 1 }; D[r][key(c)] = v; },
    onDel: r => { if (r < D.length) D.splice(r, 1); },
    onAC: pop,
  });
  S.stat.grid = g;
  push(g);
}
function statMenu() {
  const two = S.stat.type !== '1VAR', it = l => l.map(t => [tokText(t), insertTok(t)]);
  const inGrid = topScr() === S.stat.grid;
  const items = [['Type', statTypeMenu], ['Data', openStatEditor]];
  if (inGrid) {
    items.push(['Edit', () => push(new Menu([
      ['Ins', () => { const r = S.stat.grid.r; if (r < S.stat.data.length) S.stat.data.splice(r, 0, { x: 0, y: 0, f: 1 }); }],
      ['Del-A', () => { S.stat.data.length = 0; S.stat.grid.r = 0; }],
    ]))]);
  }
  items.push(
    ['Sum', () => push(new Menu(it(two ? ['Σx²', 'Σx', 'Σy²', 'Σy', 'Σxy', 'Σx³', 'Σx²y', 'Σx⁴'] : ['Σx²', 'Σx'])))],
    ['Var', () => push(new Menu(it(two ? ['n', 'x̄', 'σx', 'sx', 'ȳ', 'σy', 'sy'] : ['n', 'x̄', 'σx', 'sx'])))]
  );
  if (two) {
    items.push(['Reg', () => push(new Menu(it(S.stat.type === 'QUAD' ? ['ra', 'rb', 'rc', 'x̂1', 'x̂2', 'ŷ'] : ['ra', 'rb', 'rr', 'x̂', 'ŷ'])))]);
  } else {
    items.push(['Distr', () => push(new Menu([['P(', insertTok('P(')], ['Q(', insertTok('Q(')], ['R(', insertTok('R(')], ['▶t', insertTok('▶t')]]))]);
  }
  items.push(['MinMax', () => push(new Menu(it(two ? ['minX', 'maxX', 'minY', 'maxY'] : ['minX', 'maxX'])))]);
  push(new Menu(items));
}

/* ---------- EQN Mode ---------- */
const EQN_TYPES = [
  ['a<sub>n</sub>X+b<sub>n</sub>Y=c<sub>n</sub>', 2, 3],
  ['a<sub>n</sub>X+b<sub>n</sub>Y+c<sub>n</sub>Z=d<sub>n</sub>', 3, 4],
  ['aX²+bX+c=0', 1, 3],
  ['aX³+bX²+cX+d=0', 1, 4],
];
const eqnMenu = () => push(new Menu(EQN_TYPES.map((t, i) => [t[0], () => openEqn(i)]), { cols: 1 }));

function openEqn(i) {
  const [, R, Cn] = EQN_TYPES[i];
  const C = (S.eqn.coef[i] ||= Array.from({ length: R }, () => Array(Cn).fill(0)));
  S.stack = [];
  S.main = new Grid({
    cols: 'abcd'.slice(0, Cn).split(''), rows: () => R,
    get: (r, c) => C[r][c], set: (r, c, v) => { C[r][c] = real(v); },
    after: 'right', onAC: () => {}, onExe: () => solveEqn(i),
  });
}

function solveEqn(i) {
  const C = S.eqn.coef[i];
  let roots, lbl;
  try {
    if (i < 2) { const n = i + 2; roots = solveLinear(C.map(r => r.slice(0, n)), C.map(r => r[n])); lbl = k => 'XYZ'[k]; }
    else { roots = i === 2 ? quadRoots(...C[0]) : cubicRoots(...C[0]); lbl = k => 'X' + (k + 1); }
    if (i === 2 && isNum(roots[0]) && Math.abs(roots[0] - roots[1]) < 1e-12) { roots = [roots[0]]; lbl = () => 'X'; }
  } catch (e) { return showError(e); }
  push(new ResultList(roots.map((v, k) => [lbl(k) + '=', v])));
}

/* ---------- MATRIX & VECTOR Modes ---------- */
function pickArr(kind, cb) {
  push(new Menu(['A', 'B', 'C'].map(n => [kind + n, () => cb(n)]), { title: kind === 'Mat' ? 'Matrix?' : 'Vector?' }));
}
function editArr(kind, n) {
  const store = kind === 'Mat' ? S.mats : S.vecs, isMat = kind === 'Mat', o = store[n];
  const R = isMat ? o.r : 1, Cn = isMat ? o.c : o.v.length;
  push(new Grid({
    title: kind + n, cols: Array.from({ length: Cn }, (_, j) => String(j + 1)), rows: () => R, after: 'right',
    rowLabel: r => (isMat ? r + 1 : ''),
    get: (r, c) => (isMat ? store[n].m[r][c] : store[n].v[c]),
    set: (r, c, v) => { v = real(v); if (isMat) store[n].m[r][c] = v; else store[n].v[c] = v; },
    onAC: pop,
  }));
}
function matDims(n) {
  const dims = [[3, 3], [3, 2], [3, 1], [2, 3], [2, 2], [2, 1], [1, 3], [1, 2], [1, 1]];
  push(new Menu(dims.map(([r, c]) => [`${r}×${c}`, () => {
    S.mats[n] = new Mat(Array.from({ length: r }, () => Array(c).fill(0)));
    editArr('Mat', n);
  }]), { title: `Mat${n} (m×n)` }));
}
function vctDims(n) {
  push(new Menu([3, 2].map(d => [String(d), () => {
    S.vecs[n] = new Vec(Array(d).fill(0));
    editArr('Vct', n);
  }]), { title: `Vct${n} Dimension?` }));
}
function matrixMenu() {
  push(new Menu([
    ['Dim', () => pickArr('Mat', matDims)],
    ['Data', () => pickArr('Mat', n => (S.mats[n] ? editArr('Mat', n) : matDims(n)))],
    ['MatA', insertTok('MatA')], ['MatB', insertTok('MatB')], ['MatC', insertTok('MatC')], ['MatAns', insertTok('MatAns')],
    ['det', insertTok('det(')], ['Trn', insertTok('Trn(')],
  ]));
}
function vectorMenu() {
  push(new Menu([
    ['Dim', () => pickArr('Vct', vctDims)],
    ['Data', () => pickArr('Vct', n => (S.vecs[n] ? editArr('Vct', n) : vctDims(n)))],
    ['VctA', insertTok('VctA')], ['VctB', insertTok('VctB')], ['VctC', insertTok('VctC')], ['VctAns', insertTok('VctAns')],
    ['Dot', insertTok('·')],
  ]));
}

/* ---------- TABLE Mode ---------- */
class TableHome {
  constructor() { this.ed = new MathEditor(S.table.f); }
  render() { return `<div class="in">f(X)=${this.ed.html()}</div>`; }
  key(a) {
    if (a === '@exe' || a === '@approx') {
      if (!this.ed.isEmpty()) {
        try { this.ed.toTokens(); } catch (e) { return showError(e); }
        S.table.f = JSON.parse(JSON.stringify(this.ed.root));
        askTable();
      }
      return;
    }
    if (a === '@ac') return this.ed.clear();
    editKey(this.ed, a);
  }
}

function askTable() {
  const tb = S.table;
  push(new Prompt('Start?', tb.start, v => {
    tb.start = real(v);
    push(new Prompt('End?', tb.end, v2 => {
      tb.end = real(v2);
      push(new Prompt('Step?', tb.step, v3 => { tb.step = real(v3); buildTable(); }));
    }));
  }));
}

function buildTable() {
  const tb = S.table;
  if (tb.step <= 0 || tb.end < tb.start) return showError({ casio: ERR.MATH });
  const n = Math.floor((tb.end - tb.start) / tb.step + 1e-9) + 1;
  if (n > 30) return showError({ casio: 'Insufficient MEM' });
  let toks;
  try { toks = new MathEditor(tb.f).toTokens(); } catch (e) { return showError(e); }
  const rows = [];
  for (let k = 0; k < n; k++) {
    const x = +(tb.start + k * tb.step).toPrecision(12);
    let y;
    try { const ctx = makeCtx(); ctx.vars = { ...S.vars, X: x }; y = real(evaluate(toks, ctx)); }
    catch { y = 'ERROR'; }
    rows.push([x, y]);
  }
  push(new Grid({ cols: ['X', 'F(X)'], rows: () => rows.length, get: (r, c) => rows[r][c], readonly: true, onAC: pop }));
}

function setMode(m, keepVerify = false) {
  S.mode = m;
  if (!keepVerify) S.verify = false;
  S.stack = [];
  S.base = 10;
  S.main = new Comp();
  if (m === 'STAT') statTypeMenu();
  if (m === 'EQN') { S.main = { render: () => '<div class="msg">EQN<br><small>Press any key to choose a type</small></div>', key: eqnMenu }; eqnMenu(); }
  if (m === 'TABLE') S.main = new TableHome();
  if (m === 'MATRIX') pickArr('Mat', matDims);
  if (m === 'VECTOR') pickArr('Vct', vctDims);
}

/* ---------- 50-Key Action Mapping for fx-991ES PLUS C ---------- */
const KEYMAP = {
  SHIFT:    { n: '@shift', keep: 1 },
  ALPHA:    { n: '@alpha', keep: 1 },
  MODE:     { n: '@mode', s: '@setup' },
  ON:       { n: '@on', keep: 1 },
  UP:       { n: '@up', keep: 1 },
  DOWN:     { n: '@down', keep: 1 },
  LEFT:     { n: '@left', keep: 1 },
  RIGHT:    { n: '@right', keep: 1 },

  CALC:     { n: '@calc', s: '@solve', a: '=' },
  INTEGRAL: { n: '∫(', s: 'd/dx(', a: ':' },
  INV:      { n: '⁻¹', s: '!' },
  LOG_BASE: { n: '@logab', s: 'Σ(', a: 'Π(' },

  FRAC:     { n: '@frac', s: '@mixed', a: '÷R' },
  SQRT:     { n: '√(', s: '∛(' },
  SQ:       { n: '²', s: '³', b: '@dec' },
  POW:      { n: '^(', s: 'ˣ√(', b: '@hex' },
  LOG:      { n: 'log(', s: '10^(', b: '@bin' },
  LN:       { n: 'ln(', s: 'e^(', b: '@oct' },

  NEG:      { n: 'neg', s: '∠', a: 'A', b: 'hA' },
  DMS:      { n: '@dms', s: '@fact', a: 'B', b: 'hB' },
  HYP:      { n: '@hyp', s: 'Abs(', a: 'C', b: 'hC' },
  SIN:      { n: 'sin(', s: 'asin(', a: 'D', b: 'hD' },
  COS:      { n: 'cos(', s: 'acos(', a: 'E_', b: 'hE' },
  TAN:      { n: 'tan(', s: 'atan(', a: 'F', b: 'hF' },

  RCL:      { n: '@rcl', s: '@sto' },
  ENG:      { n: '@eng', s: '@seng', a: 'i', x: 'i' },
  LPAREN:   { n: '(', s: '%' },
  RPAREN:   { n: ')', s: ',', a: 'X' },
  SD:       { n: '@sd', s: '@abc', a: 'Y' },
  MPLUS:    { n: '@mplus', s: '@mminus', a: 'M' },

  '7':      { n: '7', s: '@const' },
  '8':      { n: '8', s: '@conv' },
  '9':      { n: '9', s: '@clr' },
  DEL:      { n: '@del', s: '@ins' },
  AC:       { n: '@ac', s: '@off' },

  '4':      { n: '4', s: '@matrix' },
  '5':      { n: '5', s: '@vector' },
  '6':      { n: '6', s: '@verify' },
  MUL:      { n: '×', s: 'nPr', a: 'GCD(' },
  DIV:      { n: '÷', s: 'nCr', a: 'LCM(' },

  '1':      { n: '1', s: '@stat' },
  '2':      { n: '2', s: '@cplx' },
  '3':      { n: '3', s: '@base' },
  ADD:      { n: '+', s: 'Pol(', a: 'Int(' },
  SUB:      { n: '−', s: 'Rec(', a: 'Intg(' },

  '0':      { n: '0', s: 'Rnd(' },
  DOT:      { n: '.', s: 'Ran#', a: 'RanInt#(' },
  EXP10:    { n: 'E', s: 'π', a: 'e' },
  ANS:      { n: 'Ans', s: '@drg', a: 'PreAns' },
  EQ:       { n: '@exe', s: '@approx' },
};

function resolveAct(d) {
  if (S.shift) return d.s ?? (d.keep ? d.n : null);
  if (S.alpha) return d.a ?? (d.keep ? d.n : null);
  if (S.mode === 'BASE' && d.b) return d.b;
  if (S.mode === 'CMPLX' && d.x) return d.x;
  return d.n;
}

function press(k) {
  const d = KEYMAP[k];
  if (!d) return;
  if (S.off) {
    if (k === 'ON') { S.off = false; S.stack = []; S.main.key('@ac'); }
    return draw();
  }
  const a = resolveAct(d);
  if (a === '@shift') { S.shift = !S.shift; S.alpha = false; return draw(); }
  if (a === '@alpha') { S.alpha = !S.alpha; S.shift = false; return draw(); }
  S.shift = S.alpha = false;

  if (S.sto || S.rcl) {
    const vn = VARS.includes(d.a) ? d.a : null, sto = S.sto;
    S.sto = S.rcl = false;
    if (vn && topScr() === S.main && S.main instanceof Comp) {
      sto ? S.main.store(vn) : S.main.recall(vn);
    }
    return draw();
  }

  const t = topScr();
  if (a === '@on') { S.stack = []; S.main.key('@ac'); return draw(); }
  if (t instanceof Message) {
    if (a === '@mode') { pop(); modeMenu(); return draw(); }
    if (a === '@setup') { pop(); setupMenu(); return draw(); }
    t.key(a);
    return draw();
  }

  const inComp = t === S.main && t instanceof Comp;
  switch (a) {
    case '@off':    S.off = true; break;
    case '@mode':   modeMenu(); break;
    case '@setup':  setupMenu(); break;
    case '@clr':    clrMenu(); break;
    case '@const':  constList(); break;
    case '@conv':   convList(); break;
    case '@hyp':    hypMenu(); break;
    case '@drg':    drgMenu(); break;
    case '@verify': verifyMenu(); break;
    case '@sto':    if (inComp) S.sto = true; break;
    case '@rcl':    if (inComp) S.rcl = true; break;
    case '@stat':   if (S.mode === 'STAT') statMenu(); else setMode('STAT'); break;
    case '@cplx':   if (S.mode === 'CMPLX') cplxMenu(); else setMode('CMPLX'); break;
    case '@base':   if (S.mode === 'BASE') baseMenu(); else setMode('BASE'); break;
    case '@matrix': if (S.mode === 'MATRIX') matrixMenu(); else setMode('MATRIX'); break;
    case '@vector': if (S.mode === 'VECTOR') vectorMenu(); else setMode('VECTOR'); break;
    case '@dec': case '@hex': case '@bin': case '@oct':
      S.base = { '@dec': 10, '@hex': 16, '@bin': 2, '@oct': 8 }[a];
      if (inComp && t.show) { try { fmtBase(t.res, S.base); } catch (e) { showError(e); } }
      break;
    default:
      t.key(a);
  }
  draw();
}

/* ---------- Render LCD Screen, 18 Hardware Annunciators & Memory Panel ---------- */
function setAnn(name, on) {
  const el = document.querySelector(`#lcdStatusBar [data-ind="${name}"]`);
  if (el) el.classList.toggle('active', Boolean(on));
}

function draw() {
  const lcdScreen = document.getElementById('lcdScreen');
  const lcdOff    = document.getElementById('lcdOffOverlay');
  const scr       = document.getElementById('lcdScr');

  lcdOff.classList.toggle('hidden', !S.off);
  if (S.off) return;

  // Live contrast control
  const c = S.setup.cont;
  lcdScreen.style.setProperty('--ink-alpha', (0.52 + c * 0.048).toFixed(2));

  NUM.angle = S.setup.angle;
  NUM.cplx = S.mode === 'CMPLX';

  const t = topScr();
  let html;
  try { html = t.render(); } catch (e) { console.error(e); html = '<div class="msg">Math ERROR</div>'; }
  scr.innerHTML = html;
  scrollCursor(scr);

  const ud = t.ind ? t.ind() : {}, st = S.setup;
  setAnn('S',     S.shift);
  setAnn('A',     S.alpha);
  setAnn('M',     S.vars.M !== 0);
  setAnn('STO',   S.sto);
  setAnn('RCL',   S.rcl);
  setAnn('STAT',  S.mode === 'STAT');
  setAnn('CMPLX', S.mode === 'CMPLX');
  setAnn('MAT',   S.mode === 'MATRIX');
  setAnn('VCT',   S.mode === 'VECTOR');
  setAnn('D',     st.angle === 'D');
  setAnn('R',     st.angle === 'R');
  setAnn('G',     st.angle === 'G');
  setAnn('FIX',   st.disp === 'Fix');
  setAnn('SCI',   st.disp === 'Sci');
  setAnn('MATH',  st.io === 'Math' && S.mode !== 'BASE');
  setAnn('DOWN',  ud.down);
  setAnn('UP',    ud.up);
  setAnn('DISP',  ud.disp);

  const shiftBtn = document.querySelector('[data-key="SHIFT"]');
  const alphaBtn = document.querySelector('[data-key="ALPHA"]');
  if (shiftBtn) shiftBtn.classList.toggle('armed-shift', S.shift);
  if (alphaBtn) alphaBtn.classList.toggle('armed-alpha', S.alpha);

  renderMemGrid();
}

function renderMemGrid() {
  const memEl = document.getElementById('memGrid');
  if (!memEl) return;
  const items = [
    ['Ans', S.ans], ['PreAns', S.preAns],
    ['A', S.vars.A], ['B', S.vars.B], ['C', S.vars.C], ['D', S.vars.D],
    ['E', S.vars.E_], ['F', S.vars.F], ['X', S.vars.X], ['Y', S.vars.Y], ['M', S.vars.M],
  ];
  memEl.innerHTML = items.map(([k, v]) =>
    `<div class="mem-item"><strong>${k}</strong><span>${v === undefined ? '0' : fmtShort(v, S.setup, false)}</span></div>`
  ).join('');
}

/* ---------- DOM Events & Physical Keyboard Shortcuts ---------- */
function flashKey(id) {
  const el = document.querySelector(`[data-key="${id}"]`);
  if (!el) return;
  el.classList.add('pressed');
  setTimeout(() => el.classList.remove('pressed'), 110);
}

const KBD = {
  '0': '0', '1': '1', '2': '2', '3': '3', '4': '4',
  '5': '5', '6': '6', '7': '7', '8': '8', '9': '9', '.': 'DOT',
  '+': 'ADD', '-': 'SUB', '*': 'MUL', '/': 'DIV', '^': 'POW',
  '(': 'LPAREN', ')': 'RPAREN', Enter: 'EQ', '=': 'EQ',
  Backspace: 'DEL', Escape: 'AC', Delete: 'AC',
  ArrowUp: 'UP', ArrowDown: 'DOWN', ArrowLeft: 'LEFT', ArrowRight: 'RIGHT',
  Tab: 'SD', s: 'SIN', c: 'COS', t: 'TAN', l: 'LOG', n: 'LN',
  r: 'SQRT', q: 'SQ', '~': 'NEG', m: 'MODE', F1: 'SHIFT', F2: 'ALPHA',
  f: 'FRAC', i: 'INTEGRAL', d: ['SHIFT', 'INTEGRAL'],
  p: ['SHIFT', 'EXP10'], ',': ['SHIFT', 'RPAREN'], '!': ['SHIFT', 'INV'],
  '%': ['SHIFT', 'LPAREN'], x: ['ALPHA', 'RPAREN'], e: ['ALPHA', 'EXP10'],
};

function initApp() {
  const calcEl = document.getElementById('calculator');
  calcEl.addEventListener('click', ev => {
    const k = ev.target.closest('[data-key]');
    if (k) { press(k.getAttribute('data-key')); return; }
    const mnum = ev.target.closest('[data-mnum]');
    if (mnum && topScr() instanceof Menu) { topScr().key(mnum.getAttribute('data-mnum')); draw(); return; }
    const cidx = ev.target.closest('[data-cidx]');
    if (cidx && topScr() instanceof CodeList) {
      const n = +cidx.getAttribute('data-cidx');
      const cl = topScr(); pop(); cl.pick(n); draw();
    }
  });

  document.addEventListener('keydown', e => {
    if (e.ctrlKey || e.metaKey || e.altKey) {
      if (e.key === 'Alt') { e.preventDefault(); press('ALPHA'); flashKey('ALPHA'); }
      return;
    }
    const m = KBD[e.key];
    if (!m) return;
    e.preventDefault();
    (Array.isArray(m) ? m : [m]).forEach(id => { press(id); flashKey(id); });
  });

  // Reference Drawer & Tabs
  const infoToggle = document.getElementById('infoToggle');
  const sidePanel  = document.getElementById('sidePanel');
  const sideClose  = document.getElementById('sideClose');
  if (infoToggle && sidePanel) {
    infoToggle.addEventListener('click', () => {
      const hidden = sidePanel.classList.toggle('hidden');
      infoToggle.setAttribute('aria-expanded', String(!hidden));
    });
  }
  if (sideClose && sidePanel) {
    sideClose.addEventListener('click', () => {
      sidePanel.classList.add('hidden');
      infoToggle.setAttribute('aria-expanded', 'false');
    });
  }

  const refConst = document.getElementById('refConst');
  const refConv  = document.getElementById('refConv');
  if (refConst) refConst.innerHTML = CONSTS.map((c, i) => `<div><b>${String(i + 1).padStart(2, '0')}</b> ${c[0]} <small>${c[1]}</small></div>`).join('');
  if (refConv)  refConv.innerHTML  = CONVS.map((c, i) => `<div><b>${String(i + 1).padStart(2, '0')}</b> ${c[0]}</div>`).join('');

  document.querySelectorAll('.tab-btn').forEach(btn => {
    btn.addEventListener('click', () => {
      document.querySelectorAll('.tab-btn').forEach(b => b.classList.remove('active'));
      document.querySelectorAll('.tab-pane').forEach(p => p.classList.remove('active'));
      btn.classList.add('active');
      const pane = document.getElementById(btn.dataset.tab);
      if (pane) pane.classList.add('active');
    });
  });

  setMode('COMP');
  draw();
}

initApp();
