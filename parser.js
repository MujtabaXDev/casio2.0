'use strict';
/* ==========================================================================
   CASIO fx-991ES PLUS C — Token Registry, Casio-Precedence Parser & Evaluator
   Includes all fx-991ES PLUS C additions: Π(, ÷R, GCD(, LCM(, Int(, Intg(,
   RanInt#(, PreAns, and VERIFY equality/inequality relations.
   ========================================================================== */

const T = {};
function defTok(k, list) {
  for (const [id, d, f] of list) T[id] = { k, d: d ?? id, f };
}

defTok('d', [['0'], ['1'], ['2'], ['3'], ['4'], ['5'], ['6'], ['7'], ['8'], ['9'], ['.'], ['E', '×10']]);
defTok('h', [['hA', 'A'], ['hB', 'B'], ['hC', 'C'], ['hD', 'D'], ['hE', 'E'], ['hF', 'F']]);
defTok('b', [
  ['+'], ['−'], ['×'], ['÷'], ['÷R', ' ÷R '], ['nPr', 'P'], ['nCr', 'C'], ['∠'], ['·'],
  ['and', ' and '], ['or', ' or '], ['xor', ' xor '], ['xnor', ' xnor '],
  ['⌟'], ['^(', '^('], ['ˣ√(', 'ˣ√('],
  ['='], ['≠'], ['>'], ['<'], ['≥'], ['≤'], [':'],
]);

defTok('f', [
  ['sin(', 'sin(', 'sin'], ['cos(', 'cos(', 'cos'], ['tan(', 'tan(', 'tan'],
  ['asin(', 'sin⁻¹(', 'asin'], ['acos(', 'cos⁻¹(', 'acos'], ['atan(', 'tan⁻¹(', 'atan'],
  ['sinh(', 'sinh(', 'sinh'], ['cosh(', 'cosh(', 'cosh'], ['tanh(', 'tanh(', 'tanh'],
  ['asinh(', 'sinh⁻¹(', 'asinh'], ['acosh(', 'cosh⁻¹(', 'acosh'], ['atanh(', 'tanh⁻¹(', 'atanh'],
  ['log(', 'log(', 'log'], ['ln(', 'ln(', 'ln'],
  ['√(', '√(', 'sqrt'], ['∛(', '∛(', 'cbrt'], ['10^(', '10^(', 'exp10'], ['e^(', 'e^(', 'expe'],
  ['Abs(', 'Abs(', 'abs'], ['Pol(', 'Pol(', 'pol'], ['Rec(', 'Rec(', 'rec'],
  ['d/dx(', 'd/dx(', 'ddx'], ['∫(', '∫(', 'integ'], ['Σ(', 'Σ(', 'sigma'], ['Π(', 'Π(', 'prod'],
  ['GCD(', 'GCD(', 'gcd'], ['LCM(', 'LCM(', 'lcm'],
  ['Int(', 'Int(', 'int'], ['Intg(', 'Intg(', 'intg'], ['RanInt#(', 'RanInt#(', 'ranint'],
  ['det(', 'det(', 'det'], ['Trn(', 'Trn(', 'trn'], ['Rnd(', 'Rnd(', 'rnd'],
  ['arg(', 'arg(', 'arg'], ['Conjg(', 'Conjg(', 'conj'],
  ['Not(', 'Not(', 'not'], ['Neg(', 'Neg(', 'negb'],
  ['P(', 'P(', 'normP'], ['Q(', 'Q(', 'normQ'], ['R(', 'R(', 'normR'],
]);

defTok('u', [['neg', '⁻'], ['pd', 'd'], ['ph', 'h'], ['pb', 'b'], ['po', 'o']]);
defTok('p', [['²'], ['³'], ['⁻¹'], ['!'], ['%'], ['°'], ['drgD', 'ᴰ'], ['drgR', 'ʳ'], ['drgG', 'ᵍ'], ['▶r∠θ'], ['▶a+bi'], ['▶t']]);
defTok('c', [['x̂'], ['ŷ'], ['x̂1', 'x̂₁'], ['x̂2', 'x̂₂']]);

defTok('v', [
  ['π'], ['e'], ['Ans'], ['PreAns'],
  ['A'], ['B'], ['C'], ['D'], ['E_', 'E'], ['F'], ['X'], ['Y'], ['M'], ['i'], ['Ran#'],
  ['MatA'], ['MatB'], ['MatC'], ['MatAns'], ['VctA'], ['VctB'], ['VctC'], ['VctAns'],
  ['n'], ['x̄'], ['σx', 'xσn'], ['sx', 'xσn-1'], ['ȳ'], ['σy', 'yσn'], ['sy', 'yσn-1'],
  ['Σx'], ['Σx²'], ['Σy'], ['Σy²'], ['Σxy'], ['Σx³'], ['Σx²y'], ['Σx⁴'],
  ['minX'], ['maxX'], ['minY'], ['maxY'], ['ra', 'a'], ['rb', 'b'], ['rc', 'c'], ['rr', 'r'],
]);

T['('] = { k: '(', d: '(' };
T[')'] = { k: ')', d: ')' };
T[','] = { k: ',', d: ',' };

const VARS = ['A', 'B', 'C', 'D', 'E_', 'F', 'X', 'Y', 'M'];
const STATV = new Set(['n', 'x̄', 'σx', 'sx', 'ȳ', 'σy', 'sy', 'Σx', 'Σx²', 'Σy', 'Σy²', 'Σxy', 'Σx³', 'Σx²y', 'Σx⁴', 'minX', 'maxX', 'minY', 'maxY', 'ra', 'rb', 'rc', 'rr']);
const REL_OPS = new Set(['=', '≠', '>', '<', '≥', '≤']);
const tokText = id => (T[id] ? T[id].d : id);

function splitStmts(tokens) {
  const stmts = [[]];
  for (const t of tokens) {
    if (t === ':') stmts.push([]);
    else stmts[stmts.length - 1].push(t);
  }
  return stmts;
}

/* ---------- Recursive-Descent Parser (Authentic Casio Priority Levels) ---------- */
function parseTokens(tk, ctx) {
  let i = 0, forceBase = 0;
  const peek = () => tk[i];
  const kind = t => T[t] && T[t].k;
  const starts = t => {
    const k = kind(t);
    return k === 'd' || k === 'v' || k === 'f' || k === '(' || k === 'u' || (k === 'h' && (ctx.base || forceBase));
  };
  const bin = (op, a, b) => ({ t: 'bin', op, a, b });
  const close = () => {
    if (peek() === ')') i++;
    else if (i < tk.length && !REL_OPS.has(peek())) cerr(ERR.SYN);
  };
  const loopBin = (ops, next) => () => {
    let a = next();
    while (ops.includes(peek())) {
      const op = tk[i++];
      a = bin(op, a, next());
    }
    return a;
  };

  function pTop() {
    const a = pOr();
    if (REL_OPS.has(peek())) {
      const op = tk[i++];
      return { t: op === '=' ? 'eq' : 'rel', op, a, b: pOr() };
    }
    return a;
  }

  const pAnd  = () => { let a = pAdd(); while (peek() === 'and') { i++; a = bin('and', a, pAdd()); } return a; };
  const pOr   = () => { let a = pAnd(); while (['or', 'xor', 'xnor'].includes(peek())) { const op = tk[i++]; a = bin(op, a, pAnd()); } return a; };
  const pAdd  = loopBin(['+', '−'], () => pMul());
  const pMul  = loopBin(['×', '÷', '÷R'], () => pDot());
  const pDot  = loopBin(['·'], () => pPerm());
  const pPerm = loopBin(['nPr', 'nCr', '∠'], () => pImp());

  function pImp() {
    let a = pConv();
    while (i < tk.length && starts(peek())) a = bin('×', a, pConv());
    return a;
  }

  function pConv() {
    let a = pNeg();
    while (kind(peek()) === 'c' || (peek() || '').startsWith('cv')) {
      a = { t: 'post', op: tk[i++], a };
    }
    return a;
  }

  function pNeg() {
    const t = peek();
    if (t === 'neg' || t === '−') { i++; return { t: 'neg', a: pNeg() }; }
    if (t === '+') { i++; return pNeg(); }
    if (kind(t) === 'u') {
      i++;
      const save = forceBase;
      forceBase = { pd: 10, ph: 16, pb: 2, po: 8 }[t];
      const r = pNeg();
      forceBase = save;
      return r;
    }
    return pFrac();
  }

  function pFrac() {
    const a = pPow();
    if (peek() !== '⌟') return a;
    i++;
    const b = pPow();
    if (peek() === '⌟') { i++; return { t: 'mixed', a, b, c: pPow() }; }
    return { t: 'frac', a, b };
  }

  function pPow() {
    let a = pPost();
    while (peek() === '^(' || peek() === 'ˣ√(') {
      const op = tk[i++] === '^(' ? '^' : 'xrt';
      const b = pOr();
      close();
      a = postfix(bin(op, a, b));
    }
    return a;
  }

  function pPost() { return postfix(primary()); }

  function postfix(a) {
    while (kind(peek()) === 'p') {
      const op = tk[i++];
      if (op === '°') {
        const parts = [a];
        while (parts.length < 3 && kind(peek()) === 'd') {
          const save = i, nnode = number();
          if (peek() === '°') { i++; parts.push(nnode); }
          else { i = save; break; }
        }
        a = { t: 'dms', parts };
      } else {
        a = { t: 'post', op, a };
      }
    }
    return a;
  }

  function number() {
    const base = forceBase || ctx.base || 10;
    let s = '';
    if (base !== 10 || ctx.base) {
      while (i < tk.length && (kind(peek()) === 'd' || kind(peek()) === 'h') && peek() !== 'E') {
        s += T[tk[i++]].d;
      }
      if (!s || s.includes('.')) cerr(ERR.SYN);
      const digits = '0123456789ABCDEF'.slice(0, base);
      if ([...s].some(ch => !digits.includes(ch))) cerr(ERR.SYN);
      return { t: 'n', v: baseParse(s, base) };
    }
    while (i < tk.length && kind(peek()) === 'd' && peek() !== 'E') s += tk[i++];
    if (peek() === 'E') {
      i++;
      let es = '';
      if (peek() === 'neg' || peek() === '−') { es = '-'; i++; }
      else if (peek() === '+') { i++; }
      while (i < tk.length && /\d/.test(peek())) es += tk[i++];
      if (!/\d/.test(es)) cerr(ERR.SYN);
      s = (s || '1') + 'e' + es;
    }
    if (!s || s === '.' || (s.match(/\./g) || []).length > 1) cerr(ERR.SYN);
    return { t: 'n', v: parseFloat(s) };
  }

  function primary() {
    const t = peek();
    if (t === undefined) cerr(ERR.SYN);
    const k = kind(t);
    if (k === 'd' || (k === 'h' && (ctx.base || forceBase))) return number();
    if (t === '(') { i++; const e = pOr(); close(); return e; }
    if (k === 'v' || (t || '').startsWith('k')) { i++; return { t: 'v', n: t }; }
    if (k === 'f') {
      i++;
      const args = [pOr()];
      while (peek() === ',') { i++; args.push(pOr()); }
      close();
      return { t: 'f', n: T[t].f, args };
    }
    cerr(ERR.SYN);
  }

  const ast = pTop();
  if (i < tk.length) cerr(ERR.SYN);
  return ast;
}

function baseParse(s, base) {
  const v = parseInt(s, base);
  if (base === 10) { if (v > 2147483647) cerr(ERR.MATH); return v; }
  if (base === 2)  { if (v > 0xFFFF) cerr(ERR.MATH); return v >= 0x8000 ? v - 0x10000 : v; }
  if (v > 0xFFFFFFFF) cerr(ERR.MATH);
  return v | 0;
}

/* ---------- Evaluator ---------- */
function evaluateStmt(tokens, ctx) {
  NUM.angle = ctx.angle;
  NUM.cplx = !!ctx.cplx;
  if (!tokens.length) cerr(ERR.SYN);
  return chk(flush(ev(parseTokens(tokens, ctx), ctx)));
}

function evaluate(tokens, ctx) {
  const stmts = splitStmts(tokens);
  let v;
  for (const s of stmts) {
    v = evaluateStmt(s, ctx);
    if (stmts.length > 1) {
      ctx.preAns = ctx.ans;
      ctx.ans = v;
    }
  }
  return v;
}

const flush = v => (isNum(v) && Math.abs(v) < 1e-99 ? 0 : v);

function withX(c, x, fn) {
  const save = c.vars.X;
  c.vars.X = x;
  try { return fn(); } finally { c.vars.X = save; }
}

function bitop(op, a, b) {
  a = intArg(a); b = intArg(b);
  switch (op) {
    case 'and': return a & b;
    case 'or':  return a | b;
    case 'xor': return a ^ b;
    case 'xnor': return ~(a ^ b);
  }
}

function ev(n, c) {
  switch (n.t) {
    case 'n': return n.v;
    case 'v': return getVal(n.n, c);
    case 'neg': return neg(ev(n.a, c));
    case 'frac': { if (c.base) cerr(ERR.SYN); return div(ev(n.a, c), ev(n.b, c)); }
    case 'mixed': {
      if (c.base) cerr(ERR.SYN);
      const a = real(ev(n.a, c)), f = real(div(ev(n.b, c), ev(n.c, c)));
      return a < 0 ? a - f : a + f;
    }
    case 'dms': {
      if (c.base) cerr(ERR.SYN);
      return n.parts.reduce((s, p, k) => s + real(ev(p, c)) / [1, 60, 3600][k], 0);
    }
    case 'eq': {
      if (c.verify) {
        const l = real(ev(n.a, c)), r = real(ev(n.b, c));
        return Math.abs(l - r) <= 1e-11 * Math.max(1, Math.abs(l), Math.abs(r)) ? 'TRUE' : 'FALSE';
      }
      if (n.a.t === 'v' && VARS.includes(n.a.n)) {
        const v = ev(n.b, c);
        c.vars[n.a.n] = v;
        return v;
      }
      cerr(ERR.SYN);
    }
    case 'rel': {
      if (!c.verify) cerr(ERR.SYN);
      const l = real(ev(n.a, c)), r = real(ev(n.b, c));
      const eq = Math.abs(l - r) <= 1e-11 * Math.max(1, Math.abs(l), Math.abs(r));
      let ok = false;
      if (n.op === '≠') ok = !eq;
      else if (n.op === '>') ok = l > r && !eq;
      else if (n.op === '<') ok = l < r && !eq;
      else if (n.op === '≥') ok = l > r || eq;
      else if (n.op === '≤') ok = l < r || eq;
      return ok ? 'TRUE' : 'FALSE';
    }
    case 'post': return postOp(n.op, ev(n.a, c), c);
    case 'f': return callFn(n.n, n.args, c);
    case 'bin': {
      const a = ev(n.a, c), b = ev(n.b, c);
      switch (n.op) {
        case '+': return add(a, b);
        case '−': return sub(a, b);
        case '×': return mul(a, b);
        case '÷': { const r = div(a, b); return c.base ? Math.trunc(real(r)) : r; }
        case '÷R': if (c.base) cerr(ERR.SYN); return divRem(a, b);
        case '^': if (c.base) cerr(ERR.SYN); return pow(a, b);
        case 'xrt': if (c.base) cerr(ERR.SYN); return xroot(a, b);
        case 'nPr': if (c.base) cerr(ERR.SYN); return nPr(a, b);
        case 'nCr': if (c.base) cerr(ERR.SYN); return nCr(a, b);
        case '∠': if (!c.cplx) cerr(ERR.SYN); return polar(a, b);
        case '·': return dot(a, b);
        default: if (!c.base) cerr(ERR.SYN); return bitop(n.op, a, b);
      }
    }
  }
  cerr(ERR.SYN);
}

function getVal(name, c) {
  if (name === 'Ans') return c.ans;
  if (name === 'PreAns') return c.preAns ?? 0;
  if (VARS.includes(name)) {
    const v = c.vars[name];
    if (!c.cplx && isC(v)) cerr(ERR.MATH);
    return v;
  }
  if (c.base) cerr(ERR.SYN);
  if (name === 'π') return Math.PI;
  if (name === 'e') return Math.E;
  if (name === 'i') { if (!c.cplx) cerr(ERR.SYN); return new Cx(0, 1); }
  if (name === 'Ran#') return Math.floor(Math.random() * 1000) / 1000;
  if (name.startsWith('Mat')) { const m = c.mats[name.slice(3)]; if (!m) cerr(ERR.DIM); return m; }
  if (name.startsWith('Vct')) { const v = c.vecs[name.slice(3)]; if (!v) cerr(ERR.DIM); return v; }
  if (STATV.has(name)) return c.stat(name);
  if (/^k\d+$/.test(name)) return CONSTS[+name.slice(1) - 1][2];
  cerr(ERR.SYN);
}

function postOp(op, a, c) {
  if (c.base) cerr(ERR.SYN);
  switch (op) {
    case '²': return mul(a, a);
    case '³': return mul(mul(a, a), a);
    case '⁻¹': return recip(a);
    case '!': return fact(a);
    case '%': return div(a, 100);
    case 'drgD': return (real(a) * ANGK.D) / ANGK[c.angle];
    case 'drgR': return real(a) / ANGK[c.angle];
    case 'drgG': return (real(a) * ANGK.G) / ANGK[c.angle];
    case '▶r∠θ': if (!c.cplx) cerr(ERR.SYN); c.polar = true; return a;
    case '▶a+bi': if (!c.cplx) cerr(ERR.SYN); c.polar = false; return a;
    case '▶t': return c.statT ? c.statT(real(a)) : cerr(ERR.SYN);
    case 'x̂': case 'ŷ': case 'x̂1': case 'x̂2': return c.statEst(op, real(a));
  }
  if (op.startsWith('cv')) return CONVS[+op.slice(2) - 1][1](real(a));
  cerr(ERR.SYN);
}

function callFn(name, args, c) {
  const need = n => { if (args.length !== n) cerr(ERR.SYN); };
  if (c.base && name !== 'not' && name !== 'negb') cerr(ERR.SYN);
  if (!c.base && (name === 'not' || name === 'negb')) cerr(ERR.SYN);

  if (name === 'ddx' || name === 'integ' || name === 'sigma' || name === 'prod') {
    const f = x => withX(c, x, () => real(ev(args[0], c)));
    if (name === 'ddx') {
      if (args.length < 2 || args.length > 3) cerr(ERR.SYN);
      return deriv(f, real(ev(args[1], c)));
    }
    if (args.length < 3 || args.length > 4) cerr(ERR.SYN);
    const a = real(ev(args[1], c)), b = real(ev(args[2], c));
    if (name === 'integ') return integrate(f, a, b);
    if (name === 'sigma') return sigma(x => withX(c, x, () => ev(args[0], c)), a, b);
    return productIter(x => withX(c, x, () => ev(args[0], c)), a, b);
  }

  const v = args.map(a => ev(a, c));
  if (name === 'log') { if (v.length === 2) return logab(v[0], v[1]); need(1); return log10v(v[0]); }
  if (name === 'pol' || name === 'rec') { need(2); return name === 'pol' ? polFn(v[0], v[1]) : recFn(v[0], v[1]); }
  if (name === 'gcd') { need(2); return gcdInt(intArg(v[0]), intArg(v[1])); }
  if (name === 'lcm') { need(2); return lcmInt(v[0], v[1]); }
  if (name === 'ranint') { need(2); return ranIntFn(v[0], v[1]); }

  need(1);
  const x = v[0];
  switch (name) {
    case 'sin': case 'cos': case 'tan': return trig(name, x);
    case 'asin': case 'acos': case 'atan': return atrig(name, x);
    case 'sinh': case 'cosh': case 'tanh': case 'asinh': case 'acosh': case 'atanh': return hyper(name, x);
    case 'ln': return lnv(x);
    case 'sqrt': return sqrtv(x);
    case 'cbrt': return cbrtv(x);
    case 'exp10': return pow(10, x);
    case 'expe': return expv(x);
    case 'abs': return absv(x);
    case 'int': return Math.trunc(real(x));
    case 'intg': return Math.floor(real(x));
    case 'det': return matDet(x);
    case 'trn': return matTrn(x);
    case 'rnd': return rndFn(x, c.setup);
    case 'arg': return argv(x);
    case 'conj': return conjv(x);
    case 'not': return ~intArg(x);
    case 'negb': return -intArg(x);
    case 'normP': return normP(x);
    case 'normQ': return normQ(x);
    case 'normR': return normR(x);
  }
  cerr(ERR.SYN);
}
