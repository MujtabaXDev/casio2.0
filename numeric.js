'use strict';
/* ==========================================================================
   CASIO fx-991ES PLUS C — Numeric Core
   Complex / Matrix / Vector arithmetic, exact fraction / compound-surd /
   dual-surd / pi recognition, Ridders derivative, adaptive Gauss-Kronrod
   quadrature, summation/product, normal distribution, prime factors & SOLVE.
   ========================================================================== */

const ERR = {
  MATH: 'Math ERROR',
  SYN: 'Syntax ERROR',
  DIM: 'Dimension ERROR',
  ARG: 'Argument ERROR',
  SOLVE: "Can't Solve",
  TIME: 'Time Out',
  NOSOL: 'No Solution',
  INFSOL: 'Infinite Sol',
};

function cerr(msg) {
  const err = new Error(msg);
  err.casio = msg;
  throw err;
}

class Cx {
  constructor(re, im = 0) {
    this.re = re;
    this.im = im;
  }
}

class Mat {
  constructor(rows) {
    this.m = rows;
  }
  get r() { return this.m.length; }
  get c() { return this.m[0].length; }
}

class Vec {
  constructor(items) {
    this.v = items;
  }
}

class Pair {
  constructor(labels, values) {
    this.lbl = labels;
    this.vals = values;
  }
}

const isC = v => v instanceof Cx;
const isM = v => v instanceof Mat;
const isV = v => v instanceof Vec;
const isArr = v => isM(v) || isV(v);
const isNum = v => typeof v === 'number';

const NUM = { cplx: false, angle: 'D' };
const ANGK = { D: Math.PI / 180, R: 1, G: Math.PI / 200 };

/* ---------- Numeric Validation & Normalization ---------- */
const toC = v => (isC(v) ? v : new Cx(v, 0));

function cnorm(z) {
  if (!isC(z)) return z;
  let { re, im } = z;
  const scale = Math.max(Math.abs(re), Math.abs(im));
  if (Math.abs(im) <= scale * 1e-14) return re;
  if (Math.abs(re) <= scale * 1e-14) re = 0;
  return new Cx(re, im);
}

function real(v) {
  if (isC(v)) {
    v = cnorm(v);
    if (isC(v)) cerr(ERR.MATH);
  }
  if (!isNum(v)) cerr(ERR.SYN);
  return v;
}

function chk(v) {
  if (isNum(v)) {
    if (!Number.isFinite(v) || Math.abs(v) >= 1e100) cerr(ERR.MATH);
  } else if (isC(v)) {
    chk(v.re);
    chk(v.im);
  } else if (isM(v)) {
    v.m.forEach(row => row.forEach(chk));
  } else if (isV(v)) {
    v.v.forEach(chk);
  }
  return v;
}

function gcdInt(a, b) {
  a = Math.abs(Math.trunc(a));
  b = Math.abs(Math.trunc(b));
  while (b !== 0) {
    const t = a % b;
    a = b;
    b = t;
  }
  return a;
}

function lcmInt(a, b) {
  a = Math.abs(intArg(a));
  b = Math.abs(intArg(b));
  if (a === 0 || b === 0) return 0;
  const r = (a / gcdInt(a, b)) * b;
  chk(r);
  return r;
}

function intArg(x) {
  x = real(x);
  if (Math.abs(x - Math.round(x)) > 1e-9) cerr(ERR.MATH);
  return Math.round(x);
}

/* ---------- Complex Primitives ---------- */
function cexp(z) {
  const ea = Math.exp(z.re);
  return new Cx(ea * Math.cos(z.im), ea * Math.sin(z.im));
}

function cln(z) {
  if (z.re === 0 && z.im === 0) cerr(ERR.MATH);
  return new Cx(Math.log(Math.hypot(z.re, z.im)), Math.atan2(z.im, z.re));
}

function cmul(a, b) {
  return new Cx(a.re * b.re - a.im * b.im, a.re * b.im + a.im * b.re);
}

function cpow(a, b) {
  return a.re === 0 && a.im === 0 ? new Cx(0, 0) : cexp(cmul(b, cln(a)));
}

/* ---------- Generic Polymorphic Arithmetic ---------- */
function elemWise(a, b, fn) {
  if (isM(a) && isM(b)) {
    if (a.r !== b.r || a.c !== b.c) cerr(ERR.DIM);
    return new Mat(a.m.map((row, i) => row.map((x, j) => fn(x, b.m[i][j]))));
  }
  if (isV(a) && isV(b)) {
    if (a.v.length !== b.v.length) cerr(ERR.DIM);
    return new Vec(a.v.map((x, i) => fn(x, b.v[i])));
  }
  cerr(ERR.DIM);
}

function add(a, b) {
  if (isArr(a) || isArr(b)) return elemWise(a, b, add);
  if (isC(a) || isC(b)) {
    const ca = toC(a), cb = toC(b);
    return cnorm(new Cx(ca.re + cb.re, ca.im + cb.im));
  }
  return a + b;
}

function sub(a, b) {
  if (isArr(a) || isArr(b)) return elemWise(a, b, sub);
  if (isC(a) || isC(b)) {
    const ca = toC(a), cb = toC(b);
    return cnorm(new Cx(ca.re - cb.re, ca.im - cb.im));
  }
  return a - b;
}

function neg(a) {
  if (isM(a)) return new Mat(a.m.map(r => r.map(neg)));
  if (isV(a)) return new Vec(a.v.map(neg));
  if (isC(a)) return new Cx(-a.re, -a.im);
  return -a;
}

function cross(a, b) {
  if (a.v.length !== b.v.length) cerr(ERR.DIM);
  const [x1, y1, z1 = 0] = a.v;
  const [x2, y2, z2 = 0] = b.v;
  return new Vec([
    sub(mul(y1, z2), mul(z1, y2)),
    sub(mul(z1, x2), mul(x1, z2)),
    sub(mul(x1, y2), mul(y1, x2)),
  ]);
}

function dot(a, b) {
  if (!isV(a) || !isV(b) || a.v.length !== b.v.length) cerr(ERR.DIM);
  return a.v.reduce((acc, x, i) => add(acc, mul(x, b.v[i])), 0);
}

function mul(a, b) {
  if (isM(a) && isM(b)) {
    if (a.c !== b.r) cerr(ERR.DIM);
    return new Mat(
      a.m.map(row =>
        b.m[0].map((_, j) => row.reduce((acc, x, k) => add(acc, mul(x, b.m[k][j])), 0))
      )
    );
  }
  if (isV(a) && isV(b)) return cross(a, b);
  if ((isM(a) && isV(b)) || (isV(a) && isM(b))) cerr(ERR.DIM);
  if (isM(a)) return new Mat(a.m.map(r => r.map(x => mul(x, b))));
  if (isM(b)) return new Mat(b.m.map(r => r.map(x => mul(a, x))));
  if (isV(a)) return new Vec(a.v.map(x => mul(x, b)));
  if (isV(b)) return new Vec(b.v.map(x => mul(a, x)));
  if (isC(a) || isC(b)) return cnorm(cmul(toC(a), toC(b)));
  return a * b;
}

function div(a, b) {
  if (isArr(b)) cerr(ERR.DIM);
  if (isArr(a)) return mul(a, div(1, b));
  if (isC(a) || isC(b)) {
    const ca = toC(a), cb = toC(b);
    const d = cb.re * cb.re + cb.im * cb.im;
    if (d === 0) cerr(ERR.MATH);
    return cnorm(new Cx((ca.re * cb.re + ca.im * cb.im) / d, (ca.im * cb.re - ca.re * cb.im) / d));
  }
  if (b === 0) cerr(ERR.MATH);
  return a / b;
}

function divRem(a, b) {
  const ia = intArg(a), ib = intArg(b);
  if (ib <= 0 || ia < 0) {
    if (ib === 0) cerr(ERR.MATH);
  }
  const q = Math.trunc(ia / ib);
  const r = ia - q * ib;
  return new Pair(['Q', 'R'], [q, r]);
}

function recip(a) {
  return isM(a) ? matInv(a) : div(1, a);
}

function pow(a, b) {
  if (isM(a)) {
    const n0 = intArg(b);
    if (a.r !== a.c) cerr(ERR.DIM);
    let base = n0 < 0 ? matInv(a) : a;
    let n = Math.abs(n0);
    let r = identity(a.r);
    while (n > 0) {
      if (n & 1) r = mul(r, base);
      base = mul(base, base);
      n >>= 1;
    }
    return r;
  }
  if (isArr(a) || isArr(b)) cerr(ERR.SYN);
  if (isC(a) || isC(b)) {
    if (isNum(b) && Number.isInteger(b) && Math.abs(b) <= 1024) {
      let r = new Cx(1, 0), base = toC(a), n = Math.abs(b);
      while (n > 0) {
        if (n & 1) r = cmul(r, base);
        base = cmul(base, base);
        n >>= 1;
      }
      return b < 0 ? div(1, r) : cnorm(r);
    }
    return cnorm(cpow(toC(a), toC(b)));
  }
  if (a === 0) {
    if (b > 0) return 0;
    cerr(ERR.MATH);
  }
  if (a < 0 && !Number.isInteger(b)) {
    const f = toFrac(b, 1000);
    if (f && f[1] % 2 === 1) {
      const r = Math.pow(-a, b);
      return f[0] % 2 ? -r : r;
    }
    if (NUM.cplx) return cnorm(cpow(toC(a), toC(b)));
    cerr(ERR.MATH);
  }
  return Math.pow(a, b);
}

function sqrtv(a) {
  if (isC(a)) return cnorm(cpow(a, new Cx(0.5, 0)));
  a = real(a);
  if (a < 0) {
    if (NUM.cplx) return new Cx(0, Math.sqrt(-a));
    cerr(ERR.MATH);
  }
  return Math.sqrt(a);
}

function cbrtv(a) {
  if (isC(a)) return cnorm(cpow(a, new Cx(1 / 3, 0)));
  return Math.cbrt(real(a));
}

function xroot(n, x) {
  n = real(n);
  if (n === 0) cerr(ERR.MATH);
  if (isC(x)) return cnorm(cpow(x, new Cx(1 / n, 0)));
  x = real(x);
  if (x < 0) {
    if (Number.isInteger(n) && Math.abs(n) % 2 === 1) return -Math.pow(-x, 1 / n);
    if (NUM.cplx) return cnorm(cpow(toC(x), new Cx(1 / n, 0)));
    cerr(ERR.MATH);
  }
  return Math.pow(x, 1 / n);
}

/* ---------- Elementary & Special Functions ---------- */
function trig(fn, x) {
  x = real(x);
  const u = NUM.angle;
  if (Math.abs(x * ANGK[u]) > 1.5e10) cerr(ERR.MATH);
  if (u !== 'R') {
    const k = x / (u === 'D' ? 90 : 100);
    if (Number.isInteger(k)) {
      const m = ((k % 4) + 4) % 4;
      if (fn === 'sin') return [0, 1, 0, -1][m];
      if (fn === 'cos') return [1, 0, -1, 0][m];
      if (m % 2) cerr(ERR.MATH);
      return 0;
    }
  }
  const rad = x * ANGK[u];
  if (fn === 'tan' && Math.abs(Math.cos(rad)) < 1e-15) cerr(ERR.MATH);
  let v = fn === 'sin' ? Math.sin(rad) : fn === 'cos' ? Math.cos(rad) : Math.tan(rad);
  if (Math.abs(v) < 1e-15) v = 0;
  return v;
}

function atrig(fn, x) {
  x = real(x);
  if (fn !== 'atan' && Math.abs(x) > 1) cerr(ERR.MATH);
  const rad = fn === 'asin' ? Math.asin(x) : fn === 'acos' ? Math.acos(x) : Math.atan(x);
  return rad / ANGK[NUM.angle];
}

function hyper(fn, x) {
  x = real(x);
  switch (fn) {
    case 'sinh': return Math.sinh(x);
    case 'cosh': return Math.cosh(x);
    case 'tanh': return Math.tanh(x);
    case 'asinh': return Math.asinh(x);
    case 'acosh': if (x < 1) cerr(ERR.MATH); return Math.acosh(x);
    case 'atanh': if (Math.abs(x) >= 1) cerr(ERR.MATH); return Math.atanh(x);
  }
}

function lnv(x) {
  if (isC(x) || (isNum(x) && x <= 0 && NUM.cplx)) return cnorm(cln(toC(x)));
  x = real(x);
  if (x <= 0) cerr(ERR.MATH);
  return Math.log(x);
}

function log10v(x) {
  if (isC(x) || (isNum(x) && x <= 0 && NUM.cplx)) return div(cln(toC(x)), Math.LN10);
  x = real(x);
  if (x <= 0) cerr(ERR.MATH);
  const r = Math.log10(x), k = Math.round(r);
  return Math.abs(r - k) < 1e-15 ? k : r;
}

function logab(a, b) {
  a = real(a);
  b = real(b);
  if (a <= 0 || a === 1 || b <= 0) cerr(ERR.MATH);
  const r = Math.log(b) / Math.log(a), k = Math.round(r);
  return Math.abs(r - k) < 1e-13 ? k : r;
}

function expv(x) {
  return isC(x) ? cnorm(cexp(x)) : Math.exp(real(x));
}

function fact(x) {
  const n = intArg(x);
  if (n < 0 || n > 69) cerr(ERR.MATH);
  let r = 1;
  for (let i = 2; i <= n; i++) r *= i;
  return r;
}

function nPr(n, r) {
  n = intArg(n);
  r = intArg(r);
  if (n < 0 || r < 0 || r > n || n >= 1e10) cerr(ERR.MATH);
  let p = 1;
  for (let i = 0; i < r; i++) p *= n - i;
  return p;
}

function nCr(n, r) {
  n = intArg(n);
  r = intArg(r);
  if (n < 0 || r < 0 || r > n || n >= 1e10) cerr(ERR.MATH);
  r = Math.min(r, n - r);
  let p = 1;
  for (let i = 1; i <= r; i++) p = (p * (n - r + i)) / i;
  return Math.round(p);
}

function absv(x) {
  if (isC(x)) return Math.hypot(x.re, x.im);
  if (isV(x)) return Math.sqrt(x.v.reduce((s, a) => s + real(a) ** 2, 0));
  if (isM(x)) return new Mat(x.m.map(r => r.map(a => Math.abs(real(a)))));
  return Math.abs(x);
}

function argv(x) {
  const z = toC(x);
  return Math.atan2(z.im, z.re) / ANGK[NUM.angle];
}

function conjv(x) {
  return isC(x) ? new Cx(x.re, -x.im) : real(x);
}

function polar(r, t) {
  r = real(r);
  t = real(t) * ANGK[NUM.angle];
  return cnorm(new Cx(r * Math.cos(t), r * Math.sin(t)));
}

function polFn(x, y) {
  x = real(x);
  y = real(y);
  if (x === 0 && y === 0) cerr(ERR.MATH);
  return new Pair(['r', 'θ'], [Math.hypot(x, y), Math.atan2(y, x) / ANGK[NUM.angle]]);
}

function recFn(r, t) {
  r = real(r);
  return new Pair(['X', 'Y'], [r * trig('cos', t), r * trig('sin', t)]);
}

function rndFn(x, st) {
  x = real(x);
  if (st.disp === 'Fix') return +x.toFixed(st.dn);
  if (st.disp === 'Sci') return +x.toPrecision(st.dn || 10);
  return +x.toPrecision(10);
}

function ranIntFn(a, b) {
  const lo = intArg(a), hi = intArg(b);
  if (lo > hi) cerr(ERR.ARG);
  return Math.floor(Math.random() * (hi - lo + 1)) + lo;
}

/* ---------- Normal Distribution (STAT 1-VAR Distr, ~1e-15 precision) ---------- */
function erfcHigh(x) {
  if (x === 0) return 1;
  if (x < 0) return 2 - erfcHigh(-x);
  if (x < 3.5) return 1 - erfHigh(x);
  if (x > 27) return 0;
  let cf = 0;
  for (let k = 40; k >= 1; k--) cf = (k * 0.5) / (x + cf);
  return Math.exp(-x * x) / (Math.sqrt(Math.PI) * (x + cf));
}

function erfHigh(x) {
  if (x === 0) return 0;
  const s = x < 0 ? -1 : 1, ax = Math.abs(x);
  if (ax < 3.5) {
    let term = ax, sum = ax;
    for (let n = 1; n < 80; n++) {
      term *= (2 * ax * ax) / (2 * n + 1);
      sum += term;
      if (term < sum * 1e-16) break;
    }
    return s * (2 / Math.sqrt(Math.PI)) * Math.exp(-ax * ax) * sum;
  }
  return s * (1 - erfcHigh(ax));
}

const normP = t => 0.5 * erfcHigh(-real(t) / Math.SQRT2);
const normQ = t => 0.5 * erfHigh(real(t) / Math.SQRT2);
const normR = t => 0.5 * erfcHigh(real(t) / Math.SQRT2);

/* ---------- Prime Factorization (FACT) ---------- */
function fmtFact(x) {
  if (!isNum(x) || !Number.isInteger(x) || x < 2 || x > 9999999999) return null;
  let n = x, out = [], d = 2;
  while (d * d <= n) {
    let c = 0;
    while (n % d === 0) { n /= d; c++; }
    if (c) out.push(c === 1 ? String(d) : `${d}<sup>${c}</sup>`);
    d = d === 2 ? 3 : d + 2;
  }
  if (n > 1) out.push(String(n));
  return out.join('×');
}

/* ---------- Matrix Operations ---------- */
function identity(n) {
  return new Mat(Array.from({ length: n }, (_, i) => Array.from({ length: n }, (_, j) => +(i === j))));
}

function matDet(A) {
  if (!isM(A) || A.r !== A.c) cerr(ERR.DIM);
  const m = A.m.map(r => r.map(real)), n = m.length;
  let d = 1;
  for (let i = 0; i < n; i++) {
    let p = i;
    for (let k = i + 1; k < n; k++) if (Math.abs(m[k][i]) > Math.abs(m[p][i])) p = k;
    if (m[p][i] === 0) return 0;
    if (p !== i) { [m[p], m[i]] = [m[i], m[p]]; d = -d; }
    d *= m[i][i];
    for (let k = i + 1; k < n; k++) {
      const f = m[k][i] / m[i][i];
      for (let j = i; j < n; j++) m[k][j] -= f * m[i][j];
    }
  }
  return Math.abs(d) < 1e-13 ? 0 : d;
}

function matInv(A) {
  if (!isM(A) || A.r !== A.c) cerr(ERR.DIM);
  const n = A.r;
  const m = A.m.map((r, i) => [...r.map(real), ...identity(n).m[i]]);
  for (let i = 0; i < n; i++) {
    let p = i;
    for (let k = i + 1; k < n; k++) if (Math.abs(m[k][i]) > Math.abs(m[p][i])) p = k;
    if (Math.abs(m[p][i]) < 1e-14) cerr(ERR.MATH);
    [m[p], m[i]] = [m[i], m[p]];
    const pv = m[i][i];
    for (let j = 0; j < 2 * n; j++) m[i][j] /= pv;
    for (let k = 0; k < n; k++) {
      if (k !== i) {
        const f = m[k][i];
        for (let j = 0; j < 2 * n; j++) m[k][j] -= f * m[i][j];
      }
    }
  }
  return new Mat(m.map(r => r.slice(n).map(x => (Math.abs(x) < 1e-14 ? 0 : x))));
}

function matTrn(A) {
  if (!isM(A)) cerr(ERR.DIM);
  return new Mat(A.m[0].map((_, j) => A.m.map(r => r[j])));
}

/* ---------- Exact Rational, Compound-Surd, Dual-Surd & Pi Recognition ---------- */
function toFrac(x, maxDen = 1e6, tol = 1e-13) {
  if (!Number.isFinite(x)) return null;
  const s = x < 0 ? -1 : 1;
  x = Math.abs(x);
  let h0 = 0, h1 = 1, k0 = 1, k1 = 0, y = x;
  for (let i = 0; i < 40; i++) {
    const a = Math.floor(y), h2 = a * h1 + h0, k2 = a * k1 + k0;
    if (k2 > maxDen) break;
    h0 = h1; h1 = h2; k0 = k1; k1 = k2;
    if (Math.abs(x - h1 / k1) <= tol * Math.max(1, x)) return [s * h1, k1];
    const f = y - a;
    if (f < 1e-15) break;
    y = 1 / f;
  }
  return null;
}

function sqfree(n) {
  let a = 1, b = n;
  for (let p = 2; p * p <= b; p++) {
    while (b % (p * p) === 0) { b /= p * p; a *= p; }
  }
  return [a, b];
}

const SQF = [2, 3, 5, 6, 7, 10, 11, 13, 14, 15, 17, 19, 21, 22, 23, 26, 29, 30, 31, 33, 34, 35, 37, 38, 39, 41, 42, 43, 46, 47];
const SQF_PAIR = [[6, 2], [3, 2], [5, 2], [5, 3], [6, 3], [7, 2], [7, 3], [10, 2], [10, 5], [15, 3], [15, 5]];

const MINUS = s => s.replace(/-/g, '−');
const decMark = (s, st) => (st && st.dec === ',' ? s.replace(/\./g, ',') : s);
const trimZ = s => (s.includes('.') ? s.replace(/\.?0+$/, '') : s);

function sciStr(x, n, trim, st) {
  let [m, e] = x.toExponential(Math.max(0, n - 1)).split('e');
  if (trim) m = trimZ(m);
  return decMark(MINUS(`${m}×10<sup>${+e}</sup>`), st);
}

function fmtReal(x, st) {
  if (x === 0 || Object.is(x, -0)) {
    return decMark(
      st.disp === 'Fix' ? (0).toFixed(st.dn) : st.disp === 'Sci' ? sciStr(0, st.dn || 10, false, st) : '0',
      st
    );
  }
  const ax = Math.abs(x);
  if (st.disp === 'Fix' && ax < 1e10) return decMark(MINUS(x.toFixed(st.dn)), st);
  if (st.disp === 'Sci') return sciStr(x, st.dn || 10, false, st);
  const v = +x.toPrecision(10), av = Math.abs(v);
  const small = st.disp === 'Norm' && (st.dn === 2 ? av < 1e-9 : av < 0.01);
  if (small || av >= 1e10) return sciStr(v, 10, true, st);
  return decMark(MINUS(trimZ(v.toFixed(Math.max(0, 9 - Math.floor(Math.log10(av)))))), st);
}

function fmtEng(x, k, st) {
  if (x === 0) return '0';
  const e = Math.floor(Math.log10(Math.abs(+x.toPrecision(10))) / 3) * 3 + 3 * k;
  const m = +(x / Math.pow(10, e)).toPrecision(10);
  return decMark(MINUS(`${trimZ(m.toFixed(Math.max(0, Math.min(20, 9 - Math.floor(Math.log10(Math.abs(m)))))))}×10<sup>${e}</sup>`), st);
}

function fmtDMS(x, st) {
  if (Math.abs(x) >= 1e7) return null;
  const sg = x < 0 ? '−' : '';
  let t = Math.round(Math.abs(x) * 360000) / 100;
  const d = Math.floor(t / 3600); t -= d * 3600;
  const m = Math.floor(t / 60);
  const s = t - m * 60;
  return decMark(`${sg}${d}°${m}′${trimZ(s.toFixed(2))}″`, st);
}

const frHTML = (n, d) => `<span class="fr"><span>${n}</span><span>${d}</span></span>`;

function fracOut(sg, p, q, st, line) {
  p = Math.abs(p);
  if (st.frac === 'ab/c' && p > q) {
    const w = Math.floor(p / q), r = p % q;
    return line ? `${sg}${w}⌟${r}⌟${q}` : `${sg}${w}${frHTML(r, q)}`;
  }
  return line ? `${sg}${p}⌟${q}` : sg + frHTML(p, q);
}

function exactForm(x, st, line) {
  if (!isNum(x) || !Number.isFinite(x) || Number.isInteger(x)) return null;
  const ax = Math.abs(x);
  if (ax >= 1e10 || ax < 1e-9) return null;
  const sg = x < 0 ? '−' : '';

  let f = toFrac(ax, 1e6);
  if (f && f[1] === 1) return null;
  if (f && String(f[0]).length + String(f[1]).length <= 10) return fracOut(sg, f[0], f[1], st, line);
  if (line) return null;

  // Pure surd: (a * sqrt(b)) / d
  f = toFrac(ax * ax, 1e4);
  if (f && f[0] * f[1] < 1e9) {
    const [a, b] = sqfree(f[0] * f[1]);
    if (b > 1) {
      let num = a, den = f[1];
      const g = gcdInt(num, den);
      num /= g; den /= g;
      if (num < 1000 && den < 1000 && b < 1000) {
        const top = `${num === 1 ? '' : num}√<span class="rt">${b}</span>`;
        return sg + (den === 1 ? top : frHTML(top, den));
      }
    }
  }

  // Compound surd (a ± b√c)/d & dual surd (a√p ± b√q)/d (e.g. sin(15) = (√6−√2)/4!)
  if (ax < 1e4) {
    for (const c of SQF) {
      const s = Math.sqrt(c);
      for (let d = 1; d <= 12; d++) {
        const y = x * d;
        for (let b = 1; b <= 30; b++) {
          for (const sb of [1, -1]) {
            const a = y - sb * b * s, ra = Math.round(a);
            if (ra !== 0 && Math.abs(a - ra) < 1e-10 * Math.max(1, Math.abs(y)) && gcdInt(gcdInt(ra, b), d) === 1) {
              const top = `${MINUS(String(ra))}${sb > 0 ? '+' : '−'}${b === 1 ? '' : b}√<span class="rt">${c}</span>`;
              return d === 1 ? top : frHTML(top, d);
            }
          }
        }
      }
    }
    for (const [p, q] of SQF_PAIR) {
      const sp = Math.sqrt(p), sq = Math.sqrt(q);
      for (let d = 1; d <= 12; d++) {
        const y = x * d;
        for (let a = 1; a <= 8; a++) {
          for (const sa of [1, -1]) {
            const rem = (y - sa * a * sp) / sq, rb = Math.round(rem);
            if (rb !== 0 && Math.abs(rb) <= 8 && Math.abs(rem - rb) < 1e-10 * Math.max(1, Math.abs(y)) && gcdInt(gcdInt(a, rb), d) === 1) {
              const t1 = `${sa < 0 ? '−' : ''}${a === 1 ? '' : a}√<span class="rt">${p}</span>`;
              const t2 = `${rb > 0 ? '+' : '−'}${Math.abs(rb) === 1 ? '' : Math.abs(rb)}√<span class="rt">${q}</span>`;
              const top = t1 + t2;
              return d === 1 ? top : frHTML(top, d);
            }
          }
        }
      }
    }
  }

  // Exact rational multiple of pi
  f = toFrac(ax / Math.PI, 1000);
  if (f && f[0] < 1000) {
    const t = `${f[0] === 1 ? '' : f[0]}π`;
    return sg + (f[1] === 1 ? t : frHTML(t, f[1]));
  }
  return null;
}

function fmtNum(x, st, exact) {
  if (exact) {
    const e = exactForm(x, st, st.io === 'Line');
    if (e) return e;
  }
  return fmtReal(x, st);
}

function fmtCx(z, st, exact, polarDisp) {
  if (polarDisp) {
    const r = Math.hypot(z.re, z.im), t = Math.atan2(z.im, z.re) / ANGK[NUM.angle];
    return `${fmtNum(r, st, exact)}∠${fmtNum(t, st, exact)}`;
  }
  const { re, im } = z, ai = Math.abs(im);
  let s = re !== 0 ? fmtNum(re, st, exact) : '';
  const is1 = Math.abs(ai - 1) < 1e-12;
  s += (im < 0 ? '−' : re !== 0 ? '+' : '') + (is1 ? '' : fmtNum(ai, st, exact)) + '<i>i</i>';
  return s;
}

function fmtShort(v, st, exact) {
  if (isC(v)) return fmtCx(v, st, false, false);
  if (!isNum(v)) return typeof v === 'string' ? v : '';
  if (exact) {
    const e = exactForm(v, st, st.io === 'Line');
    if (e) return e;
  }
  if (v === 0) return '0';
  const av = Math.abs(v);
  if (av >= 1e6 || av < 1e-4) return sciStr(+v.toPrecision(4), 4, true, st);
  return decMark(MINUS(String(+v.toPrecision(6))), st);
}

/* ---------- Ridders Derivative, Adaptive Gauss-Kronrod Integral, Sigma/Prod & SOLVE ---------- */
function deriv(f, x) {
  let h0 = 0.1 * Math.max(Math.abs(x), 1e-3);
  for (let attempt = 0; attempt < 6; attempt++, h0 /= 10) {
    try {
      const CON = 1.4, CON2 = CON * CON, a = [];
      let h = h0, err = Infinity, ans = NaN;
      a[0] = [(f(x + h) - f(x - h)) / (2 * h)];
      for (let i = 1; i < 10; i++) {
        h /= CON;
        a[i] = [(f(x + h) - f(x - h)) / (2 * h)];
        let fac = CON2;
        for (let j = 1; j <= i; j++) {
          a[i][j] = (a[i][j - 1] * fac - a[i - 1][j - 1]) / (fac - 1);
          fac *= CON2;
          const e = Math.max(Math.abs(a[i][j] - a[i][j - 1]), Math.abs(a[i][j] - a[i - 1][j - 1]));
          if (e <= err) { err = e; ans = a[i][j]; }
        }
        if (Math.abs(a[i][i] - a[i - 1][i - 1]) >= 2 * err) break;
      }
      if (!Number.isFinite(ans)) cerr(ERR.MATH);
      const k = Math.round(ans);
      return Math.abs(ans - k) < 1e-9 * Math.max(1, Math.abs(ans)) ? k : ans;
    } catch (e) {
      if (attempt === 5) throw e;
    }
  }
}

const GKX = [0.991455371120812639, 0.949107912342758525, 0.864864423359769073, 0.741531185599394440, 0.586087235467691130, 0.405845151377397167, 0.207784955007898468, 0];
const GKW = [0.022935322010529225, 0.063092092629978553, 0.104790010322250184, 0.140653259715525919, 0.169004726639267903, 0.190350578064785410, 0.204432940075298892, 0.209482141084727828];
const GW  = [0.129484966168869693, 0.279705391489276668, 0.381830050505118945, 0.417959183673469388];

function gk15(f, a, b) {
  const c = (a + b) / 2, h = (b - a) / 2, fc = f(c);
  let k = GKW[7] * fc, g = GW[3] * fc;
  for (let j = 0; j < 7; j++) {
    const dx = h * GKX[j], s = f(c - dx) + f(c + dx);
    k += GKW[j] * s;
    if (j % 2 === 1) g += GW[(j - 1) / 2] * s;
  }
  return [k * h, Math.abs((k - g) * h)];
}

function integrate(f, a, b) {
  if (a === b) return 0;
  let evals = 0;
  const rec = (a, b, tol, depth, whole) => {
    if (++evals > 8000) return whole[0];
    const m = (a + b) / 2, L = gk15(f, a, m), R = gk15(f, m, b), err = L[1] + R[1];
    if (err <= tol || depth > 52 || Math.abs(L[0] + R[0] - whole[0]) <= tol * 1e-2) return L[0] + R[0];
    return rec(a, m, tol / 2, depth + 1, L) + rec(m, b, tol / 2, depth + 1, R);
  };
  const w = gk15(f, a, b), tol = Math.max(1e-12, Math.abs(w[0]) * 1e-11);
  const r = w[1] <= tol ? w[0] : rec(a, b, tol, 0, w);
  const k = Math.round(r);
  return Math.abs(r - k) < 1e-10 * Math.max(1, Math.abs(r)) ? k : r;
}

function sigma(f, a, b) {
  a = intArg(a); b = intArg(b);
  if (b < a || b - a > 1e5) cerr(ERR.MATH);
  let s = 0;
  for (let x = a; x <= b; x++) s = add(s, f(x));
  return s;
}

function productIter(f, a, b) {
  a = intArg(a); b = intArg(b);
  if (b < a || b - a > 1e5) cerr(ERR.MATH);
  let p = 1;
  for (let x = a; x <= b; x++) p = mul(p, f(x));
  return p;
}

function solveEq(f, x0) {
  const safe = x => {
    try { const v = f(x); return Number.isFinite(v) ? v : NaN; } catch { return NaN; }
  };
  let x = x0, fx = safe(x);
  if (Number.isNaN(fx)) {
    for (const d of [1e-3, 0.1, 1, 10]) {
      for (const s of [1, -1]) {
        if (!Number.isNaN(safe(x0 + s * d))) { x = x0 + s * d; break; }
      }
      if (!Number.isNaN((fx = safe(x)))) break;
    }
  }
  if (Number.isNaN(fx)) cerr(ERR.SOLVE);

  for (let it = 0; it < 300 && fx !== 0; it++) {
    const h = 1e-7 * Math.max(1, Math.abs(x));
    let d = (safe(x + h) - safe(x - h)) / (2 * h);
    if (!Number.isFinite(d) || d === 0) d = (fx >= 0 ? 1 : -1) * Math.max(1, Math.abs(fx));
    const step = fx / d;
    let lam = 1, nx = x, nf = NaN;
    for (let k = 0; k < 40; k++, lam /= 2) {
      nx = x - lam * step;
      nf = safe(nx);
      if (!Number.isNaN(nf) && Math.abs(nf) < Math.abs(fx)) break;
    }
    if (Number.isNaN(nf)) break;
    const done = Math.abs(nx - x) <= 1e-15 * Math.max(1, Math.abs(x));
    x = nx; fx = nf;
    if (done) break;
  }
  if (Number.isNaN(fx) || Math.abs(fx) > 1e-8 * Math.max(1, Math.abs(x))) cerr(ERR.SOLVE);
  return { x: Math.abs(x) < 1e-14 ? 0 : x, lr: Math.abs(fx) < 1e-14 ? 0 : fx };
}
