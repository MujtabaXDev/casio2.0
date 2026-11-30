'use strict';
/* ==========================================================================
   CASIO fx-991ES PLUS C — 40 Scientific Constants, 40 Unit Conversions,
   8-Model Statistics & Regression, Analytical Linear/Quadratic/Cubic Solvers,
   and BASE-N Integer Formatting.
   ========================================================================== */

/* ---------- 40 Scientific Constants (SHIFT + 7 CONST) ---------- */
const CONSTS = [
  ['mp',  'proton mass',               1.672621637e-27],
  ['mn',  'neutron mass',              1.674927211e-27],
  ['me',  'electron mass',             9.10938215e-31],
  ['mμ',  'muon mass',                 1.8835313e-28],
  ['a0',  'Bohr radius',               5.2917720859e-11],
  ['h',   'Planck constant',           6.62606896e-34],
  ['μN',  'nuclear magneton',          5.05078324e-27],
  ['μB',  'Bohr magneton',             9.27400915e-24],
  ['ħ',   'Planck const, rationalized',1.054571628e-34],
  ['α',   'fine-structure const',      7.2973525376e-3],
  ['re',  'classical electron radius', 2.8179402894e-15],
  ['λc',  'Compton wavelength',        2.4263102175e-12],
  ['γp',  'proton gyromagnetic ratio', 2.675222099e8],
  ['λcp', 'proton Compton wavelength', 1.3214098446e-15],
  ['λcn', 'neutron Compton wavelength',1.3195908951e-15],
  ['R∞',  'Rydberg constant',          10973731.568527],
  ['u',   'atomic mass unit',          1.660538782e-27],
  ['μp',  'proton magnetic moment',    1.410606662e-26],
  ['μe',  'electron magnetic moment', -9.28476377e-24],
  ['μn',  'neutron magnetic moment',  -9.6623641e-27],
  ['μμ',  'muon magnetic moment',     -4.49044786e-26],
  ['F',   'Faraday constant',          96485.3399],
  ['e',   'elementary charge',         1.602176487e-19],
  ['NA',  'Avogadro constant',         6.02214179e23],
  ['k',   'Boltzmann constant',        1.3806504e-23],
  ['Vm',  'molar volume (273.15K)',    0.022413996],
  ['R',   'molar gas constant',        8.314472],
  ['c0',  'speed of light',            299792458],
  ['c1',  'first radiation const',     3.74177118e-16],
  ['c2',  'second radiation const',    0.014387752],
  ['σ',   'Stefan-Boltzmann const',    5.6704e-8],
  ['ε0',  'electric constant',         8.854187817e-12],
  ['μ0',  'magnetic constant',         1.2566370614e-6],
  ['φ0',  'magnetic flux quantum',     2.067833667e-15],
  ['g',   'standard gravity',          9.80665],
  ['G0',  'conductance quantum',       7.7480917004e-5],
  ['Z0',  'impedance of vacuum',       376.730313461],
  ['t',   'Celsius temperature',       273.15],
  ['G',   'Newtonian gravitation',     6.67428e-11],
  ['atm', 'standard atmosphere',       101325],
];
CONSTS.forEach((c, i) => { T['k' + (i + 1)] = { k: 'v', d: c[0] }; });

/* ---------- 40 Metric Conversions (SHIFT + 8 CONV) ---------- */
const CONVS = [];
[
  ['in', 'cm', 2.54], ['ft', 'm', 0.3048], ['yd', 'm', 0.9144], ['mile', 'km', 1.609344],
  ['n mile', 'm', 1852], ['acre', 'm²', 4046.856422], ['gal(US)', 'ℓ', 3.785411784], ['gal(UK)', 'ℓ', 4.54609],
  ['pc', 'km', 3.0856775813e13], ['km/h', 'm/s', 1 / 3.6], ['oz', 'g', 28.349523125], ['lb', 'kg', 0.45359237],
  ['atm', 'Pa', 101325], ['mmHg', 'Pa', 133.322368], ['hp', 'kW', 0.745699872], ['kgf/cm²', 'Pa', 98066.5],
  ['kgf·m', 'J', 9.80665], ['lbf/in²', 'kPa', 6.894757293],
].forEach(([a, b, f]) => {
  CONVS.push([`${a}▶${b}`, x => x * f], [`${b}▶${a}`, x => x / f]);
});
CONVS.push(
  ['°F▶°C', x => ((x - 32) * 5) / 9],
  ['°C▶°F', x => (x * 9) / 5 + 32],
  ['J▶cal', x => x / 4.1868],
  ['cal▶J', x => x * 4.1868]
);
CONVS.forEach((c, i) => { T['cv' + (i + 1)] = { k: 'c', d: c[0] }; });

/* ---------- 8-Model Statistics & Regression ---------- */
const STAT_TYPES = [
  ['1VAR', '1-VAR'], ['LIN', 'A+BX'], ['QUAD', '_+CX²'], ['LOG', 'ln X'],
  ['EXP', 'e^X'], ['ABEXP', 'A·B^X'], ['POW', 'A·X^B'], ['INV', '1/X'],
];

function linFit(pts) {
  let n = 0, su = 0, sv = 0, suu = 0, svv = 0, suv = 0;
  for (const [u, v, f] of pts) {
    n += f; su += f * u; sv += f * v;
    suu += f * u * u; svv += f * v * v; suv += f * u * v;
  }
  const du = n * suu - su * su, dv = n * svv - sv * sv;
  if (n === 0 || du === 0) cerr(ERR.MATH);
  const b = (n * suv - su * sv) / du, a = (sv - b * su) / n;
  const r = dv === 0 ? NaN : (n * suv - su * sv) / Math.sqrt(du * dv);
  return { a, b, r };
}

function statCalc(data, type) {
  const rows = data.filter(d => d.f !== 0);
  if (!rows.length) cerr(ERR.MATH);
  const R = { n: 0, 'Σx': 0, 'Σx²': 0, 'Σy': 0, 'Σy²': 0, 'Σxy': 0, 'Σx³': 0, 'Σx²y': 0, 'Σx⁴': 0 };
  let minX = Infinity, maxX = -Infinity, minY = Infinity, maxY = -Infinity;
  for (const { x, y = 0, f } of rows) {
    if (f < 0) cerr(ERR.MATH);
    R.n += f; R['Σx'] += f * x; R['Σx²'] += f * x * x;
    R['Σy'] += f * y; R['Σy²'] += f * y * y; R['Σxy'] += f * x * y;
    R['Σx³'] += f * x ** 3; R['Σx²y'] += f * x * x * y; R['Σx⁴'] += f * x ** 4;
    minX = Math.min(minX, x); maxX = Math.max(maxX, x);
    minY = Math.min(minY, y); maxY = Math.max(maxY, y);
  }
  const n = R.n;
  const sd = (s, s2) => Math.sqrt(Math.max(0, (s2 - (s * s) / n) / n));
  const ss = (s, s2) => (n > 1 ? Math.sqrt(Math.max(0, (s2 - (s * s) / n) / (n - 1))) : NaN);
  Object.assign(R, { 'x̄': R['Σx'] / n, 'σx': sd(R['Σx'], R['Σx²']), 'sx': ss(R['Σx'], R['Σx²']), minX, maxX });
  if (type !== '1VAR') {
    Object.assign(R, { 'ȳ': R['Σy'] / n, 'σy': sd(R['Σy'], R['Σy²']), 'sy': ss(R['Σy'], R['Σy²']), minY, maxY });
  }
  const P = rows.map(d => [d.x, d.y, d.f]);
  const safeLn = v => { if (v <= 0) cerr(ERR.MATH); return Math.log(v); };
  let fit;
  switch (type) {
    case 'LIN':   fit = linFit(P); break;
    case 'LOG':   fit = linFit(P.map(([x, y, f]) => [safeLn(x), y, f])); break;
    case 'EXP':   fit = linFit(P.map(([x, y, f]) => [x, safeLn(y), f])); fit.a = Math.exp(fit.a); break;
    case 'ABEXP': fit = linFit(P.map(([x, y, f]) => [x, safeLn(y), f])); fit.a = Math.exp(fit.a); fit.b = Math.exp(fit.b); break;
    case 'POW':   fit = linFit(P.map(([x, y, f]) => [safeLn(x), safeLn(y), f])); fit.a = Math.exp(fit.a); break;
    case 'INV':   fit = linFit(P.map(([x, y, f]) => { if (x === 0) cerr(ERR.MATH); return [1 / x, y, f]; })); break;
    case 'QUAD': {
      const s = [n, R['Σx'], R['Σx²'], R['Σx³'], R['Σx⁴']];
      const sol = solveLinear([[s[0], s[1], s[2]], [s[1], s[2], s[3]], [s[2], s[3], s[4]]], [R['Σy'], R['Σxy'], R['Σx²y']]);
      fit = { a: sol[0], b: sol[1], c: sol[2] };
      break;
    }
  }
  if (fit) {
    R.ra = fit.a; R.rb = fit.b;
    if ('c' in fit) R.rc = fit.c;
    if (Number.isFinite(fit.r)) R.rr = fit.r;
  }
  return R;
}

function statEst(type, R, op, v) {
  const { ra: A, rb: B, rc: C } = R;
  if (type === '1VAR' || A === undefined) cerr(ERR.SYN);
  if (op === 'ŷ') {
    switch (type) {
      case 'LIN':   return A + B * v;
      case 'QUAD':  return A + B * v + C * v * v;
      case 'LOG':   return A + B * lnv(v);
      case 'EXP':   return A * Math.exp(B * v);
      case 'ABEXP': return A * Math.pow(B, v);
      case 'POW':   return A * pow(v, B);
      case 'INV':   return A + div(B, v);
    }
  }
  if (type === 'QUAD') {
    if (op === 'x̂') cerr(ERR.SYN);
    const D = B * B - 4 * C * (A - v);
    if (D < 0 || C === 0) cerr(ERR.MATH);
    return (op === 'x̂1' ? -B + Math.sqrt(D) : -B - Math.sqrt(D)) / (2 * C);
  }
  if (op !== 'x̂') cerr(ERR.SYN);
  switch (type) {
    case 'LIN':   return div(v - A, B);
    case 'LOG':   return Math.exp(div(v - A, B));
    case 'EXP':   return div(lnv(div(v, A)), B);
    case 'ABEXP': return div(lnv(div(v, A)), lnv(B));
    case 'POW':   return pow(div(v, A), div(1, B));
    case 'INV':   return div(B, v - A);
  }
}

/* ---------- Analytical Linear (2x2, 3x3), Quadratic & Cubic Solvers ---------- */
function solveLinear(A, b) {
  const n = b.length, m = A.map((r, i) => [...r, b[i]]);
  const maxAll = Math.max(...m.flat().map(Math.abs), 1);
  let row = 0;
  for (let col = 0; col < n && row < n; col++) {
    let p = row;
    for (let k = row + 1; k < n; k++) if (Math.abs(m[k][col]) > Math.abs(m[p][col])) p = k;
    if (Math.abs(m[p][col]) <= 1e-13 * maxAll) continue;
    [m[p], m[row]] = [m[row], m[p]];
    const pv = m[row][col];
    for (let j = col; j <= n; j++) m[row][j] /= pv;
    for (let k = 0; k < n; k++) {
      if (k !== row) {
        const f = m[k][col];
        for (let j = col; j <= n; j++) m[k][j] -= f * m[row][j];
      }
    }
    row++;
  }
  if (row < n) {
    for (let k = row; k < n; k++) {
      if (Math.abs(m[k][n]) > 1e-11 * maxAll) cerr(ERR.NOSOL);
    }
    cerr(ERR.INFSOL);
  }
  return m.map(r => (Math.abs(r[n]) < 1e-14 ? 0 : r[n]));
}

function quadRoots(a, b, c) {
  if (a === 0) cerr(ERR.MATH);
  const D = b * b - 4 * a * c;
  if (D >= 0) {
    const q = -0.5 * (b + (b >= 0 ? 1 : -1) * Math.sqrt(D));
    let r1 = q / a, r2 = q !== 0 ? c / q : 0;
    if (D === 0) r1 = r2 = -b / (2 * a);
    const cl = v => (Math.abs(v) < 1e-14 ? 0 : v);
    r1 = cl(r1); r2 = cl(r2);
    return r1 >= r2 ? [r1, r2] : [r2, r1];
  }
  const re = Math.abs(-b / (2 * a)) < 1e-14 ? 0 : -b / (2 * a);
  const im = Math.sqrt(-D) / (2 * Math.abs(a));
  return [new Cx(re, im), new Cx(re, -im)];
}

function cubicRoots(a, b, c, d) {
  if (a === 0) cerr(ERR.MATH);
  const B = b / a, C = c / a, D = d / a;
  const shift = -B / 3;
  const p = C - (B * B) / 3;
  const q = (2 * B * B * B - 9 * B * C + 27 * D) / 27;
  const disc = (q / 2) ** 2 + (p / 3) ** 3;
  const scale = Math.max(1, Math.abs(q / 2) ** 2, Math.abs(p / 3) ** 3);
  const cl = v => (Math.abs(v) < 1e-13 ? 0 : v);
  const f = x => ((x + B) * x + C) * x + D;
  const df = x => (3 * x + 2 * B) * x + C;
  const polish = x => {
    for (let k = 0; k < 6; k++) {
      const fx = f(x), d1 = df(x);
      if (Math.abs(d1) < 1e-12) break;
      const nx = x - fx / d1;
      if (Math.abs(nx - x) <= 1e-15 * Math.max(1, Math.abs(x))) { x = nx; break; }
      x = nx;
    }
    return cl(x);
  };
  let out;
  if (Math.abs(disc) <= 1e-14 * scale) {
    if (Math.abs(p) <= 1e-14 * Math.max(1, B * B)) {
      const r = cl(shift); out = [r, r, r];
    } else {
      const u = Math.cbrt(-q / 2);
      const r1 = polish(2 * u + shift), r2 = cl(-u + shift);
      out = [r1, r2, r2];
    }
  } else if (disc > 0) {
    const s = Math.sqrt(disc);
    const u = Math.cbrt(-q / 2 + s), v = Math.cbrt(-q / 2 - s);
    const r1 = polish(u + v + shift);
    const re = cl(-(u + v) / 2 + shift), im = Math.abs(((u - v) * Math.sqrt(3)) / 2);
    out = [r1, new Cx(re, im), new Cx(re, -im)];
  } else {
    const r = 2 * Math.sqrt(-p / 3);
    const arg = Math.max(-1, Math.min(1, (-q / 2) / Math.sqrt(-((p / 3) ** 3))));
    const phi = Math.acos(arg) / 3;
    out = [0, 1, 2].map(k => polish(r * Math.cos(phi + (2 * Math.PI * k) / 3) + shift));
  }
  const reals = out.filter(isNum).sort((u, v) => v - u);
  const cs = out.filter(isC).sort((u, v) => v.im - u.im);
  return [...reals, ...cs];
}

/* ---------- BASE-N Formatting ---------- */
const BASE_NAME = { 10: 'Dec', 16: 'Hex', 2: 'Bin', 8: 'Oct' };
function fmtBase(v, base) {
  v = real(v);
  if (!Number.isInteger(v)) v = Math.trunc(v);
  if (v < -2147483648 || v > 2147483647) cerr(ERR.MATH);
  if (base === 10) return MINUS(String(v));
  if (base === 16) return (v >>> 0).toString(16).toUpperCase().padStart(8, '0');
  if (base === 8)  return (v >>> 0).toString(8).padStart(11, '0');
  if (v < -32768 || v > 32767) cerr(ERR.MATH);
  return (v & 0xFFFF).toString(2).padStart(16, '0');
}
