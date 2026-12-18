/* ============================================================
 * psy-engine.js  -  Mesin perhitungan Psychometrics Learning Lab
 *
 * Terjemahan fungsi-fungsi app.R (Shiny v2.0.0) ke JavaScript.
 * Bilangan acak memakai rng.js yang identik dengan R, sehingga data
 * simulasi dengan seed yang sama persis sama dengan versi R.
 * ============================================================ */
(function (root) {
  "use strict";
  var RNG = root.CatRng || (typeof require !== "undefined" ? require("./rng.js") : null);
  var RRng = RNG.RRng, rround = RNG.rround;
  var APP_VERSION = "3.1.0";

  /* ======================= utilitas statistik ======================= */
  function Acc() { this.s = 0; this.c = 0; }
  Acc.prototype.add = function (x) {
    var t = this.s + x;
    if (Math.abs(this.s) >= Math.abs(x)) this.c += (this.s - t) + x; else this.c += (x - t) + this.s;
    this.s = t;
  };
  Acc.prototype.value = function () { return this.s + this.c; };
  function sum(x) { var A = new Acc(); for (var i = 0; i < x.length; i++) A.add(x[i]); return A.value(); }
  function mean(x) { return sum(x) / x.length; }
  function variance(x) {
    var n = x.length; if (n < 2) return NaN;
    var m = mean(x), A = new Acc();
    for (var i = 0; i < n; i++) { var d = x[i] - m; A.add(d * d); }
    return A.value() / (n - 1);
  }
  function sd(x) { return Math.sqrt(variance(x)); }
  function cor(x, y) {
    var n = x.length, mx = mean(x), my = mean(y), sxy = new Acc(), sxx = new Acc(), syy = new Acc();
    for (var i = 0; i < n; i++) { var dx = x[i] - mx, dy = y[i] - my; sxy.add(dx * dy); sxx.add(dx * dx); syy.add(dy * dy); }
    var r = sxy.value() / (Math.sqrt(sxx.value()) * Math.sqrt(syy.value()));
    return Math.max(-1, Math.min(1, r));
  }
  function plogis(x) { return 1 / (1 + Math.exp(-x)); }
  function clamp(x, lo, hi) { return Math.max(lo, Math.min(hi, x)); }
  function sorted(x) { return x.slice().sort(function (a, b) { return a - b; }); }

  // quantile(type = 7), sama dengan R
  function quantile7(x, probs) {
    var s = sorted(x), n = s.length;
    return probs.map(function (p) {
      var index = 1 + Math.max(n - 1, 0) * p, lo = Math.floor(index), hi = Math.ceil(index);
      var qs = s[lo - 1];
      if (index > lo && s[hi - 1] !== qs) { var h = index - lo; qs = (1 - h) * qs + h * s[hi - 1]; }
      return qs;
    });
  }
  // quantile(type = 1)
  function quantile1(x, probs) {
    var s = sorted(x), n = s.length, fuzz = 4 * 2.220446049250313e-16;
    return probs.map(function (p) {
      var nppm = n * p, j = Math.floor(nppm + fuzz), h = nppm > j;
      var pad = function (k) { return k <= 0 ? s[0] : k > n ? s[n - 1] : s[k - 1]; };
      return h ? pad(j + 1) : pad(j);
    });
  }
  // seq(from, to, length.out = n)
  function seqLen(from, to, n) {
    if (n === 1) return [from];
    if (n === 2) return [from, to];
    var by = (to - from) / (n - 1), out = [from];
    for (var i = 1; i < n - 1; i++) out.push(from + i * by);
    out.push(to);
    return out;
  }

  /* ---------- pnorm (algoritma Cody, sama dengan pnorm.c R) ---------- */
  function pnormBoth(x) {
    var a = [2.2352520354606839287, 161.02823106855587881, 1067.6894854603709582, 18154.981253343561249, 0.065682337918207449113];
    var b = [47.20258190468824187, 976.09855173777669322, 10260.932208618978205, 45507.789335026729956];
    var c = [0.39894151208813466764, 8.8831497943883759412, 93.506656132177855979, 597.27027639480026226, 2494.5375852903726711,
      6848.1904505362823326, 11602.651437647350124, 9842.7148383839780218, 1.0765576773720192317e-8];
    var d = [22.266688044328115691, 235.38790178262499861, 1519.377599407554805, 6485.558298266760755, 18615.571640885098091,
      34900.952721145977266, 38912.003286093271411, 19685.429676859990727];
    var p = [0.21589853405795699, 0.1274011611602473639, 0.022235277870649807, 0.001421619193227893466, 2.9112874951168792e-5, 0.02307344176494017303];
    var q = [1.28426009614491121, 0.468238212480865118, 0.0659881378689285515, 0.00378239633202758244, 7.29751555083966205e-5];
    var cum, ccum, xnum, xden, temp, del, xsq, i, y = Math.abs(x), eps = 2.220446049250313e-16 * 0.5;
    var doDel = function (X) {
      xsq = Math.trunc(X * 16) / 16;
      del = (X - xsq) * (X + xsq);
      cum = Math.exp(-xsq * xsq * 0.5) * Math.exp(-del * 0.5) * temp;
      ccum = 1.0 - cum;
    };
    var swap = function () { if (x > 0) { temp = cum; cum = ccum; ccum = temp; } };
    if (y <= 0.67448975) {
      if (y > eps) {
        xsq = x * x; xnum = a[4] * xsq; xden = xsq;
        for (i = 0; i < 3; ++i) { xnum = (xnum + a[i]) * xsq; xden = (xden + b[i]) * xsq; }
      } else { xnum = 0; xden = 0; }
      temp = x * (xnum + a[3]) / (xden + b[3]);
      cum = 0.5 + temp; ccum = 0.5 - temp;
    } else if (y <= 5.656854249492380195206754896838) {
      xnum = c[8] * y; xden = y;
      for (i = 0; i < 7; ++i) { xnum = (xnum + c[i]) * y; xden = (xden + d[i]) * y; }
      temp = (xnum + c[7]) / (xden + d[7]);
      doDel(y); swap();
    } else if (-37.5193 < x && x < 37.5193) {
      xsq = 1.0 / (x * x); xnum = p[5] * xsq; xden = xsq;
      for (i = 0; i < 4; ++i) { xnum = (xnum + p[i]) * xsq; xden = (xden + q[i]) * xsq; }
      temp = xsq * (xnum + p[4]) / (xden + q[4]);
      temp = (0.398942280401432677939946059934 - temp) / y;
      doDel(x); swap();
    } else if (x > 0) { cum = 1; ccum = 0; } else { cum = 0; ccum = 1; }
    return [cum, ccum];
  }
  function pnorm(x, lower) { var r = pnormBoth(x); return lower === false ? r[1] : r[0]; }

  /* ---------- lgamma, pbeta, qf ---------- */
  var LG = [0.99999999999980993, 676.5203681218851, -1259.1392167224028, 771.32342877765313,
    -176.61502916214059, 12.507343278686905, -0.13857109526572012, 9.9843695780195716e-6, 1.5056327351493116e-7];
  function lgamma(z) {
    if (z < 0.5) return Math.log(Math.PI / Math.abs(Math.sin(Math.PI * z))) - lgamma(1 - z);
    z -= 1;
    var x = LG[0];
    for (var i = 1; i < 9; i++) x += LG[i] / (z + i);
    var t = z + 7.5;
    return 0.5 * Math.log(2 * Math.PI) + (z + 0.5) * Math.log(t) - t + Math.log(x);
  }
  function betacf(a, b, x) {
    var MAXIT = 20000, EPS = 1e-16, FPMIN = 1e-300;
    var qab = a + b, qap = a + 1, qam = a - 1, c = 1, d = 1 - qab * x / qap;
    if (Math.abs(d) < FPMIN) d = FPMIN;
    d = 1 / d;
    var h = d;
    for (var m = 1; m <= MAXIT; m++) {
      var m2 = 2 * m, aa = m * (b - m) * x / ((qam + m2) * (a + m2));
      d = 1 + aa * d; if (Math.abs(d) < FPMIN) d = FPMIN;
      c = 1 + aa / c; if (Math.abs(c) < FPMIN) c = FPMIN;
      d = 1 / d; h *= d * c;
      aa = -(a + m) * (qab + m) * x / ((a + m2) * (qap + m2));
      d = 1 + aa * d; if (Math.abs(d) < FPMIN) d = FPMIN;
      c = 1 + aa / c; if (Math.abs(c) < FPMIN) c = FPMIN;
      d = 1 / d;
      var del = d * c;
      h *= del;
      if (Math.abs(del - 1) < EPS) break;
    }
    return h;
  }
  function pbeta(x, a, b) {
    if (x <= 0) return 0;
    if (x >= 1) return 1;
    var lbt = lgamma(a + b) - lgamma(a) - lgamma(b) + a * Math.log(x) + b * Math.log1p(-x);
    if (x < (a + 1) / (a + b + 2)) return Math.exp(lbt) * betacf(a, b, x) / a;
    return 1 - Math.exp(lbt) * betacf(b, a, 1 - x) / b;
  }
  function qbeta(p, a, b) {
    var lo = 0, hi = 1, mid;
    for (var i = 0; i < 200; i++) {
      mid = 0.5 * (lo + hi);
      if (pbeta(mid, a, b) < p) lo = mid; else hi = mid;
      if (hi - lo < 1e-17) break;
    }
    return 0.5 * (lo + hi);
  }
  function qf(p, df1, df2) {
    var x = qbeta(p, df1 / 2, df2 / 2);
    return (df2 / df1) * x / (1 - x);
  }

  /* ======================= aljabar linear ======================= */
  function zeros(r, c) { var m = []; for (var i = 0; i < r; i++) m.push(new Float64Array(c)); return m; }
  function matmul(A, B) {
    var n = A.length, k = B.length, m = B[0].length, C = zeros(n, m);
    for (var i = 0; i < n; i++) for (var j = 0; j < m; j++) { var s = 0; for (var t = 0; t < k; t++) s += A[i][t] * B[t][j]; C[i][j] = s; }
    return C;
  }
  function transpose(A) { var r = A.length, c = A[0].length, T = zeros(c, r); for (var i = 0; i < r; i++) for (var j = 0; j < c; j++) T[j][i] = A[i][j]; return T; }
  // eigen(symmetric) dengan metode Jacobi; nilai diurutkan menurun.
  function eigenSym(Ain, wantVectors) {
    var n = Ain.length, A = Ain.map(function (r) { return Float64Array.from(r); }), V = null, i, j, k;
    if (wantVectors) { V = zeros(n, n); for (i = 0; i < n; i++) V[i][i] = 1; }
    for (var sweep = 0; sweep < 100; sweep++) {
      var off = 0;
      for (i = 0; i < n; i++) for (j = i + 1; j < n; j++) off += A[i][j] * A[i][j];
      if (off < 1e-30) break;
      for (var p = 0; p < n - 1; p++) for (var q = p + 1; q < n; q++) {
        var apq = A[p][q];
        if (Math.abs(apq) < 1e-300) continue;
        var theta = (A[q][q] - A[p][p]) / (2 * apq);
        var t = (theta >= 0 ? 1 : -1) / (Math.abs(theta) + Math.sqrt(theta * theta + 1));
        var cs = 1 / Math.sqrt(t * t + 1), sn = t * cs;
        for (k = 0; k < n; k++) {
          var akp = A[k][p], akq = A[k][q];
          A[k][p] = cs * akp - sn * akq; A[k][q] = sn * akp + cs * akq;
        }
        for (k = 0; k < n; k++) {
          var apk = A[p][k], aqk = A[q][k];
          A[p][k] = cs * apk - sn * aqk; A[q][k] = sn * apk + cs * aqk;
        }
        if (V) for (k = 0; k < n; k++) {
          var vkp = V[k][p], vkq = V[k][q];
          V[k][p] = cs * vkp - sn * vkq; V[k][q] = sn * vkp + cs * vkq;
        }
      }
    }
    var idx = []; for (i = 0; i < n; i++) idx.push(i);
    idx.sort(function (x, y) { return A[y][y] - A[x][x]; });
    var vals = idx.map(function (ii) { return A[ii][ii]; });
    var vecs = null;
    if (V) { vecs = zeros(n, n); for (i = 0; i < n; i++) for (j = 0; j < n; j++) vecs[i][j] = V[i][idx[j]]; }
    return { values: vals, vectors: vecs };
  }
  // chol(): faktor segitiga atas R dengan A = R'R
  function cholUpper(A) {
    var n = A.length, R = zeros(n, n);
    for (var j = 0; j < n; j++) {
      var s = A[j][j];
      for (var k = 0; k < j; k++) s -= R[k][j] * R[k][j];
      R[j][j] = Math.sqrt(s);
      for (var i = j + 1; i < n; i++) {
        var t = A[j][i];
        for (k = 0; k < j; k++) t -= R[k][j] * R[k][i];
        R[j][i] = t / R[j][j];
      }
    }
    return R;
  }
  function inverse(Ain) {
    var n = Ain.length, A = Ain.map(function (r) { return Float64Array.from(r); }), I = zeros(n, n), i, j, k;
    for (i = 0; i < n; i++) I[i][i] = 1;
    for (i = 0; i < n; i++) {
      var piv = i;
      for (k = i + 1; k < n; k++) if (Math.abs(A[k][i]) > Math.abs(A[piv][i])) piv = k;
      var tmp = A[i]; A[i] = A[piv]; A[piv] = tmp; tmp = I[i]; I[i] = I[piv]; I[piv] = tmp;
      var d = A[i][i];
      for (j = 0; j < n; j++) { A[i][j] /= d; I[i][j] /= d; }
      for (k = 0; k < n; k++) if (k !== i) {
        var f = A[k][i];
        if (f === 0) continue;
        for (j = 0; j < n; j++) { A[k][j] -= f * A[i][j]; I[k][j] -= f * I[i][j]; }
      }
    }
    return I;
  }
  function corMatrix(cols) {
    var p = cols.length, n = cols[0].length, R = zeros(p, p), z = [], i, j, k;
    for (j = 0; j < p; j++) {
      var m = mean(cols[j]), A = new Acc(), c = new Float64Array(n);
      for (i = 0; i < n; i++) { c[i] = cols[j][i] - m; A.add(c[i] * c[i]); }
      var s = Math.sqrt(A.value());
      for (i = 0; i < n; i++) c[i] /= s;
      z.push(c);
    }
    for (j = 0; j < p; j++) {
      R[j][j] = 1;
      for (k = j + 1; k < p; k++) {
        var s2 = 0, cmp = 0, a = z[j], b = z[k];
        for (i = 0; i < n; i++) {
          var x = a[i] * b[i], t = s2 + x;
          if (Math.abs(s2) >= Math.abs(x)) cmp += (s2 - t) + x; else cmp += (x - t) + s2;
          s2 = t;
        }
        R[j][k] = R[k][j] = Math.max(-1, Math.min(1, s2 + cmp));
      }
    }
    return R;
  }

  /* ======================= factanal (ML) ======================= */
  function faStar(psi, S) {
    var p = S.length, Ss = zeros(p, p);
    for (var i = 0; i < p; i++) for (var j = 0; j < p; j++) Ss[i][j] = S[i][j] / Math.sqrt(psi[i] * psi[j]);
    return Ss;
  }
  function faLoad(psi, S, q, E) {
    E = E || eigenSym(faStar(psi, S), true);
    var p = S.length, L = zeros(p, q);
    for (var k = 0; k < q; k++) {
      var s = Math.sqrt(Math.max(E.values[k] - 1, 0));
      for (var i = 0; i < p; i++) L[i][k] = Math.sqrt(psi[i]) * E.vectors[i][k] * s;
    }
    return L;
  }
  function faFn(psi, S, q) {
    var e = eigenSym(faStar(psi, S), false).values, v = 0;
    for (var i = q; i < e.length; i++) v += Math.log(e[i]) - e[i];
    v = v - q + S.length;
    return -v;
  }
  function faGr(psi, S, q) {
    var p = S.length, L = faLoad(psi, S, q), g = new Float64Array(p);
    for (var i = 0; i < p; i++) {
      var ll = 0; for (var k = 0; k < q; k++) ll += L[i][k] * L[i][k];
      g[i] = (ll + psi[i] - S[i][i]) / (psi[i] * psi[i]);
    }
    return g;
  }
  // Minimasi dengan batas [lo, hi] (L-BFGS terproyeksi).
  function minimizeBox(f, grad, x0, lo, hi) {
    var n = x0.length, x = Float64Array.from(x0, function (v) { return clamp(v, lo, hi); });
    var fx = f(x), g = grad(x), S = [], Y = [], m = 12;
    for (var it = 0; it < 3000; it++) {
      var pg = 0, i, free = new Uint8Array(n);
      for (i = 0; i < n; i++) {
        var atLo = x[i] <= lo && g[i] > 0, atHi = x[i] >= hi && g[i] < 0;
        free[i] = !(atLo || atHi);
        if (free[i]) pg = Math.max(pg, Math.abs(g[i]));
      }
      if (pg < 1e-11) break;
      var qv = new Float64Array(n);
      for (i = 0; i < n; i++) qv[i] = free[i] ? g[i] : 0;
      var alpha = [], k;
      for (k = S.length - 1; k >= 0; k--) {
        var rho = 0, sq = 0;
        for (i = 0; i < n; i++) if (free[i]) { rho += Y[k][i] * S[k][i]; sq += S[k][i] * qv[i]; }
        var a = rho > 0 ? sq / rho : 0;
        alpha[k] = [a, rho];
        for (i = 0; i < n; i++) if (free[i]) qv[i] -= a * Y[k][i];
      }
      if (S.length) {
        var sy = 0, yy = 0, last = S.length - 1;
        for (i = 0; i < n; i++) if (free[i]) { sy += S[last][i] * Y[last][i]; yy += Y[last][i] * Y[last][i]; }
        var gam = yy > 0 && sy > 0 ? sy / yy : 1;
        for (i = 0; i < n; i++) qv[i] *= gam;
      } else {
        var gn = 0; for (i = 0; i < n; i++) gn += qv[i] * qv[i];
        var sc = Math.min(1, 0.01 / Math.sqrt(gn || 1));
        for (i = 0; i < n; i++) qv[i] *= sc;
      }
      for (k = 0; k < S.length; k++) {
        if (!(alpha[k][1] > 0)) continue;
        var by = 0; for (i = 0; i < n; i++) if (free[i]) by += Y[k][i] * qv[i];
        var beta = by / alpha[k][1];
        for (i = 0; i < n; i++) if (free[i]) qv[i] += S[k][i] * (alpha[k][0] - beta);
      }
      var dg = 0; for (i = 0; i < n; i++) { qv[i] = free[i] ? -qv[i] : 0; dg += qv[i] * g[i]; }
      if (dg >= 0) { S = []; Y = []; for (i = 0; i < n; i++) qv[i] = free[i] ? -g[i] * 1e-3 : 0; }
      var t = 1, xn, fn, ok = false;
      for (var ls = 0; ls < 60; ls++) {
        xn = new Float64Array(n);
        var dec = 0;
        for (i = 0; i < n; i++) { xn[i] = clamp(x[i] + t * qv[i], lo, hi); dec += g[i] * (xn[i] - x[i]); }
        fn = f(xn);
        if (fn <= fx + 1e-4 * dec) { ok = true; break; }
        t *= 0.5;
      }
      if (!ok) break;
      var gnew = grad(xn), s = new Float64Array(n), y = new Float64Array(n), syv = 0;
      for (i = 0; i < n; i++) { s[i] = xn[i] - x[i]; y[i] = gnew[i] - g[i]; syv += s[i] * y[i]; }
      if (syv > 1e-20) { S.push(s); Y.push(y); if (S.length > m) { S.shift(); Y.shift(); } }
      var df = fx - fn;
      x = xn; g = gnew; fx = fn;
      if (df >= 0 && df < 1e-17 * Math.max(1, Math.abs(fx)) && it > 5) break;
    }
    return { par: x, value: fx };
  }

  function varimax(x, eps) {
    eps = eps === undefined ? 1e-5 : eps;
    var p = x.length, nc = x[0].length, i, j, k;
    if (nc < 2) return { loadings: x, rotmat: [[1]] };
    var sc = x.map(function (r) { var s = 0; for (var c = 0; c < nc; c++) s += r[c] * r[c]; return Math.sqrt(s); });
    var X = x.map(function (r, ii) { return Float64Array.from(r, function (v) { return v / sc[ii]; }); });
    var TT = zeros(nc, nc); for (i = 0; i < nc; i++) TT[i][i] = 1;
    var d = 0;
    for (var iter = 0; iter < 1000; iter++) {
      var z = matmul(X, TT), cs = new Float64Array(nc);
      for (i = 0; i < p; i++) for (j = 0; j < nc; j++) cs[j] += z[i][j] * z[i][j];
      var Z = zeros(p, nc);
      for (i = 0; i < p; i++) for (j = 0; j < nc; j++) Z[i][j] = Math.pow(z[i][j], 3) - z[i][j] * cs[j] / p;
      var B = matmul(transpose(X), Z);
      // TT = u v' dari SVD B = polar factor B (B'B)^{-1/2}
      var BtB = matmul(transpose(B), B), E = eigenSym(BtB, true);
      var Dinv = zeros(nc, nc), sv = 0;
      for (k = 0; k < nc; k++) { var s = Math.sqrt(Math.max(E.values[k], 0)); sv += s; Dinv[k][k] = s > 0 ? 1 / s : 0; }
      var Vm = E.vectors;
      TT = matmul(B, matmul(matmul(Vm, Dinv), transpose(Vm)));
      var dpast = d;
      d = sv;
      if (d < dpast * (1 + eps)) break;
    }
    var zz = matmul(X, TT);
    for (i = 0; i < p; i++) for (j = 0; j < nc; j++) zz[i][j] *= sc[i];
    return { loadings: zz, rotmat: TT };
  }
  function promax(x, m) {
    m = m || 4;
    var nc = x[0].length;
    if (nc < 2) return { loadings: x };
    var xx = varimax(x), L = xx.loadings, p = L.length, i, j;
    var Q = zeros(p, nc);
    for (i = 0; i < p; i++) for (j = 0; j < nc; j++) Q[i][j] = L[i][j] * Math.pow(Math.abs(L[i][j]), m - 1);
    var Lt = transpose(L), U = matmul(inverse(matmul(Lt, L)), matmul(Lt, Q));
    var dd = inverse(matmul(transpose(U), U));
    for (i = 0; i < nc; i++) { var s = Math.sqrt(dd[i][i]); for (j = 0; j < nc; j++) U[j][i] *= s; }
    return { loadings: matmul(L, U), rotmat: matmul(xx.rotmat, U) };
  }
  function sortLoadings(L) {
    var p = L.length, q = L[0].length, ssq = [];
    for (var k = 0; k < q; k++) { var s = 0; for (var i = 0; i < p; i++) s += L[i][k] * L[i][k]; ssq.push(-s); }
    var ord = ssq.map(function (v, k) { return k; }).sort(function (a, b) { return ssq[a] - ssq[b] || a - b; });
    var out = zeros(p, q);
    ord.forEach(function (src, dst) {
      var cs = 0; for (var i = 0; i < p; i++) cs += L[i][src];
      var sg = cs < 0 ? -1 : 1;
      for (i = 0; i < p; i++) out[i][dst] = sg * L[i][src];
    });
    return out;
  }
  // factanal(): ML factor analysis pada matriks korelasi, batas uniqueness [0.005, 1]
  function factanal(cmat, q, rotation) {
    var p = cmat.length;
    var dof = 0.5 * ((p - q) * (p - q) - p - q);
    if (dof < 0) throw new Error(q + " faktor terlalu banyak untuk " + p + " variabel.");
    var inv = inverse(cmat), start = new Float64Array(p);
    for (var i = 0; i < p; i++) start[i] = (1 - 0.5 * q / p) / inv[i][i];
    var res = minimizeBox(function (ps) { return faFn(ps, cmat, q); }, function (ps) { return faGr(ps, cmat, q); }, start, 0.005, 1);
    var L = faLoad(res.par, cmat, q);
    if (rotation === "promax" && q > 1) L = promax(L).loadings;
    else if (rotation === "varimax" && q > 1) L = varimax(L).loadings;
    return { loadings: sortLoadings(L), uniquenesses: Array.from(res.par), objective: res.value, dof: dof };
  }

  /* ======================= reliability ======================= */
  // dat: array kolom (setiap kolom array angka)
  function rowTotals(cols) {
    var n = cols[0].length, t = new Float64Array(n);
    for (var j = 0; j < cols.length; j++) for (var i = 0; i < n; i++) t[i] += cols[j][i];
    return Array.from(t);
  }
  function cronbachAlpha(cols) {
    var k = cols.length;
    if (k < 2) return NaN;
    var iv = sum(cols.map(variance)), tv = variance(rowTotals(cols));
    if (!isFinite(tv) || tv <= 0) return NaN;
    return k / (k - 1) * (1 - iv / tv);
  }
  function meanInteritemR(cols) {
    var R = corMatrix(cols), v = [];
    for (var i = 0; i < R.length; i++) for (var j = i + 1; j < R.length; j++) v.push(R[i][j]);
    return v.length ? mean(v) : NaN;
  }
  function spearmanBrown(r, mult) {
    mult = mult || 2;
    if (!isFinite(r)) return NaN;
    var den = 1 + (mult - 1) * r;
    if (!isFinite(den) || Math.abs(den) < 1e-8) return NaN;
    return (mult * r) / den;
  }
  function alphaFeldtCI(alpha, n, k, conf) {
    conf = conf || 0.95;
    if (!isFinite(alpha) || n < 3 || k < 2) return [NaN, NaN];
    var a = 1 - conf, df1 = n - 1, df2 = (n - 1) * (k - 1);
    return [1 - (1 - alpha) * qf(1 - a / 2, df1, df2), 1 - (1 - alpha) * qf(a / 2, df1, df2)];
  }
  // McDonald omega total dari model satu faktor (ML), setara cfa(std.lv = TRUE) di lavaan.
  function omegaTotal(cols) {
    if (cols.length < 3) return NaN;
    try {
      var R = corMatrix(cols), fit = factanal(R, 1, "none");
      var s = cols.map(sd), sl = 0, st = 0;
      for (var j = 0; j < cols.length; j++) { sl += fit.loadings[j][0] * s[j]; st += fit.uniquenesses[j] * s[j] * s[j]; }
      var den = sl * sl + st;
      if (!isFinite(den) || den <= 0) return NaN;
      return sl * sl / den;
    } catch (e) { return NaN; }
  }
  function itemAnalysis(cols, names) {
    var total = rowTotals(cols);
    return cols.map(function (c, j) {
      var corrected = total.map(function (t, i) { return t - c[i]; });
      return { item: names[j], mean: mean(c), sd: sd(c), corrected_item_total: cor(c, corrected),
        alpha_if_deleted: cronbachAlpha(cols.filter(function (_, k) { return k !== j; })) };
    });
  }
  function itemNames(k) { var o = []; for (var j = 1; j <= k; j++) o.push("Item_" + (j < 10 ? "0" : "") + j); return o; }

  function simulateLikert(n, k, loading, reverseN, badN, seed) {
    var rng = new RRng(seed), trait = [], i, j;
    for (i = 0; i < n; i++) trait.push(rng.rnorm(0, 1));
    var loadings = []; for (j = 0; j < k; j++) loadings.push(loading);
    var badIdx = [];
    if (badN > 0) { var m = Math.min(badN, k); for (j = k - m; j < k; j++) badIdx.push(j); }
    for (j = 0; j < badIdx.length; j++) loadings[badIdx[j]] = rng.runif(0.05, 0.25);
    var cols = [];
    for (j = 0; j < k; j++) {
      var col = new Array(n), e = Math.sqrt(Math.max(1 - loadings[j] * loadings[j], 0.05));
      for (i = 0; i < n; i++) {
        var y = loadings[j] * trait[i] + e * rng.rnorm(0, 1);
        col[i] = y <= -0.85 ? 1 : y <= -0.20 ? 2 : y <= 0.35 ? 3 : y <= 1.05 ? 4 : 5;
      }
      cols.push(col);
    }
    var revIdx = [];
    if (reverseN > 0) for (j = 0; j < Math.min(reverseN, k); j++) revIdx.push(j);
    revIdx.forEach(function (jj) { cols[jj] = cols[jj].map(function (v) { return 6 - v; }); });
    return { cols: cols, names: itemNames(k), trait: trait, loadings: loadings, reverseIdx: revIdx, badIdx: badIdx };
  }

  // Kurva panjang tes: item ditambahkan dalam urutan acak (rata-rata permutasi).
  function alphaLengthCurve(cols, nPerm, seed) {
    var k = cols.length; if (k < 2) return null;
    var n = cols[0].length, rng = new RRng(seed), ks = [], j, i;
    for (j = 2; j <= k; j++) ks.push(j);
    var iv = cols.map(variance);
    var alphaPrefix = function (ord) {
      var tot = new Float64Array(n), sIv = new Acc(), out = [];
      for (var m = 0; m < ord.length; m++) {
        var c = cols[ord[m]];
        for (i = 0; i < n; i++) tot[i] += c[i];
        sIv.add(iv[ord[m]]);
        if (m >= 1) {
          var tv = variance(tot), kk = m + 1;
          out.push(isFinite(tv) && tv > 0 ? kk / (kk - 1) * (1 - sIv.value() / tv) : NaN);
        }
      }
      return out;
    };
    var perms = [];
    for (var r = 0; r < nPerm; r++) perms.push(alphaPrefix(rng.samplePerm(k).map(function (v) { return v - 1; })));
    var natural = []; for (j = 0; j < k; j++) natural.push(j);
    var ordered = alphaPrefix(natural);
    return ks.map(function (kk, idx) {
      var vals = perms.map(function (p) { return p[idx]; });
      var qq = quantile7(vals, [0.10, 0.90]);
      return { items: kk, alpha_random: mean(vals), lo: qq[0], hi: qq[1], alpha_ordered: ordered[idx] };
    });
  }

  function reliabilitySummary(sim) {
    var cols = sim.cols, n = cols[0].length, k = cols.length;
    var alpha = cronbachAlpha(cols), total = rowTotals(cols);
    var ia = itemAnalysis(cols, sim.names);
    return {
      alpha: alpha, ci: alphaFeldtCI(alpha, n, k), omega: omegaTotal(cols), total: total,
      sem: sd(total) * Math.sqrt(Math.max(1 - alpha, 0)),
      mean_rit: mean(ia.map(function (r) { return r.corrected_item_total; }).filter(isFinite)),
      mean_r: meanInteritemR(cols), sb_double: spearmanBrown(alpha, 2), items: ia
    };
  }

  function stepwiseReview(sim, cutoff, minItems, maxSteps) {
    minItems = minItems || 3; maxSteps = maxSteps === undefined ? 12 : maxSteps;
    var keep = sim.names.map(function (_, j) { return j; }), rows = [], step = 0;
    for (;;) {
      var cols = keep.map(function (j) { return sim.cols[j]; }), names = keep.map(function (j) { return sim.names[j]; });
      var ia = itemAnalysis(cols, names), wi = 0;
      for (var q = 1; q < ia.length; q++) if (ia[q].corrected_item_total < ia[wi].corrected_item_total) wi = q;
      var worstR = ia[wi].corrected_item_total, a = cronbachAlpha(cols);
      var stop = !isFinite(worstR) || worstR >= cutoff || keep.length <= minItems || step >= maxSteps;
      rows.push({ langkah: step, n_item: keep.length, alpha: a, omega: omegaTotal(cols),
        sem: sd(rowTotals(cols)) * Math.sqrt(Math.max(1 - a, 0)), min_rit: worstR, dibuang: stop ? null : ia[wi].item });
      if (stop) break;
      keep.splice(wi, 1);
      step++;
    }
    return { table: rows, keep: keep.map(function (j) { return sim.names[j]; }), truncated: step >= maxSteps };
  }

  /* ======================= factor analysis lab ======================= */
  function factorSim(n, nf, ipf, loading, cross, fr, seed, maxComm) {
    maxComm = maxComm || 0.90;
    var rng = new RRng(seed), p = nf * ipf, i, j, k;
    var Rf = zeros(nf, nf);
    for (i = 0; i < nf; i++) for (j = 0; j < nf; j++) Rf[i][j] = i === j ? 1 : fr;
    var ev = eigenSym(Rf, false).values;
    if (Math.min.apply(null, ev) <= 0) for (i = 0; i < nf; i++) Rf[i][i] += Math.abs(Math.min.apply(null, ev)) + 0.01;
    var Lam = zeros(p, nf);
    for (var f = 0; f < nf; f++) {
      for (i = f * ipf; i < (f + 1) * ipf; i++) {
        Lam[i][f] = loading;
        if (nf > 1 && cross > 0) Lam[i][f === nf - 1 ? 0 : f + 1] = cross;
      }
    }
    var commOf = function () {
      var LR = matmul(Lam, Rf), c = [];
      for (i = 0; i < p; i++) { var s = 0; for (k = 0; k < nf; k++) s += LR[i][k] * Lam[i][k]; c.push(s); }
      return c;
    };
    var comm = commOf(), rescaled = false;
    comm.forEach(function (c, ii) {
      if (c > maxComm) { rescaled = true; var s = Math.sqrt(maxComm / c); for (k = 0; k < nf; k++) Lam[ii][k] *= s; }
    });
    if (rescaled) comm = commOf();
    var uniq = comm.map(function (c) { return Math.max(1 - c, 0.01); });
    var Lc = cholUpper(Rf);
    var Z = zeros(n, nf);
    for (k = 0; k < nf; k++) for (i = 0; i < n; i++) Z[i][k] = rng.rnorm(0, 1);
    var F = matmul(Z, Lc);
    var cols = [];
    var Eraw = [];
    for (j = 0; j < p; j++) { var e = new Float64Array(n); for (i = 0; i < n; i++) e[i] = rng.rnorm(0, 1); Eraw.push(e); }
    for (j = 0; j < p; j++) {
      var col = new Array(n), su = Math.sqrt(uniq[j]);
      for (i = 0; i < n; i++) {
        var s2 = 0; for (k = 0; k < nf; k++) s2 += F[i][k] * Lam[j][k];
        col[i] = s2 + Eraw[j][i] * su;
      }
      cols.push(col);
    }
    return { cols: cols, names: itemNames(p), lambda: Lam, Rf: Rf, communality: comm, uniqueness: uniq,
      implied_var: comm.map(function (c, ii) { return c + uniq[ii]; }), rescaled: rescaled };
  }
  function parallelRandomEigen(n, p, reps, seed) {
    var rng = new RRng(seed), vals = [], i, j, r;
    for (r = 0; r < reps; r++) {
      var cols = [];
      for (j = 0; j < p; j++) { var c = new Array(n); for (i = 0; i < n; i++) c[i] = rng.rnorm(0, 1); cols.push(c); }
      vals.push(eigenSym(corMatrix(cols), false).values);
    }
    var out = [];
    for (j = 0; j < p; j++) out.push(quantile7(vals.map(function (v) { return v[j]; }), [0.95])[0]);
    return out;
  }
  function parallelRetain(obs, cut) {
    if (!obs.length || !(obs[0] > cut[0])) return 0;
    for (var i = 0; i < obs.length; i++) if (!(obs[i] > cut[i])) return i;
    return obs.length;
  }
  function faSolution(cfg) {
    var sim = factorSim(cfg.n, cfg.nf, cfg.ipf, cfg.loading, cfg.cross, cfg.fr, cfg.seed);
    var R = corMatrix(sim.cols), obs = eigenSym(R, false).values;
    var rnd = parallelRandomEigen(cfg.n, sim.cols.length, 80, cfg.seed + 1);
    var rotation = cfg.nf > 1 ? "promax" : "none", fit = null, err = null;
    try { fit = factanal(R, cfg.nf, rotation); } catch (e) { err = e.message; }
    return { sim: sim, obs: obs, rnd: rnd, fit: fit, error: err, rotation: rotation, cfg: cfg };
  }

  /* ======================= IRT ======================= */
  var DICHOTOMOUS = ["Rasch", "2PL", "3PL", "4PL"], POLYTOMOUS = ["RSM", "PCM", "GRM"];
  function isDich(m) { return DICHOTOMOUS.indexOf(m) >= 0; }
  function defaultSteps(ncat) {
    var ns = Math.max(2, ncat - 1);
    return seqLen(-(ns - 1) / 2, (ns - 1) / 2, ns);
  }
  function formatSteps(x) {
    var r = x.map(function (v) { return rround(v, 2); });
    var dec = 0;
    r.forEach(function (v) { var s = Math.abs(v).toString(); if (s.indexOf("e") < 0 && s.indexOf(".") >= 0) dec = Math.max(dec, Math.min(2, s.split(".")[1].length)); });
    return r.map(function (v) { var s = v.toFixed(dec); return s === "-0" || /^-0\.0+$/.test(s) ? s.slice(1) : s; }).join(", ");
  }
  function parseNumVec(x) {
    if (x === null || x === undefined || !String(x).trim()) return [];
    return String(x).replace(/;/g, ",").split(/[,\s]+/).filter(function (s) { return s.length; }).map(function (s) {
      var v = Number(s); return s.trim() === "" ? NaN : v;
    });
  }
  function prepareSteps(x, ncat, ordered) {
    var ns = ncat - 1, raw = parseNumVec(x);
    var valid = raw.length === ns && raw.every(isFinite);
    if (!valid) raw = defaultSteps(ncat);
    var m = mean(raw), c = raw.map(function (v) { return v - m; });
    var unsorted = false;
    if (ordered) { for (var i = 1; i < c.length; i++) if (!(c[i] > c[i - 1])) unsorted = true; c = sorted(c); }
    return { values: c, valid: valid, wasUnsorted: unsorted };
  }
  function irtProb(theta, a, b, c, d, model) {
    if (model === "Rasch") { a = 1; c = 0; d = 1; }
    if (model === "2PL") { c = 0; d = 1; }
    if (model === "3PL") d = 1;
    return c + (d - c) * plogis(a * (theta - b));
  }
  function irtInfo(theta, a, b, c, d, model) {
    if (model === "Rasch") { a = 1; c = 0; d = 1; }
    if (model === "2PL") { c = 0; d = 1; }
    if (model === "3PL") d = 1;
    var L = plogis(a * (theta - b)), P = c + (d - c) * L, dP = (d - c) * a * L * (1 - L);
    P = clamp(P, 1e-10, 1 - 1e-10);
    return dP * dP / (P * (1 - P));
  }
  function pcmProbs(theta, b, steps) {
    var m = mean(steps), eta = [0], cs = 0, k;
    for (k = 0; k < steps.length; k++) { cs += theta - (b + (steps[k] - m)); eta.push(cs); }
    var mx = Math.max.apply(null, eta), w = eta.map(function (e) { return Math.exp(e - mx); }), s = sum(w);
    return w.map(function (v) { return v / s; });
  }
  function grmProbs(theta, a, b, dev) {
    var m = mean(dev), th = sorted(dev.map(function (v) { return v - m; })).map(function (v) { return b + v; });
    var k = th.length + 1, ge = th.map(function (t) { return plogis(a * (theta - t)); }), out = new Array(k);
    out[0] = 1 - ge[0];
    for (var j = 1; j < k - 1; j++) out[j] = ge[j - 1] - ge[j];
    out[k - 1] = ge[k - 2];
    out = out.map(function (v) { return Math.max(v, 0); });
    var s = sum(out);
    return out.map(function (v) { return v / s; });
  }
  function itemProbs(theta, it, model, common) {
    if (isDich(model)) { var p = irtProb(theta, it.a, it.b, it.c, it.d, model); return [1 - p, p]; }
    if (model === "RSM") return pcmProbs(theta, it.b, common);
    if (model === "PCM") return pcmProbs(theta, it.b, it.steps);
    return grmProbs(theta, it.a, it.b, it.steps);
  }
  function itemInfoGeneral(theta, it, model, common) {
    if (isDich(model)) return irtInfo(theta, it.a, it.b, it.c, it.d, model);
    var h = 1e-4, p0 = itemProbs(theta, it, model, common), pp = itemProbs(theta + h, it, model, common), pm = itemProbs(theta - h, it, model, common);
    var s = 0;
    for (var k = 0; k < p0.length; k++) { var dp = (pp[k] - pm[k]) / (2 * h); s += dp * dp / Math.max(p0[k], 1e-12); }
    return s;
  }
  function itemExpected(theta, it, model, common) {
    var p = itemProbs(theta, it, model, common), s = 0;
    for (var k = 0; k < p.length; k++) s += p[k] * k;
    return s;
  }

  /* ======================= IRT Scoring Lab ======================= */
  // Bank 40 soal: a ~ U(0,5; 2) dan b ~ N(0, 1), keduanya dibulatkan dua desimal.
  // Tes memakai n soal pertama dari bank lalu diurutkan dari termudah ke tersulit,
  // sehingga menambah jumlah soal tidak mengubah soal yang sudah ada.
  var SCORING_BANK = 40, SCORING_LIM = 4, SCORING_NQ = 161, SCORING_STEP = 0.01;
  function scoringBank(seed) {
    var rng = new RRng(seed), a = [], b = [], i;
    for (i = 0; i < SCORING_BANK; i++) a.push(rround(rng.runif(0.5, 2), 2));
    for (i = 0; i < SCORING_BANK; i++) b.push(clamp(rround(rng.rnorm(0, 1), 2), -2.5, 2.5));
    return { a: a, b: b, rng: rng };
  }
  // cfg: { seed, n, model ("Rasch" | "2PL" | "3PL"), c }
  function scoringTest(cfg) {
    var bank = scoringBank(cfg.seed), n = Math.max(1, Math.min(SCORING_BANK, cfg.n)), idx = [], i;
    for (i = 0; i < n; i++) idx.push(i);
    idx.sort(function (x, y) { return bank.b[x] - bank.b[y] || x - y; });
    var items = idx.map(function (j) {
      return { bank: j + 1, a: cfg.model === "Rasch" ? 1 : bank.a[j], b: bank.b[j], c: cfg.model === "3PL" ? cfg.c : 0, d: 1 };
    });
    return { items: items, model: cfg.model, rng: bank.rng };
  }
  function scoringP(theta, it) { return it.c + (1 - it.c) * plogis(it.a * (theta - it.b)); }
  // Bobot jawaban benar pada persamaan skor (turunan log-likelihood):
  // d logL / d theta = sum_i w_i(theta) * (x_i - P_i(theta)),  w_i = a_i * L_i / P_i
  // Rasch: w = 1; 2PL: w = a; 3PL: w bergantung pada theta karena ada peluang menebak.
  function scoringWeight(theta, it) {
    var L = plogis(it.a * (theta - it.b));
    return it.a * L / (it.c + (1 - it.c) * L);
  }
  function scoringInfo(theta, items) {
    var s = 0;
    for (var j = 0; j < items.length; j++) s += irtInfo(theta, items[j].a, items[j].b, items[j].c, 1, "4PL");
    return s;
  }
  function scoringLogLik(theta, x, items) {
    var s = 0;
    for (var j = 0; j < items.length; j++) { var p = scoringP(theta, items[j]); s += x[j] ? Math.log(p) : Math.log(1 - p); }
    return s;
  }
  // Tabel log P dan log (1 - P) pada titik kuadratur, dipakai berulang untuk banyak peserta.
  function scoringTables(items) {
    var q = seqLen(-SCORING_LIM, SCORING_LIM, SCORING_NQ), grid = [], g;
    for (g = 0; g <= Math.round(2 * SCORING_LIM / SCORING_STEP); g++) grid.push(-SCORING_LIM + g * SCORING_STEP);
    var mk = function (pts) {
      var lp = [], lq = [];
      items.forEach(function (it) {
        var a = new Float64Array(pts.length), b = new Float64Array(pts.length);
        for (var k = 0; k < pts.length; k++) { var p = scoringP(pts[k], it); a[k] = Math.log(p); b[k] = Math.log(1 - p); }
        lp.push(a); lq.push(b);
      });
      return { lp: lp, lq: lq };
    };
    var tq = mk(q), tg = mk(grid);
    var prior = q.map(function (t) { return Math.exp(-0.5 * t * t) / Math.sqrt(2 * Math.PI); });
    return { items: items, q: q, prior: prior, lpq: tq.lp, lqq: tq.lq, grid: grid, lpg: tg.lp, lqg: tg.lq };
  }
  function llOnTable(x, lp, lq, len) {
    var ll = new Float64Array(len);
    for (var j = 0; j < lp.length; j++) {
      var row = x[j] ? lp[j] : lq[j];
      for (var k = 0; k < len; k++) ll[k] += row[k];
    }
    return ll;
  }
  // EAP dengan prior N(0, 1) pada 161 titik kuadratur di [-4, 4]
  function scoringEAP(x, T, keepPost) {
    var nq = T.q.length, ll = llOnTable(x, T.lpq, T.lqq, nq), mx = -Infinity, k;
    for (k = 0; k < nq; k++) if (ll[k] > mx) mx = ll[k];
    var w = new Float64Array(nq), sw = 0, sm = 0;
    for (k = 0; k < nq; k++) { w[k] = Math.exp(ll[k] - mx) * T.prior[k]; sw += w[k]; sm += T.q[k] * w[k]; }
    var m = sm / sw, sv = 0;
    for (k = 0; k < nq; k++) sv += (T.q[k] - m) * (T.q[k] - m) * w[k];
    var out = { theta: m, se: Math.sqrt(sv / sw), boundary: 0 };
    if (keepPost) out.post = Array.prototype.map.call(w, function (v) { return v / sw; });
    return out;
  }
  // MLE: cari maksimum pada grid 0,01 di [-4, 4], lalu perhalus dengan golden-section.
  // Bila maksimum ada di tepi, likelihood terus naik ke luar rentang: theta dilaporkan
  // pada batas dan diberi tanda boundary (-1 atau +1).
  function scoringMLE(x, T) {
    var G = T.grid.length, ll = llOnTable(x, T.lpg, T.lqg, G), best = 0, k;
    for (k = 1; k < G; k++) if (ll[k] > ll[best]) best = k;
    if (best === 0 || best === G - 1) return { theta: T.grid[best], se: NaN, boundary: best === 0 ? -1 : 1 };
    var lo = T.grid[best] - SCORING_STEP, hi = T.grid[best] + SCORING_STEP, gr = (Math.sqrt(5) - 1) / 2;
    var f = function (t) { return scoringLogLik(t, x, T.items); };
    var c1 = hi - gr * (hi - lo), c2 = lo + gr * (hi - lo), f1 = f(c1), f2 = f(c2);
    for (var it = 0; it < 200 && hi - lo > 1e-12; it++) {
      if (f1 >= f2) { hi = c2; c2 = c1; f2 = f1; c1 = hi - gr * (hi - lo); f1 = f(c1); }
      else { lo = c1; c1 = c2; f1 = f2; c2 = lo + gr * (hi - lo); f2 = f(c2); }
    }
    var th = (lo + hi) / 2;
    return { theta: th, se: 1 / Math.sqrt(scoringInfo(th, T.items)), boundary: 0 };
  }
  function scoringEstimate(x, T, method, keepPost) {
    if (method === "MLE") {
      var r = scoringMLE(x, T);
      if (keepPost) {
        var ll = llOnTable(x, T.lpq, T.lqq, T.q.length), mx = Math.max.apply(null, ll);
        r.post = Array.prototype.map.call(ll, function (v) { return Math.exp(v - mx); });
      }
      return r;
    }
    return scoringEAP(x, T, keepPost);
  }
  // Pasangan soal (i lebih mudah dari j) dengan soal mudah salah tetapi soal sulit benar.
  function guttmanErrors(x) {
    var e = 0, wrongBefore = 0;
    for (var j = 0; j < x.length; j++) { if (x[j]) e += wrongBefore; else wrongBefore++; }
    return e;
  }
  // Lord-Wingersky: P(skor benar = r | theta) pada titik kuadratur.
  function lordWingersky(items, q) {
    var nq = q.length, L = [new Float64Array(nq).fill(1)];
    items.forEach(function (it) {
      var p = q.map(function (t) { return scoringP(t, it); }), m = L.length, N = [];
      for (var r = 0; r <= m; r++) {
        var row = new Float64Array(nq);
        for (var k = 0; k < nq; k++) row[k] = (r < m ? L[r][k] * (1 - p[k]) : 0) + (r > 0 ? L[r - 1][k] * p[k] : 0);
        N.push(row);
      }
      L = N;
    });
    return L;
  }
  // EAP berbasis jumlah benar (summed-score EAP): satu skor untuk tiap jumlah benar.
  function summedScoreEAP(items) {
    var q = seqLen(-SCORING_LIM, SCORING_LIM, SCORING_NQ), prior = q.map(function (t) { return Math.exp(-0.5 * t * t) / Math.sqrt(2 * Math.PI); });
    var L = lordWingersky(items, q);
    return L.map(function (row, r) {
      var sw = 0, sm = 0, sv = 0, k;
      for (k = 0; k < q.length; k++) { var w = row[k] * prior[k]; sw += w; sm += q[k] * w; }
      var m = sm / sw;
      for (k = 0; k < q.length; k++) sv += (q[k] - m) * (q[k] - m) * row[k] * prior[k];
      return { raw: r, theta: m, se: Math.sqrt(sv / sw), prob: sw * (q[1] - q[0]) };
    });
  }
  // Simulasi peserta dari model yang sama, lalu skoring setiap pola jawaban.
  // Melanjutkan aliran acak bank soal: theta <- rnorm(N), lalu rbinom per kolom soal.
  function scoringSimulate(cfg, S, T, method) {
    var rng = S.rng, N = cfg.N, items = S.items, n = items.length, i, j;
    var theta = new Array(N);
    for (i = 0; i < N; i++) theta[i] = rng.rnorm(0, 1);
    var X = [];
    for (j = 0; j < n; j++) {
      var col = new Array(N);
      for (i = 0; i < N; i++) col[i] = rng.rbinom1(scoringP(theta[i], items[j]));
      X.push(col);
    }
    var raw = new Array(N), est = new Array(N), se = new Array(N), bnd = new Array(N), x = new Array(n), cache = {};
    for (i = 0; i < N; i++) {
      var s = 0, key = "";
      for (j = 0; j < n; j++) { x[j] = X[j][i]; s += x[j]; key += x[j]; }
      var r = cache[key] || (cache[key] = scoringEstimate(x, T, method, false));
      raw[i] = s; est[i] = r.theta; se[i] = r.se; bnd[i] = r.boundary;
    }
    var pval = X.map(function (col) { return mean(col); });
    return { theta: theta, X: X, raw: raw, est: est, se: se, boundary: bnd, pvalue: pval };
  }

  /* ======================= DIF ======================= */
  function simulateDIF(cfg) {
    var rng = new RRng(cfg.seed), n = cfg.n_per_group, i, j;
    var aF = clamp(cfg.a + cfg.delta_a, 0.20, 3.50), bF = cfg.b + cfg.delta_b;
    var theta = [], group = [];
    for (i = 0; i < n; i++) { theta.push(rng.rnorm(0, 1)); group.push("Reference"); }
    for (i = 0; i < n; i++) { theta.push(rng.rnorm(cfg.focal_theta_mean, 1)); group.push("Focal"); }
    var N = theta.length, ab = seqLen(-1.6, 1.6, cfg.n_anchor), anchor = [];
    for (j = 0; j < cfg.n_anchor; j++) {
      var col = new Array(N);
      for (i = 0; i < N; i++) col[i] = rng.rbinom1(plogis(1.0 * (theta[i] - ab[j])));
      anchor.push(col);
    }
    var studied = new Array(N);
    for (i = 0; i < N; i++) {
      var p = group[i] === "Reference" ? plogis(cfg.a * (theta[i] - cfg.b)) : plogis(aF * (theta[i] - bF));
      studied[i] = rng.rbinom1(p);
    }
    var rest = rowTotals(anchor), total = rest.map(function (r, ii) { return r + studied[ii]; });
    return { theta: theta, group: group, studied: studied, rest: rest, total: total, anchor: anchor,
      a_ref: cfg.a, b_ref: cfg.b, a_focal: aF, b_focal: bF, cfg: cfg };
  }
  function difMatch(sim, method) { return method === "theta" ? sim.theta : method === "total" ? sim.total : sim.rest; }

  // formatC(x, digits = d, width = 1) dengan format "g" (seperti sprintf %.dg di C)
  function toPrecHalfEven(x, P) {
    var s = Number(x).toPrecision(P), e = Math.floor(Math.log10(Math.abs(x)));
    var scale = Math.pow(10, P - 1 - e), y = Math.abs(x) * scale;
    if (y % 1 === 0.5 && Math.floor(y) % 2 === 0 && Number.isInteger(Math.abs(x) * 2 * scale)) {
      var v = (x < 0 ? -1 : 1) * Math.floor(y) / scale;
      s = Number(v).toPrecision(P);
    }
    return s;
  }
  function fmtG(x, P) {
    if (x === Infinity) return " Inf";
    if (x === -Infinity) return "-Inf";
    if (x === 0) return "0";
    var s = toPrecHalfEven(x, P), mm = s.match(/e([+-]\d+)/), e;
    e = mm ? parseInt(mm[1], 10) : Math.floor(Math.log10(Math.abs(Number(s))));
    if (e < -4 || e >= P) {
      var ex = Number(s).toExponential(P - 1).split("e"), man = ex[0];
      if (man.indexOf(".") >= 0) man = man.replace(/0+$/, "").replace(/\.$/, "");
      var ev = parseInt(ex[1], 10);
      return man + "e" + (ev < 0 ? "-" : "+") + (Math.abs(ev) < 10 ? "0" : "") + Math.abs(ev);
    }
    if (mm) s = Number(s).toFixed(Math.max(0, P - 1 - e));
    if (s.indexOf(".") >= 0) s = s.replace(/0+$/, "").replace(/\.$/, "");
    return s;
  }
  // cut(x, breaks, include.lowest = TRUE): mengembalikan label dan indeks interval
  function cutInfo(x, br) {
    var nb = br.length, ch;
    for (var dig = 3; dig <= 12; dig++) {
      ch = br.map(function (b) { return fmtG(b, dig); });
      var ok = true;
      for (var q = 1; q < nb; q++) if (ch[q] === ch[q - 1]) ok = false;
      if (ok) break;
    }
    var labels = [];
    for (q = 0; q < nb - 1; q++) labels.push((q === 0 ? "[" : "(") + ch[q] + "," + ch[q + 1] + "]");
    var idx = x.map(function (v) {
      for (var k = 0; k < nb - 1; k++) if ((k === 0 ? v >= br[0] : v > br[k]) && v <= br[k + 1]) return k;
      return -1;
    });
    return { labels: labels, index: idx };
  }
  function difStrata(mv, method, nBins) {
    nBins = nBins || 10;
    var probs = seqLen(0, 1, nBins + 1), br;
    if (method === "theta") {
      br = quantile7(mv, probs); br[0] = -Infinity; br[br.length - 1] = Infinity;
      br = br.filter(function (v, i) { return br.indexOf(v) === i; });
      return cutInfo(mv, br);
    }
    br = quantile1(mv, probs).filter(function (v, i, a) { return a.indexOf(v) === i; });
    if (br.length < 3) {
      var lv = sorted(mv.filter(function (v, i, a) { return a.indexOf(v) === i; }));
      return { labels: lv.map(String), index: mv.map(function (v) { return lv.indexOf(v); }) };
    }
    br[0] = -Infinity; br[br.length - 1] = Infinity;
    return cutInfo(mv, br);
  }
  function mantelHaenszel(resp, group, strata) {
    var nS = strata.labels.length, num = 0, den = 0, sumA = 0, sumE = 0, sumV = 0, used = 0;
    var cells = []; for (var s = 0; s < nS; s++) cells.push({ N: 0, nR: 0, n1: 0, A: 0, C: 0 });
    for (var i = 0; i < resp.length; i++) {
      var c = cells[strata.index[i]], isR = group[i] === "Reference";
      c.N++; if (isR) c.nR++; if (resp[i] === 1) { c.n1++; if (isR) c.A++; else c.C++; }
    }
    cells.forEach(function (c) {
      var N = c.N, nR = c.nR, nF = N - nR, n1 = c.n1, n0 = N - n1;
      if (N < 2 || nR === 0 || nF === 0 || n1 === 0 || n0 === 0) return;
      var A = c.A, B = nR - A, C = c.C, D = nF - C;
      num += A * D / N; den += B * C / N; sumA += A; sumE += nR * n1 / N;
      sumV += (nR * nF * n1 * n0) / (N * N * (N - 1)); used++;
    });
    if (used === 0 || den <= 0 || num <= 0 || sumV <= 0) return null;
    var alpha = num / den, delta = -2.35 * Math.log(alpha);
    var chisq = Math.pow(Math.abs(sumA - sumE) - 0.5, 2) / sumV;
    var p = 2 * pnorm(-Math.sqrt(chisq), true);
    var ets = !isFinite(p) || p >= 0.05 || Math.abs(delta) < 1.0 ? "A (dapat diabaikan)" : Math.abs(delta) >= 1.5 ? "C (besar)" : "B (sedang)";
    return { alpha_mh: alpha, delta_mh: delta, chisq: chisq, p: p, ets: ets, n_strata: used };
  }
  // glm(response ~ match * group, family = binomial): IRLS persis seperti glm.fit di R
  // (kriteria konvergensi deviance 1e-8; SE dari bobot iterasi terakhir).
  // opts.center = true: variabel matching dipusatkan pada reratanya (match_c), sehingga
  // koefisien groupFocal dibaca pada kemampuan rata-rata, bukan pada skor 0.
  function logisticDIF(sim, method, opts) {
    var center = !!(opts && opts.center);
    var m = difMatch(sim, method), y = sim.studied, N = y.length, P = 4, EPS = 2.220446049250313e-16, i, r, c;
    if (center) { var mm = mean(m); m = m.map(function (v) { return v - mm; }); }
    var X = []; for (i = 0; i < N; i++) { var g = sim.group[i] === "Focal" ? 1 : 0; X.push([1, m[i], g, m[i] * g]); }
    var linkinv = function (e) { var t = e < -30 ? EPS : e > 30 ? 1 / EPS : Math.exp(e); return t / (1 + t); };
    var muEta = function (e) { var o = 1 + Math.exp(e); return e > 30 || e < -30 ? EPS : Math.exp(e) / (o * o); };
    var devOf = function (mu) { var d = new Acc(); for (var k = 0; k < N; k++) d.add(2 * (y[k] ? -Math.log(mu[k]) : -Math.log(1 - mu[k]))); return d.value(); };
    var eta = y.map(function (v) { var u = (v + 0.5) / 2; return Math.log(u / (1 - u)); });
    var mu = eta.map(linkinv), devold = devOf(mu), beta = null, XtWXinv = null;
    for (var it = 0; it < 25; it++) {
      var A = zeros(P, P), bvec = new Float64Array(P);
      for (i = 0; i < N; i++) {
        var me = muEta(eta[i]), z = eta[i] + (y[i] - mu[i]) / me, w = me * me / (mu[i] * (1 - mu[i]));
        for (r = 0; r < P; r++) { bvec[r] += X[i][r] * w * z; for (c = 0; c < P; c++) A[r][c] += X[i][r] * w * X[i][c]; }
      }
      XtWXinv = inverse(A);
      beta = new Float64Array(P);
      for (r = 0; r < P; r++) for (c = 0; c < P; c++) beta[r] += XtWXinv[r][c] * bvec[c];
      for (i = 0; i < N; i++) { var e = 0; for (r = 0; r < P; r++) e += X[i][r] * beta[r]; eta[i] = e; mu[i] = linkinv(e); }
      var dev = devOf(mu);
      if (Math.abs(dev - devold) / (Math.abs(dev) + 0.1) < 1e-8) break;
      devold = dev;
    }
    var mn = center ? "match_c" : "match", terms = ["(Intercept)", mn, "groupFocal", mn + ":groupFocal"];
    var table = terms.map(function (t, k) {
      var se = Math.sqrt(XtWXinv[k][k]), zz = beta[k] / se;
      return { term: t, estimate: beta[k], se: se, z: zz, p: 2 * pnorm(-Math.abs(zz), true) };
    });
    return { table: table, p_group: table[2].p, p_inter: table[3].p };
  }
  function difResults(sim, method, opts) {
    var mv = difMatch(sim, method);
    return { method: method, match: mv, logistic: logisticDIF(sim, method, opts), mh: mantelHaenszel(sim.studied, sim.group, difStrata(mv, method)) };
  }

  /* ======================= validity ======================= */
  function simulateValidity(cfg) {
    var rng = new RRng(cfg.seed), n = cfg.n, i;
    var rho = clamp(cfg.rho_true, -0.99, 0.99), rx = clamp(cfg.rel_x, 0.05, 0.99), ry = clamp(cfg.rel_y, 0.05, 0.99);
    var z1 = [], z2 = [], tx = [], ty = [], x = [], y = [];
    for (i = 0; i < n; i++) z1.push(rng.rnorm(0, 1));
    for (i = 0; i < n; i++) z2.push(rho * z1[i] + Math.sqrt(1 - rho * rho) * rng.rnorm(0, 1));
    for (i = 0; i < n; i++) { tx.push(z1[i] * Math.sqrt(rx)); ty.push(z2[i] * Math.sqrt(ry)); }
    var sx = Math.sqrt(1 - rx), sy = Math.sqrt(1 - ry);
    for (i = 0; i < n; i++) x.push(tx[i] + rng.rnorm(0, sx));
    for (i = 0; i < n; i++) y.push(ty[i] + rng.rnorm(0, sy));
    var rObs = cor(x, y), keep = clamp(cfg.select_top_pct, 5, 100);
    var cutoff = quantile7(x, [1 - keep / 100])[0], sel = x.map(function (v) { return v >= cutoff; });
    var xs = x.filter(function (_, k) { return sel[k]; }), ys = y.filter(function (_, k) { return sel[k]; });
    var sdF = sd(x), sdS = sd(xs), rSel = xs.length > 3 ? cor(xs, ys) : NaN;
    var rDis = rObs / Math.sqrt(rx * ry), ratio = sdF / sdS;
    var rRR = isFinite(rSel) ? (rSel * ratio) / Math.sqrt(1 - rSel * rSel + rSel * rSel * ratio * ratio) : NaN;
    return { x: x, y: y, true_x: tx, true_y: ty, selected: sel, rho_true: rho, r_observed: rObs, r_disattenuated: rDis,
      r_selected: rSel, r_range_corrected: rRR, r_both_corrected: isFinite(rRR) ? rRR / Math.sqrt(rx * ry) : NaN,
      sd_full: sdF, sd_selected: sdS, n_selected: xs.length, max_possible: Math.sqrt(rx * ry),
      cfg: { n: n, rho_true: rho, rel_x: rx, rel_y: ry, select_top_pct: keep, seed: cfg.seed } };
  }
  function lmFit(x, y) {
    var mx = mean(x), my = mean(y), sxy = new Acc(), sxx = new Acc();
    for (var i = 0; i < x.length; i++) { sxy.add((x[i] - mx) * (y[i] - my)); sxx.add((x[i] - mx) * (x[i] - mx)); }
    var b = sxy.value() / sxx.value();
    return { intercept: my - b * mx, slope: b };
  }
  function standardize(x) { var s = sd(x), m = mean(x); if (!isFinite(s) || s === 0) return x.map(function () { return 0; }); return x.map(function (v) { return (v - m) / s; }); }

  var api = {
    APP_VERSION: APP_VERSION, RRng: RRng, rround: rround,
    sum: sum, mean: mean, variance: variance, sd: sd, cor: cor, plogis: plogis, clamp: clamp, quantile7: quantile7, quantile1: quantile1,
    seqLen: seqLen, pnorm: pnorm, pbeta: pbeta, qf: qf, lgamma: lgamma, eigenSym: eigenSym, cholUpper: cholUpper, inverse: inverse,
    corMatrix: corMatrix, factanal: factanal, varimax: varimax, promax: promax, minimizeBox: minimizeBox,
    rowTotals: rowTotals, cronbachAlpha: cronbachAlpha, meanInteritemR: meanInteritemR, spearmanBrown: spearmanBrown,
    alphaFeldtCI: alphaFeldtCI, omegaTotal: omegaTotal, itemAnalysis: itemAnalysis, simulateLikert: simulateLikert,
    alphaLengthCurve: alphaLengthCurve, reliabilitySummary: reliabilitySummary, stepwiseReview: stepwiseReview,
    factorSim: factorSim, parallelRandomEigen: parallelRandomEigen, parallelRetain: parallelRetain, faSolution: faSolution,
    DICHOTOMOUS: DICHOTOMOUS, POLYTOMOUS: POLYTOMOUS, isDich: isDich, defaultSteps: defaultSteps, formatSteps: formatSteps,
    prepareSteps: prepareSteps, irtProb: irtProb, irtInfo: irtInfo, itemProbs: itemProbs, itemInfoGeneral: itemInfoGeneral,
    itemExpected: itemExpected,
    SCORING_BANK: SCORING_BANK, scoringBank: scoringBank, scoringTest: scoringTest, scoringP: scoringP, scoringWeight: scoringWeight,
    scoringInfo: scoringInfo, scoringLogLik: scoringLogLik, scoringTables: scoringTables, scoringEAP: scoringEAP, scoringMLE: scoringMLE,
    scoringEstimate: scoringEstimate, guttmanErrors: guttmanErrors, lordWingersky: lordWingersky, summedScoreEAP: summedScoreEAP,
    scoringSimulate: scoringSimulate, simulateDIF: simulateDIF, difMatch: difMatch, difStrata: difStrata, cutInfo: cutInfo, fmtG: fmtG,
    mantelHaenszel: mantelHaenszel, logisticDIF: logisticDIF, difResults: difResults,
    simulateValidity: simulateValidity, lmFit: lmFit, standardize: standardize, itemNames: itemNames
  };
  if (typeof module !== "undefined" && module.exports) module.exports = api;
  root.PsyEngine = api;
})(typeof self !== "undefined" ? self : this);
