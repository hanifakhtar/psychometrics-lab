/* ============================================================
 * rng.js  -  Generator bilangan acak yang identik dengan R
 *
 * Meniru R (>= 3.6) dengan RNGkind default:
 *   "Mersenne-Twister", normal.kind "Inversion", sample.kind "Rejection".
 * Dengan seed yang sama, set.seed(seed) di R dan new RRng(seed) di sini
 * menghasilkan runif(), rnorm(), rbinom(1, 1, p), dan sample() yang sama
 * persis. Ini yang membuat hasil aplikasi versi web sama dengan versi Shiny.
 * ============================================================ */
(function (root) {
  "use strict";

  var N = 624, M = 397;
  var MATRIX_A = 0x9908b0df, UPPER_MASK = 0x80000000, LOWER_MASK = 0x7fffffff;
  var I2_32M1 = 2.328306437080797e-10; // 1/(2^32 - 1)
  var BIG = 134217728; // 2^27

  function RRng(seed) {
    this.mt = new Uint32Array(N);
    this.mti = N + 1;
    this.setSeed(seed === undefined ? 2026 : seed);
  }

  // set.seed(seed): pengacakan awal LCG 69069 seperti RNG_Init() di R.
  RRng.prototype.setSeed = function (seed) {
    var s = (seed | 0) >>> 0;
    var j;
    for (j = 0; j < 50; j++) s = (Math.imul(69069, s) + 1) >>> 0;
    // i_seed[0] adalah mti; nilainya diganti 624 oleh FixupSeeds().
    s = (Math.imul(69069, s) + 1) >>> 0;
    for (j = 0; j < N; j++) {
      s = (Math.imul(69069, s) + 1) >>> 0;
      this.mt[j] = s;
    }
    this.mti = N;
  };

  RRng.prototype.genrand = function () {
    var mt = this.mt, y, kk;
    if (this.mti >= N) {
      for (kk = 0; kk < N - M; kk++) {
        y = (mt[kk] & UPPER_MASK) | (mt[kk + 1] & LOWER_MASK);
        mt[kk] = mt[kk + M] ^ (y >>> 1) ^ ((y & 1) ? MATRIX_A : 0);
      }
      for (; kk < N - 1; kk++) {
        y = (mt[kk] & UPPER_MASK) | (mt[kk + 1] & LOWER_MASK);
        mt[kk] = mt[kk + (M - N)] ^ (y >>> 1) ^ ((y & 1) ? MATRIX_A : 0);
      }
      y = (mt[N - 1] & UPPER_MASK) | (mt[0] & LOWER_MASK);
      mt[N - 1] = mt[M - 1] ^ (y >>> 1) ^ ((y & 1) ? MATRIX_A : 0);
      this.mti = 0;
    }
    y = mt[this.mti++];
    y ^= (y >>> 11);
    y ^= (y << 7) & 0x9d2c5680;
    y ^= (y << 15) & 0xefc60000;
    y ^= (y >>> 18);
    return (y >>> 0) * 2.3283064365386963e-10;
  };

  // unif_rand(): nilai 0 dan 1 tidak pernah dikembalikan.
  RRng.prototype.unif = function () {
    var x = this.genrand();
    if (x <= 0.0) return 0.5 * I2_32M1;
    if (1.0 - x <= 0.0) return 1.0 - 0.5 * I2_32M1;
    return x;
  };

  RRng.prototype.runif = function (a, b) {
    var u = this.unif();
    return a + (b - a) * u;
  };

  // norm_rand() dengan metode Inversion.
  RRng.prototype.normRand = function () {
    var u = this.unif();
    u = Math.trunc(BIG * u) + this.unif();
    return qnorm(u / BIG);
  };

  RRng.prototype.rnorm = function (mean, sd) {
    if (mean === undefined) mean = 0;
    if (sd === undefined) sd = 1;
    return mean + sd * this.normRand();
  };

  // rbinom(1, 1, pp): cabang inversi np < 30 dari rbinom.c.
  RRng.prototype.rbinom1 = function (pp) {
    if (!(pp >= 0 && pp <= 1)) return NaN;
    if (pp === 0) return 0;
    if (pp === 1) return 1;
    var n = 1;
    var p = Math.min(pp, 1 - pp);
    var q = 1 - p;
    var r = p / q;
    var g = r * (n + 1);
    var qn = q; // R_pow_di(q, 1)
    var ix, f, u;
    for (;;) {
      ix = 0;
      f = qn;
      u = this.unif();
      var done = false;
      for (;;) {
        if (u < f) { done = true; break; }
        if (ix > 110) break;
        u -= f;
        ix++;
        f *= (g / ix - r);
      }
      if (done) break;
    }
    if (pp > 0.5) ix = n - ix;
    return ix;
  };

  function rbits(rng, bits) {
    var v = 0;
    for (var n = 0; n <= bits; n += 16) {
      var v1 = Math.floor(rng.unif() * 65536);
      v = 65536 * v + v1;
    }
    return v % Math.pow(2, bits);
  }

  // R_unif_index(dn): bilangan bulat 0..dn-1 dengan rejection sampling.
  RRng.prototype.unifIndex = function (dn) {
    if (dn <= 0) return 0;
    var bits = Math.ceil(Math.log2(dn));
    var dv;
    do { dv = rbits(this, bits); } while (dn <= dv);
    return dv;
  };

  // sample(seq_len(n), 1) - 1  (indeks berbasis 0)
  RRng.prototype.sampleIndex = function (n) {
    return this.unifIndex(n);
  };

  // sample(n): permutasi 1..n tanpa pengembalian, seperti do_sample() di R.
  RRng.prototype.samplePerm = function (n) {
    var x = new Array(n), y = new Array(n), i, j, m = n;
    for (i = 0; i < n; i++) x[i] = i;
    for (i = 0; i < n; i++) {
      j = this.unifIndex(m);
      y[i] = x[j] + 1;
      x[j] = x[--m];
    }
    return y;
  };

  // qnorm(p, 0, 1): algoritma AS241 (Wichura), sama dengan qnorm.c di R.
  function qnorm(p) {
    if (isNaN(p)) return NaN;
    if (p <= 0) return -Infinity;
    if (p >= 1) return Infinity;
    var q = p - 0.5, r, val;
    if (Math.abs(q) <= 0.425) {
      r = 0.180625 - q * q;
      val = q * (((((((r * 2509.0809287301226727 +
        33430.575583588128105) * r + 67265.770927008700853) * r +
        45921.953931549871457) * r + 13731.693765509461125) * r +
        1971.5909503065514427) * r + 133.14166789178437745) * r +
        3.387132872796366608) /
        (((((((r * 5226.495278852545925 +
        28729.085735721942674) * r + 39307.89580009271061) * r +
        21213.794301586595867) * r + 5394.1960214247511077) * r +
        687.1870074920579083) * r + 42.313330701600911252) * r + 1.0);
      return val;
    }
    var lp = Math.log(q > 0 ? (0.5 - p + 0.5) : p);
    r = Math.sqrt(-lp);
    if (r <= 5.0) {
      r += -1.6;
      val = (((((((r * 7.7454501427834140764e-4 +
        0.0227238449892691845833) * r + 0.24178072517745061177) *
        r + 1.27045825245236838258) * r +
        3.64784832476320460504) * r + 5.7694972214606914055) *
        r + 4.6303378461565452959) * r +
        1.42343711074968357734) /
        (((((((r *
        1.05075007164441684324e-9 + 5.475938084995344946e-4) *
        r + 0.0151986665636164571966) * r +
        0.14810397642748007459) * r + 0.68976733498510000455) *
        r + 1.6763848301838038494) * r +
        2.05319162663775882187) * r + 1.0);
    } else if (r >= 816) {
      val = r * Math.SQRT2;
    } else {
      r += -5.0;
      val = (((((((r * 2.01033439929228813265e-7 +
        2.71155556874348757815e-5) * r +
        0.0012426609473880784386) * r + 0.026532189526576123093) *
        r + 0.29656057182850489123) * r +
        1.7848265399172913358) * r + 5.4637849111641143699) *
        r + 6.6579046435011037772) /
        (((((((r *
        2.04426310338993978564e-15 + 1.4215117583164458887e-7) *
        r + 1.8463183175100546818e-5) * r +
        7.868691311456132591e-4) * r + 0.0148753612908506148525) *
        r + 0.13692988092273580531) * r +
        0.59983220655588793769) * r + 1.0);
    }
    if (q < 0.0) val = -val;
    return val;
  }

  // round(x, digits) versi R >= 4.0: pilih kandidat terdekat, seri ke genap.
  function rround(x, dig) {
    if (!isFinite(x) || x === 0) return x;
    if (dig === 0) return roundHalfEven(x);
    var sgn = 1;
    if (x < 0) { sgn = -1; x = -x; }
    var l10x = 0.30102999566398119521 * (0.5 + Math.floor(Math.log2(x)));
    if (l10x + dig > 15) return sgn * x;
    var pow10 = Math.pow(10, dig);
    var x10 = pow10 * x, i10 = Math.floor(x10);
    var xd = i10 / pow10, xu = Math.ceil(x10) / pow10;
    var du = xu - x, dd = x - xd;
    var res = (du < dd || (du === dd && (i10 % 2) === 1)) ? xu : xd;
    return sgn * res;
  }

  function roundHalfEven(x) {
    var r = Math.round(x);
    if (Math.abs(x % 1) === 0.5) r = 2 * Math.round(x / 2);
    return r;
  }

  var api = { RRng: RRng, qnorm: qnorm, rround: rround };
  if (typeof module !== "undefined" && module.exports) module.exports = api;
  root.CatRng = api;
})(typeof self !== "undefined" ? self : this);
