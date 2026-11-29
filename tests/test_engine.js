/* Menguji js/psy-engine.js terhadap keluaran app.R (Shiny v2.0.0).
 *   node tests/test_engine.js
 */
"use strict";
const path = require("path"), fs = require("fs");
const E = require(path.join(__dirname, "..", "js", "psy-engine.js"));
const ref = JSON.parse(fs.readFileSync(path.join(__dirname, "ref", "reference.json"), "utf8"));
let pass = 0, fail = 0; const failures = []; const worst = {};
function check(name, ok, detail) { if (ok) pass++; else { fail++; if (failures.length < 50) failures.push(name + (detail ? "  ->  " + detail : "")); } }
const arr = (x) => (x === null || x === undefined ? [] : Array.isArray(x) ? x : [x]);
const isNA = (x) => x === null || x === undefined || (typeof x === "number" && isNaN(x));
function close(a, b, tol, tag) {
  if (isNA(a) && isNA(b)) return true;
  if (isNA(a) || isNA(b)) return false;
  const d = Math.abs(a - b);
  if (tag) worst[tag] = Math.max(worst[tag] || 0, d);
  return d <= (tol || 1e-9) * Math.max(1, Math.abs(b));
}

// A. reliability
ref.rel.forEach((r, k) => {
  const c = r.cfg, s = E.simulateLikert(c.n, c.k, c.loading, c.reverse, c.bad, c.seed), z = E.reliabilitySummary(s);
  check(`rel#${k} data`, s.cols.every((col, j) => col.reduce((a, b) => a + b, 0) === r.colsum[j]));
  check(`rel#${k} alpha`, close(z.alpha, r.alpha, 1e-12, "alpha"));
  check(`rel#${k} Feldt CI`, close(z.ci[0], r.ci[0], 1e-9, "feldt") && close(z.ci[1], r.ci[1], 1e-9, "feldt"), `${z.ci} vs ${r.ci}`);
  check(`rel#${k} omega`, close(z.omega, r.omega, 1e-5, "omega"), `${z.omega} vs ${r.omega}`);
  check(`rel#${k} sem/meanr/sb`, close(z.sem, r.sem, 1e-12) && close(z.mean_r, r.mean_r, 1e-12) && close(z.sb_double, r.sb, 1e-12));
  check(`rel#${k} item analysis`, r.items.every((q, j) => close(z.items[j].corrected_item_total, q.corrected_item_total, 1e-12) &&
    close(z.items[j].alpha_if_deleted, q.alpha_if_deleted, 1e-12) && close(z.items[j].mean, q.mean, 1e-12) && close(z.items[j].sd, q.sd, 1e-12)));
  const cv = E.alphaLengthCurve(s.cols, 120, c.seed);
  check(`rel#${k} kurva panjang tes`, r.curve.every((q, j) => close(cv[j].alpha_random, q.alpha_random, 1e-12, "curve") &&
    close(cv[j].lo, q.lo, 1e-12) && close(cv[j].hi, q.hi, 1e-12) && close(cv[j].alpha_ordered, q.alpha_ordered, 1e-12)));
});

// B. factor analysis
ref.fa.forEach((r, k) => {
  const c = r.cfg, z = E.faSolution(c);
  check(`fa#${k} data`, close(z.sim.cols[0][0], r.x11, 1e-12) && arr(r.colmeans).every((m, j) => close(E.mean(z.sim.cols[j]), m, 1e-9)));
  check(`fa#${k} communality bangkitan`, arr(r.communality).every((v, j) => close(z.sim.communality[j], v, 1e-12)) && z.sim.rescaled === r.rescaled);
  check(`fa#${k} eigen data`, arr(r.obs).every((v, j) => close(z.obs[j], v, 1e-10, "eigen")));
  check(`fa#${k} parallel analysis`, arr(r.rnd).every((v, j) => close(z.rnd[j], v, 1e-10, "parallel")) && E.parallelRetain(z.obs, z.rnd) === r.retain);
  const L = r.loadings, q = c.nf;
  let ok = true, md = 0;
  for (let i = 0; i < L.length; i++) for (let f = 0; f < q; f++) { const v = Array.isArray(L[i]) ? L[i][f] : L[i]; md = Math.max(md, Math.abs(z.fit.loadings[i][f] - v)); }
  worst.loading = Math.max(worst.loading || 0, md);
  check(`fa#${k} loading (selisih maks ${md.toExponential(1)})`, md < 2e-3);
  const mu = Math.max(...arr(r.uniq).map((v, j) => Math.abs(z.fit.uniquenesses[j] - v)));
  worst.uniq = Math.max(worst.uniq || 0, mu);
  check(`fa#${k} uniqueness (selisih maks ${mu.toExponential(1)})`, mu < 2e-3);
});

// C. DIF
ref.dif.forEach((r, k) => {
  const z = E.simulateDIF(r.cfg);
  check(`dif#${k} data`, z.studied.reduce((a, b) => a + b, 0) === r.studied_sum && z.rest.reduce((a, b) => a + b, 0) === r.rest_sum &&
    arr(r.theta1).every((t, i) => close(z.theta[i], t, 1e-14)));
  r.res.forEach((q) => {
    const res = E.difResults(z, q.method);
    check(`dif#${k} ${q.method} logistic`, q.coef.every((c, i) => close(res.logistic.table[i].estimate, c.estimate, 1e-6, "glm") &&
      close(res.logistic.table[i].se, c.se, 1e-6) && close(res.logistic.table[i].p, c.p, 1e-5)));
    check(`dif#${k} ${q.method} MH`, q.mh ? close(res.mh.delta_mh, q.mh.delta_mh, 1e-12) && close(res.mh.chisq, q.mh.chisq, 1e-12) &&
      close(res.mh.p, q.mh.p, 1e-9) && res.mh.ets === q.mh.ets && res.mh.n_strata === q.mh.n_strata : res.mh === null);
    const st8 = E.difStrata(z[q.method === "theta" ? "theta" : q.method], q.method, 8);
    const cnt = st8.labels.map((_, i) => st8.index.filter((v) => v === i).length);
    check(`dif#${k} ${q.method} label strata`, st8.labels.join("|") === arr(q.levels8).join("|") && cnt.join() === arr(q.counts8).join(),
      st8.labels.join("|") + " vs " + arr(q.levels8).join("|"));
  });
});

// D. validity
ref.val.forEach((r, k) => {
  const z = E.simulateValidity(r.config);
  ["r_observed", "r_disattenuated", "r_selected", "r_range_corrected", "r_both_corrected", "sd_full", "sd_selected", "max_possible", "n_selected"].forEach((key) =>
    check(`val#${k} ${key}`, close(z[key], r[key], 1e-12), `${z[key]} vs ${r[key]}`));
});

// E. scale development
ref.sc.forEach((r, k) => {
  const c = r.cfg, s = E.simulateLikert(c.n, c.k, c.loading, c.reverse, c.bad, c.seed), st = E.stepwiseReview(s, c.cut);
  check(`sc#${k} urutan pembuangan`, st.table.length === r.table.length && st.table.every((row, i) => (row.dibuang || null) === (r.table[i].dibuang || null)));
  check(`sc#${k} alpha/sem/rit`, r.table.every((q, i) => close(st.table[i].alpha, q.alpha, 1e-12) && close(st.table[i].sem, q.sem, 1e-12) && close(st.table[i].min_rit, q.min_rit, 1e-12)));
  check(`sc#${k} omega`, r.table.every((q, i) => close(st.table[i].omega, q.omega, 1e-5, "omega")));
  check(`sc#${k} item tersisa`, st.keep.join() === arr(r.keep).join());
});

// F. IRT
ref.irt.forEach((r, k) => {
  const base = [{ a: 1.2, b: -1, c: 0.15, d: 0.92, steps: [-1.2, 0.1, 1.4] }, { a: 0.7, b: 0.5, c: 0, d: 1, steps: [0.8, -0.3, -0.5] }, { a: 2.1, b: 1.8, c: 0.25, d: 0.97, steps: [-0.4, 0.4, 1.1] }][r.item - 1];
  const it = Object.assign({}, base);
  if (r.model === "GRM") it.steps = E.prepareSteps(base.steps.join(","), 4, true).values;
  if (r.model === "PCM") it.steps = E.prepareSteps(base.steps.join(","), 4, false).values;
  const cs = r.model === "RSM" ? [-1.5, 0.2, 1.3].map((v) => v - (-1.5 + 0.2 + 1.3) / 3) : null;
  const p = E.itemProbs(r.theta, it, r.model, cs);
  check(`irt ${r.model} item ${r.item} θ=${r.theta}`, arr(r.probs).every((v, i) => close(p[i], v, 1e-12)) &&
    close(E.itemInfoGeneral(r.theta, it, r.model, cs), r.info, 1e-7, "irt_info") && close(E.itemExpected(r.theta, it, r.model, cs), r.expected, 1e-12));
});
ref.steps.forEach((r) => {
  const p = E.prepareSteps(r.input, r.ncat, true);
  check(`step "${r.input}"`, arr(r.val).every((v, i) => close(p.values[i], v, 1e-12)) && E.formatSteps(p.values) === r.fmt, E.formatSteps(p.values) + " vs " + r.fmt);
});
[3, 4, 5, 6].forEach((k, i) => check(`default steps ${k}`, E.formatSteps(E.defaultSteps(k)) === ref.defsteps[i], E.formatSteps(E.defaultSteps(k)) + " vs " + ref.defsteps[i]));

// G. fungsi kecil
ref.qf.forEach((r) => check(`qf(${r.p}, ${r.d1}, ${r.d2})`, close(E.qf(r.p, r.d1, r.d2), r.q, 1e-10, "qf"), `${E.qf(r.p, r.d1, r.d2)} vs ${r.q}`));
ref.fmtg.forEach((r) => check(`formatC ${r.x}`, E.fmtG(r.x, 3) === r.g3 && E.fmtG(r.x, 4) === r.g4, `${E.fmtG(r.x, 3)}/${E.fmtG(r.x, 4)} vs ${r.g3}/${r.g4}`));

// H. regresi logistik DIF dengan matching dipusatkan (dipakai aplikasi versi web)
const refC = JSON.parse(fs.readFileSync(path.join(__dirname, "ref", "reference_dif_centered.json"), "utf8"));
refC.forEach((r, k) => {
  const c = r.cfg;
  const sim = E.simulateDIF({ n_per_group: c[0], n_anchor: c[1], a: c[2], b: c[3], delta_b: c[4], delta_a: c[5], focal_theta_mean: c[6], seed: c[7] });
  const tb = E.difResults(sim, r.method, { center: true }).logistic.table;
  check(`dif centered#${k} ${r.method}`, tb.every((t, i) => close(t.estimate, r.est[i], 1e-6, "glm") && close(t.se, r.se[i], 1e-6) && close(t.p, r.p[i], 1e-5)));
});

console.log(`\nLULUS: ${pass}   GAGAL: ${fail}`);
console.log("Selisih terbesar terhadap R:", Object.keys(worst).map((k) => k + " " + worst[k].toExponential(2)).join(", "));
failures.forEach((f) => console.log("  x " + f));
process.exit(fail ? 1 : 0);
