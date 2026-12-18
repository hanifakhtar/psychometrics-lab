/* ============================================================
 * app.js  -  Antarmuka Psychometrics Learning Lab (versi web 3.1.0)
 * Padanan server() pada app.R Shiny v2.0.0 untuk enam modul:
 * IRT Playground, Reliability, Factor Analysis, DIF, Validity,
 * dan Scale Development. Versi 3.1.0 menambah IRT Scoring Lab.
 * ============================================================ */
(function () {
  "use strict";
  // Alamat CAT Teaching & Simulation Lab. Ubah bila repository-nya bernama lain.
  var CAT_LAB_URL = "https://hanifakhtar.github.io/cat-lab/";

  var E = window.PsyEngine, Charts = window.CatCharts, Tables = window.CatTables;

  /* ============================== utilitas ============================== */
  function $(id) { return document.getElementById(id); }
  function qsa(sel, root) { return Array.prototype.slice.call((root || document).querySelectorAll(sel)); }
  function esc(s) { return String(s).replace(/[&<>"']/g, function (c) { return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]; }); }
  function f(x, d) { return isFinite(x) ? Number(x).toFixed(d === undefined ? 3 : d) : "NA"; }
  function fs(x, d) { if (!isFinite(x)) return "NA"; var s = Number(x).toFixed(d === undefined ? 3 : d); return (x >= 0 ? "+" : "") + s; }
  function fp(p) { if (!isFinite(p)) return "NA"; return p < 0.001 ? "< .001" : p.toFixed(3); }
  function html(id, s) { var e = $(id); if (e) e.innerHTML = s; }
  function num(id) {
    var e = $(id), x = parseFloat(e.value);
    if (!isFinite(x)) x = parseFloat(e.defaultValue);
    var lo = parseFloat(e.min), hi = parseFloat(e.max);
    if (isFinite(lo) && x < lo) x = lo;
    if (isFinite(hi) && x > hi) x = hi;
    if (e.step === "1") x = Math.round(x);
    return x;
  }
  function radio(id) { var r = document.querySelector("#" + id + " input:checked"); return r ? r.value : null; }
  function toast(msg, type, ms) {
    var box = $("toasts"), t = document.createElement("div");
    t.className = "toast " + (type || ""); t.textContent = msg; box.appendChild(t);
    setTimeout(function () { t.style.transition = "opacity .3s"; t.style.opacity = "0"; }, (ms || 4500) - 300);
    setTimeout(function () { t.remove(); }, ms || 4500);
  }
  function metric(k, v, s) { v = String(v).replace(/(^|[\s(\[])-(?=\d)/g, "$1\u2212"); return '<div class="metric"><div class="k">' + k + '</div><div class="v">' + v + "</div>" + (s ? '<div class="s">' + s + "</div>" : "") + "</div>"; }
  function note(head, body, formula) { return '<div class="note"><strong>' + head + "</strong><br>" + body + (formula ? '<span class="formula">' + esc(formula) + "</span>" : "") + "</div>"; }
  function card(title, paras) { return '<div class="card"><h4>' + title + "</h4>" + paras.filter(Boolean).map(function (p) { return "<p>" + p + "</p>"; }).join("") + "</div>"; }
  function insight(lead, text) { return '<div class="insight"><strong>' + lead + "</strong> " + text + "</div>"; }
  function copyText(txt, cb) {
    var legacy = function () {
      var ta = document.createElement("textarea"); ta.value = txt; ta.style.position = "fixed"; ta.style.top = "-1000px";
      document.body.appendChild(ta); ta.select(); var ok = false;
      try { ok = document.execCommand("copy"); } catch (e) { ok = false; }
      ta.remove(); cb(ok);
    };
    if (navigator.clipboard && navigator.clipboard.writeText) navigator.clipboard.writeText(txt).then(function () { cb(true); }, legacy);
    else legacy();
  }
  function downloadCSV(rows, cols, name) { Tables.downloadText(Tables.toCSV(rows, cols), name, "text/csv"); }
  function dlButton(label, fn) { var b = document.createElement("button"); b.className = "btn btn-sm"; b.type = "button"; b.textContent = "⬇ " + label; b.onclick = fn; return b; }
  function setDl(id, buttons) { var e = $(id); e.innerHTML = ""; buttons.forEach(function (b) { e.appendChild(b); }); }
  function colsCSV(names, cols, extra) {
    var rows = [], n = cols[0].length;
    for (var i = 0; i < n; i++) { var r = {}; names.forEach(function (nm, j) { r[nm] = cols[j][i]; }); rows.push(r); }
    return { rows: rows, cols: names.map(function (nm) { return { key: nm }; }).concat(extra || []) };
  }

  /* ============================== ikon ============================== */
  var ICONS = {
    irt: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M3 19c5 0 6-2 9-7s4-7 9-7"/><circle cx="12" cy="12" r="1.6" fill="currentColor"/></svg>',
    rel: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2"><circle cx="12" cy="12" r="8.5"/><circle cx="12" cy="12" r="4.5"/><circle cx="12" cy="12" r="1" fill="currentColor"/></svg>',
    fa: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><circle cx="12" cy="5" r="2.5"/><circle cx="5" cy="19" r="2"/><circle cx="12" cy="19" r="2"/><circle cx="19" cy="19" r="2"/><path d="M11 7.3 6 17M12 7.5V17M13 7.3 18 17"/></svg>',
    dif: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M3 18c5 0 5-2 7.5-6S14 6 19 6"/><path d="M5 20c5 0 5-2 7.5-6S16 8 21 8" stroke-dasharray="2.5 2.5"/></svg>',
    val: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M4 20 20 5"/><circle cx="7" cy="15" r="1.2" fill="currentColor"/><circle cx="10" cy="11" r="1.2" fill="currentColor"/><circle cx="14" cy="12" r="1.2" fill="currentColor"/><circle cx="16" cy="7" r="1.2" fill="currentColor"/><circle cx="6" cy="19" r="1.2" fill="currentColor"/></svg>',
    sc: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M9 6h11M9 12h11M9 18h11"/><path d="m3.5 6 1.5 1.5L7.5 5M3.5 12l1.5 1.5L7.5 11"/><path d="M4 17l3 3M7 17l-3 3"/></svg>',
    cat: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M4 18 9 11l4 3 7-9"/><path d="M15 5h5v5"/></svg>',
    skor: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M3.5 17a8.5 8.5 0 0 1 17 0"/><path d="M12 17l4.2-5.2"/><circle cx="12" cy="17" r="1.5" fill="currentColor"/><path d="M6.2 11.2l1.3 1M12 8.5v1.6M17.8 11.2l-1.3 1"/></svg>',
    moon: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M20 14.5A8 8 0 1 1 9.5 4a6.5 6.5 0 0 0 10.5 10.5z"/></svg>',
    sun: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><circle cx="12" cy="12" r="4"/><path d="M12 2v2M12 20v2M4.9 4.9l1.4 1.4M17.7 17.7l1.4 1.4M2 12h2M20 12h2M4.9 19.1l1.4-1.4M17.7 6.3l1.4-1.4"/></svg>'
  };

  /* ============================== tema & navigasi ============================== */
  function themeMode() { return document.documentElement.getAttribute("data-theme") === "dark" ? "dark" : "light"; }
  function setTheme(m) {
    if (m === "dark") document.documentElement.setAttribute("data-theme", "dark"); else document.documentElement.removeAttribute("data-theme");
    try { localStorage.setItem("psylab-theme", m); } catch (e) { /* abaikan */ }
    $("theme_btn").innerHTML = m === "dark" ? ICONS.sun : ICONS.moon;
    Charts.redrawAll();
  }
  var PAGES = ["home", "irt", "skor", "rel", "fa", "dif", "val", "sc"], current = "home", dirty = {};
  function showPage(p, noHash) {
    if (PAGES.indexOf(p) < 0) p = "home";
    current = p;
    qsa("#nav button").forEach(function (b) {
      var on = b.getAttribute("data-page") === p; b.classList.toggle("active", on);
      if (on) { var nav = $("nav"); if (nav.scrollWidth > nav.clientWidth) nav.scrollTo({ left: Math.max(0, b.offsetLeft - nav.clientWidth / 2 + b.offsetWidth / 2), behavior: "smooth" }); }
    });
    qsa(".page").forEach(function (s) { s.classList.toggle("active", s.id === "page-" + p); });
    if (!noHash) { try { history.replaceState(null, "", location.pathname + location.search + (p === "home" ? "" : "#" + p)); } catch (e) { /* abaikan */ } }
    if (dirty[p]) run(p);
    Charts.refreshVisible($("page-" + p));
    window.scrollTo({ top: 0 });
    setTimeout(sidebarFade, 30);
  }
  function showTab(group, name) {
    qsa('[data-tabs="' + group + '"] button').forEach(function (b) { b.classList.toggle("active", b.getAttribute("data-tab") === name); });
    qsa('[data-tabpage^="' + group + ':"]').forEach(function (p) { p.classList.toggle("active", p.getAttribute("data-tabpage") === group + ":" + name); });
    Charts.refreshVisible(document.querySelector('[data-tabpage="' + group + ":" + name + '"]'));
  }
  function updateSlider(el) {
    var lo = parseFloat(el.min), hi = parseFloat(el.max), v = parseFloat(el.value);
    el.style.setProperty("--pct", (100 * (v - lo) / (hi - lo || 1)) + "%");
    var lab = document.querySelector('[data-val="' + el.id + '"]');
    if (lab) {
      var st = el.step && el.step.indexOf(".") >= 0 ? el.step.split(".")[1].length : 0;
      lab.textContent = v.toFixed(st) + (lab.getAttribute("data-suffix") || "");
    }
  }

  /* ============================== Syntax R ============================== */
  function highlightR(code) {
    var re = /(#[^\n]*)|("(?:[^"\\\n]|\\.)*"|'(?:[^'\\\n]|\\.)*')|(\b\d+(?:\.\d+)?(?:e[+-]?\d+)?\b|\.\d+\b)|\b(function|if|else|for|in|repeat|break|next|return|library|TRUE|FALSE|NULL)\b/g;
    var out = "", last = 0, m;
    while ((m = re.exec(code))) {
      out += esc(code.slice(last, m.index));
      var cls = m[1] ? "c" : m[2] ? "s" : m[3] ? "n" : "k";
      out += '<span class="' + cls + '">' + esc(m[0]) + "</span>";
      last = re.lastIndex;
    }
    return out + esc(code.slice(last));
  }
  function syntaxPanel(id, code, fname) {
    var el = $(id);
    el.innerHTML = '<div class="note">Kode di bawah memakai seed yang sama dengan simulasi di layar, sehingga angkanya sama ketika dijalankan di R. Unduh datanya pada tab lain bila Anda ingin menganalisis dataset yang persis sama tanpa membangkitkannya ulang.</div>' +
      '<div class="code-wrap"><div class="code-head"><span>Syntax R untuk hasil di layar</span><button class="btn btn-sm" type="button" data-act="copy">Salin</button><button class="btn btn-sm" type="button" data-act="dl">⬇ Unduh .R</button></div>' +
      '<pre class="code">' + highlightR(code) + "</pre></div>";
    el.querySelector('[data-act="copy"]').onclick = function () {
      var b = this; copyText(code, function (ok) { b.textContent = ok ? "Tersalin" : "Gagal menyalin"; setTimeout(function () { b.textContent = "Salin"; }, 1400); });
    };
    el.querySelector('[data-act="dl"]').onclick = function () { Tables.downloadText(code, fname, "text/plain"); };
  }

  /* ============================================================
   *                         IRT PLAYGROUND
   * ============================================================ */
  var IRT = { items: [] };
  var A_PAT = [1.0, 1.4, 0.8, 1.2, 1.6];
  function irtPresetItems(name) {
    var out = [], i, n;
    if (name === "three") {
      for (i = 0; i < 3; i++) out.push({ a: [1, 1.5, 2][i], b: [-1, 0, 1][i], c: [0.10, 0.15, 0.20][i], d: 0.95 });
      return out;
    }
    n = name === "hard10" ? 10 : 20;
    for (i = 0; i < n; i++) {
      var b = name === "spread20" ? -2 + 4 * i / (n - 1) : name === "center20" ? -0.6 + 1.2 * i / (n - 1) : 0.5 + 2 * i / (n - 1);
      out.push({ a: A_PAT[i % 5], b: E.rround(b, 1), c: 0.15, d: 0.95 });
    }
    return out;
  }
  function irtInitItems() {
    var three = irtPresetItems("three"), spread = irtPresetItems("spread20");
    IRT.items = [];
    for (var i = 0; i < 20; i++) {
      var it = Object.assign({}, i < 3 ? three[i] : spread[i]);
      it.steps = E.formatSteps(E.defaultSteps(4));
      IRT.items.push(it);
    }
  }
  var MODEL_NOTE = {
    Rasch: "Dikotomus. a = 1 dan c = 0. Ubah b untuk melihat perubahan lokasi item.",
    "2PL": "Dikotomus. Setiap item memiliki discrimination (a) dan difficulty (b).",
    "3PL": "Dikotomus. Ditambah lower asymptote (c), misalnya karena guessing.",
    "4PL": "Dikotomus. Ditambah lower asymptote (c) dan upper asymptote (d).",
    RSM: "Politomus. Semua item berbagi common step deviations; tiap item punya lokasi keseluruhan (b).",
    PCM: "Politomus. Tiap item boleh punya step deviations sendiri; discrimination ditetapkan 1.",
    GRM: "Politomus. Tiap item punya discrimination (a) dan ordered thresholds."
  };
  function irtModel() { return $("irt_model").value; }
  function irtSpecs() {
    var model = irtModel(), n = num("irt_n_items"), ncat = num("irt_ncat"), warn = [], common = null;
    if (model === "RSM") {
      var st = E.prepareSteps($("irt_common_steps").value, ncat, false);
      common = st.values;
      if (!st.valid) warn.push("Common step harus berisi tepat " + (ncat - 1) + " angka. Nilai default sementara digunakan.");
    }
    var items = IRT.items.slice(0, n).map(function (src, i) {
      var a = ["2PL", "3PL", "4PL", "GRM"].indexOf(model) >= 0 ? src.a : 1;
      var c = model === "3PL" || model === "4PL" ? src.c : 0;
      var d = model === "4PL" ? src.d : 1;
      if (d <= c) { d = Math.min(1, c + 0.05); warn.push("Item " + (i + 1) + ": d harus lebih besar dari c; d disesuaikan sementara."); }
      var steps = null;
      if (model === "PCM" || model === "GRM") {
        var s2 = E.prepareSteps(src.steps, ncat, model === "GRM");
        steps = s2.values;
        if (!s2.valid) warn.push("Item " + (i + 1) + ": diperlukan tepat " + (ncat - 1) + " step/threshold. Nilai default sementara digunakan.");
        if (s2.wasUnsorted) warn.push("Item " + (i + 1) + ": threshold GRM diurutkan otomatis agar category probabilities valid.");
      }
      return { a: a, b: src.b, c: c, d: d, steps: steps };
    });
    return { model: model, ncat: ncat, items: items, common: common, warnings: warn.filter(function (w, k, arr) { return arr.indexOf(w) === k; }) };
  }
  function irtItemSummary(it, model) {
    var parts = [];
    if (["2PL", "3PL", "4PL", "GRM"].indexOf(model) >= 0) parts.push("a " + f(it.a, 2));
    parts.push("b " + f(it.b, 2));
    if (model === "3PL" || model === "4PL") parts.push("c " + f(it.c, 2));
    if (model === "4PL") parts.push("d " + f(it.d, 2));
    return parts.join(" · ");
  }
  function irtRenderEditor() {
    var model = irtModel(), n = num("irt_n_items"), ncat = num("irt_ncat"), box = $("irt_items"), open = {};
    qsa("details.item-card", box).forEach(function (d) { if (d.open) open[d.getAttribute("data-i")] = true; });
    var first = !box.children.length;
    box.innerHTML = "";
    for (var i = 0; i < n; i++) (function (i) {
      var it = IRT.items[i], det = document.createElement("details");
      det.className = "item-card"; det.setAttribute("data-i", i);
      if ((first && n <= 3) || open[i]) det.open = true;
      var sum = document.createElement("summary");
      sum.innerHTML = "<strong>Item " + (i + 1) + "</strong><span>" + irtItemSummary(it, model) + "</span>";
      det.appendChild(sum);
      var inner = document.createElement("div"); inner.className = "inner";
      var slider = function (key, label, lo, hi, step) {
        var fd = document.createElement("div"); fd.className = "field";
        var id = "irt_" + key + (i + 1);
        fd.innerHTML = '<label for="' + id + '">' + label + ' <span class="val" data-val="' + id + '"></span></label><input type="range" id="' + id + '" min="' + lo + '" max="' + hi + '" step="' + step + '" value="' + it[key] + '">';
        var inp = fd.querySelector("input");
        inp.addEventListener("input", function () {
          it[key] = parseFloat(inp.value); updateSlider(inp);
          sum.querySelector("span").textContent = irtItemSummary(it, irtModel());
          schedule("irt", 0);
        });
        inner.appendChild(fd); updateSlider(inp);
      };
      if (["2PL", "3PL", "4PL", "GRM"].indexOf(model) >= 0) slider("a", "Discrimination (a)", 0.3, 3, 0.05);
      slider("b", "Difficulty / lokasi (b)", -3, 3, 0.1);
      if (model === "3PL" || model === "4PL") slider("c", "Lower asymptote (c)", 0, 0.4, 0.01);
      if (model === "4PL") slider("d", "Upper asymptote (d)", 0.6, 1, 0.01);
      if (model === "PCM" || model === "GRM") {
        var fd = document.createElement("div"); fd.className = "field";
        fd.innerHTML = '<label>' + (model === "GRM" ? "Threshold deviations" : "Step deviations") + '</label><input type="text" value="' + esc(it.steps) + '"><div class="hint">Masukkan ' + (ncat - 1) + " angka dipisahkan koma.</div>";
        var t = fd.querySelector("input");
        t.addEventListener("change", function () { it.steps = t.value; schedule("irt", 0); });
        inner.appendChild(fd);
      }
      det.appendChild(inner); box.appendChild(det);
      setTimeout(function () { qsa("input[type=range]", det).forEach(updateSlider); }, 0);
    })(i);
  }
  function irtCondUI() {
    var m = irtModel(), poly = E.POLYTOMOUS.indexOf(m) >= 0;
    qsa('#page-irt [data-cond="poly"]').forEach(function (e) { e.classList.toggle("hidden", !poly); });
    qsa('#page-irt [data-cond="rsm"]').forEach(function (e) { e.classList.toggle("hidden", m !== "RSM"); });
    $("irt_model_note").textContent = MODEL_NOTE[m];
  }
  function irtTestValues(theta, z) {
    var infos = z.items.map(function (it) { return E.itemInfoGeneral(theta, it, z.model, z.common); });
    var expv = z.items.map(function (it) { return E.itemExpected(theta, it, z.model, z.common); });
    return { infos: infos, expected: expv, test_info: E.sum(infos), test_expected: E.sum(expv) };
  }
  var PAL = ["c1", "c2", "c3", "c4", "c5", "c6", "c7", "c8"], DASH = [null, "7 4", "2 4", "9 3 2 3"];
  function runIRT() {
    var z = irtSpecs(), th = num("irt_theta"), tv = irtTestValues(th, z), dich = E.isDich(z.model);
    var maxItem = dich ? 1 : z.ncat - 1, maxTest = z.items.length * maxItem, se = tv.test_info > 0 ? 1 / Math.sqrt(tv.test_info) : NaN;
    html("irt_warn", z.warnings.length ? '<div class="status warn">' + z.warnings.map(esc).join("<br>") + "</div>" : "");
    html("irt_metrics", metric("Theta peserta", f(th, 2), "garis vertikal pada grafik") +
      metric(dich ? "Skor benar harapan" : "Skor total harapan", f(tv.test_expected, 2) + " / " + maxTest, "pada θ peserta") +
      metric("Test information", f(tv.test_info), z.items.length + " item pada θ peserta") +
      metric("SE perkiraan", f(se), "1/√(test information)") + metric("Model", z.model, MODEL_NOTE[z.model].split(".")[0]));
    var grid = []; for (var g = 0; g <= 400; g++) grid.push(-4 + g * 0.02);
    var xAx = { domain: [-4, 4], nice: false, ticks: [-4, -3, -2, -1, 0, 1, 2, 3, 4] };
    var many = z.items.length > 10;
    var itemStyle = function (i) { return { color: PAL[i % 8], dash: DASH[Math.floor(i / 8) % 4] }; };
    var legendItems = many ? null : z.items.map(function (_, i) { var s = itemStyle(i); return { label: "Item " + (i + 1), color: s.color, dash: s.dash }; });
    // kurva respons
    var cbox = $("irt_curves");
    if (dich) {
      cbox.className = ""; cbox.innerHTML = '<div id="irt_curves_one"></div>';
      var ly = [{ type: "vline", x: th, color: "muted", dash: "2 4" }];
      z.items.forEach(function (it, i) {
        var s = itemStyle(i);
        ly.push({ type: "line", points: grid.map(function (t) { return [t, E.itemProbs(t, it, z.model, z.common)[1]]; }), color: s.color, dash: s.dash, width: 2.2 });
      });
      ly.push({ type: "points", color: "fg", size: 4, points: z.items.map(function (it, i) { var p = E.itemProbs(th, it, z.model, z.common)[1]; return [th, p, "Item " + (i + 1) + ": P = " + f(p)]; }) });
      Charts.draw($("irt_curves_one"), { title: "Item response curves", subtitle: many ? "Arahkan kursor ke titik untuk melihat item; warna berulang setiap delapan item." : null,
        height: 400, filename: "irt_response_curves", xLabel: "θ", yLabel: "Peluang benar", x: xAx, y: { domain: [0, 1], nice: false, ticks: [0, 0.2, 0.4, 0.6, 0.8, 1] }, layers: ly, legend: legendItems });
    } else {
      cbox.className = "grid-3"; cbox.innerHTML = "";
      z.items.forEach(function (it, i) {
        var d = document.createElement("div"); cbox.appendChild(d);
        var ly2 = [{ type: "vline", x: th, color: "muted", dash: "2 4" }], K = z.ncat;
        var P = grid.map(function (t) { return E.itemProbs(t, it, z.model, z.common); });
        for (var k = 0; k < K; k++) ly2.push({ type: "line", points: grid.map(function (t, gi) { return [t, P[gi][k]]; }), color: PAL[k], dash: DASH[k % 4], width: 2 });
        Charts.draw(d, { title: "Item " + (i + 1), height: 270, filename: "irt_category_curves_item" + (i + 1), xLabel: "θ", yLabel: i % 3 === 0 ? "Peluang kategori" : null,
          x: xAx, y: { domain: [0, 1], nice: false, ticks: [0, 0.5, 1] }, layers: ly2,
          legend: i === 0 ? Array.from({ length: K }, function (_, k) { return { label: "Kat " + k, color: PAL[k], dash: DASH[k % 4] }; }) : null });
      });
    }
    // item information
    var ly3 = [{ type: "vline", x: th, color: "muted", dash: "2 4" }];
    z.items.forEach(function (it, i) {
      var s = itemStyle(i);
      ly3.push({ type: "line", points: grid.map(function (t) { return [t, E.itemInfoGeneral(t, it, z.model, z.common)]; }), color: s.color, dash: s.dash, width: 2.2 });
    });
    ly3.push({ type: "points", color: "fg", size: 4, points: tv.infos.map(function (v, i) { return [th, v, "Item " + (i + 1) + ": I = " + f(v)]; }) });
    Charts.draw($("irt_iif"), { title: "Item information functions", height: 400, filename: "irt_item_information", xLabel: "θ", yLabel: "Item information", x: xAx, y: { zero: true }, layers: ly3, legend: legendItems });
    // test information, SE, TCC
    var TI = grid.map(function (t) { return E.sum(z.items.map(function (it) { return E.itemInfoGeneral(t, it, z.model, z.common); })); });
    var EX = grid.map(function (t) { return E.sum(z.items.map(function (it) { return E.itemExpected(t, it, z.model, z.common); })); });
    Charts.draw($("irt_tif"), { title: "Test information function", height: 330, filename: "irt_test_information", xLabel: "θ", yLabel: "Test information", x: xAx, y: { zero: true },
      layers: [{ type: "vline", x: th, color: "muted", dash: "2 4" }, { type: "line", points: grid.map(function (t, i) { return [t, TI[i]]; }), color: "c1", width: 2.4 },
        { type: "points", points: [[th, tv.test_info, "I = " + f(tv.test_info)]], color: "fg", size: 4.5 }] });
    var SE = TI.map(function (v) { return Math.min(1 / Math.sqrt(Math.max(v, 1e-12)), 5); }), seTh = isFinite(se) ? Math.min(se, 5) : NaN;
    var seMax = Math.min(5, Math.max.apply(null, SE) * 1.05);
    Charts.draw($("irt_se"), { title: "Presisi pengukuran", height: 330, filename: "irt_standard_error", xLabel: "θ", yLabel: "SE perkiraan", x: xAx,
      subtitle: seMax >= 4.99 ? "Tampilan SE dibatasi 5." : null, y: { domain: [0, seMax], nice: false },
      layers: [{ type: "vline", x: th, color: "muted", dash: "2 4" }, { type: "line", points: grid.map(function (t, i) { return [t, SE[i]]; }), color: "c2", width: 2.4 },
        { type: "points", points: [[th, seTh, "SE = " + f(se)]], color: "fg", size: 4.5 }] });
    Charts.draw($("irt_tcc"), { title: "Test characteristic curve", height: 400, filename: "irt_test_characteristic_curve", xLabel: "θ", yLabel: "Skor total harapan", x: xAx,
      y: { domain: [0, maxTest], nice: false }, layers: [{ type: "vline", x: th, color: "muted", dash: "2 4" }, { type: "line", points: grid.map(function (t, i) { return [t, EX[i]]; }), color: "c1", width: 2.4 },
        { type: "points", points: [[th, tv.test_expected, "Skor harapan = " + f(tv.test_expected)]], color: "fg", size: 4.5 }] });
    // ringkasan item
    var rows = z.items.map(function (it, i) {
      var pr = E.itemProbs(th, it, z.model, z.common), r = { Item: "Item " + (i + 1), b: it.b };
      if (["2PL", "3PL", "4PL", "GRM"].indexOf(z.model) >= 0) r.a = it.a;
      if (z.model === "3PL" || z.model === "4PL") r.c = it.c;
      if (z.model === "4PL") r.d = it.d;
      if (!dich) r.steps = E.formatSteps(z.model === "RSM" ? z.common : it.steps);
      if (dich) r.P = pr[1]; else { r.ex = tv.expected[i]; pr.forEach(function (p, k) { r["P" + k] = p; }); }
      r.info = tv.infos[i];
      return r;
    });
    var cols = [{ key: "Item", label: "Item" }, { key: "b", label: "b", num: true, digits: 2 }];
    if (["2PL", "3PL", "4PL", "GRM"].indexOf(z.model) >= 0) cols.push({ key: "a", label: "a", num: true, digits: 2 });
    if (z.model === "3PL" || z.model === "4PL") cols.push({ key: "c", label: "c", num: true, digits: 2 });
    if (z.model === "4PL") cols.push({ key: "d", label: "d", num: true, digits: 2 });
    if (!dich) cols.push({ key: "steps", label: "Step/threshold" });
    if (dich) cols.push({ key: "P", label: "P(benar)", num: true, digits: 3 });
    else { cols.push({ key: "ex", label: "Skor harapan", num: true, digits: 3 }); for (var k = 0; k < z.ncat; k++) cols.push({ key: "P" + k, label: "P(kat " + k + ")", num: true, digits: 3 }); }
    cols.push({ key: "info", label: "Information", num: true, digits: 3 });
    Tables.render($("irt_summary"), { title: "Ringkasan item pada θ = " + f(th, 2), rows: rows, columns: cols, filename: "irt_ringkasan_item", pageSize: 20 });
    // interpretasi
    var best = 0; tv.infos.forEach(function (v, i) { if (v > tv.infos[best]) best = i; });
    var modelText = {
      Rasch: "Pada Rasch semua item memiliki discrimination yang sama, sehingga perbedaan utama antar-item adalah lokasi difficulty.",
      "2PL": "Pada 2PL item dapat berbeda pada difficulty maupun discrimination. Item dengan a lebih tinggi berkurva lebih curam dan dapat memberi information lebih besar pada rentang yang sempit.",
      "3PL": "Pada 3PL parameter c memberi peluang benar pada kemampuan sangat rendah, dan itu menurunkan information di bagian bawah skala.",
      "4PL": "Pada 4PL parameter c dan d membatasi peluang respons minimum dan maksimum, sehingga respons tidak harus mendekati 0 atau 1 pada kemampuan ekstrem.",
      RSM: "Pada RSM semua item memakai struktur step yang sama; item terutama berbeda pada lokasi keseluruhannya.",
      PCM: "Pada PCM tiap item boleh memiliki struktur step berbeda, sehingga perpindahan antar-kategori dapat terjadi pada lokasi yang berbeda.",
      GRM: "Pada GRM discrimination dan ordered thresholds menentukan seberapa tajam dan di mana category probability berubah."
    }[z.model];
    var seLine = isFinite(se) ? (se <= 0.32 ? " SE sebesar ini sudah setara reliability sekitar " + f(1 - se * se, 2) + ", tingkat presisi yang lazim untuk tes sungguhan." :
      se >= 0.7 ? " SE sebesar ini masih sangat besar; tes yang sesungguhnya biasanya membutuhkan lebih banyak item. Coba contoh tes 20 item." : "") : "";
    html("irt_interpret", card("Konsep utama", ["IRT memandang respons item sebagai fungsi dari posisi peserta pada latent trait dan karakteristik item. Karena itu item yang sama tidak harus sama informatifnya bagi semua peserta.", modelText]) +
      card("Membaca hasil saat ini", [
        "Pada θ = " + f(th, 2) + ", total information dari " + z.items.length + " item adalah " + f(tv.test_info) + ", dan SE perkiraan sekitar " + f(se) + "." + seLine,
        "Item " + (best + 1) + " memberi information terbesar (" + f(tv.infos[best]) + "), sehingga item itulah yang paling membantu membedakan peserta di sekitar θ yang sedang dipilih.",
        z.items.length > 1 ? "Test information bukan rata-rata dan bukan information item terbaik saja; nilainya adalah jumlah kontribusi semua item pada θ yang sama." : "Tambahkan item, atau pakai contoh tes 20 item, untuk melihat bagaimana information dari beberapa item dijumlahkan.",
        "Karena SE berbanding terbalik dengan akar information, kurva SE turun tepat di tempat kurva test information naik."]) +
      insight("Coba ini:", dich ? "pakai contoh tes 20 item dengan b tersebar, lalu bandingkan dengan b terpusat. Perhatikan bentuk test information dan di mana SE paling kecil. Setelah itu kembali ke 3 item dan naikkan a salah satu item." :
        "gunakan tiga item dengan empat kategori, lalu ubah step atau threshold satu item saja dan amati perubahan category response curves serta skor total harapan."));
    syntaxPanel("irt_syntax", irtCode(z, th), "irt_playground.R");
  }
  function irtCode(z, th) {
    var f2 = function (v) { return f(v, 2); }, dich = E.isDich(z.model);
    var parLines = z.items.map(function (it) {
      if (dich) return "  list(a = " + f2(it.a) + ", b = " + f2(it.b) + ", c = " + f2(it.c) + ", d = " + f2(it.d) + ")";
      if (z.model === "RSM") return "  list(b = " + f2(it.b) + ")";
      return "  list(a = " + f2(it.a) + ", b = " + f2(it.b) + ", steps = c(" + it.steps.map(f2).join(", ") + "))";
    }).join(",\n");
    var common = z.model === "RSM" ? "common_steps <- c(" + z.common.map(f2).join(", ") + ")\n" : "";
    var fn;
    if (dich) fn = "\n# Model " + z.model + ": probabilitas dan information\nirt_prob <- function(theta, a, b, c = 0, d = 1) c + (d - c) * plogis(a * (theta - b))\nirt_info <- function(theta, a, b, c = 0, d = 1) {\n  L  <- plogis(a * (theta - b))\n  P  <- c + (d - c) * L\n  dP <- (d - c) * a * L * (1 - L)\n  P  <- pmin(pmax(P, 1e-10), 1 - 1e-10)\n  dP^2 / (P * (1 - P))\n}\n\ntheta <- " + f2(th) + "\ninfo  <- sapply(items, function(it) irt_info(theta, it$a, it$b, it$c, it$d))\nprob  <- sapply(items, function(it) irt_prob(theta, it$a, it$b, it$c, it$d))\n\ndata.frame(item = seq_along(items), P = round(prob, 3), I = round(info, 3))\nsum(info)            # test information\n1 / sqrt(sum(info))  # SE perkiraan";
    else if (z.model === "GRM") fn = "\n# GRM: probabilitas kategori dari selisih cumulative logistic\ngrm_probs <- function(theta, a, b, dev) {\n  th <- b + sort(dev - mean(dev))\n  ge <- sapply(th, function(t) plogis(a * (theta - t)))\n  k  <- length(th) + 1\n  p  <- numeric(k)\n  p[1] <- 1 - ge[1]\n  if (k > 2) for (j in 2:(k - 1)) p[j] <- ge[j - 1] - ge[j]\n  p[k] <- ge[k - 1]\n  p / sum(p)\n}\n\ntheta <- " + f2(th) + "\nt(sapply(items, function(it) round(grm_probs(theta, it$a, it$b, it$steps), 3)))";
    else fn = "\n# " + z.model + ": probabilitas kategori dari adjacent-category logit\npcm_probs <- function(theta, b, steps) {\n  delta <- b + (steps - mean(steps))\n  eta   <- c(0, cumsum(theta - delta))\n  w     <- exp(eta - max(eta))\n  w / sum(w)\n}\n\ntheta <- " + f2(th) + "\n" +
      (z.model === "RSM" ? "t(sapply(items, function(it) round(pcm_probs(theta, it$b, common_steps), 3)))" : "t(sapply(items, function(it) round(pcm_probs(theta, it$b, it$steps), 3)))");
    return "# Psychometrics Learning Lab: IRT Playground\n# Model: " + z.model + "\n\n" + common + "items <- list(\n" + parLines + "\n)\n" + fn + "\n";
  }

  /* ============================================================
   *                         IRT SCORING LAB
   * ============================================================ */
  var NB = 40;
  function zeros40() { var z = []; for (var i = 0; i < NB; i++) z.push(0); return z; }
  var SK = { pat: { A: { preset: "easy", x: zeros40() }, B: { preset: "hard", x: zeros40() } }, simKey: null, sim: null };
  var SK_NOTE = {
    Rasch: "a = 1 dan c = 0. Jumlah benar menentukan estimasi θ sepenuhnya.",
    "2PL": "Setiap soal punya a dan b. Estimasi θ ditentukan oleh jumlah benar berbobot a.",
    "3PL": "Ditambah peluang menebak (c). Bobot jawaban benar bergantung pada θ."
  };
  var LEVEL = ["", "mudah", "sedang", "sulit"];
  function skorLevel(b) { return b < -0.5 ? 1 : b > 0.5 ? 3 : 2; }
  function skorCfg() {
    return { model: $("skor_model").value, n: num("skor_n"), c: num("skor_c"), seed: num("skor_seed"), method: radio("skor_method") || "EAP",
      mean: num("skor_mean"), sd: num("skor_sd"), N: num("skor_N"), db: num("skor_db"), k: num("skor_k") };
  }
  // Pola dalam urutan tes (termudah -> tersulit). Disimpan per nomor bank agar tetap
  // menempel pada soal yang sama ketika jumlah soal diubah.
  function skorPattern(p, items, k) {
    var st = SK.pat[p], n = items.length;
    if (st.preset === "easy" || st.preset === "hard") {
      st.x = zeros40();
      items.forEach(function (it, j) { st.x[it.bank - 1] = (st.preset === "easy" ? j < k : j >= n - k) ? 1 : 0; });
    }
    return items.map(function (it) { return st.x[it.bank - 1] ? 1 : 0; });
  }
  function skorBuildEditor() {
    var box = $("skor_editor");
    box.innerHTML = '<div class="pat-top"><div><h4>Pola jawaban dua peserta</h4><div class="small-note">Soal diurutkan dari termudah (kiri) ke tersulit (kanan). Klik nomor soal untuk mengubah benar atau salah. Soal yang tidak dijawab dinilai sama dengan salah.</div></div>' +
      '<div class="field pat-k"><label for="skor_k">k untuk isi cepat <span class="val" data-val="skor_k"></span></label><input type="range" id="skor_k" min="0" max="20" step="1" value="10"></div></div>' +
      ["A", "B"].map(function (p) {
        return '<div class="pat-row" data-p="' + p + '"><div class="pat-label"><strong><i style="background:var(--' + (p === "A" ? "c1" : "c2") + ')"></i>Peserta ' + p + '</strong><span id="skor_raw_' + p + '"></span></div>' +
          '<div class="pat-body"><div class="chips" id="skor_chips_' + p + '"></div><div class="pat-actions"><span>k benar di soal</span>' +
          '<button class="btn btn-sm" type="button" data-pat="' + p + ':easy" title="Benar pada k soal termudah">termudah</button>' +
          '<button class="btn btn-sm" type="button" data-pat="' + p + ':hard" title="Benar pada k soal tersulit">tersulit</button>' +
          '<button class="btn btn-sm" type="button" data-pat="' + p + ':rand" title="Benar pada k soal yang dipilih acak">acak</button></div></div></div>';
      }).join("") +
      '<div class="pat-legend"><span>Garis di bawah nomor:</span><span><b style="background:var(--dif-1)"></b>mudah (b &lt; −0.5)</span><span><b style="background:var(--dif-2)"></b>sedang</span><span><b style="background:var(--dif-3)"></b>sulit (b &gt; 0.5)</span></div>';
    box.addEventListener("click", function (ev) {
      var chip = ev.target.closest(".chip"), act = ev.target.closest("[data-pat]"), st;
      if (chip) {
        st = SK.pat[chip.getAttribute("data-p")]; var bi = +chip.getAttribute("data-bank") - 1;
        st.preset = null; st.x[bi] = st.x[bi] ? 0 : 1; schedule("skor", 0);
      } else if (act) {
        var parts = act.getAttribute("data-pat").split(":"); st = SK.pat[parts[0]];
        if (parts[1] === "rand") {
          var n = num("skor_n"), k = Math.min(num("skor_k"), n), pos = [], i;
          for (i = 0; i < n; i++) pos.push(i);
          for (i = n - 1; i > 0; i--) { var r = Math.floor(Math.random() * (i + 1)), t = pos[i]; pos[i] = pos[r]; pos[r] = t; }
          st.x = zeros40(); pos.slice(0, k).forEach(function (j) { st.x[j] = 1; }); st.preset = null;
        } else st.preset = parts[1];
        schedule("skor", 0);
      }
    });
  }
  function skorPatCode(p, n) { var st = SK.pat[p]; return st.preset || st.x.slice(0, n).join(""); }
  function skorSetPat(p, v) {
    if (v === "easy" || v === "hard") { SK.pat[p].preset = v; return true; }
    if (/^[01]{1,40}$/.test(v)) { var x = zeros40(); v.split("").forEach(function (ch, i) { x[i] = +ch; }); SK.pat[p] = { preset: null, x: x }; return true; }
    return false;
  }
  function skorSim(cfg, S, T) {
    var key = [cfg.seed, cfg.n, cfg.model, cfg.model === "3PL" ? cfg.c : 0, cfg.N, cfg.method].join("|");
    if (SK.simKey !== key) { SK.sim = E.scoringSimulate({ N: cfg.N }, S, T, cfg.method); SK.simKey = key; }
    return SK.sim;
  }
  function runSkor() {
    var cfg = skorCfg(), S = E.scoringTest(cfg), items = S.items, n = items.length, T = E.scoringTables(items);
    var kEl = $("skor_k"); kEl.max = String(n); if (+kEl.value > n) kEl.value = String(n); updateSlider(kEl);
    var k = Math.min(num("skor_k"), n), dich3 = cfg.model === "3PL";
    var em = dich3 && cfg.c < 0.005 ? "2PL" : cfg.model;   // 3PL dengan c = 0 identik dengan 2PL
    qsa('#page-skor [data-cond="3pl"]').forEach(function (e) { e.classList.toggle("hidden", !dich3); });
    $("skor_model_note").textContent = SK_NOTE[cfg.model];
    var xA = skorPattern("A", items, k), xB = skorPattern("B", items, k);
    var eA = E.scoringEstimate(xA, T, cfg.method, true), eB = E.scoringEstimate(xB, T, cfg.method, true);
    var scale = function (t) { return cfg.mean + cfg.sd * t; };
    var rA = E.sum(xA), rB = E.sum(xB), sA = scale(eA.theta), sB = scale(eB.theta), diff = sA - sB;
    var thTxt = function (e) { return e.boundary ? (e.boundary < 0 ? "−∞" : "+∞") : f(e.theta, 2); };
    var scTxt = function (e) { return (e.boundary ? (e.boundary < 0 ? "≤ " : "≥ ") : "") + f(scale(e.theta), 1); };
    var sim = skorSim(cfg, S, T), simScore = sim.est.map(scale);
    var sumTab = E.summedScoreEAP(items);
    // ----- editor pola -----
    ["A", "B"].forEach(function (p) {
      var x = p === "A" ? xA : xB;
      $("skor_chips_" + p).innerHTML = items.map(function (it, j) {
        return '<button type="button" class="chip d' + skorLevel(it.b) + (x[j] ? " on" : "") + '" data-p="' + p + '" data-bank="' + it.bank + '" aria-pressed="' + (x[j] ? "true" : "false") +
          '" title="Soal ' + (j + 1) + " (" + LEVEL[skorLevel(it.b)] + ") · b = " + f(it.b, 2) + " · a = " + f(it.a, 2) + (x[j] ? " · benar" : " · salah") + '">' + (j + 1) + "</button>";
      }).join("");
      $("skor_raw_" + p).textContent = E.sum(x) + " / " + n + " benar";
    });
    // ----- metrik -----
    var byRaw = {};
    sim.raw.forEach(function (r, i) { (byRaw[r] = byRaw[r] || []).push(simScore[i]); });
    var grpA = byRaw[rA] || [], loA = grpA.length ? Math.min.apply(null, grpA) : NaN, hiA = grpA.length ? Math.max.apply(null, grpA) : NaN;
    html("skor_metrics",
      metric("Peserta A", scTxt(eA), rA + "/" + n + " benar · θ = " + thTxt(eA) + (isFinite(eA.se) ? " · SE " + f(eA.se, 2) : "")) +
      metric("Peserta B", scTxt(eB), rB + "/" + n + " benar · θ = " + thTxt(eB) + (isFinite(eB.se) ? " · SE " + f(eB.se, 2) : "")) +
      metric("Selisih A − B", eA.boundary || eB.boundary ? "–" : Math.abs(diff) < 0.05 ? "0.0" : fs(diff, 1),
        eA.boundary || eB.boundary ? "MLE salah satu pola tidak berhingga" : rA === rB ? "jumlah benar sama" : "selisih jumlah benar " + fs(rA - rB, 0).replace("-", "−")) +
      metric("Skor untuk " + rA + " benar", grpA.length ? (hiA - loA < 0.05 ? f(loA, 1) : f(loA, 1) + "–" + f(hiA, 1)) : "–",
        grpA.length ? grpA.length + " dari " + cfg.N + " peserta simulasi" : "tidak ada di simulasi") +
      metric("Model", cfg.model + " · " + cfg.method, dich3 ? "c = " + f(cfg.c, 2) : cfg.model === "2PL" ? "a bervariasi" : "a = 1"));
    // ----- tab 1: posterior / likelihood -----
    var q = T.q, dq = q[1] - q[0], eap = cfg.method === "EAP";
    var curve = function (e) { return q.map(function (t, g) { return [t, eap ? e.post[g] / dq : e.post[g]]; }); };
    var cA = curve(eA), cB = curve(eB), xAx = { domain: [-4, 4], nice: false, ticks: [-4, -3, -2, -1, 0, 1, 2, 3, 4] };
    Charts.draw($("skor_like"), { title: eap ? "Distribusi posterior θ untuk pola A dan B" : "Likelihood θ untuk pola A dan B",
      subtitle: eap ? "Estimasi θ (EAP) adalah rerata posterior. Garis vertikal menandai estimasi θ masing-masing peserta." : "Estimasi θ (MLE) adalah puncak likelihood. Likelihood diskalakan agar puncaknya 1.",
      height: 380, filename: "skoring_posterior_AB", xLabel: "θ", yLabel: eap ? "Densitas posterior" : "Likelihood relatif", x: xAx, y: { zero: true },
      legend: [{ label: "Peserta A: θ = " + thTxt(eA) + ", skor " + scTxt(eA), color: "c1" }, { label: "Peserta B: θ = " + thTxt(eB) + ", skor " + scTxt(eB), color: "c2", dash: "7 4" }],
      layers: [{ type: "area", points: cA.map(function (p) { return [p[0], 0, p[1]]; }), color: "c1", opacity: 0.12 },
        { type: "area", points: cB.map(function (p) { return [p[0], 0, p[1]]; }), color: "c2", opacity: 0.12 },
        { type: "line", points: cA, color: "c1", width: 2.4 }, { type: "line", points: cB, color: "c2", dash: "7 4", width: 2.4 },
        { type: "vline", x: eA.theta, color: "c1", dash: "2 4", width: 1.6 }, { type: "vline", x: eB.theta, color: "c2", dash: "2 4", width: 1.6 }] });
    var lvl = function (x) { var c = [0, 0, 0, 0]; items.forEach(function (it, j) { if (x[j]) c[skorLevel(it.b)]++; }); return c[1] + " / " + c[2] + " / " + c[3]; };
    var wsum = function (x) { var s = 0; items.forEach(function (it, j) { if (x[j]) s += it.a; }); return s; };
    var wA = items.map(function (it) { return E.scoringWeight(eA.theta, it); }), wB = items.map(function (it) { return E.scoringWeight(eB.theta, it); });
    var meanW = function (x, w) { var s = 0, m = 0; x.forEach(function (v, j) { if (v) { s += w[j]; m++; } }); return m ? s / m : NaN; };
    var gA = E.guttmanErrors(xA), gB = E.guttmanErrors(xB);
    var row = function (lab, a, b) { return "<tr><td>" + lab + '</td><td class="num">' + a + '</td><td class="num">' + b + "</td></tr>"; };
    html("skor_cmp_table", '<div class="card"><h4>Perbandingan kedua pola</h4><table class="mini-table"><thead><tr><th></th><th class="num ca">Peserta A</th><th class="num cb">Peserta B</th></tr></thead><tbody>' +
      row("Jumlah benar", rA + " / " + n, rB + " / " + n) + row("Benar di soal mudah / sedang / sulit", lvl(xA), lvl(xB)) +
      (em === "2PL" ? row("Jumlah benar berbobot Σ a·x", f(wsum(xA), 2), f(wsum(xB), 2)) : "") +
      (em === "3PL" ? row("Rerata bobot jawaban benar pada estimasi θ", f(meanW(xA, wA), 2), f(meanW(xB, wB), 2)) : "") +
      row("Guttman error", gA, gB) + row("Estimasi θ (" + cfg.method + ")", thTxt(eA), thTxt(eB)) +
      row(eap ? "SE (posterior SD)" : "SE (1/√information)", isFinite(eA.se) ? f(eA.se, 3) : "–", isFinite(eB.se) ? f(eB.se, 3) : "–") +
      row("Skor skala", scTxt(eA), scTxt(eB)) + "</tbody></table>" +
      '<div class="small-note">Guttman error = banyaknya pasangan soal ketika soal yang lebih mudah dijawab salah tetapi soal yang lebih sulit dijawab benar.</div></div>');
    var head, body, formula;
    if (rA === rB) head = eA.boundary || eB.boundary ? "Jumlah benar sama (" + rA + "), tetapi MLE salah satu pola tidak berhingga" :
      Math.abs(diff) < 0.05 ? "Jumlah benar sama (" + rA + "), skor sama" : "Jumlah benar sama (" + rA + "), skor berbeda " + f(Math.abs(diff), 1) + " poin";
    else head = "A menjawab benar " + rA + " soal, B menjawab benar " + rB + " soal";
    if (em === "Rasch") {
      body = "Pada Rasch, persamaan skornya hanya memuat jumlah benar. Soal mana yang dijawab benar tidak ikut dihitung, sehingga dua pola dengan jumlah benar yang sama selalu mendapat skor yang sama.";
      formula = "Σ xᵢ = Σ Pᵢ(θ)";
    } else if (em === "2PL") {
      body = (dich3 ? "Dengan c = 0, model 3PL identik dengan 2PL. " : "") + "Pada 2PL, pola jawaban masuk ke perhitungan lewat jumlah benar berbobot Σ a·x (A = " + f(wsum(xA), 2) + ", B = " + f(wsum(xB), 2) + "). Bobotnya adalah discrimination, bukan difficulty: soal sulit hanya berbobot besar bila a-nya kebetulan besar.";
      formula = "Σ aᵢ xᵢ = Σ aᵢ Pᵢ(θ)";
    } else {
      body = "Pada 3PL, bobot satu jawaban benar bergantung pada θ. Jawaban benar pada soal yang jauh di atas kemampuan peserta mudah dijelaskan sebagai tebakan, sehingga bobotnya kecil. Pola dengan banyak Guttman error (A: " + gA + ", B: " + gB + ") cenderung dibaca sebagai kemampuan lebih rendah yang beruntung menebak.";
      formula = "Σ wᵢ(θ) xᵢ = Σ wᵢ(θ) Pᵢ(θ),  wᵢ(θ) = aᵢ·Lᵢ(θ)/Pᵢ(θ)";
    }
    var bnote = [eA, eB].map(function (e, i) {
      if (!e.boundary) return "";
      return " MLE untuk pola " + (i ? "B" : "A") + " tidak berhingga: likelihood terus naik ke arah θ " + (e.boundary < 0 ? "rendah" : "tinggi") + ", sehingga estimasi θ dilaporkan di batas " + (e.boundary < 0 ? "−4" : "4") + "." +
        (e.boundary < 0 && (i ? rB : rA) > 0 ? " Pada 3PL ini bisa terjadi untuk pola yang tidak konsisten. EAP tidak memiliki masalah ini karena prior menahan estimasinya." : "");
    }).join("");
    html("skor_cmp_note", note(head, body + bnote + (eap ? " Pada EAP, persamaan di bawah ditambah tarikan prior ke arah 0, tetapi logika bobotnya sama." : ""), "Persamaan skor yang diselesaikan untuk θ (MLE): " + formula));
    // ----- tab 2: jumlah benar vs skor -----
    var jit = function (i) { return ((i * 0.6180339887) % 1 - 0.5) * 0.44; };
    var ly = [{ type: "points", points: sim.raw.map(function (r, i) { return [r + jit(i), simScore[i]]; }), color: "c6", size: 2.4, opacity: 0.32 }];
    var leg = [{ label: "Peserta simulasi", color: "c6", shape: "circle", line: false }];
    if (eap) { ly.push({ type: "line", points: sumTab.map(function (r) { return [r.raw, scale(r.theta)]; }), color: "c5", width: 2.2 }); leg.push({ label: "Summed-score EAP (satu skor per jumlah benar)", color: "c5" }); }
    ly.push({ type: "points", points: [[rA, sA, "Peserta A: " + rA + " benar, skor " + scTxt(eA)]], color: "c1", size: 7.5 });
    ly.push({ type: "points", points: [[rB, sB, "Peserta B: " + rB + " benar, skor " + scTxt(eB)]], color: "c2", size: 8, shape: "triangle" });
    leg.push({ label: "Peserta A", color: "c1", shape: "circle", line: false }, { label: "Peserta B", color: "c2", shape: "triangle", line: false });
    Charts.draw($("skor_scatter"), { title: "Jumlah benar dan skor IRT pada " + cfg.N + " peserta simulasi",
      subtitle: cfg.model === "Rasch" ? "Pada Rasch setiap jumlah benar menghasilkan tepat satu skor, sehingga titik membentuk tangga. Titik digeser sedikit ke samping agar tidak bertumpuk." :
        "Sebaran vertikal pada jumlah benar yang sama adalah efek pola jawaban. Titik digeser sedikit ke samping agar tidak bertumpuk.",
      height: 430, filename: "skoring_jumlah_benar_vs_skor", xLabel: "Jumlah benar", yLabel: "Skor skala", x: { domain: [-0.6, n + 0.6], nice: false, integer: true }, legend: leg, layers: ly });
    var rangeRows = Object.keys(byRaw).map(Number).sort(function (a, b) { return a - b; }).map(function (r) {
      var v = byRaw[r], qq = E.quantile7(v, [0.5])[0], lo = Math.min.apply(null, v), hi = Math.max.apply(null, v);
      return { raw: r, n: v.length, min: lo, med: qq, max: hi, range: hi - lo, ss: scale(sumTab[r].theta) };
    });
    var rcols = [{ key: "raw", label: "Jumlah benar" }, { key: "n", label: "n" }, { key: "min", label: "Minimum", num: true, digits: 1 }, { key: "med", label: "Median", num: true, digits: 1 },
      { key: "max", label: "Maksimum", num: true, digits: 1 }, { key: "range", label: "Rentang", num: true, digits: 1 }];
    if (eap) rcols.push({ key: "ss", label: "Summed-score EAP", num: true, digits: 1 });
    Tables.render($("skor_range"), { title: "Rentang skor untuk tiap jumlah benar (baris kuning: jumlah benar A atau B)", rows: rangeRows, columns: rcols, filename: "skoring_rentang_per_jumlah_benar", pageSize: 45,
      rowClass: function (r) { return r.raw === rA || r.raw === rB ? "hl" : ""; } });
    setDl("skor_dl", [dlButton("Data peserta simulasi (CSV)", function () {
      var rows = sim.raw.map(function (r, i) {
        var o = { id: i + 1, theta_true: sim.theta[i], jumlah_benar: r, theta_hat: sim.est[i], se: sim.se[i], skor: simScore[i] };
        items.forEach(function (_, j) { o["S" + (j < 9 ? "0" : "") + (j + 1)] = sim.X[j][i]; });
        return o;
      });
      downloadCSV(rows, Object.keys(rows[0]).map(function (kk) { return { key: kk }; }), "skoring_peserta_simulasi.csv");
    })]);
    // ----- tab 3: bobot -----
    var tipW = function (w, who) { return items.map(function (it, j) { return [it.b, w[j], "Soal " + (j + 1) + " (" + who + "): b = " + f(it.b, 2) + ", a = " + f(it.a, 2) + ", bobot = " + f(w[j], 3)]; }); };
    Charts.draw($("skor_weight"), { title: "Bobot satu jawaban benar menurut tingkat kesulitan soal",
      subtitle: "Dihitung pada estimasi θ masing-masing peserta. Bobot adalah koefisien jawaban benar pada persamaan skor: aᵢ·Lᵢ(θ)/Pᵢ(θ).",
      height: 380, filename: "skoring_bobot_vs_b", xLabel: "Difficulty (b), makin ke kanan makin sulit", yLabel: "Bobot jawaban benar", y: { zero: true },
      legend: [{ label: "Pada θ peserta A (" + thTxt(eA) + ")", color: "c1", shape: "circle", line: false }, { label: "Pada θ peserta B (" + thTxt(eB) + ")", color: "c2", shape: "triangle", line: false }]
        .concat(em === "3PL" ? [{ label: "a (bobot bila tidak ada tebakan)", color: "muted", shape: "open", line: false }] : []),
      layers: (em === "3PL" ? [{ type: "points", points: items.map(function (it, j) { return [it.b, it.a, "Soal " + (j + 1) + ": a = " + f(it.a, 2)]; }), color: "muted", shape: "open", size: 5.5 }] : [])
        .concat([{ type: "points", points: tipW(wA, "θ A"), color: "c1", size: 5 }, { type: "points", points: tipW(wB, "θ B"), color: "c2", size: 5, shape: "triangle", opacity: 0.85 }]) });
    var byLvl = function (w) { var s = [0, 0, 0, 0], m = [0, 0, 0, 0]; items.forEach(function (it, j) { var l = skorLevel(it.b); s[l] += w[j]; m[l]++; }); return [1, 2, 3].map(function (l) { return m[l] ? s[l] / m[l] : NaN; }); };
    var lA = byLvl(wA), lB = byLvl(wB), ra = E.cor(items.map(function (it) { return it.a; }), items.map(function (it) { return it.b; }));
    var wtxt;
    if (em === "Rasch") wtxt = note("Rasch: setiap jawaban benar berbobot 1", "Semua titik berada pada bobot 1, pada θ berapa pun. Soal sulit dan soal mudah menyumbang persis sama; yang membedakan hanya jumlah benarnya.");
    else if (em === "2PL") wtxt = note((dich3 ? "3PL dengan c = 0 sama dengan 2PL: bobot" : "2PL: bobot") + " = discrimination (a), tidak bergantung pada θ", "Titik A dan B berimpit karena bobotnya sama untuk semua peserta. Pada paket ini korelasi antara a dan b adalah " + f(ra, 2) +
      (Math.abs(ra) < 0.2 ? ", hampir nol: soal sulit tidak otomatis berbobot lebih besar." : ra > 0 ? ", sehingga soal sulit kebetulan cenderung berbobot lebih besar. Ini sifat paket soal, bukan aturan IRT." : ", sehingga soal sulit kebetulan cenderung berbobot lebih kecil. Ini sifat paket soal, bukan aturan IRT."));
    else wtxt = note("3PL: bobot bergantung pada θ dan turun pada soal yang terlalu sulit",
      "Rerata bobot soal mudah / sedang / sulit pada θ A: " + [0, 1, 2].map(function (i) { return f(lA[i], 2); }).join(" / ") + "; pada θ B: " + [0, 1, 2].map(function (i) { return f(lB[i], 2); }).join(" / ") +
      ". Untuk dua soal dengan a yang sama, jawaban benar pada soal yang lebih sulit selalu berbobot lebih kecil, karena sebagian peluang benarnya berasal dari menebak. Makin rendah θ, makin besar porsi tebakan itu.", "Bila c = 0 (2PL), bobot kembali menjadi a untuk semua θ.");
    html("skor_weight_note", wtxt);
    var pick = [0, Math.floor((n - 1) / 2), n - 1], gridW = [];
    for (var g = 0; g <= 160; g++) gridW.push(-4 + g * 0.05);
    var wl = [{ type: "vline", x: eA.theta, color: "c1", dash: "2 4" }, { type: "vline", x: eB.theta, color: "c2", dash: "2 4" }];
    var wleg = [];
    pick.forEach(function (j, kk) {
      var it = items[j], col = ["c3", "c5", "c4"][kk], dash = [null, "7 4", "2 3"][kk];
      wl.push({ type: "line", points: gridW.map(function (t) { return [t, E.scoringWeight(t, it)]; }), color: col, dash: dash, width: 2.4 });
      wleg.push({ label: "Soal " + (j + 1) + " (" + ["termudah", "tengah", "tersulit"][kk] + ", a = " + f(it.a, 2) + ", b = " + f(it.b, 2) + ")", color: col, dash: dash });
    });
    Charts.draw($("skor_weight_theta"), { title: "Bobot sebagai fungsi θ untuk tiga soal", subtitle: "Garis vertikal menandai estimasi θ peserta A (biru) dan B (merah).",
      height: 340, filename: "skoring_bobot_vs_theta", xLabel: "θ", yLabel: "Bobot jawaban benar", x: xAx, y: { zero: true }, legend: wleg, layers: wl });
    // ----- tab 4: paket soal berbeda -----
    var items2 = items.map(function (it) { return Object.assign({}, it, { b: it.b + cfg.db }); });
    var conv2 = E.summedScoreEAP(items2), s1 = sumTab.map(function (r) { return scale(r.theta); }), s2 = conv2.map(function (r) { return scale(r.theta); });
    var equiv = function (target) {   // jumlah benar (pecahan) di paket 1 dengan skor = target
      if (target <= s1[0]) return 0; if (target >= s1[n]) return n;
      for (var r = 0; r < n; r++) if (s1[r + 1] >= target) return r + (target - s1[r]) / (s1[r + 1] - s1[r]);
      return n;
    };
    Charts.draw($("skor_forms"), { title: "Konversi jumlah benar ke skor pada dua paket soal",
      subtitle: "Summed-score EAP (rekursi Lord–Wingersky): satu skor untuk setiap jumlah benar pada paket tersebut. Model " + cfg.model + ".",
      height: 400, filename: "skoring_konversi_dua_paket", xLabel: "Jumlah benar", yLabel: "Skor skala", x: { domain: [-0.5, n + 0.5], nice: false, integer: true },
      legend: [{ label: "Paket 1 (soal di layar)", color: "c1", shape: "circle" }, { label: "Paket 2 (b " + (cfg.db >= 0 ? "+ " : "− ") + f(Math.abs(cfg.db), 1) + ")", color: "c2", dash: "7 4", shape: "triangle" }],
      layers: [{ type: "line", points: s1.map(function (v, r) { return [r, v]; }), color: "c1", width: 2.2 }, { type: "points", points: s1.map(function (v, r) { return [r, v, "Paket 1, " + r + " benar: " + f(v, 1)]; }), color: "c1", size: 3.6 },
        { type: "line", points: s2.map(function (v, r) { return [r, v]; }), color: "c2", dash: "7 4", width: 2.2 }, { type: "points", points: s2.map(function (v, r) { return [r, v, "Paket 2, " + r + " benar: " + f(v, 1)]; }), color: "c2", shape: "triangle", size: 4 },
        { type: "vline", x: rA, color: "muted", dash: "2 4" }] });
    var eq = equiv(s2[rA]);
    html("skor_form_note", Math.abs(cfg.db) < 0.05 ? note("Kedua paket identik", "Geser Δb untuk membuat paket 2 lebih sulit atau lebih mudah, lalu bandingkan konversinya.") :
      note("Dengan " + rA + " benar: skor " + f(s1[rA], 1) + " di paket 1, " + f(s2[rA], 1) + " di paket 2",
        "Paket 2 " + (cfg.db > 0 ? "lebih sulit" : "lebih mudah") + " sebesar " + f(Math.abs(cfg.db), 1) + " pada skala θ. " + rA + " benar di paket 2 setara dengan sekitar " + f(eq, 1) + " benar di paket 1. " +
        "Di sinilah tingkat kesulitan diperhitungkan: bukan sebagai bobot per soal, melainkan dalam konversi jumlah benar ke skor untuk setiap paket. Syaratnya, parameter kedua paket sudah berada pada skala θ yang sama (hasil linking atau kalibrasi bersama)."));
    Tables.render($("skor_form_table"), { title: "Tabel konversi jumlah benar ke skor", filename: "skoring_tabel_konversi", pageSize: 45,
      rows: s1.map(function (v, r) { return { raw: r, p1: v, p2: s2[r], d: s2[r] - v }; }), rowClass: function (r) { return r.raw === rA ? "hl" : ""; },
      columns: [{ key: "raw", label: "Jumlah benar" }, { key: "p1", label: "Skor paket 1", num: true, digits: 1 }, { key: "p2", label: "Skor paket 2", num: true, digits: 1 }, { key: "d", label: "Paket 2 − paket 1", num: true, digits: 1 }] });
    // ----- tab 5: ringkasan soal -----
    var irows = items.map(function (it, j) {
      return { no: j + 1, bank: it.bank, a: it.a, b: it.b, c: it.c, lvl: LEVEL[skorLevel(it.b)], p: sim.pvalue[j], A: xA[j] ? "benar" : "salah", B: xB[j] ? "benar" : "salah",
        PA: E.scoringP(eA.theta, it), PB: E.scoringP(eB.theta, it), wA: wA[j], wB: wB[j] };
    });
    var icols = [{ key: "no", label: "No" }, { key: "bank", label: "Bank" }, { key: "a", label: "a", num: true, digits: 2 }, { key: "b", label: "b", num: true, digits: 2 }];
    if (dich3) icols.push({ key: "c", label: "c", num: true, digits: 2 });
    icols.push({ key: "lvl", label: "Kategori" }, { key: "p", label: "Proporsi benar", num: true, digits: 3 }, { key: "A", label: "A" }, { key: "B", label: "B" },
      { key: "PA", label: "P(benar) A", num: true, digits: 3 }, { key: "PB", label: "P(benar) B", num: true, digits: 3 }, { key: "wA", label: "Bobot A", num: true, digits: 3 }, { key: "wB", label: "Bobot B", num: true, digits: 3 });
    Tables.render($("skor_items"), { title: "Parameter soal, respons A dan B, serta peluang benar dan bobot pada estimasi θ masing-masing", rows: irows, columns: icols, filename: "skoring_ringkasan_soal", pageSize: 40 });
    // ----- tab 6: interpretasi -----
    var sameRaw = rA === rB, p1;
    if (sameRaw) p1 = "Peserta A dan B sama-sama menjawab benar " + rA + " dari " + n + " soal. " + (eA.boundary || eB.boundary ? "A memperoleh skor " + scTxt(eA) + " dan B " + scTxt(eB) + "; selisihnya tidak bisa dihitung karena MLE salah satu pola tidak berhingga." :
      Math.abs(diff) < 0.05 ? "Skor keduanya sama, yaitu " + scTxt(eA) + "." :
      "Meski begitu, A memperoleh skor " + scTxt(eA) + " dan B " + scTxt(eB) + ", selisih " + f(Math.abs(diff), 1) + " poin pada skala dengan SD " + cfg.sd + ".");
    else p1 = "Peserta A menjawab benar " + rA + " soal dan memperoleh skor " + scTxt(eA) + "; peserta B menjawab benar " + rB + " soal dan memperoleh skor " + scTxt(eB) + ".";
    var p2;
    if (em === "Rasch") p2 = sameRaw ? "Pada Rasch hasil ini pasti terjadi, karena jumlah benar adalah sufficient statistic untuk θ. Coba klik soal mana pun pada pola B: selama jumlah benarnya tetap, skornya tidak berubah." :
      "Pada Rasch, skor hanya bergantung pada jumlah benar, sehingga selisih skor A dan B sepenuhnya berasal dari selisih jumlah benar.";
    else if (em === "2PL") p2 = (dich3 ? "Dengan c = 0, model 3PL identik dengan 2PL. " : "") + "Pada 2PL, pola jawaban masuk ke perhitungan lewat jumlah benar berbobot Σ a·x: A = " + f(wsum(xA), 2) + " dan B = " + f(wsum(xB), 2) +
      ". Soal yang dijawab benar oleh A rata-rata memiliki a = " + f(meanW(xA, items.map(function (it) { return it.a; })), 2) + ", oleh B = " + f(meanW(xB, items.map(function (it) { return it.a; })), 2) + ". Yang membuat satu jawaban benar bernilai lebih besar adalah discrimination soal, bukan letaknya pada urutan mudah sampai sulit.";
    else p2 = "Pada 3PL, bobot satu jawaban benar bergantung pada θ peserta. Pola A memiliki " + gA + " Guttman error, pola B " + gB + ". " +
      (gA !== gB && Math.abs(diff) >= 0.05 && ((gA < gB) === (diff > 0)) ? "Pola yang lebih konsisten (" + (gA < gB ? "A" : "B") + ") mendapat skor lebih tinggi. Pola yang salah di soal mudah tetapi benar di soal sulit lebih masuk akal sebagai peserta berkemampuan lebih rendah yang beruntung menebak daripada sebagai peserta berkemampuan tinggi yang gagal di soal mudah. " : "") +
      "Pada estimasi θ masing-masing, rerata bobot jawaban benar A adalah " + f(meanW(xA, wA), 2) + " dan B " + f(meanW(xB, wB), 2) + ".";
    var nonzero = rangeRows.filter(function (r) { return r.n >= 10; }), widest = nonzero.length ? nonzero.reduce(function (m, r) { return r.range > m.range ? r : m; }) : null;
    var p3 = cfg.model === "Rasch" ? "Pada " + cfg.N + " peserta simulasi, setiap jumlah benar menghasilkan tepat satu skor (tab Jumlah benar vs skor)." :
      "Pada " + cfg.N + " peserta simulasi, " + grpA.length + " orang menjawab benar " + rA + " soal dan skor mereka berkisar " + f(loA, 1) + " sampai " + f(hiA, 1) + "." +
      (widest ? (widest.raw === rA ? " Ini rentang terlebar di antara semua jumlah benar yang diikuti sedikitnya 10 peserta." :
        " Rentang terlebar ada pada " + widest.raw + " benar: " + f(widest.range, 1) + " poin (" + widest.n + " peserta).") : "");
    var p4 = eap ? "EAP menarik estimasi ke arah rerata populasi (prior N(0, 1)), terutama ketika SE besar. Karena itu peserta dengan semua benar pun mendapat skor terhingga." :
      "MLE tidak memakai prior. Untuk pola semua benar, semua salah, atau pola 3PL yang sangat tidak konsisten, MLE tidak berhingga dan di sini dipotong pada batas θ = ±4.";
    var eqTxt = Math.abs(cfg.db) >= 0.05 ? " Pada setelan sekarang (Δb = " + f(cfg.db, 1) + "), " + rA + " benar di paket 2 setara dengan sekitar " + f(eq, 1) + " benar di paket 1." : "";
    html("skor_interpret", card("Konsep utama", ["Skoring IRT tidak menjumlahkan poin per soal. Parameter setiap soal diestimasi lebih dulu dari respons seluruh peserta. Setelah itu, untuk setiap peserta dicari θ yang paling sesuai dengan seluruh pola jawabannya, lalu estimasi θ diubah ke skala laporan dengan transformasi linear.",
        { Rasch: "Pada Rasch, jumlah benar adalah sufficient statistic: dua peserta dengan jumlah benar sama pasti mendapat estimasi θ yang sama.", "2PL": "Pada 2PL, estimasi θ ditentukan oleh jumlah benar berbobot discrimination (Σ a·x).",
          "3PL": "Pada 3PL, tidak ada ringkasan sederhana. Seluruh pola ikut menentukan, dan jawaban benar yang kemungkinan hasil menebak diberi bobot kecil." }[em]]) +
      card("Membaca hasil saat ini", [p1, p2, p3, p4]) +
      card("Kaitannya dengan skor UTBK", ["Penjelasan yang sering beredar: soal yang dijawab benar oleh sedikit peserta berbobot lebih besar. Pada IRT standar, gambarannya lebih tepat seperti berikut.",
        "<strong>Bobot satu jawaban benar</strong> berasal dari discrimination (a), bukan dari tingkat kesulitan. Pada Rasch dan 2PL, soal sulit dan soal mudah dengan a yang sama berbobot persis sama. Pada 3PL, tingkat kesulitan memang ikut berperan, tetapi arahnya berlawanan dengan anggapan populer: untuk a yang sama, jawaban benar pada soal yang lebih sulit berbobot lebih kecil karena lebih mungkin hasil menebak. Lihat tab Bobot jawaban.",
        "<strong>Tingkat kesulitan bekerja di tingkat paket.</strong> Dengan jumlah benar yang sama, paket yang lebih sulit menghasilkan skor lebih tinggi. Selama parameter semua paket berada pada skala yang sama, cara ini membuat skor dari paket soal yang berbeda dapat dibandingkan." + eqTxt,
        "<strong>Tidak ada pengurangan untuk jawaban salah.</strong> Mengubah satu jawaban dari salah menjadi benar tidak pernah menurunkan estimasi θ pada model ini, sehingga menjawab semua soal tidak pernah merugikan.",
        "<strong>Skor tidak bisa dihitung sendiri dari jumlah benar</strong>, karena bergantung pada parameter soal yang diestimasi dari respons seluruh peserta dan pada pola jawaban.",
        "Model, parameter soal, metode estimasi, dan transformasi skala UTBK tidak dipublikasikan secara rinci. Modul ini menjelaskan mekanismenya, bukan menghitung ulang skor resmi."]) +
      insight("Coba ini:", "mulai dengan 3PL: A benar di 10 soal termudah, B di 10 soal tersulit. Lalu ganti model ke Rasch dan lihat selisihnya hilang. Pilih 2PL dan pindahkan beberapa jawaban benar B ke soal ber-a tinggi (lihat tab Ringkasan soal). Terakhir buka tab Paket soal berbeda dan geser Δb."));
    syntaxPanel("skor_syntax", skorCode(cfg, xA, xB, n), "irt_scoring_lab.R");
  }
  function skorCode(cfg, xA, xB, n) {
    var vec = function (x) { var parts = []; for (var i = 0; i < x.length; i += 20) parts.push(x.slice(i, i + 20).join(", ")); return "c(" + parts.join(",\n        ") + ")"; };
    var est = cfg.method === "EAP" ? "eap" : "mle", db = f(cfg.db, 1);
    return "# Psychometrics Learning Lab: IRT Scoring Lab\n# Model " + cfg.model + ", estimasi " + cfg.method + ", skor = " + cfg.mean + " + " + cfg.sd + " * theta\n# Hanya base R. Seed dan urutan bilangan acak sama dengan simulasi di layar.\n\n" +
      "set.seed(" + cfg.seed + ")\nn <- " + n + "; model <- \"" + cfg.model + "\"; guess <- " + f(cfg.c, 2) + "\n" +
      "p3 <- function(theta, a, b, c) c + (1 - c) * plogis(a * (theta - b))\nscale_score <- function(theta) " + cfg.mean + " + " + cfg.sd + " * theta\n\n" +
      "# --- bank 40 soal; tes memakai n soal pertama, diurutkan dari termudah ---\n" +
      "a_bank <- round(runif(40, 0.5, 2), 2)\nb_bank <- pmin(pmax(round(rnorm(40), 2), -2.5), 2.5)\nidx    <- order(b_bank[1:n])\n" +
      "items  <- data.frame(bank = idx,\n                     a = if (model == \"Rasch\") 1 else a_bank[idx],\n                     b = b_bank[idx],\n                     c = if (model == \"3PL\") guess else 0)\nitems\n\n" +
      "# --- pola jawaban (1 = benar), urutannya sama dengan baris items ---\nxA <- " + vec(xA) + "\nxB <- " + vec(xB) + "\n\n" +
      "# --- EAP: prior N(0, 1) pada 161 titik kuadratur di [-4, 4] ---\n" +
      "q     <- seq(-4, 4, length.out = 161)\nprior <- dnorm(q)\nPq    <- sapply(seq_len(n), function(j) p3(q, items$a[j], items$b[j], items$c[j]))\n" +
      "eap <- function(x) {\n  ll <- as.vector(log(Pq) %*% x + log(1 - Pq) %*% (1 - x))\n  w  <- exp(ll - max(ll)) * prior\n  m  <- sum(q * w) / sum(w)\n  c(theta = m, se = sqrt(sum((q - m)^2 * w) / sum(w)))\n}\n\n" +
      "# --- MLE: grid 0.01, lalu optimize. Maksimum di tepi berarti theta tak berhingga ---\n" +
      "grid <- seq(-4, 4, by = 0.01)\nPg   <- sapply(seq_len(n), function(j) p3(grid, items$a[j], items$b[j], items$c[j]))\n" +
      "mle <- function(x) {\n  ll <- as.vector(log(Pg) %*% x + log(1 - Pg) %*% (1 - x))\n  k  <- which.max(ll)\n  if (k == 1 || k == length(grid)) return(c(theta = grid[k], se = NA))\n" +
      "  f  <- function(t) { P <- p3(t, items$a, items$b, items$c); sum(x * log(P) + (1 - x) * log(1 - P)) }\n" +
      "  th <- optimize(f, grid[k] + c(-0.01, 0.01), maximum = TRUE, tol = 1e-10)$maximum\n" +
      "  L  <- plogis(items$a * (th - items$b)); P <- p3(th, items$a, items$b, items$c)\n" +
      "  c(theta = th, se = 1 / sqrt(sum((items$a * (1 - items$c) * L * (1 - L))^2 / (P * (1 - P)))))\n}\n\n" +
      "res <- rbind(A = " + est + "(xA), B = " + est + "(xB))\n" +
      "data.frame(benar = c(sum(xA), sum(xB)), theta = round(res[, 1], 3), se = round(res[, 2], 3),\n           skor = round(scale_score(res[, 1]), 1), row.names = c(\"A\", \"B\"))\n\n" +
      "# --- bobot satu jawaban benar pada persamaan skor: a * L(theta) / P(theta) ---\n" +
      "bobot <- function(t) { L <- plogis(items$a * (t - items$b)); items$a * L / p3(t, items$a, items$b, items$c) }\n" +
      "round(data.frame(items[, c(\"a\", \"b\")], A = xA, B = xB,\n                 bobot_A = bobot(res[\"A\", 1]), bobot_B = bobot(res[\"B\", 1])), 3)\n\n" +
      "# --- " + cfg.N + " peserta simulasi (melanjutkan aliran acak setelah bank soal) ---\n" +
      "N     <- " + cfg.N + "\ntheta <- rnorm(N)\nP     <- sapply(seq_len(n), function(j) p3(theta, items$a[j], items$b[j], items$c[j]))\n" +
      "X     <- sapply(seq_len(n), function(j) rbinom(N, 1, P[, j]))\nraw   <- rowSums(X)\nest   <- t(apply(X, 1, " + est + "))\nskor  <- scale_score(est[, \"theta\"])\n" +
      "round(colMeans(X), 3)   # proporsi benar tiap soal\n\n" +
      "# rentang skor untuk tiap jumlah benar\nt(sapply(split(skor, raw), function(s)\n  round(c(n = length(s), min = min(s), median = median(s), max = max(s), rentang = max(s) - min(s)), 1)))\n" +
      "plot(raw + runif(N, -.22, .22), skor, pch = 16, col = rgb(0, 0, 0, .25),\n     xlab = \"Jumlah benar\", ylab = \"Skor\")\n\n" +
      "# --- konversi jumlah benar -> skor untuk dua paket (summed-score EAP, Lord-Wingersky) ---\n" +
      "lw <- function(Pq) {\n  L <- matrix(1, nrow(Pq), 1)\n  for (j in seq_len(ncol(Pq))) L <- cbind(L * (1 - Pq[, j]), 0) + cbind(0, L * Pq[, j])\n  L   # kolom r + 1 = P(jumlah benar = r | q)\n}\n" +
      "sum_eap <- function(it) {\n  Pq <- sapply(seq_len(nrow(it)), function(j) p3(q, it$a[j], it$b[j], it$c[j]))\n  apply(lw(Pq), 2, function(l) { w <- l * prior; sum(q * w) / sum(w) })\n}\n" +
      "items2 <- transform(items, b = b + " + db + ")   # paket 2: semua soal digeser " + db + "\n" +
      "data.frame(benar = 0:n, paket1 = round(scale_score(sum_eap(items)), 1),\n           paket2 = round(scale_score(sum_eap(items2)), 1))\n";
  }

  /* ============================================================
   *                       RELIABILITY EXPLORER
   * ============================================================ */
  function relCfg() { return { n: num("rel_n"), k: num("rel_k"), loading: num("rel_loading"), reverse: num("rel_reverse"), bad: num("rel_bad"), seed: num("rel_seed") }; }
  function runRel() {
    var c = relCfg(), s = E.simulateLikert(c.n, c.k, c.loading, c.reverse, c.bad, c.seed), z = E.reliabilitySummary(s);
    var cv = E.alphaLengthCurve(s.cols, 120, c.seed), gap = z.omega - z.alpha;
    html("rel_metrics", metric("Cronbach alpha", f(z.alpha), isFinite(z.ci[0]) ? "95% CI [" + f(z.ci[0]) + ", " + f(z.ci[1]) + "]" : "") +
      metric("McDonald omega", f(z.omega), isFinite(gap) ? "selisih dari alpha " + fs(gap) : "") + metric("Mean inter-item r", f(z.mean_r)) +
      metric("Mean corrected item-total", f(z.mean_rit)) + metric("SEM (dari alpha)", f(z.sem, 2), "satuan skor total") + metric("SB bila digandakan", f(z.sb_double), "prediksi Spearman-Brown"));
    var obs = E.standardize(z.total), lm = E.lmFit(s.trait, obs), tr = [Math.min.apply(null, s.trait), Math.max.apply(null, s.trait)];
    Charts.draw($("rel_true_obs"), { title: "Trait dan skor teramati", height: 380, filename: "reliability_trait_vs_skor", xLabel: "Latent true score (terstandar)", yLabel: "Skor total teramati (terstandar)",
      layers: [{ type: "points", points: s.trait.map(function (t, i) { return [t, obs[i]]; }), color: "c1", size: 2.6, opacity: 0.4 },
        { type: "line", points: tr.map(function (t) { return [t, lm.intercept + lm.slope * t]; }), color: "c2", width: 2.4 }] });
    setDl("rel_dl", [dlButton("Data respons (CSV)", function () { var d = colsCSV(s.names, s.cols); downloadCSV(d.rows, d.cols, "reliability_responses.csv"); }),
      dlButton("Analisis item (CSV)", function () { downloadCSV(z.items, [{ key: "item" }, { key: "mean" }, { key: "sd" }, { key: "corrected_item_total" }, { key: "alpha_if_deleted" }], "reliability_item_analysis.csv"); })]);
    Tables.render($("rel_items"), { title: "Analisis item", rows: z.items, filename: "reliability_item_analysis", pageSize: 15,
      rowClass: function (r) { return r.corrected_item_total < 0.2 ? "hl" : ""; },
      columns: [{ key: "item", label: "Item" }, { key: "mean", label: "Mean", num: true, digits: 3 }, { key: "sd", label: "SD", num: true, digits: 3 },
        { key: "corrected_item_total", label: "Corrected item-total", num: true, digits: 3 }, { key: "alpha_if_deleted", label: "Alpha if deleted", num: true, digits: 3 }] });
    if (cv) {
      Charts.draw($("rel_curve"), { title: "Pengaruh panjang tes terhadap reliability", subtitle: "Pita = rentang 10–90% dari 120 permutasi urutan item.", height: 390, filename: "reliability_panjang_tes",
        xLabel: "Jumlah item yang disertakan", yLabel: "Cronbach's alpha", x: { integer: true, domain: [2, c.k], nice: false }, y: { max: 1 },
        legend: [{ label: "Urutan acak (rerata)", color: "c1" }, { label: "Urutan kolom apa adanya", color: "c2", dash: "7 4" }],
        layers: [{ type: "area", points: cv.map(function (r) { return [r.items, r.lo, r.hi]; }), color: "c1", opacity: 0.14 }, { type: "hline", y: 0, color: "grid", width: 1.2 },
          { type: "line", points: cv.map(function (r) { return [r.items, r.alpha_random]; }), color: "c1", width: 2.4 },
          { type: "line", points: cv.map(function (r) { return [r.items, r.alpha_ordered]; }), color: "c2", dash: "7 4", width: 2.4 }] });
      var mono = cv.every(function (r, i) { return i === 0 || r.alpha_random > cv[i - 1].alpha_random; });
      var mgap = Math.max.apply(null, cv.map(function (r) { return Math.abs(r.alpha_random - r.alpha_ordered); }));
      html("rel_curve_note", note("Kurva acak " + (mono ? "" : "tidak ") + "naik monoton; selisih terbesar dari kurva urutan kolom = " + f(mgap),
        "Garis biru menjawab pertanyaan yang sebenarnya ingin diajukan tab ini: apa efek menambah item dengan kualitas seperti ini? Garis merah menambahkan item persis sesuai urutan kolom simulasi. Karena reverse item diletakkan di kolom awal sementara item lemah di kolom akhir, garis itu lebih menggambarkan komposisi item daripada panjang tes." +
        (s.reverseIdx.length ? " Pada setelan sekarang ada " + s.reverseIdx.length + " reverse item yang belum direcode, sehingga jurangnya terlihat jelas." : " Setel beberapa reverse item tanpa recoding untuk melihat kedua garis terpisah jauh."),
        "alpha dihitung untuk 2..k item, dirata-ratakan dari 120 urutan acak"));
    }
    var quality = isFinite(z.alpha) && z.alpha >= 0.8 ? "cukup tinggi dalam simulasi ini" : isFinite(z.alpha) && z.alpha >= 0.6 ? "sedang dalam simulasi ini" : "relatif rendah dalam simulasi ini";
    html("rel_interpret", card("Reliability", ["Reliability menunjukkan konsistensi dan presisi skor. Reliability yang lebih tinggi umumnya menunjukkan proporsi measurement error yang lebih kecil, tetapi reliability bukan validity: skala dapat menghasilkan skor yang konsisten dan tetap tidak merepresentasikan construct yang dimaksud.",
      "Alpha mengasumsikan seluruh item memberi kontribusi setara terhadap true score. Omega dihitung dari factor loading, sehingga tidak menuntut asumsi itu. Ketika asumsi alpha terpenuhi, keduanya berdekatan; ketika tidak, jaraknya melebar."]) +
      card("Membaca hasil saat ini", [
        "Alpha = " + f(z.alpha) + " (" + quality + ")" + (isFinite(z.ci[0]) ? " dengan 95% CI [" + f(z.ci[0]) + ", " + f(z.ci[1]) + "]" : "") + ", omega = " + f(z.omega) + ", mean inter-item r = " + f(z.mean_r) + ", dan mean corrected item-total = " + f(z.mean_rit) + ".",
        isFinite(gap) && Math.abs(gap) >= 0.05 ? "<strong>Omega " + (gap > 0 ? "melampaui" : "berada di bawah") + " alpha sebesar " + f(Math.abs(gap)) + ".</strong> Jarak sebesar ini menandakan item tidak memberi kontribusi setara. Periksa tab Analisis item untuk melihat item mana penyebabnya." : "Alpha dan omega berdekatan, yang konsisten dengan item yang kontribusinya relatif setara.",
        "SEM berbasis alpha = " + f(z.sem, 2) + " dalam satuan skor total; prediksi Spearman-Brown bila panjang tes digandakan = " + f(z.sb_double) + ".",
        s.reverseIdx.length ? "Simulasi memasukkan " + s.reverseIdx.length + " reverse item yang sengaja belum direcode. Item tersebut dapat memiliki corrected item-total correlation negatif dan menurunkan alpha maupun omega." : null,
        s.badIdx.length ? "Sebanyak " + s.badIdx.length + " item dibuat lemah hubungannya dengan trait. Bandingkan corrected item-total correlation dan alpha if deleted item-item tersebut dengan item lain." : null,
        "Jangan memakai satu cutoff alpha secara mekanis. Interpretasi perlu mempertimbangkan tujuan pengukuran, keluasan construct, panjang tes, dan bukti isi."]) +
      insight("Coba ini:", "mulai dengan 8 item dan hubungan .60, lalu naikkan menjadi 24 item tanpa mengubah hubungannya. Setelah itu kembalikan ke 12 item dan tambahkan reverse item tanpa recoding. Bandingkan alpha, omega, dan jarak antara keduanya."));
    syntaxPanel("rel_syntax", relCode(c), "reliability_explorer.R");
  }
  function relCode(c) {
    return "# Psychometrics Learning Lab: Reliability Explorer\nlibrary(lavaan)\nset.seed(" + c.seed + ")\n\nn <- " + c.n + "; k <- " + c.k + "; loading <- " + f(c.loading, 2) +
      "\nreverse_n <- " + c.reverse + "   # item yang arahnya dibalik dan sengaja TIDAK direcode\nbad_n     <- " + c.bad + "   # item dengan hubungan lemah terhadap trait\n\n" +
      "trait    <- rnorm(n)\nloadings <- rep(loading, k)\nif (bad_n > 0) loadings[(k - bad_n + 1):k] <- runif(bad_n, .05, .25)\n\n" +
      "dat <- sapply(seq_len(k), function(j) {\n  y <- loadings[j] * trait + sqrt(max(1 - loadings[j]^2, .05)) * rnorm(n)\n  as.integer(cut(y, breaks = c(-Inf, -.85, -.20, .35, 1.05, Inf), labels = 1:5))\n})\n" +
      'colnames(dat) <- sprintf("Item_%02d", seq_len(k))\ndat <- as.data.frame(dat)\nif (reverse_n > 0) dat[, 1:reverse_n] <- 6 - dat[, 1:reverse_n]\n\n' +
      "# --- Cronbach alpha ---\ncronbach_alpha <- function(x) {\n  k <- ncol(x)\n  k / (k - 1) * (1 - sum(sapply(x, var)) / var(rowSums(x)))\n}\nalpha <- cronbach_alpha(dat); alpha\n\n" +
      "# --- interval Feldt untuk alpha ---\ndf1 <- n - 1; df2 <- (n - 1) * (ncol(dat) - 1)\nc(lo = 1 - (1 - alpha) * qf(.975, df1, df2),\n  hi = 1 - (1 - alpha) * qf(.025, df1, df2))\n\n" +
      '# --- McDonald omega dari CFA satu faktor ---\nmod <- paste0("F =~ ", paste(names(dat), collapse = " + "))\nfit <- cfa(mod, data = dat, std.lv = TRUE)\nest <- parameterEstimates(fit)\nlam <- est$est[est$op == "=~"]\nth  <- est$est[est$op == "~~" & est$lhs == est$rhs & est$lhs %in% names(dat)]\nsum(lam)^2 / (sum(lam)^2 + sum(th))\n\n' +
      "# --- kurva panjang tes: item ditambah dalam urutan ACAK ---\n# Menambahkan item sesuai urutan kolom akan menggambarkan komposisi item,\n# bukan efek panjang tes, karena reverse item ada di kolom awal.\nset.seed(" + c.seed + ")\nks    <- 2:ncol(dat)\nperms <- replicate(120, {\n  ord <- sample(ncol(dat))\n  sapply(ks, function(j) cronbach_alpha(dat[, ord[seq_len(j)], drop = FALSE]))\n})\ndata.frame(items = ks, alpha = round(rowMeans(perms), 3))\n";
  }

  /* ============================================================
   *                       FACTOR ANALYSIS LAB
   * ============================================================ */
  function faCfg() { return { n: num("fa_n"), nf: num("fa_nf"), ipf: num("fa_ipf"), loading: num("fa_loading"), cross: num("fa_cross"), fr: num("fa_fr"), seed: num("fa_seed") }; }
  function runFA() {
    var c = faCfg(), z = E.faSolution(c), retain = E.parallelRetain(z.obs, z.rnd), p = z.sim.cols.length;
    var meanComm = z.fit ? E.mean(z.fit.uniquenesses.map(function (u) { return 1 - u; })) : NaN;
    html("fa_metrics", metric("Faktor disimulasikan", c.nf) + metric("Saran parallel analysis", retain) + metric("Jumlah item", p) +
      metric("Rerata communality (hasil)", f(meanComm)) + metric("Rerata communality (bangkitan)", f(E.mean(z.sim.communality))) + metric("Rotasi", z.rotation === "promax" ? "Promax" : "Tanpa rotasi", z.rotation === "promax" ? "oblique" : null));
    var k = z.obs.map(function (_, i) { return i + 1; });
    var A = k.map(function (i) { return [i, z.obs[i - 1]]; }), B = k.map(function (i) { return [i, z.rnd[i - 1]]; });
    Charts.draw($("fa_scree"), { title: "Scree plot dan parallel analysis", subtitle: "Faktor dipertahankan selama eigenvalue data masih di atas garis data acak.", height: 390, filename: "fa_scree_parallel",
      xLabel: "Nomor komponen / faktor", yLabel: "Eigenvalue", x: { integer: true, domain: [1, p], nice: false }, y: { zero: true },
      legend: [{ label: "Data simulasi", color: "c1", shape: "circle" }, { label: "Data acak, persentil 95", color: "c2", dash: "7 4", shape: "triangle" }],
      layers: [{ type: "line", points: A, color: "c1", width: 2.4 }, { type: "points", points: A, color: "c1", size: 3.6 },
        { type: "line", points: B, color: "c2", dash: "7 4", width: 2.4 }, { type: "points", points: B, color: "c2", shape: "triangle", size: 4 }] });
    var rows = z.sim.names.map(function (nm, i) {
      var r = { Item: nm };
      for (var q = 0; q < c.nf; q++) r["Bangkitan_F" + (q + 1)] = z.sim.lambda[i][q];
      if (z.fit) for (q = 0; q < c.nf; q++) r["Factor" + (q + 1)] = z.fit.loadings[i][q];
      return r;
    });
    var lcols = [{ key: "Item", label: "Item" }];
    for (var q = 0; q < c.nf; q++) lcols.push({ key: "Bangkitan_F" + (q + 1), label: "Bangkitan F" + (q + 1), csvLabel: "Bangkitan_F" + (q + 1), num: true, digits: 3 });
    if (z.fit) for (q = 0; q < c.nf; q++) lcols.push({ key: "Factor" + (q + 1), label: "Factor" + (q + 1), num: true, digits: 3 });
    Tables.render($("fa_loadings"), { title: "Factor loadings: bangkitan dan hasil ekstraksi", rows: rows, columns: lcols, filename: "factor_loadings", pageSize: 40 });
    html("fa_loading_note", !z.fit ? '<div class="status bad"><strong>Ekstraksi tidak menemukan solusi.</strong> ' + esc(z.error || "Coba ubah jumlah faktor atau jumlah item per faktor.") + "</div>" :
      note("Varians tiap item pada data bangkitan = " + f(E.mean(z.sim.implied_var)),
        "Kolom Bangkitan adalah loading yang dipakai membangkitkan data; kolom Factor adalah hasil ekstraksi. Keduanya tidak harus sama persis. Rotasi oblique memulihkan pola, bukan angka: makin besar cross-loading dan korelasi antar-faktor, makin jauh pattern matrix hasil rotasi dari matriks pembangkitnya. Yang penting dinilai adalah apakah setiap item tetap memiliki satu loading dominan pada faktor yang benar. Urutan dan tanda faktor hasil ekstraksi juga bebas: Factor1 dapat saja memulihkan F2 bangkitan." +
        (z.sim.rescaled ? " Catatan: pada setelan ini loading pembangkit diskalakan sedikit agar communality tidak melewati .90 dan varians item tetap 1." : ""),
        "communality = diag(Lambda %*% Phi %*% t(Lambda)); uniqueness = 1 - communality"));
    if (z.fit) {
      var items = z.sim.names.slice();
      Charts.draw($("fa_communal"), { title: "Varians item yang dijelaskan common factors", height: Math.max(320, 26 * p + 120), filename: "fa_communality",
        xLabel: "Communality", x: { domain: [0, 1], nice: false, ticks: [0, 0.2, 0.4, 0.6, 0.8, 1] }, y: { type: "band", domain: items.slice().reverse(), pad: 0.2 },
        legend: [{ label: "Bangkitan", color: "c3", shape: "box" }, { label: "Hasil ekstraksi", color: "c1", shape: "box" }],
        layers: [{ type: "bars", horizontal: true, color: "c3", offset: -0.25, widthFrac: 0.48, bars: items.map(function (nm, i) { return [nm, z.sim.communality[i]]; }) },
          { type: "bars", horizontal: true, color: "c1", offset: 0.25, widthFrac: 0.48, bars: items.map(function (nm, i) { return [nm, 1 - z.fit.uniquenesses[i]]; }) }] });
    } else Charts.draw($("fa_communal"), { empty: "Tidak ada solusi ekstraksi." });
    setDl("fa_dl", [dlButton("Data simulasi (CSV)", function () { var d = colsCSV(z.sim.names, z.sim.cols); downloadCSV(d.rows, d.cols, "factor_analysis_data.csv"); }),
      dlButton("Tabel loading (CSV)", function () { downloadCSV(rows, lcols.map(function (x) { return { key: x.key, label: x.csvLabel || x.label }; }), "factor_loadings.csv"); })]);
    html("fa_interpret", card("Factor analysis", ["Factor analysis mencoba menjelaskan korelasi antar-item menggunakan satu atau beberapa latent factor. Item yang mengukur faktor yang sama diharapkan memiliki pola loading yang serupa.",
      "Tujuan simulasi ini bukan mengejar satu angka fit, melainkan melihat bagaimana primary loading, cross-loading, korelasi antar-faktor, dan jumlah indicator memengaruhi kejelasan struktur."]) +
      card("Membaca hasil saat ini", ["Data dibangkitkan dari " + c.nf + " faktor dengan primary loading " + f(c.loading, 2) + ", cross-loading " + f(c.cross, 2) + ", dan korelasi antar-faktor " + f(c.fr, 2) + ".",
        "Parallel analysis menyarankan " + retain + " faktor. Bandingkan dengan " + c.nf + " faktor yang benar-benar dipakai membangkitkan data.",
        retain !== c.nf ? "<strong>Perhatikan selisihnya.</strong> Parallel analysis tidak selalu memulihkan jumlah faktor yang sebenarnya, terutama ketika loading rendah, cross-loading besar, faktor sangat berkorelasi, atau indicator per faktor sedikit. Ini bukan kegagalan metode, melainkan pengingat bahwa penentuan jumlah faktor selalu memerlukan pertimbangan isi." : null,
        "Pada tabel Factor loadings, simple structure terlihat lebih jelas ketika setiap item memiliki satu loading dominan dan cross-loading yang jauh lebih kecil.",
        "Communality menunjukkan proporsi varians item yang dijelaskan common factors. Nilai rendah berarti sebagian besar varians item belum dijelaskan struktur yang diekstraksi."]) +
      insight("Coba ini:", "gunakan dua faktor dengan primary loading .75 dan cross-loading 0. Setelah itu naikkan cross-loading ke .35, lalu turunkan primary loading ke .35. Perhatikan scree plot, saran parallel analysis, dan seberapa jauh loading hasil ekstraksi bergeser dari loading bangkitannya."));
    syntaxPanel("fa_syntax", faCode(c), "factor_analysis_lab.R");
  }
  function faCode(c) {
    return "# Psychometrics Learning Lab: Factor Analysis Lab\nset.seed(" + c.seed + ")\n\nn <- " + c.n + "; n_factors <- " + c.nf + "; items_per_factor <- " + c.ipf + "\nloading <- " + f(c.loading, 2) + "; cross_loading <- " + f(c.cross, 2) + "; factor_r <- " + f(c.fr, 2) + "\np <- n_factors * items_per_factor\n\n" +
      "# Matriks korelasi antar-faktor\nPhi <- matrix(factor_r, n_factors, n_factors); diag(Phi) <- 1\n\n# Pola loading\nLambda <- matrix(0, p, n_factors)\nfor (f in seq_len(n_factors)) {\n  idx <- ((f - 1) * items_per_factor + 1):(f * items_per_factor)\n  Lambda[idx, f] <- loading\n  if (n_factors > 1 && cross_loading > 0) {\n    other <- if (f == n_factors) 1 else f + 1\n    Lambda[idx, other] <- cross_loading\n  }\n}\n\n" +
      "# Communality untuk faktor yang BERKORELASI adalah diag(Lambda %*% Phi %*% t(Lambda)).\n# Memakai rowSums(Lambda^2) hanya benar bila faktor orthogonal; bila tidak,\n# varians item menjadi lebih besar dari 1 dan loading yang dipulihkan tidak\n# lagi sebanding dengan angka yang disetel.\ncommunality <- diag(Lambda %*% Phi %*% t(Lambda))\ntoo_big     <- communality > .90\nif (any(too_big)) {\n  Lambda[too_big, ] <- Lambda[too_big, , drop = FALSE] * sqrt(.90 / communality[too_big])\n  communality <- diag(Lambda %*% Phi %*% t(Lambda))\n}\nuniqueness <- 1 - communality\n\n" +
      'Fscores <- matrix(rnorm(n * n_factors), n, n_factors) %*% chol(Phi)\nE       <- matrix(rnorm(n * p), n, p) %*% diag(sqrt(uniqueness), p)\nX       <- as.data.frame(Fscores %*% t(Lambda) + E)\nnames(X) <- sprintf("Item_%02d", seq_len(p))\n\nround(apply(X, 2, var), 3)   # seharusnya mendekati 1\n\n' +
      "# --- Scree dan parallel analysis ---\nobs <- eigen(cor(X), symmetric = TRUE, only.values = TRUE)$values\nset.seed(" + (c.seed + 1) + ")\nrnd <- apply(replicate(80, {\n  z <- matrix(rnorm(n * p), n, p)\n  eigen(cor(z), symmetric = TRUE, only.values = TRUE)$values\n}), 1, quantile, .95)\ndata.frame(komponen = seq_along(obs), data = round(obs, 3), acak = round(rnd, 3))\n\n" +
      "# --- Ekstraksi ---\nfit <- factanal(X, factors = n_factors, rotation = " + (c.nf > 1 ? '"promax"' : '"none"') + ")\nprint(fit$loadings, cutoff = 0)\nround(1 - fit$uniquenesses, 3)   # communality hasil ekstraksi\n";
  }

  /* ============================================================
   *                          DIF EXPLORER
   * ============================================================ */
  var DIF = { key: null, sim: null };
  function difCfg() { return { n_per_group: num("dif_n"), n_anchor: num("dif_anchor"), a: num("dif_a"), b: num("dif_b"), delta_a: num("dif_da"), delta_b: num("dif_db"), focal_theta_mean: num("dif_mean"), seed: num("dif_seed") }; }
  function methodLabel(m) { return { rest: "rest score", total: "skor total", theta: "true theta" }[m] || m; }
  function runDIF() {
    var c = difCfg(), key = JSON.stringify(c);
    if (DIF.key !== key) { DIF.sim = E.simulateDIF(c); DIF.key = key; DIF.res = {}; }
    var z = DIF.sim, m = radio("dif_match") || "rest";
    if (!DIF.res[m]) DIF.res[m] = E.difResults(z, m, { center: true });
    var r = DIF.res[m], mh = r.mh, th = num("dif_theta");
    var pR = E.plogis(z.a_ref * (th - z.b_ref)), pF = E.plogis(z.a_focal * (th - z.b_focal));
    var mR = E.mean(z.studied.filter(function (_, i) { return z.group[i] === "Reference"; })), mF = E.mean(z.studied.filter(function (_, i) { return z.group[i] === "Focal"; }));
    html("dif_metrics", metric("P Reference", f(pR), "pada θ = " + f(th, 1)) + metric("P Focal", f(pF), "pada θ = " + f(th, 1)) + metric("Selisih Focal − Reference", fs(pF - pR)) +
      metric("Delta MH", mh ? fs(mh.delta_mh, 2) : "NA", mh ? mh.ets : "tidak dapat dihitung") + metric("p group (logistic)", fp(r.logistic.p_group), "matching: " + methodLabel(m)) +
      metric("p interaksi (logistic)", fp(r.logistic.p_inter), "komponen non-uniform") + metric("Selisih proporsi mentah", fs(mF - mR), "tanpa pencocokan kemampuan"));
    var grid = []; for (var g = 0; g <= 400; g++) grid.push(-4 + g * 0.02);
    var xAx = { domain: [-4, 4], nice: false, ticks: [-4, -3, -2, -1, 0, 1, 2, 3, 4] };
    Charts.draw($("dif_icc"), { title: "Kurva item menurut group", subtitle: "Kurva yang berhimpit berarti item berfungsi sama pada level θ yang sama.", height: 400, filename: "dif_kurva_item",
      xLabel: "θ", yLabel: "P(benar)", x: xAx, y: { domain: [0, 1], nice: false, ticks: [0, 0.2, 0.4, 0.6, 0.8, 1] },
      legend: [{ label: "Reference", color: "c1", shape: "circle" }, { label: "Focal", color: "c2", dash: "7 4", shape: "circle" }],
      layers: [{ type: "vline", x: th, color: "muted", dash: "2 4" }, { type: "line", points: grid.map(function (t) { return [t, E.plogis(z.a_ref * (t - z.b_ref))]; }), color: "c1", width: 2.4 },
        { type: "line", points: grid.map(function (t) { return [t, E.plogis(z.a_focal * (t - z.b_focal))]; }), color: "c2", dash: "7 4", width: 2.4 },
        { type: "points", points: [[th, pR, "Reference: " + f(pR)]], color: "c1", size: 5 }, { type: "points", points: [[th, pF, "Focal: " + f(pF)]], color: "c2", size: 5 }] });
    Charts.draw($("dif_gap"), { title: "Selisih probabilitas pada θ yang sama", subtitle: "Selisih yang arahnya konstan menunjukkan uniform DIF; yang berubah tanda menunjukkan komponen non-uniform.", height: 380, filename: "dif_selisih_probabilitas",
      xLabel: "θ", yLabel: "P(Focal) − P(Reference)", x: xAx,
      layers: [{ type: "hline", y: 0, color: "muted", dash: "6 4" }, { type: "vline", x: th, color: "muted", dash: "2 4" },
        { type: "line", points: grid.map(function (t) { return [t, E.plogis(z.a_focal * (t - z.b_focal)) - E.plogis(z.a_ref * (t - z.b_ref))]; }), color: "c1", width: 2.4 }] });
    // empiris per strata
    var st = E.difStrata(r.match, m, 8), agg = {};
    st.index.forEach(function (bi, i) {
      var k2 = bi + "|" + z.group[i];
      if (!agg[k2]) agg[k2] = { n: 0, s: 0 };
      agg[k2].n++; agg[k2].s += z.studied[i];
    });
    var ptsR = [], ptsF = [], used = {};
    st.labels.forEach(function (lab, bi) {
      ["Reference", "Focal"].forEach(function (gr) {
        var a = agg[bi + "|" + gr];
        if (a && a.n >= 5) { (gr === "Reference" ? ptsR : ptsF).push([lab, a.s / a.n, gr + " " + lab + ": " + f(a.s / a.n) + " (n = " + a.n + ")"]); used[lab] = true; }
      });
    });
    var labs = st.labels.filter(function (l) { return used[l]; });
    Charts.draw($("dif_empirical"), labs.length ? { title: "Proporsi benar pada tiap tingkat kemampuan", subtitle: "Hanya strata dengan minimal 5 peserta per group yang ditampilkan. Inilah bentuk data yang tersedia pada analisis nyata.",
      height: 400, filename: "dif_empiris", xLabel: "Strata " + methodLabel(m), yLabel: "Proporsi benar teramati", x: { type: "band", domain: labs, pad: 0 }, y: { domain: [0, 1], nice: false, ticks: [0, 0.2, 0.4, 0.6, 0.8, 1] },
      legend: [{ label: "Reference", color: "c1", shape: "circle" }, { label: "Focal", color: "c2", dash: "7 4", shape: "triangle" }],
      layers: [{ type: "line", points: ptsR, color: "c1", width: 2.2 }, { type: "points", points: ptsR, color: "c1", size: 4.2 },
        { type: "line", points: ptsF, color: "c2", dash: "7 4", width: 2.2 }, { type: "points", points: ptsF, color: "c2", shape: "triangle", size: 4.6 }] } : { empty: "Belum cukup data pada tiap strata." });
    setDl("dif_dl", [dlButton("Data respons (CSV)", function () {
      var names = ["group", "theta", "studied", "rest", "total"], rows = [];
      for (var i = 0; i < z.theta.length; i++) {
        var row = { group: z.group[i], theta: z.theta[i], studied: z.studied[i], rest: z.rest[i], total: z.total[i] };
        z.anchor.forEach(function (col, j) { row["anchor_" + (j < 9 ? "0" : "") + (j + 1)] = col[i]; });
        rows.push(row);
      }
      var cols = names.map(function (k) { return { key: k }; }).concat(z.anchor.map(function (_, j) { return { key: "anchor_" + (j < 9 ? "0" : "") + (j + 1) }; }));
      downloadCSV(rows, cols, "dif_responses.csv");
    })]);
    if (!mh) html("dif_detect", '<div class="status warn">Mantel-Haenszel tidak dapat dihitung: sebagian strata tidak memiliki variasi respons pada kedua group. Naikkan N per group atau kurangi jumlah strata.</div>');
    else html("dif_detect", '<div class="status ' + (/^A/.test(mh.ets) ? "ok" : /^B/.test(mh.ets) ? "warn" : "bad") + '"><strong>Klasifikasi ETS: ' + mh.ets + "</strong><br>Delta MH = " + fs(mh.delta_mh, 2) + ", alpha MH = " + f(mh.alpha_mh) + ", chi-square MH = " + f(mh.chisq, 2) + ", p " + (mh.p < 0.001 ? "< .001" : "= " + f(mh.p)) + ", dari " + mh.n_strata + " strata.<br>Matching memakai " + methodLabel(m) + ".</div>" +
      note("Membaca dua pendekatan berdampingan", "Regresi logistik menguji apakah group menambah penjelasan setelah kemampuan diperhitungkan (koefisien groupFocal, komponen uniform), dan apakah kemiringannya berbeda (koefisien interaksi, komponen non-uniform). Variabel matching dipusatkan pada reratanya (match_c), sehingga groupFocal dibaca sebagai selisih pada kemampuan rata-rata, bukan pada skor 0 yang hampir tidak pernah muncul. Mantel-Haenszel memberi ukuran besarnya efek: Delta MH negatif berarti item lebih menguntungkan Reference group. Klasifikasi A/B/C dipakai justru karena p-value ikut mengecil hanya karena N bertambah, sementara Delta MH tidak.",
        "Delta MH = -2.35 * ln(alpha MH); A jika |Delta MH| < 1 atau tidak signifikan, C jika >= 1.5 dan signifikan") +
      '<p class="small-note">Catatan: aturan ETS lengkap juga mensyaratkan Delta MH berbeda signifikan dari 1.0 untuk kategori C. Versi di sini memakai bentuk ringkas yang lazim dipakai pada bahan ajar.</p>');
    Tables.render($("dif_coef"), { title: "Koefisien regresi logistik", rows: r.logistic.table, filename: "dif_logistic", sortable: false,
      columns: [{ key: "term", label: "Term" }, { key: "estimate", label: "Estimate", num: true, digits: 3 }, { key: "se", label: "SE", num: true, digits: 3 },
        { key: "z", label: "z", num: true, digits: 3 }, { key: "p", label: "p", num: true, format: function (v) { return v < 0.001 ? v.toExponential(2) : v.toFixed(3); } }] });
    var cfg = z.cfg, type = Math.abs(cfg.delta_b) < 1e-8 && Math.abs(cfg.delta_a) < 1e-8 ? "tidak ada DIF yang sengaja dibangkitkan" : Math.abs(cfg.delta_a) < 1e-8 ? "uniform DIF" : Math.abs(cfg.delta_b) < 1e-8 ? "non-uniform DIF" : "kombinasi uniform dan non-uniform DIF";
    var comp = ["theta", "total", "rest"].map(function (mm) {
      if (!DIF.res[mm]) DIF.res[mm] = E.difResults(z, mm, { center: true });
      var rr = DIF.res[mm];
      return "<tr><td>" + methodLabel(mm) + "</td><td>" + fp(rr.logistic.p_group) + "</td><td>" + (rr.mh ? fs(rr.mh.delta_mh, 2) : "NA") + "</td><td>" + (rr.mh ? rr.mh.ets : "NA") + "</td></tr>";
    }).join("");
    html("dif_interpret", card("Differential Item Functioning", ["DIF terjadi ketika item berfungsi berbeda antar-group setelah peserta dibandingkan pada level kemampuan yang sama. Pertanyaannya bukan apakah rerata skor kedua group berbeda, melainkan apakah peluang menjawab benar tetap sama ketika kemampuannya disamakan.",
      "Reference dan Focal hanya label untuk dua group yang dibandingkan. Label Focal tidak menunjukkan bahwa group tersebut lebih rendah atau bermasalah."]) +
      card("Membaca konfigurasi saat ini", ["Simulasi membangkitkan " + type + ". Pada Reference a = " + f(z.a_ref, 2) + " dan b = " + f(z.b_ref, 2) + "; pada Focal a = " + f(z.a_focal, 2) + " dan b = " + f(z.b_focal, 2) + ".",
        "Pada θ = " + f(th, 2) + ", P(benar) Reference = " + f(pR) + " dan Focal = " + f(pF) + ", sehingga selisihnya " + fs(pF - pR) + ".",
        mh ? "Mantel-Haenszel dengan matching " + methodLabel(m) + " memberi Delta MH = " + fs(mh.delta_mh, 2) + ", yang masuk kategori " + mh.ets + "." : null,
        "Selisih proporsi benar tanpa pencocokan = " + fs(mF - mR) + ". Angka ini tidak boleh disamakan dengan DIF: ia dapat muncul hanya karena distribusi kemampuan kedua group berbeda.",
        Math.abs(cfg.focal_theta_mean) > 1e-8 ? "Pada simulasi ini mean θ Focal memang digeser " + fs(cfg.focal_theta_mean, 2) + ". Itu latent mean difference, bukan DIF." : null]) +
      '<div class="card"><h4>Pengaruh pilihan matching variable</h4><p>Data yang sama, tiga cara mencocokkan kemampuan:</p><table class="mini-table"><thead><tr><th>Metode</th><th>p group</th><th>Delta MH</th><th>ETS</th></tr></thead><tbody>' + comp + "</tbody></table>" +
      "<p><strong>Mengapa berbeda.</strong> True theta hanya tersedia dalam simulasi dan memberi hasil paling bersih. Skor total tersedia dalam analisis nyata, tetapi item yang sedang diperiksa ikut menyumbang ke skor itu, sehingga sebagian DIF tersembunyi ke dalam kriteria pencocokannya sendiri. Rest score membuang item tersebut dari skor pembanding. Itulah versi paling sederhana dari purification, dan biasanya paling mendekati true theta.</p></div>" +
      insight("Urutan belajar yang disarankan:", "(1) set Δb = 0 dan Δa = 0; (2) ubah hanya Δb untuk melihat uniform DIF; (3) kembalikan Δb ke 0 lalu ubah Δa untuk melihat non-uniform DIF; (4) kembalikan keduanya ke 0 lalu geser hanya mean kemampuan Focal. Perhatikan selisih proporsi mentah membesar sementara Delta MH tetap di kategori A."));
    syntaxPanel("dif_syntax", difCode(cfg, m), "dif_explorer.R");
  }
  function difCode(c, m) {
    return "# Psychometrics Learning Lab: DIF Explorer\nset.seed(" + c.seed + ")\n\nn_per_group <- " + c.n_per_group + "\nn_anchor    <- " + c.n_anchor + "\na <- " + f(c.a, 2) + "; b <- " + f(c.b, 2) + "                 # item yang dipelajari, Reference\na_focal <- " +
      f(E.clamp(c.a + c.delta_a, 0.2, 3.5), 2) + "; b_focal <- " + f(c.b + c.delta_b, 2) + "     # item yang sama, Focal\n\ntheta <- c(rnorm(n_per_group, 0, 1), rnorm(n_per_group, " + f(c.focal_theta_mean, 2) + ', 1))\ngroup <- factor(rep(c("Reference", "Focal"), each = n_per_group),\n                levels = c("Reference", "Focal"))\n\n' +
      "# Item jangkar: berfungsi identik pada kedua group\nanchor_b <- seq(-1.6, 1.6, length.out = n_anchor)\nanchor   <- sapply(anchor_b, function(bb) rbinom(length(theta), 1, plogis(theta - bb)))\n\n" +
      '# Item yang dipelajari\np_studied <- ifelse(group == "Reference",\n                    plogis(a * (theta - b)),\n                    plogis(a_focal * (theta - b_focal)))\nstudied <- rbinom(length(theta), 1, p_studied)\n\nrest  <- rowSums(anchor)          # skor tanpa item yang diuji (purified)\ntotal <- rest + studied\n\n' +
      "# --- Pilih matching variable ---\nmatch_var <- " + ({ theta: "theta   # hanya tersedia pada simulasi", total: "total   # termasuk item yang diuji" }[m] || "rest    # skor total tanpa item yang diuji") + "\n\n" +
      "# --- Regresi logistik ---\n# match_var dipusatkan agar koefisien groupFocal dibaca pada kemampuan rata-rata\n# (uniform DIF), bukan pada skor 0 yang hampir tidak pernah muncul.\nmatch_c <- match_var - mean(match_var)\nfit <- glm(studied ~ match_c * group, family = binomial())\nsummary(fit)$coefficients\n\n" +
      "# --- Mantel-Haenszel ---\nbr     <- unique(quantile(match_var, seq(0, 1, length.out = 11), type = 1))\nbr[1]  <- -Inf; br[length(br)] <- Inf\nstrata <- cut(match_var, breaks = br, include.lowest = TRUE)\n\n" +
      'num <- den <- sumA <- sumE <- sumV <- 0\nfor (s in levels(strata)) {\n  k <- strata == s\n  N <- sum(k); if (N < 2) next\n  nR <- sum(k & group == "Reference"); nF <- N - nR\n  n1 <- sum(studied[k] == 1);          n0 <- N - n1\n  if (nR == 0 || nF == 0 || n1 == 0 || n0 == 0) next\n  A <- sum(k & studied == 1 & group == "Reference"); B <- nR - A\n  C <- sum(k & studied == 1 & group == "Focal");     D <- nF - C\n  num  <- num + A * D / N\n  den  <- den + B * C / N\n  sumA <- sumA + A\n  sumE <- sumE + nR * n1 / N\n  sumV <- sumV + (nR * nF * n1 * n0) / (N^2 * (N - 1))\n}\n' +
      "alpha_mh <- num / den\ndelta_mh <- -2.35 * log(alpha_mh)          # negatif = menguntungkan Reference\nchisq_mh <- (abs(sumA - sumE) - 0.5)^2 / sumV\nc(alpha_MH = alpha_mh, Delta_MH = delta_mh,\n  chisq = chisq_mh, p = pchisq(chisq_mh, 1, lower.tail = FALSE))\n";
  }

  /* ============================================================
   *                          VALIDITY LAB
   * ============================================================ */
  function valCfg() { return { n: num("val_n"), rho_true: num("val_rho"), rel_x: num("val_relx"), rel_y: num("val_rely"), select_top_pct: num("val_select"), seed: num("val_seed") }; }
  function runVal() {
    var z = E.simulateValidity(valCfg()), c = z.cfg, restricted = c.select_top_pct < 100;
    html("val_metrics", metric("Korelasi sebenarnya", f(z.rho_true), "ρ antar true score") + metric("Batas atas r teramati", f(z.max_possible), "√(rel_x × rel_y)") +
      metric("r teramati (semua pelamar)", f(z.r_observed)) + metric("r setelah seleksi", f(z.r_selected), "n = " + z.n_selected + " dari " + c.n) +
      metric("Koreksi attenuation", f(z.r_disattenuated)) + metric("Koreksi range restriction", f(z.r_range_corrected)) + metric("Kedua koreksi", f(z.r_both_corrected)));
    var rel = []; for (var i = 0; i < 200; i++) rel.push(0.2 + i * 0.8 / 199);
    Charts.draw($("val_atten"), { title: "Attenuation: error pengukuran menekan korelasi", subtitle: "Garis putus-putus mendatar = korelasi sebenarnya. Titik = posisi setelan Anda sekarang.", height: 390, filename: "validity_attenuation",
      xLabel: "Reliability prediktor (X)", yLabel: "Korelasi teramati dengan kriteria", x: { domain: [0.2, 1], nice: false, ticks: [0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1] }, y: { domain: [0, 1], nice: false, ticks: [0, 0.2, 0.4, 0.6, 0.8, 1] },
      legend: [{ label: "Reliability kriteria tetap " + f(c.rel_y, 2), color: "c1" }, { label: "Kriteria sempurna (rel = 1)", color: "c2", dash: "7 4" }],
      layers: [{ type: "hline", y: z.rho_true, color: "muted", dash: "6 4" },
        { type: "line", points: rel.map(function (r) { return [r, z.rho_true * Math.sqrt(r * c.rel_y)]; }), color: "c1", width: 2.4 },
        { type: "line", points: rel.map(function (r) { return [r, z.rho_true * Math.sqrt(r)]; }), color: "c2", dash: "7 4", width: 2.4 },
        { type: "points", points: [[c.rel_x, z.rho_true * z.max_possible, "Setelan sekarang"]], color: "fg", size: 5.5 }] });
    html("val_atten_note", note("Dengan rel_x = " + f(c.rel_x, 2) + " dan rel_y = " + f(c.rel_y, 2) + ", korelasi teramati tidak dapat melebihi " + f(z.max_possible),
      "Korelasi sebenarnya " + f(z.rho_true, 2) + " muncul sebagai " + f(z.r_observed) + " pada data teramati. Inilah alasan reliability disebut membatasi validity: seberapa pun kuat hubungan yang sesungguhnya, error pengukuran pada kedua sisi menekan korelasi ke arah nol. Perhatikan juga bahwa menaikkan reliability prediktor memberi hasil yang makin kecil ketika kriteria tetap tidak reliabel; memperbaiki alat ukur kriteria sering lebih berdampak daripada terus memoles prediktor.",
      "r_xy teramati = rho * sqrt(rel_x * rel_y)"));
    var sel = [], nos = [];
    z.x.forEach(function (x, k) { (z.selected[k] ? sel : nos).push([x, z.y[k]]); });
    var xr = [Math.min.apply(null, z.x), Math.max.apply(null, z.x)], all = E.lmFit(z.x, z.y);
    var xsSel = z.x.filter(function (_, k) { return z.selected[k]; }), ysSel = z.y.filter(function (_, k) { return z.selected[k]; }), lmS = xsSel.length > 2 ? E.lmFit(xsSel, ysSel) : null;
    var sxr = [Math.min.apply(null, xsSel), Math.max.apply(null, xsSel)];
    var lineAll = { type: "line", points: xr.map(function (x) { return [x, all.intercept + all.slope * x]; }), color: "c1", dash: restricted ? "7 4" : null, width: 2.4 };
    if (restricted) {
      var ly = [{ type: "points", points: nos, color: "c6", size: 2.3, opacity: 0.35 }, { type: "points", points: sel, color: "c2", size: 2.3, opacity: 0.45 }, lineAll];
      if (lmS) ly.push({ type: "line", points: sxr.map(function (x) { return [x, lmS.intercept + lmS.slope * x]; }), color: "c2", width: 2.6 });
      Charts.draw($("val_scatter"), { title: "Range restriction: hanya " + c.select_top_pct + "% teratas yang terlihat kriterianya", subtitle: "Garis putus-putus = seluruh pelamar; garis solid = hanya yang diterima. Kemiringan yang lebih landai adalah range restriction.",
        height: 420, filename: "validity_range_restriction", xLabel: "Skor prediktor (X)", yLabel: "Skor kriteria (Y)", layers: ly,
        legend: [{ label: "Diterima", color: "c2", shape: "circle", line: false }, { label: "Tidak diterima", color: "c6", shape: "circle", line: false }, { label: "Garis semua pelamar", color: "c1", dash: "7 4" }, { label: "Garis yang diterima", color: "c2" }] });
    } else {
      Charts.draw($("val_scatter"), { title: "Belum ada seleksi: kriteria semua pelamar terlihat", subtitle: "Turunkan slider Persentase teratas yang diterima untuk melihat range restriction bekerja.",
        height: 420, filename: "validity_range_restriction", xLabel: "Skor prediktor (X)", yLabel: "Skor kriteria (Y)",
        layers: [{ type: "points", points: sel, color: "c1", size: 2.3, opacity: 0.4 }, lineAll],
        legend: [{ label: "Pelamar", color: "c1", shape: "circle", line: false }, { label: "Garis regresi", color: "c1" }] });
    }
    setDl("val_dl", [dlButton("Data simulasi (CSV)", function () {
      var rows = z.x.map(function (x, k) { return { true_x: z.true_x[k], true_y: z.true_y[k], x: x, y: z.y[k], selected: z.selected[k] ? "TRUE" : "FALSE" }; });
      downloadCSV(rows, ["true_x", "true_y", "x", "y", "selected"].map(function (k) { return { key: k }; }), "validity_data.csv");
    })]);
    var rows = [["Korelasi true score (ρ)", z.rho_true, "Hubungan sebenarnya antar konstruk; hanya diketahui karena ini simulasi"],
      ["Batas atas karena reliability", z.max_possible, "√(rel_x × rel_y): tidak mungkin dilampaui r teramati"],
      ["r teramati, semua pelamar", z.r_observed, "Yang akan Anda hitung bila seluruh pelamar diukur kriterianya"],
      ["r teramati, hanya yang diterima", z.r_selected, "Yang biasanya benar-benar tersedia pada studi validasi seleksi"],
      ["Dikoreksi attenuation", z.r_disattenuated, "r_obs / √(rel_x × rel_y)"],
      ["Dikoreksi range restriction", z.r_range_corrected, "Koreksi Thorndike Case II memakai rasio SD prediktor"],
      ["Dikoreksi keduanya", z.r_both_corrected, "Range restriction dikoreksi lebih dulu, baru attenuation"]].map(function (r) { return { Ukuran: r[0], Nilai: r[1], Keterangan: r[2] }; });
    Tables.render($("val_table"), { title: "Ringkasan koreksi", rows: rows, sortable: false, filename: "validity_ringkasan",
      columns: [{ key: "Ukuran", label: "Ukuran" }, { key: "Nilai", label: "Nilai", num: true, digits: 3 }, { key: "Keterangan", label: "Keterangan" }] });
    html("val_interpret", card("Reliability membatasi validity", ["Korelasi antara dua skor teramati tidak dapat melebihi akar dari hasil kali reliability keduanya. Karena itu, tes dengan reliability rendah tidak akan menunjukkan hubungan yang kuat dengan kriteria apa pun, bukan karena hubungannya tidak ada, melainkan karena alat ukurnya terlalu berisik untuk memperlihatkannya.",
      "Konsekuensi praktisnya sering terbalik dari dugaan: ketika kriteria sendiri tidak reliabel, menyempurnakan prediktor memberi hasil yang makin sedikit. Memperbaiki pengukuran kriteria biasanya lebih berdampak."]) +
      card("Membaca simulasi saat ini", ["Korelasi sebenarnya " + f(z.rho_true, 2) + ", reliability prediktor " + f(c.rel_x, 2) + ", reliability kriteria " + f(c.rel_y, 2) + ". Batas atas r teramati = " + f(z.max_possible) + ", dan yang terhitung " + f(z.r_observed) + ".",
        "Koreksi attenuation mengembalikan estimasi ke " + f(z.r_disattenuated) + ", yang mendekati " + f(z.rho_true, 2) + " sebagaimana seharusnya.",
        restricted ? "Dengan seleksi " + c.select_top_pct + "% teratas, SD prediktor menyusut dari " + f(z.sd_full, 2) + " menjadi " + f(z.sd_selected, 2) + ", dan korelasi turun dari " + f(z.r_observed) + " ke " + f(z.r_selected) + ". Koreksi Thorndike mengembalikannya ke " + f(z.r_range_corrected) + ", lalu koreksi attenuation ke " + f(z.r_both_corrected) + "."
          : "Belum ada seleksi (100% pelamar dipakai). Turunkan slider seleksi untuk melihat range restriction bekerja. Ini persis situasi validasi tes seleksi, ketika kriteria hanya terlihat pada mereka yang diterima.",
        "<strong>Koreksi adalah estimasi, bukan pengukuran ulang.</strong> Keduanya bergantung pada asumsi: koreksi attenuation mengandaikan estimasi reliability yang tepat, dan koreksi Thorndike mengandaikan seleksi hanya terjadi pada prediktor serta hubungan yang linear dan homoscedastic. Laporkan nilai terkoreksi berdampingan dengan nilai aslinya, jangan menggantikannya."]) +
      insight("Coba ini:", "set korelasi sebenarnya .60 dan reliability prediktor .90. Turunkan reliability kriteria dari .90 ke .40 dan perhatikan batas atasnya runtuh. Setelah itu kembalikan keduanya ke .80 dan turunkan seleksi ke 20%. Bandingkan mana yang lebih merusak, error pengukuran atau range restriction."));
    syntaxPanel("val_syntax", valCode(c), "validity_lab.R");
  }
  function valCode(c) {
    return "# Psychometrics Learning Lab: Validity Lab\nset.seed(" + c.seed + ")\n\nn     <- " + c.n + "\nrho   <- " + f(c.rho_true, 2) + "    # korelasi antar TRUE score\nrel_x <- " + f(c.rel_x, 2) + "    # reliability prediktor\nrel_y <- " + f(c.rel_y, 2) + "    # reliability kriteria\n\n" +
      "# X = T + E dengan var(T) = rel dan var(E) = 1 - rel, sehingga var(X) = 1\nz1 <- rnorm(n)\nz2 <- rho * z1 + sqrt(1 - rho^2) * rnorm(n)\nx  <- z1 * sqrt(rel_x) + rnorm(n, 0, sqrt(1 - rel_x))\ny  <- z2 * sqrt(rel_y) + rnorm(n, 0, sqrt(1 - rel_y))\n\n" +
      "r_obs <- cor(x, y); r_obs\nsqrt(rel_x * rel_y)          # batas atas r teramati\nr_obs / sqrt(rel_x * rel_y)  # koreksi attenuation (Spearman)\n\n" +
      "# --- Range restriction: hanya " + c.select_top_pct + "% teratas yang diterima ---\ncutoff   <- quantile(x, 1 - " + f(c.select_top_pct / 100, 2) + ")\nselected <- x >= cutoff\nr_sel    <- cor(x[selected], y[selected]); r_sel\n\n" +
      "# Koreksi Thorndike Case II\nratio <- sd(x) / sd(x[selected])\nr_rr  <- (r_sel * ratio) / sqrt(1 - r_sel^2 + r_sel^2 * ratio^2)\nr_rr\n\nr_rr / sqrt(rel_x * rel_y)   # dikoreksi keduanya\n";
  }

  /* ============================================================
   *                       SCALE DEVELOPMENT
   * ============================================================ */
  function scCfg() { return { n: num("sc_n"), k: num("sc_k"), loading: num("sc_loading"), bad: num("sc_bad"), reverse: num("sc_reverse"), cut: num("sc_cut"), seed: num("sc_seed") }; }
  function runSC() {
    var c = scCfg(), s = E.simulateLikert(c.n, c.k, c.loading, c.reverse, c.bad, c.seed), ia = E.itemAnalysis(s.cols, s.names);
    ia.forEach(function (r) { r.flag = r.corrected_item_total < c.cut ? "Review" : "Keep"; });
    var steps = E.stepwiseReview(s, c.cut), t = steps.table, a0 = t[0].alpha, o0 = t[0].omega, a1 = t[t.length - 1].alpha, o1 = t[t.length - 1].omega;
    var flagged = ia.filter(function (r) { return r.flag === "Review"; }).length, removed = t.map(function (r) { return r.dibuang; }).filter(Boolean);
    html("sc_metrics", metric("Alpha sebelum", f(a0)) + metric("Alpha sesudah", f(a1)) + metric("Omega sebelum", f(o0)) + metric("Omega sesudah", f(o1)) +
      metric("Item ter-flag", flagged, "pada tinjauan awal") + metric("Item tersisa", steps.keep.length, "dari " + c.k + " item awal"));
    Tables.render($("sc_table"), { title: "Tabel keputusan (cutoff " + f(c.cut, 2) + ")", rows: ia, filename: "scale_development_decisions", pageSize: 20,
      rowClass: function (r) { return r.flag === "Review" ? "hl" : ""; },
      columns: [{ key: "item", label: "Item" }, { key: "mean", label: "Mean", num: true, digits: 2 }, { key: "sd", label: "SD", num: true, digits: 2 },
        { key: "corrected_item_total", label: "Corrected item-total", num: true, digits: 3 }, { key: "alpha_if_deleted", label: "Alpha if deleted", num: true, digits: 3 }, { key: "flag", label: "Keputusan" }] });
    setDl("sc_dl", [dlButton("Data respons (CSV)", function () { var d = colsCSV(s.names, s.cols); downloadCSV(d.rows, d.cols, "scale_development_responses.csv"); }),
      dlButton("Tabel keputusan (CSV)", function () { downloadCSV(ia, ["item", "mean", "sd", "corrected_item_total", "alpha_if_deleted", "flag"].map(function (k) { return { key: k }; }), "scale_development_decisions.csv"); })]);
    var box = $("sc_stepwise"); box.innerHTML = "";
    [["alpha", "Cronbach alpha", "c1"], ["omega", "McDonald omega", "c3"], ["sem", "SEM (skor total)", "c2"], ["n_item", "Jumlah item", "c4"]].forEach(function (spec) {
      var d = document.createElement("div"); box.appendChild(d);
      var pts = t.map(function (r) { return [r.langkah, r[spec[0]], "Langkah " + r.langkah + ": " + f(r[spec[0]], spec[0] === "n_item" ? 0 : 3) + (r.dibuang ? " (berikutnya buang " + r.dibuang + ")" : "")]; });
      var last = t.length - 1, tk = []; for (var q = 0; q <= last; q++) tk.push(q);
      Charts.draw(d, { title: spec[1], height: 260, filename: "scale_development_" + spec[0], xLabel: "Langkah penghapusan", x: { domain: [-0.25, last + 0.25], nice: false, ticks: tk },
        layers: [{ type: "line", points: pts, color: spec[2], width: 2.4 }, { type: "points", points: pts, color: "fg", size: 3.6 }] });
    });
    html("sc_step_note", note(removed.length + " item dibuang dalam " + (t.length - 1) + " langkah; alpha " + f(a0) + " → " + f(a1) + ", omega " + f(o0) + " → " + f(o1),
      (removed.length ? "Urutan pembuangan: " + removed.join(" → ") + ". " : "Tidak ada item yang di bawah cutoff, sehingga tidak ada yang dibuang. ") +
      "Penghapusan dilakukan satu per satu karena setiap pembuangan mengubah skor total, dan karena itu mengubah corrected item-total correlation seluruh item lain. Item yang tadinya aman bisa menjadi ter-flag, dan sebaliknya. Hal ini tidak terlihat bila semua item ter-flag dibuang sekaligus." +
      (steps.truncated ? " Proses dihentikan pada batas 12 langkah." : ""), "pada tiap langkah: buang item dengan corrected item-total terendah, lalu hitung ulang") +
      '<div class="status warn"><strong>Perhatikan naiknya SEM.</strong> Alpha bisa naik sementara SEM juga naik, karena skor total menjadi lebih pendek. Reliability yang lebih tinggi pada tes yang lebih pendek tidak otomatis berarti skor yang lebih presisi dalam satuan yang Anda pakai untuk mengambil keputusan.</div>');
    var keep = ia.filter(function (r) { return r.flag === "Keep"; }), rev = ia.filter(function (r) { return r.flag === "Review"; });
    var lbl = function (rows) { return rows.map(function (r) { return [r.corrected_item_total, r.alpha_if_deleted, r.item.replace("Item_", "")]; }); };
    var tip = function (rows) { return rows.map(function (r) { return [r.corrected_item_total, r.alpha_if_deleted, r.item + ": r = " + f(r.corrected_item_total) + ", alpha if deleted = " + f(r.alpha_if_deleted)]; }); };
    Charts.draw($("sc_diag"), { title: "Diagnostik item", subtitle: "Angka menandai nomor item yang perlu ditinjau; arahkan kursor ke titik lain untuk melihat nomornya. Garis putus-putus adalah cutoff.", height: 420, filename: "scale_development_diagnostik",
      xLabel: "Corrected item-total correlation", yLabel: "Alpha bila item dihapus",
      legend: [{ label: "Keep", color: "c1", shape: "circle", line: false }, { label: "Review", color: "c2", shape: "triangle", line: false }],
      layers: [{ type: "vline", x: c.cut, color: "c2", dash: "6 4", width: 1.8 }, { type: "points", points: tip(keep), color: "c1", size: 4.5, opacity: 0.8 },
        { type: "points", points: tip(rev), color: "c2", shape: "triangle", size: 5 }, { type: "labels", points: lbl(rev), color: "text" }] });
    html("sc_interpret", card("Scale development", ["Scale development adalah proses membangun sekumpulan item yang bersama-sama merepresentasikan target construct. Statistik item membantu menemukan potensi masalah, tetapi item yang menaikkan alpha belum tentu memberi representasi construct yang lebih baik.",
      "Karena itu aplikasi memakai kata Review, bukan Delete. Flag berarti item perlu diperiksa lebih lanjut, bukan langsung dibuang."]) +
      card("Membaca hasil saat ini", ["Dengan cutoff " + f(c.cut, 2) + ", " + flagged + " dari " + c.k + " item mendapat flag pada tinjauan awal, dan " + removed.length + " item benar-benar terbuang pada proses bertahap.",
        "Alpha bergerak dari " + f(a0) + " ke " + f(a1) + ", omega dari " + f(o0) + " ke " + f(o1) + ".",
        s.reverseIdx.length ? "Simulasi memuat " + s.reverseIdx.length + " reverse item yang belum direcode. Perhatikan apakah item itulah yang pertama terbuang. Bila ya, yang sebenarnya Anda temukan adalah kesalahan scoring, bukan item yang buruk." : null,
        "Corrected item-total correlation yang rendah dapat muncul karena item lemah, reverse scoring yang belum benar, wording ambigu, variance respons yang sempit, atau karena item merepresentasikan aspek construct yang berbeda namun tetap penting.",
        "Alpha if deleted menunjukkan konsekuensi statistik dari penghapusan, bukan kualitas isinya. Membuang semua item yang menurunkan alpha dapat mempersempit domain construct dan justru melemahkan bukti content validity."]) +
      card("Sebelum memutuskan membuang item", ["Periksa setidaknya: kesesuaian item dengan construct blueprint, scoring dan reverse coding, wording, distribusi respons, corrected item-total correlation, factor loading dan cross-loading bila tersedia, konten yang tumpang tindih, expert judgment, serta cakupan domain."]) +
      insight("Coba ini:", "gunakan 20 item dengan beberapa item lemah dan dua reverse item tanpa recoding. Catat urutan pembuangannya. Lalu set reverse item ke 0 dengan seed yang sama, dan perhatikan apakah diagnosisnya berubah hanya karena scoring diperbaiki."));
    syntaxPanel("sc_syntax", scCode(c), "scale_development.R");
  }
  function scCode(c) {
    return "# Psychometrics Learning Lab: Scale Development Lab\nset.seed(" + c.seed + ")\n\nn <- " + c.n + "; k <- " + c.k + "; loading <- " + f(c.loading, 2) + "\nreverse_n <- " + c.reverse + "; bad_n <- " + c.bad + "; cutoff <- " + f(c.cut, 2) + "\n\n" +
      "trait    <- rnorm(n)\nloadings <- rep(loading, k)\nif (bad_n > 0) loadings[(k - bad_n + 1):k] <- runif(bad_n, .05, .25)\ndat <- as.data.frame(sapply(seq_len(k), function(j) {\n  y <- loadings[j] * trait + sqrt(max(1 - loadings[j]^2, .05)) * rnorm(n)\n  as.integer(cut(y, breaks = c(-Inf, -.85, -.20, .35, 1.05, Inf), labels = 1:5))\n}))\n" +
      'names(dat) <- sprintf("Item_%02d", seq_len(k))\nif (reverse_n > 0) dat[, 1:reverse_n] <- 6 - dat[, 1:reverse_n]\n\ncronbach_alpha <- function(x) {\n  k <- ncol(x); k / (k - 1) * (1 - sum(sapply(x, var)) / var(rowSums(x)))\n}\n' +
      "item_stats <- function(x) {\n  total <- rowSums(x)\n  data.frame(\n    item = names(x),\n    rit  = sapply(names(x), function(j) cor(x[[j]], total - x[[j]])),\n    a_if_deleted = sapply(names(x), function(j) cronbach_alpha(x[, setdiff(names(x), j)]))\n  )\n}\nitem_stats(dat)\n\n" +
      '# --- Penghapusan BERTAHAP, bukan sekaligus ---\n# Setiap pembuangan mengubah skor total, sehingga corrected item-total\n# correlation seluruh item lain ikut berubah.\nkeep <- names(dat)\nrepeat {\n  st    <- item_stats(dat[, keep, drop = FALSE])\n  worst <- st$item[which.min(st$rit)]\n  if (min(st$rit) >= cutoff || length(keep) <= 3) break\n  cat(sprintf("buang %s (rit = %.3f), alpha sekarang %.3f\\n",\n              worst, min(st$rit), cronbach_alpha(dat[, keep, drop = FALSE])))\n  keep <- setdiff(keep, worst)\n}\nkeep\ncronbach_alpha(dat[, keep, drop = FALSE])\n';
  }

  /* ============================== sidebar ============================== */
  function sidebarFade() {
    qsa(".sidebar").forEach(function (sb) {
      var more = sb.scrollHeight - sb.clientHeight - sb.scrollTop > 6 && getComputedStyle(sb).overflowY === "auto";
      sb.classList.toggle("has-more", more);
    });
  }

  /* ============================== penjadwal ============================== */
  var RUNNERS = { irt: runIRT, skor: runSkor, rel: runRel, fa: runFA, dif: runDIF, val: runVal, sc: runSC }, timers = {};
  function run(p) {
    if (!RUNNERS[p]) return;
    dirty[p] = false;
    try { RUNNERS[p](); } catch (e) { console.error(e); toast("Terjadi kesalahan saat menghitung: " + e.message, "error", 8000); }
    setTimeout(sidebarFade, 30);
  }
  function schedule(p, delay) {
    if (current !== p) { dirty[p] = true; return; }
    clearTimeout(timers[p]);
    timers[p] = setTimeout(function () { run(p); }, delay === undefined ? 60 : delay);
  }

  /* ============================== tautan setelan ============================== */
  var SHARE = {
    irt: ["irt_theta", "irt_model", "irt_n_items", "irt_ncat", "irt_common_steps"],
    skor: ["skor_model", "skor_n", "skor_c", "skor_seed", "skor_method", "skor_mean", "skor_sd", "skor_N", "skor_db", "skor_k"],
    rel: ["rel_n", "rel_k", "rel_loading", "rel_reverse", "rel_bad", "rel_seed"],
    fa: ["fa_n", "fa_nf", "fa_ipf", "fa_loading", "fa_cross", "fa_fr", "fa_seed"],
    dif: ["dif_theta", "dif_a", "dif_b", "dif_db", "dif_da", "dif_mean", "dif_match", "dif_n", "dif_anchor", "dif_seed"],
    val: ["val_n", "val_rho", "val_relx", "val_rely", "val_select", "val_seed"],
    sc: ["sc_n", "sc_k", "sc_loading", "sc_bad", "sc_reverse", "sc_cut", "sc_seed"]
  };
  function getVal(id) { var e = $(id); if (!e) return null; if (e.classList.contains("seg")) return radio(id); return e.value; }
  function setVal(id, v) {
    var e = $(id); if (!e) return false;
    if (e.classList.contains("seg")) { var ok = false; qsa("input", e).forEach(function (x) { if (x.value === v) { x.checked = true; ok = true; } }); return ok; }
    if (e.tagName === "SELECT") { if (!qsa("option", e).some(function (o) { return o.value === v; })) return false; e.value = v; return true; }
    if (e.type === "range" || e.type === "number") { var x = parseFloat(v); if (!isFinite(x)) return false; e.value = String(x); if (e.type === "range") updateSlider(e); return true; }
    e.value = v; return true;
  }
  function shareModule(p) {
    var parts = ["modul=" + p];
    SHARE[p].forEach(function (id) { parts.push(id + "=" + encodeURIComponent(getVal(id))); });
    if (p === "irt") parts.push("irt_items=" + encodeURIComponent(IRT.items.slice(0, num("irt_n_items")).map(function (it) {
      return [it.a, it.b, it.c, it.d].join(",") + ":" + String(it.steps).replace(/[;:~]/g, ",");
    }).join("~")));
    if (p === "skor") { var nn = num("skor_n"); parts.push("skor_pa=" + skorPatCode("A", nn), "skor_pb=" + skorPatCode("B", nn)); }
    var url = location.origin + location.pathname + "?" + parts.join("&");
    try { history.replaceState(null, "", "?" + parts.join("&")); } catch (e) { /* abaikan */ }
    copyText(url, function (ok) { toast(ok ? "Tautan setelan disalin ke clipboard." : "Penyalinan otomatis tidak diizinkan. Salin dari bilah alamat browser.", ok ? "success" : "warning", 6000); });
  }
  function restore() {
    var q = {};
    location.search.replace(/^\?/, "").split("&").forEach(function (kv) {
      if (!kv) return;
      var i = kv.indexOf("=");
      q[decodeURIComponent(i < 0 ? kv : kv.slice(0, i))] = i < 0 ? "" : decodeURIComponent(kv.slice(i + 1).replace(/\+/g, " "));
    });
    var p = q.modul && SHARE[q.modul] ? q.modul : null, n = 0;
    if (!p) return null;
    SHARE[p].forEach(function (id) { if (q[id] !== undefined && setVal(id, q[id])) n++; });
    if (p === "irt" && q.irt_items) {
      q.irt_items.split("~").forEach(function (s, i) {
        if (i >= 20) return;
        var parts = s.split(":"), v = parts[0].split(",").map(Number);
        if (v.length === 4 && v.every(isFinite)) { IRT.items[i].a = v[0]; IRT.items[i].b = v[1]; IRT.items[i].c = v[2]; IRT.items[i].d = v[3]; }
        if (parts[1]) IRT.items[i].steps = parts[1];
      });
      n++;
    }
    if (p === "skor") { if (q.skor_pa && skorSetPat("A", q.skor_pa)) n++; if (q.skor_pb && skorSetPat("B", q.skor_pb)) n++; }
    if (n) toast("Setelan dipulihkan dari tautan (" + n + " parameter).", "success", 6000);
    return p;
  }

  /* ============================== inisialisasi ============================== */
  function init() {
    $("app_version").textContent = "· versi " + E.APP_VERSION;
    $("theme_btn").innerHTML = themeMode() === "dark" ? ICONS.sun : ICONS.moon;
    $("theme_btn").onclick = function () { setTheme(themeMode() === "dark" ? "light" : "dark"); };
    qsa("[data-icon]").forEach(function (e) { e.innerHTML = ICONS[e.getAttribute("data-icon")] || ""; });
    $("cat_lab_card").href = CAT_LAB_URL; $("irt_cat_link").href = CAT_LAB_URL;
    qsa("#nav button").forEach(function (b) { b.onclick = function () { showPage(b.getAttribute("data-page")); }; });
    qsa("[data-go]").forEach(function (b) { b.addEventListener("click", function (ev) { ev.preventDefault(); showPage(b.getAttribute("data-go")); }); });
    qsa("[data-tabs]").forEach(function (g) {
      var group = g.getAttribute("data-tabs");
      qsa("button", g).forEach(function (b) { b.onclick = function () { showTab(group, b.getAttribute("data-tab")); }; });
    });
    qsa("[data-share]").forEach(function (b) { b.onclick = function () { shareModule(b.getAttribute("data-share")); }; });
    qsa("[data-dice]").forEach(function (b) {
      b.onclick = function () { var id = b.getAttribute("data-dice"); $(id).value = 1 + Math.floor(Math.random() * 99999); schedule(id.split("_")[0]); };
    });
    qsa('input[type="range"]').forEach(updateSlider);
    document.addEventListener("input", function (ev) {
      var t = ev.target; if (!t.id) return;
      if (t.type === "range") updateSlider(t);
      var mod = t.id.split("_")[0];
      if (t.id === "irt_theta" || t.id === "dif_theta" || t.id === "skor_k") schedule(mod, 0);
    });
    document.addEventListener("change", function (ev) {
      var t = ev.target, id = t.id || (t.name || ""), mod = id.split("_")[0];
      if (!RUNNERS[mod]) return;
      if (/^irt_(a|b|c|d)\d+$/.test(id)) return;
      if (id === "irt_model" || id === "irt_n_items") { irtCondUI(); irtRenderEditor(); }
      if (id === "irt_ncat") {
        var def = E.formatSteps(E.defaultSteps(num("irt_ncat")));
        IRT.items.forEach(function (it) { it.steps = def; });
        $("irt_common_steps").value = def;
        irtRenderEditor();
      }
      schedule(mod, 40);
    });
    $("irt_apply_preset").onclick = function () {
      var items = irtPresetItems($("irt_preset").value);
      items.forEach(function (it, i) { Object.assign(IRT.items[i], it); });
      setVal("irt_n_items", String(items.length));
      irtRenderEditor(); schedule("irt", 0);
      toast("Contoh tes diterapkan: " + $("irt_preset").selectedOptions[0].textContent + ".", "success");
    };
    window.addEventListener("hashchange", function () { var h = location.hash.slice(1) || "home"; if (h !== current && PAGES.indexOf(h) >= 0) showPage(h, true); });
    qsa(".sidebar").forEach(function (sb) { sb.addEventListener("scroll", sidebarFade, { passive: true }); });
    window.addEventListener("resize", sidebarFade);
    document.addEventListener("toggle", function () { setTimeout(sidebarFade, 20); }, true);
    irtInitItems();
    skorBuildEditor();
    var fromLink = restore();
    irtCondUI(); irtRenderEditor();
    PAGES.forEach(function (p) { if (RUNNERS[p]) dirty[p] = true; });
    var start = fromLink || (location.hash ? location.hash.slice(1) : "home");
    showPage(start, !!fromLink);
  }

  window.PsyApp = { run: run, showPage: showPage };
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", init); else init();
})();
