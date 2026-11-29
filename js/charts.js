/* ============================================================
 * charts.js  -  Pustaka grafik SVG kecil tanpa dependensi.
 * Menggantikan ggplot2 pada versi Shiny. Setiap grafik dapat
 * diunduh sebagai PNG dan otomatis mengikuti light/dark mode.
 * ============================================================ */
(function (root) {
  "use strict";
  var NS = "http://www.w3.org/2000/svg";
  var FONT = 'system-ui, -apple-system, "Segoe UI", Roboto, Arial, sans-serif';
  var SIZE = { tick: 13, axis: 14, title: 16, subtitle: 13, legend: 13, label: 12.5 };
  var registry = [];

  function cssVar(name) {
    return getComputedStyle(document.documentElement).getPropertyValue(name).trim();
  }
  function col(c) {
    if (!c) return cssVar("--chart-fg");
    if (/^(c[1-8]|fg|muted|grid|text|bg|accent|heat-lo|heat-hi)$/.test(c)) {
      if (c === "accent") return cssVar("--accent");
      if (/^c[1-8]$/.test(c)) return cssVar("--" + c);
      return cssVar("--chart-" + c) || cssVar("--" + c);
    }
    return c;
  }
  function el(tag, attrs, parent) {
    var e = document.createElementNS(NS, tag);
    if (attrs) for (var k in attrs) if (attrs[k] !== undefined && attrs[k] !== null) e.setAttribute(k, attrs[k]);
    if (parent) parent.appendChild(e);
    return e;
  }
  function textWidth(s, size) { return String(s).length * size * 0.56; }
  function wrap(s, maxW, size) {
    var words = String(s).split(/\s+/), lines = [], cur = "";
    words.forEach(function (w) {
      var t = cur ? cur + " " + w : w;
      if (textWidth(t, size) > maxW && cur) { lines.push(cur); cur = w; } else cur = t;
    });
    if (cur) lines.push(cur);
    return lines;
  }

  /* ---------------- skala ---------------- */
  function niceStep(span, count) {
    var raw = span / Math.max(1, count), mag = Math.pow(10, Math.floor(Math.log10(raw))), r = raw / mag;
    var step = r >= 7.5 ? 10 : r >= 3.5 ? 5 : r >= 1.5 ? 2 : 1;
    return step * mag;
  }
  function linearScale(domain, range, opts) {
    opts = opts || {};
    var d0 = domain[0], d1 = domain[1];
    if (!(isFinite(d0) && isFinite(d1))) { d0 = 0; d1 = 1; }
    if (d0 === d1) { d0 -= 0.5; d1 += 0.5; }
    var count = opts.tickCount || 6;
    var step = opts.step || niceStep(d1 - d0, count);
    if (opts.integer && step < 1) step = 1;
    if (opts.nice !== false) { d0 = Math.floor(d0 / step + 1e-9) * step; d1 = Math.ceil(d1 / step - 1e-9) * step; }
    var ticks = [];
    if (opts.ticks) ticks = opts.ticks.slice();
    else for (var t = Math.ceil(d0 / step - 1e-9) * step; t <= d1 + step * 1e-9; t += step) ticks.push(Math.abs(t) < step * 1e-9 ? 0 : t);
    var dec = Math.max(0, -Math.floor(Math.log10(step) + 1e-9));
    if (opts.integer) dec = 0;
    var fmt = opts.format || function (v) { return Number(v).toFixed(dec).replace(/^-0(\.0+)?$/, "0$1"); };
    var f = function (v) { return range[0] + (v - d0) / (d1 - d0) * (range[1] - range[0]); };
    f.ticks = ticks; f.format = fmt; f.domain = [d0, d1]; f.type = "linear";
    return f;
  }
  function bandScale(cats, range, pad) {
    pad = pad === undefined ? 0.25 : pad;
    var n = cats.length, w = (range[1] - range[0]) / Math.max(1, n);
    var f = function (c) { var i = cats.indexOf(c); return range[0] + w * (i + 0.5); };
    f.bandwidth = Math.abs(w) * (1 - pad); f.step = Math.abs(w); f.cats = cats; f.type = "band";
    f.ticks = cats; f.format = function (v) { return v; };
    return f;
  }

  function extentOf(spec, axis) {
    var lo = Infinity, hi = -Infinity;
    var upd = function (v) { if (isFinite(v)) { if (v < lo) lo = v; if (v > hi) hi = v; } };
    (spec.layers || []).forEach(function (L) {
      if (L.skipExtent) return;
      var i = axis === "x" ? 0 : 1;
      if (L.type === "line" || L.type === "points" || L.type === "labels") L.points.forEach(function (p) { upd(p[i]); });
      else if (L.type === "area") L.points.forEach(function (p) { if (axis === "x") upd(p[0]); else { upd(p[1]); upd(p[2]); } });
      else if (L.type === "errorbar") L.bars.forEach(function (b) { if (axis === "x") upd(b[0]); else { upd(b[1]); upd(b[2]); } });
      else if (L.type === "hline" && axis === "y") upd(L.y);
      else if (L.type === "vline" && axis === "x") upd(L.x);
      else if (L.type === "bars") L.bars.forEach(function (b) { if ((axis === "y") !== !!L.horizontal) { upd(b[1]); upd(0); } });
      else if (L.type === "boxplot" && axis === "y") L.groups.forEach(function (g) { g[1].forEach(upd); });
      else if (L.type === "heatmap") { if (axis === "x") { upd(L.xs[0]); upd(L.xs[L.xs.length - 1]); } }
    });
    return [lo, hi];
  }

  function quantile7(sorted, p) {
    var n = sorted.length; if (!n) return NaN;
    var h = (n - 1) * p, lo = Math.floor(h), hi = Math.ceil(h);
    return sorted[lo] + (h - lo) * (sorted[hi] - sorted[lo]);
  }

  function hexToRgb(h) {
    h = h.replace("#", "");
    if (h.length === 3) h = h.split("").map(function (x) { return x + x; }).join("");
    return [parseInt(h.slice(0, 2), 16), parseInt(h.slice(2, 4), 16), parseInt(h.slice(4, 6), 16)];
  }

  /* ---------------- gambar ---------------- */
  function draw(container, spec) {
    if (!container) return;
    container._spec = spec;
    if (registry.indexOf(container) < 0) registry.push(container);
    render(container);
  }

  function render(container) {
    var spec = container._spec;
    // Grafik di tab yang tersembunyi tidak punya lebar; gambar saat tab dibuka.
    if (container.offsetParent === null) { container._stale = true; return; }
    container._stale = false;
    container.innerHTML = "";
    container.classList.add("chart-card");
    if (!spec || spec.empty) {
      var em = document.createElement("div");
      em.className = "chart-empty";
      em.textContent = (spec && spec.empty) || "Belum ada data.";
      container.appendChild(em);
      return;
    }
    var W = Math.max(320, container.clientWidth - 12 || 640);
    var H = spec.height || 340;
    var fg = col("fg"), text = col("text"), muted = col("muted"), grid = col("grid"), bg = col("bg");
    var svg = el("svg", { xmlns: NS, viewBox: "0 0 " + W + " " + H, width: W, height: H, "font-family": FONT, role: "img" });
    if (spec.title) el("title", {}, svg).textContent = spec.title;
    el("rect", { x: 0, y: 0, width: W, height: H, fill: bg }, svg);

    // judul, subjudul, legenda
    var y0 = 12, padR = 16;
    var toolsW = 70;
    if (spec.title) {
      wrap(spec.title, W - 28 - toolsW, SIZE.title).forEach(function (ln) {
        y0 += SIZE.title + 3;
        var t = el("text", { x: 14, y: y0, "font-size": SIZE.title, "font-weight": 700, fill: text }, svg); t.textContent = ln;
      });
    }
    if (spec.subtitle) {
      y0 += 2;
      wrap(spec.subtitle, W - 28 - (spec.title ? 0 : toolsW), SIZE.subtitle).forEach(function (ln) {
        y0 += SIZE.subtitle + 4;
        var t = el("text", { x: 14, y: y0, "font-size": SIZE.subtitle, fill: muted }, svg); t.textContent = ln;
      });
    }
    if (spec.legend && spec.legend.length) {
      y0 += 10;
      var lx = 14, ly = y0 + 6;
      spec.legend.forEach(function (it) {
        var w = 26 + textWidth(it.label, SIZE.legend) + 16;
        if (lx + w > W - 10) { lx = 14; ly += 20; }
        drawKey(svg, lx, ly, it);
        var t = el("text", { x: lx + 26, y: ly + 4.5, "font-size": SIZE.legend, fill: text }, svg); t.textContent = it.label;
        lx += w;
      });
      y0 = ly + 8;
    }
    var top = y0 + 14;

    // skala
    var xCfg = spec.x || {}, yCfg = spec.y || {};
    var yTmp, xTmp;
    var yDomain = yCfg.domain || extentOf(spec, "y");
    if (!yCfg.domain && yCfg.type !== "band") {
      var padY = (yDomain[1] - yDomain[0]) * 0.04 || 0.5;
      yDomain = [yDomain[0] - padY, yDomain[1] + padY];
      if (yCfg.zero) yDomain[0] = Math.min(0, yDomain[0] + padY);
      var labelled = (spec.layers || []).some(function (L) { return L.type === "bars" && L.labelFmt && !L.horizontal; });
      if (labelled) yDomain[1] += (yDomain[1] - yDomain[0]) * 0.1;
      if (yCfg.min !== undefined) yDomain[0] = yCfg.min;
      if (yCfg.max !== undefined) yDomain[1] = yCfg.max;
    }
    var bottomPad = 34 + (spec.xLabel ? 20 : 0);
    var yRange = [H - bottomPad, top];
    // label sumbu-x kategori dapat dibungkus beberapa baris
    var xIsBand = xCfg.type === "band";
    if (yCfg.type === "band") yTmp = bandScale(yCfg.domain, yRange, yCfg.pad);
    else yTmp = linearScale(yDomain, yRange, yCfg);
    var leftLab = 0;
    if (yCfg.hideLabels) leftLab = 0;
    else yTmp.ticks.forEach(function (t) { leftLab = Math.max(leftLab, textWidth(yTmp.format(t), SIZE.tick)); });
    var left = 14 + (spec.yLabel ? 22 : 0) + Math.min(leftLab, 170) + 8;
    var right = W - padR - (spec.rightPad || 0);
    if (xIsBand) {
      var bw = (right - left) / Math.max(1, xCfg.domain.length);
      var maxLines = 1;
      xCfg.domain.forEach(function (c) { maxLines = Math.max(maxLines, wrap(c, bw - 6, SIZE.tick).length); });
      bottomPad = 18 + maxLines * (SIZE.tick + 3) + (spec.xLabel ? 20 : 0);
      yRange = [H - bottomPad, top];
      yTmp = yCfg.type === "band" ? bandScale(yCfg.domain, yRange, yCfg.pad) : linearScale(yDomain, yRange, yCfg);
      xTmp = bandScale(xCfg.domain, [left, right], xCfg.pad);
    } else {
      var xDomain = xCfg.domain || extentOf(spec, "x");
      if (!xCfg.domain) {
        var px = (xDomain[1] - xDomain[0]) * 0.03 || 0.5; xDomain = [xDomain[0] - px, xDomain[1] + px];
        if (xCfg.zero) xDomain[0] = Math.min(0, xDomain[0] + px);
        var hl = (spec.layers || []).some(function (L) { return L.type === "bars" && L.labelFmt && L.horizontal; });
        if (hl) xDomain[1] += (xDomain[1] - xDomain[0]) * 0.22;
      }
      if (xCfg.max !== undefined) xDomain[1] = xCfg.max;
      if (xCfg.min !== undefined) xDomain[0] = xCfg.min;
      xTmp = linearScale(xDomain, [left, right], xCfg);
    }
    var xs = xTmp, ys = yTmp, plotTop = yRange[1], plotBot = yRange[0];

    // grid & sumbu
    var gAxis = el("g", {}, svg);
    if (ys.type === "linear") ys.ticks.forEach(function (t) {
      var yy = ys(t); if (yy < plotTop - 0.5 || yy > plotBot + 0.5) return;
      el("line", { x1: left, x2: right, y1: yy, y2: yy, stroke: grid, "stroke-width": 1 }, gAxis);
      if (!yCfg.hideLabels) { var tt = el("text", { x: left - 7, y: yy + 4.5, "text-anchor": "end", "font-size": SIZE.tick, fill: muted }, gAxis); tt.textContent = ys.format(t); }
    });
    else if (!yCfg.hideLabels) ys.cats.forEach(function (c) {
      var tt = el("text", { x: left - 7, y: ys(c) + 4.5, "text-anchor": "end", "font-size": SIZE.tick, fill: muted }, gAxis); tt.textContent = c;
    });
    if (xs.type === "linear") xs.ticks.forEach(function (t) {
      var xx = xs(t); if (xx < left - 0.5 || xx > right + 0.5) return;
      el("line", { x1: xx, x2: xx, y1: plotTop, y2: plotBot, stroke: grid, "stroke-width": 1 }, gAxis);
      var tt = el("text", { x: xx, y: plotBot + 18, "text-anchor": "middle", "font-size": SIZE.tick, fill: muted }, gAxis); tt.textContent = xs.format(t);
    });
    else xs.cats.forEach(function (c) {
      wrap(c, xs.step - 6, SIZE.tick).forEach(function (ln, k) {
        var tt = el("text", { x: xs(c), y: plotBot + 18 + k * (SIZE.tick + 3), "text-anchor": "middle", "font-size": SIZE.tick, fill: muted }, gAxis); tt.textContent = ln;
      });
    });
    if (spec.xLabel) { var xl = el("text", { x: (left + right) / 2, y: H - 8, "text-anchor": "middle", "font-size": SIZE.axis, fill: text }, svg); xl.textContent = spec.xLabel; }
    if (spec.yLabel) { var yl = el("text", { transform: "translate(" + 18 + "," + ((plotTop + plotBot) / 2) + ") rotate(-90)", "text-anchor": "middle", "font-size": SIZE.axis, fill: text }, svg); yl.textContent = spec.yLabel; }

    // area plot dengan clip
    var cid = "clip" + Math.random().toString(36).slice(2, 9);
    var defs = el("defs", {}, svg);
    var cp = el("clipPath", { id: cid }, defs);
    el("rect", { x: left, y: plotTop - 2, width: right - left, height: plotBot - plotTop + 4 }, cp);
    var g = el("g", { "clip-path": "url(#" + cid + ")" }, svg);
    var gTop = el("g", {}, svg);
    (spec.layers || []).forEach(function (L) { drawLayer(L, g, gTop, xs, ys, { left: left, right: right, top: plotTop, bottom: plotBot, defs: defs, svg: svg, W: W }); });

    container.appendChild(svg);
    // tombol unduh
    if (spec.download !== false) {
      var tools = document.createElement("div");
      tools.className = "chart-tools";
      var b = document.createElement("button");
      b.className = "btn btn-sm"; b.type = "button"; b.textContent = "Unduh PNG";
      b.title = "Simpan grafik ini sebagai gambar PNG";
      b.onclick = function () { downloadPNG(svg, (spec.filename || "grafik") + ".png"); };
      tools.appendChild(b);
      container.appendChild(tools);
    }
  }

  function drawKey(svg, x, y, it) {
    var c = col(it.color);
    if (it.shape === "box") { el("rect", { x: x, y: y - 6, width: 18, height: 12, rx: 2, fill: c, opacity: it.opacity || 1 }, svg); return; }
    if (it.line !== false) el("line", { x1: x, x2: x + 20, y1: y, y2: y, stroke: c, "stroke-width": it.width || 2, "stroke-dasharray": it.dash || null }, svg);
    if (it.shape) drawShape(svg, x + 10, y, it.shape, 4.5, c);
  }

  function drawShape(g, x, y, shape, r, c, opacity) {
    var op = opacity === undefined ? 1 : opacity, e;
    switch (shape) {
      case "open": e = el("circle", { cx: x, cy: y, r: r, fill: "none", stroke: c, "stroke-width": 1.6, opacity: op }, g); break;
      case "triangle": e = el("path", { d: "M" + x + "," + (y - r * 1.15) + "L" + (x + r * 1.05) + "," + (y + r * 0.75) + "L" + (x - r * 1.05) + "," + (y + r * 0.75) + "Z", fill: c, opacity: op }, g); break;
      case "square": e = el("rect", { x: x - r * 0.9, y: y - r * 0.9, width: r * 1.8, height: r * 1.8, fill: c, opacity: op }, g); break;
      case "diamond": e = el("path", { d: "M" + x + "," + (y - r * 1.2) + "L" + (x + r * 1.2) + "," + y + "L" + x + "," + (y + r * 1.2) + "L" + (x - r * 1.2) + "," + y + "Z", fill: c, opacity: op }, g); break;
      case "cross": e = el("path", { d: "M" + (x - r) + "," + y + "H" + (x + r) + "M" + x + "," + (y - r) + "V" + (y + r), stroke: c, "stroke-width": 2, opacity: op }, g); break;
      default: e = el("circle", { cx: x, cy: y, r: r, fill: c, opacity: op }, g);
    }
    return e;
  }

  function okX(v) { return typeof v === "string" || isFinite(v); }
  function drawLayer(L, g, gTop, xs, ys, box) {
    var c = col(L.color);
    var X = function (v) { return xs(v); }, Y = function (v) { return ys(v); };
    if (L.type === "line") {
      var pts = L.points.filter(function (p) { return okX(p[0]) && isFinite(p[1]); });
      if (pts.length < 2) return;
      var d = pts.map(function (p, i) { return (i ? "L" : "M") + X(p[0]).toFixed(2) + "," + Y(p[1]).toFixed(2); }).join("");
      el("path", { d: d, fill: "none", stroke: c, "stroke-width": L.width || 2, "stroke-dasharray": L.dash || null, "stroke-linejoin": "round", opacity: L.opacity }, g);
    } else if (L.type === "points") {
      L.points.forEach(function (p, i) {
        if (!okX(p[0]) || !isFinite(p[1])) return;
        var r = L.sizes ? L.sizes[i] : (L.size || 4);
        var e = drawShape(g, X(p[0]), Y(p[1]), L.shapes ? L.shapes[i] : L.shape, r, L.colors ? col(L.colors[i]) : c, L.opacity);
        if (p[2]) { var t = document.createElementNS(NS, "title"); t.textContent = p[2]; e.appendChild(t); }
      });
    } else if (L.type === "errorbar") {
      var cw = L.cap || 7;
      L.bars.forEach(function (b) {
        if (!isFinite(b[1]) || !isFinite(b[2])) return;
        var x = X(b[0]), y1 = Y(b[1]), y2 = Y(b[2]);
        el("path", { d: "M" + x + "," + y1 + "V" + y2 + "M" + (x - cw / 2) + "," + y1 + "h" + cw + "M" + (x - cw / 2) + "," + y2 + "h" + cw,
          stroke: c, "stroke-width": 1.4, opacity: L.opacity || 0.75, fill: "none" }, g);
      });
    } else if (L.type === "hline") {
      if (!isFinite(L.y)) return;
      el("line", { x1: box.left, x2: box.right, y1: Y(L.y), y2: Y(L.y), stroke: c, "stroke-width": L.width || 1.4, "stroke-dasharray": L.dash || null }, g);
    } else if (L.type === "vline") {
      if (!isFinite(L.x)) return;
      el("line", { x1: X(L.x), x2: X(L.x), y1: box.top, y2: box.bottom, stroke: c, "stroke-width": L.width || 1.4, "stroke-dasharray": L.dash || null }, g);
    } else if (L.type === "bars") {
      L.bars.forEach(function (b) {
        var fill = b[2] ? col(b[2]) : c, lab = L.labelFmt ? L.labelFmt(b[1]) : null, t;
        if (L.horizontal) {
          var yc = Y(b[0]) + (L.offset || 0) * ys.bandwidth, h = ys.bandwidth * (L.widthFrac || 1), x0 = X(0), x1 = X(b[1]);
          el("rect", { x: Math.min(x0, x1), y: yc - h / 2, width: Math.abs(x1 - x0), height: h, fill: fill, rx: 2 }, g);
          if (lab) { t = el("text", { x: Math.max(x0, x1) + 6, y: yc + 4.5, "font-size": SIZE.label, fill: col("text") }, gTop); t.textContent = lab; }
        } else {
          var xc = X(b[0]) + (L.offset || 0) * xs.bandwidth, w = xs.bandwidth * (L.widthFrac || 1), y0 = Y(0), y1 = Y(b[1]);
          el("rect", { x: xc - w / 2, y: Math.min(y0, y1), width: w, height: Math.abs(y1 - y0), fill: fill, rx: 2 }, g);
          if (lab) { t = el("text", { x: xc, y: Math.min(y0, y1) - 6, "text-anchor": "middle", "font-size": SIZE.label, fill: col("text") }, gTop); t.textContent = lab; }
        }
      });
    } else if (L.type === "boxplot") {
      L.groups.forEach(function (gr) {
        var v = gr[1].filter(isFinite).slice().sort(function (a, b) { return a - b; });
        if (!v.length) return;
        var q1 = quantile7(v, 0.25), q2 = quantile7(v, 0.5), q3 = quantile7(v, 0.75), iqr = q3 - q1;
        var lo = v.filter(function (x) { return x >= q1 - 1.5 * iqr; })[0];
        var hi = v.filter(function (x) { return x <= q3 + 1.5 * iqr; }).pop();
        var xc = X(gr[0]), w = Math.min(xs.bandwidth, 110), fill = col(L.fill || "bg");
        el("line", { x1: xc, x2: xc, y1: Y(lo), y2: Y(q1), stroke: c, "stroke-width": 1.4 }, g);
        el("line", { x1: xc, x2: xc, y1: Y(q3), y2: Y(hi), stroke: c, "stroke-width": 1.4 }, g);
        el("rect", { x: xc - w / 2, y: Y(q3), width: w, height: Math.max(1, Y(q1) - Y(q3)), fill: fill, stroke: c, "stroke-width": 1.4 }, g);
        el("line", { x1: xc - w / 2, x2: xc + w / 2, y1: Y(q2), y2: Y(q2), stroke: c, "stroke-width": 2.4 }, g);
        v.forEach(function (x) { if (x < lo || x > hi) el("circle", { cx: xc, cy: Y(x), r: 2.4, fill: c, opacity: 0.7 }, g); });
      });
    } else if (L.type === "heatmap") {
      var nr = L.z.length, nc = L.xs.length, cv = document.createElement("canvas");
      cv.width = nc; cv.height = nr;
      var ctx = cv.getContext("2d"), img = ctx.createImageData(nc, nr);
      var lo3 = hexToRgb(col("heat-lo")), hi3 = hexToRgb(col("heat-hi")), zmax = L.zmax, zmin = L.zmin || 0;
      for (var r = 0; r < nr; r++) for (var k = 0; k < nc; k++) {
        var t = Math.max(0, Math.min(1, (L.z[r][k] - zmin) / ((zmax - zmin) || 1)));
        t = Math.sqrt(t);
        var o = (r * nc + k) * 4;
        img.data[o] = lo3[0] + (hi3[0] - lo3[0]) * t; img.data[o + 1] = lo3[1] + (hi3[1] - lo3[1]) * t;
        img.data[o + 2] = lo3[2] + (hi3[2] - lo3[2]) * t; img.data[o + 3] = 255;
      }
      ctx.putImageData(img, 0, 0);
      var x0 = X(L.xs[0]), x1 = X(L.xs[nc - 1]);
      el("image", { x: x0, y: box.top, width: x1 - x0, height: box.bottom - box.top, preserveAspectRatio: "none",
        href: cv.toDataURL("image/png"), style: "image-rendering:pixelated;image-rendering:crisp-edges" }, g);
      // colorbar
      var gid = "grad" + Math.random().toString(36).slice(2, 8);
      var lg = el("linearGradient", { id: gid, x1: 0, x2: 0, y1: 1, y2: 0 }, box.defs);
      for (var s = 0; s <= 10; s++) {
        var tt = s / 10, u = Math.sqrt(tt);
        el("stop", { offset: tt, "stop-color": "rgb(" + Math.round(lo3[0] + (hi3[0] - lo3[0]) * u) + "," + Math.round(lo3[1] + (hi3[1] - lo3[1]) * u) + "," + Math.round(lo3[2] + (hi3[2] - lo3[2]) * u) + ")" }, lg);
      }
      var bx = box.right + 16, bh = Math.min(150, box.bottom - box.top);
      el("rect", { x: bx, y: box.top + 18, width: 14, height: bh, fill: "url(#" + gid + ")", stroke: col("grid") }, box.svg);
      var lt = el("text", { x: bx - 2, y: box.top + 10, "font-size": SIZE.label, fill: col("text") }, box.svg); lt.textContent = L.zLabel || "";
      var l1 = el("text", { x: bx + 18, y: box.top + 24, "font-size": SIZE.label, fill: col("muted") }, box.svg); l1.textContent = zmax.toFixed(2);
      var l0 = el("text", { x: bx + 18, y: box.top + 18 + bh, "font-size": SIZE.label, fill: col("muted") }, box.svg); l0.textContent = zmin.toFixed(1);
    } else if (L.type === "area") {
      var ap = L.points.filter(function (p) { return okX(p[0]) && isFinite(p[1]) && isFinite(p[2]); });
      if (ap.length < 2) return;
      var dd = ap.map(function (p, i) { return (i ? "L" : "M") + X(p[0]).toFixed(2) + "," + Y(p[2]).toFixed(2); }).join("") +
        ap.slice().reverse().map(function (p) { return "L" + X(p[0]).toFixed(2) + "," + Y(p[1]).toFixed(2); }).join("") + "Z";
      el("path", { d: dd, fill: c, opacity: L.opacity === undefined ? 0.15 : L.opacity, stroke: "none" }, g);
    } else if (L.type === "labels") {
      L.points.forEach(function (p) {
        if (!okX(p[0]) || !isFinite(p[1])) return;
        var tl = el("text", { x: X(p[0]) + (L.dx || 0), y: Y(p[1]) + (L.dy === undefined ? -9 : L.dy), "text-anchor": "middle", "font-size": L.size || 11.5, fill: c }, gTop);
        tl.textContent = p[2];
      });
    } else if (L.type === "text") {
      var tx = el("text", { x: X(L.x) + (L.dx || 0), y: Y(L.y) + (L.dy || 0), "text-anchor": L.anchor || "start", "font-size": L.size || SIZE.label, fill: c }, gTop);
      tx.textContent = L.text;
    }
  }

  /* ---------------- unduh PNG ---------------- */
  function downloadPNG(svg, filename) {
    var clone = svg.cloneNode(true);
    clone.setAttribute("xmlns", NS);
    var w = +svg.getAttribute("width"), h = +svg.getAttribute("height");
    var src = new XMLSerializer().serializeToString(clone);
    var url = "data:image/svg+xml;charset=utf-8," + encodeURIComponent(src);
    var img = new Image();
    img.onload = function () {
      var scale = 2, cv = document.createElement("canvas");
      cv.width = w * scale; cv.height = h * scale;
      var ctx = cv.getContext("2d");
      ctx.scale(scale, scale);
      ctx.drawImage(img, 0, 0, w, h);
      cv.toBlob(function (blob) {
        if (!blob) return;
        var a = document.createElement("a");
        a.href = URL.createObjectURL(blob); a.download = filename;
        document.body.appendChild(a); a.click(); a.remove();
        setTimeout(function () { URL.revokeObjectURL(a.href); }, 2000);
      }, "image/png");
    };
    img.onerror = function () {
      // cadangan: unduh sebagai SVG
      var a = document.createElement("a");
      a.href = url; a.download = filename.replace(/\.png$/, ".svg");
      document.body.appendChild(a); a.click(); a.remove();
    };
    img.src = url;
  }

  function redrawAll() {
    registry = registry.filter(function (c) { return document.body.contains(c); });
    registry.forEach(function (c) { if (c.offsetParent !== null) render(c); else c._stale = true; });
  }
  function refreshVisible(scope) {
    registry.forEach(function (c) { if (c._stale && c.offsetParent !== null && (!scope || scope.contains(c))) { c._stale = false; render(c); } });
  }
  var rt = null;
  if (typeof window !== "undefined") window.addEventListener("resize", function () {
    clearTimeout(rt); rt = setTimeout(redrawAll, 160);
  });

  root.CatCharts = { draw: draw, redrawAll: redrawAll, refreshVisible: refreshVisible, downloadPNG: downloadPNG };
})(this);
