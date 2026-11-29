/* ============================================================
 * tables.js  -  Tabel ringan pengganti DT::datatable
 * Fitur: urut kolom, filter per kolom, halaman, unduh CSV.
 * ============================================================ */
(function (root) {
  "use strict";

  function fmtCell(v, c) {
    if (v === null || v === undefined || (typeof v === "number" && isNaN(v))) return "–";
    if (c.format) return c.format(v);
    if (typeof v === "boolean") return v ? "TRUE" : "FALSE";
    if (typeof v === "number" && c.digits !== undefined) return v.toFixed(c.digits).replace(/^-/, "\u2212");
    return String(v);
  }

  // Filter: teks biasa (mengandung), atau untuk angka: ">1", "<-2", "1..2".
  function matchFilter(v, f, isNum) {
    if (!f) return true;
    f = f.trim();
    if (isNum && typeof v === "number") {
      var m;
      if ((m = f.match(/^(-?[\d.]+)\s*\.\.\s*(-?[\d.]+)$/))) return v >= +m[1] && v <= +m[2];
      if ((m = f.match(/^(>=|<=|>|<|=)\s*(-?[\d.]+)$/))) {
        var x = +m[2];
        return m[1] === ">" ? v > x : m[1] === "<" ? v < x : m[1] === ">=" ? v >= x : m[1] === "<=" ? v <= x : v === x;
      }
    }
    return String(v).toLowerCase().indexOf(f.toLowerCase()) >= 0;
  }

  function render(container, opt) {
    if (!container) return;
    var state = container._tstate || { page: 0, sort: null, filters: {} };
    if (opt.resetState) state = { page: 0, sort: null, filters: {} };
    container._tstate = state;
    container._topt = opt;
    draw(container);
  }

  function draw(container) {
    var opt = container._topt, state = container._tstate;
    var cols = opt.columns, rows = opt.rows || [];
    container.innerHTML = "";
    var wrap = document.createElement("div");
    wrap.className = "table-wrap";
    var head = document.createElement("div");
    head.className = "table-head";
    var title = document.createElement("div");
    title.className = "title";
    title.textContent = opt.title || "";
    head.appendChild(title);
    if (opt.csv !== false && rows.length) {
      var b = document.createElement("button");
      b.className = "btn btn-sm"; b.type = "button"; b.textContent = "Unduh CSV";
      b.onclick = function () { downloadCSV(container); };
      head.appendChild(b);
    }
    wrap.appendChild(head);
    if (!rows.length) {
      var em = document.createElement("div");
      em.className = "small-note"; em.style.padding = "10px 4px 12px";
      em.textContent = opt.empty || "Belum ada data.";
      wrap.appendChild(em); container.appendChild(wrap); return;
    }
    // filter & urut
    var view = rows.filter(function (r) {
      return cols.every(function (c) { return matchFilter(c.get ? c.get(r) : r[c.key], state.filters[c.key], c.num); });
    });
    if (state.sort) {
      var sc = cols.filter(function (c) { return c.key === state.sort.key; })[0], dir = state.sort.dir;
      if (sc) view = view.map(function (r, i) { return [r, i]; }).sort(function (a, b) {
        var x = sc.get ? sc.get(a[0]) : a[0][sc.key], y = sc.get ? sc.get(b[0]) : b[0][sc.key];
        var cmp = (typeof x === "number" && typeof y === "number") ? x - y : String(x).localeCompare(String(y), "id", { numeric: true });
        return dir * cmp || a[1] - b[1];
      }).map(function (p) { return p[0]; });
    }
    var ps = opt.pageSize || 1e9, np = Math.max(1, Math.ceil(view.length / ps));
    if (state.page >= np) state.page = np - 1;
    var pageRows = view.slice(state.page * ps, state.page * ps + ps);

    var scroll = document.createElement("div"); scroll.className = "table-scroll";
    var tbl = document.createElement("table"); tbl.className = "dt";
    var thead = document.createElement("thead"), tr = document.createElement("tr");
    cols.forEach(function (c) {
      var th = document.createElement("th");
      th.textContent = c.label;
      if (c.num) th.className = "num";
      if (opt.sortable !== false) {
        th.classList.add("sortable");
        if (state.sort && state.sort.key === c.key) th.textContent += state.sort.dir > 0 ? " ▲" : " ▼";
        th.onclick = function () {
          if (state.sort && state.sort.key === c.key) state.sort.dir = -state.sort.dir; else state.sort = { key: c.key, dir: 1 };
          draw(container);
        };
      }
      if (c.title) th.title = c.title;
      tr.appendChild(th);
    });
    thead.appendChild(tr);
    if (opt.filter) {
      var fr = document.createElement("tr");
      cols.forEach(function (c) {
        var th = document.createElement("th"), inp = document.createElement("input");
        inp.type = "text"; inp.className = "colfilter"; inp.placeholder = c.num ? "mis. >1" : "cari";
        inp.value = state.filters[c.key] || "";
        inp.oninput = function () {
          state.filters[c.key] = inp.value; state.page = 0;
          var pos = inp.selectionStart; draw(container);
          var again = container.querySelector('input.colfilter[data-k="' + c.key + '"]');
          if (again) { again.focus(); try { again.setSelectionRange(pos, pos); } catch (e) { /* abaikan */ } }
        };
        inp.setAttribute("data-k", c.key);
        th.appendChild(inp); fr.appendChild(th);
      });
      thead.appendChild(fr);
    }
    tbl.appendChild(thead);
    var tb = document.createElement("tbody");
    pageRows.forEach(function (r) {
      var trr = document.createElement("tr");
      if (opt.rowClass) { var rc = opt.rowClass(r); if (rc) trr.className = rc; }
      cols.forEach(function (c) {
        var td = document.createElement("td"), v = c.get ? c.get(r) : r[c.key];
        td.textContent = fmtCell(v, c);
        if (c.num) td.className = "num";
        trr.appendChild(td);
      });
      tb.appendChild(trr);
    });
    tbl.appendChild(tb); scroll.appendChild(tbl); wrap.appendChild(scroll);
    if (opt.pageSize && view.length > opt.pageSize || view.length !== rows.length) {
      var foot = document.createElement("div"); foot.className = "table-foot";
      var info = document.createElement("span");
      info.textContent = "Menampilkan " + (view.length ? state.page * ps + 1 : 0) + "-" + Math.min(view.length, state.page * ps + ps) +
        " dari " + view.length + " baris" + (view.length !== rows.length ? " (difilter dari " + rows.length + ")" : "");
      foot.appendChild(info);
      if (np > 1) {
        var pager = document.createElement("div"); pager.className = "pager";
        var mk = function (lab, p, dis) {
          var bb = document.createElement("button"); bb.className = "btn btn-sm"; bb.type = "button"; bb.textContent = lab; bb.disabled = dis;
          bb.onclick = function () { state.page = p; draw(container); }; pager.appendChild(bb);
        };
        mk("‹ Sebelumnya", state.page - 1, state.page === 0);
        var sp = document.createElement("span"); sp.textContent = " " + (state.page + 1) + " / " + np + " "; pager.appendChild(sp);
        mk("Berikutnya ›", state.page + 1, state.page >= np - 1);
        foot.appendChild(pager);
      }
      wrap.appendChild(foot);
    }
    container.appendChild(wrap);
  }

  function downloadCSV(container) {
    var opt = container._topt;
    var cols = opt.csvColumns || opt.columns;
    var csv = toCSV(opt.rows, cols.map(function (c) {
      return { key: c.key, label: c.csvLabel || c.label, get: c.get, digits: c.csvDigits };
    }));
    downloadText(csv, (opt.filename || "tabel") + ".csv", "text/csv");
  }

  function toCSV(rows, cols) {
    var esc = function (v) {
      if (v === null || v === undefined || (typeof v === "number" && isNaN(v))) return "NA";
      var t = String(v);
      return /[",\n]/.test(t) ? '"' + t.replace(/"/g, '""') + '"' : t;
    };
    var lines = [cols.map(function (c) { return esc(c.label || c.key); }).join(",")];
    rows.forEach(function (r) {
      lines.push(cols.map(function (c) {
        var v = c.get ? c.get(r) : r[c.key];
        if (typeof v === "number" && c.digits !== undefined && isFinite(v)) v = Number(v.toFixed(c.digits));
        return esc(v);
      }).join(","));
    });
    return lines.join("\n") + "\n";
  }

  function downloadText(text, filename, mime) {
    var blob = new Blob([text], { type: (mime || "text/plain") + ";charset=utf-8" });
    var a = document.createElement("a");
    a.href = URL.createObjectURL(blob); a.download = filename;
    document.body.appendChild(a); a.click(); a.remove();
    setTimeout(function () { URL.revokeObjectURL(a.href); }, 2000);
  }

  root.CatTables = { render: render, downloadText: downloadText, toCSV: toCSV };
})(this);
