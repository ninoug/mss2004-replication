/* When the rains fail - interactive charts (no libraries).
   All numbers come from data.js, written by code/08_website_data.R. */
(function () {
  "use strict";
  const M = window.MSS;
  const NS = "http://www.w3.org/2000/svg";
  const tip = document.getElementById("tooltip");
  const reduceMotion = window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  // ---------- small helpers ----------
  function el(name, attrs, parent) {
    const n = document.createElementNS(NS, name);
    for (const k in attrs) n.setAttribute(k, attrs[k]);
    if (parent) parent.appendChild(n);
    return n;
  }
  const fmt = (x, k = 2) => (x < 0 ? "−" : "") + Math.abs(x).toFixed(k);
  const pct = (x, k = 0) => (x < 0 ? "−" : "") + Math.abs(x * 100).toFixed(k) + "%";
  const stars = p => (p < 0.01 ? "***" : p < 0.05 ? "**" : p < 0.1 ? "*" : "");
  const lerp = (a, b, t) => a + (b - a) * t;
  function hexRgb(h) { const n = parseInt(h.slice(1), 16); return [n >> 16, (n >> 8) & 255, n & 255]; }
  function mix(c1, c2, t) {
    const a = hexRgb(c1), b = hexRgb(c2);
    return "rgb(" + a.map((v, i) => Math.round(lerp(v, b[i], t))).join(",") + ")";
  }
  const css = getComputedStyle(document.documentElement);
  const C = {
    dry: css.getPropertyValue("--dry").trim(), wet: css.getPropertyValue("--wet").trim(),
    neutral: css.getPropertyValue("--neutral").trim()
  };
  function rainColor(r) {
    const t = Math.max(-1, Math.min(1, r / 0.35));
    return t < 0 ? mix(C.neutral, C.dry, Math.pow(-t, 0.8)) : mix(C.neutral, C.wet, Math.pow(t, 0.8));
  }
  function showTip(html, ev) {
    tip.innerHTML = html; tip.hidden = false;
    const pad = 14, w = tip.offsetWidth, h = tip.offsetHeight;
    let x = ev.clientX + pad, y = ev.clientY + pad;
    if (x + w > window.innerWidth - 8) x = ev.clientX - w - pad;
    if (y + h > window.innerHeight - 8) y = ev.clientY - h - pad;
    tip.style.left = x + "px"; tip.style.top = y + "px";
  }
  function hideTip() { tip.hidden = true; }
  function radioGroup(container, attr, onChange) {
    const btns = [...container.querySelectorAll("button[" + attr + "]")];
    btns.forEach(b => b.addEventListener("click", () => {
      btns.forEach(o => o.setAttribute("aria-checked", o === b ? "true" : "false"));
      onChange(b.getAttribute(attr));
    }));
    container.addEventListener("keydown", e => {
      if (e.key !== "ArrowRight" && e.key !== "ArrowLeft") return;
      const i = btns.findIndex(b => b.getAttribute("aria-checked") === "true");
      const j = (i + (e.key === "ArrowRight" ? 1 : btns.length - 1)) % btns.length;
      btns[j].click(); btns[j].focus(); e.preventDefault();
    });
  }

  const short = { "Tanzania, United Republic of": "Tanzania" };
  M.countries.forEach(c => { c.n = short[c.n] || c.n; });
  M.panel.forEach(p => { p.n = short[p.n] || p.n; });
  const names = {}; M.countries.forEach(c => (names[c.c] = c.n));
  const years = [...new Set(M.panel.map(p => p.y))].sort((a, b) => a - b);

  // ======================================================================
  // 1. Ledger: countries x years, rainfall change + conflict dots
  // ======================================================================
  (function ledger() {
    const svg = document.getElementById("ledger");
    const labelW = 150, cw = 28, ch = 13, gap = 2, top = 22;
    const W = labelW + years.length * (cw + gap), H = top + M.countries.length * (ch + gap) + 4;
    svg.setAttribute("viewBox", `0 0 ${W} ${H}`);

    years.forEach((y, j) => {
      if (y % 2 === 1 || j === 0 || j === years.length - 1) {
        el("text", { x: labelW + j * (cw + gap) + cw / 2, y: 13, "text-anchor": "middle", class: "year-label" }, svg)
          .textContent = y;
      }
    });

    const byC = {};
    M.panel.forEach(p => (byC[p.c] = byC[p.c] || []).push(p));
    const stats = M.countries.map(c => {
      const rows = byC[c.c] || [];
      const mean = rows.reduce((s, r) => s + r.r, 0) / rows.length;
      const sd = Math.sqrt(rows.reduce((s, r) => s + (r.r - mean) ** 2, 0) / rows.length);
      return { c: c.c, n: c.n, conflict: rows.reduce((s, r) => s + r.a, 0), swing: sd };
    });

    const rowsG = {};
    stats.forEach(s => {
      const g = el("g", { class: "row" }, svg);
      el("text", { x: labelW - 8, y: ch - 2.5, "text-anchor": "end", class: "row-label" }, g).textContent = s.n;
      (byC[s.c] || []).forEach(p => {
        const j = years.indexOf(p.y), x = labelW + j * (cw + gap);
        const cell = el("g", { class: reduceMotion ? "" : "col-in", style: `animation-delay:${j * 55}ms` }, g);
        el("rect", { x, y: 0, width: cw, height: ch, rx: 1.5, fill: rainColor(p.r), class: "cell" }, cell);
        if (p.a) el("circle", { cx: x + cw / 2, cy: ch / 2, r: p.w ? 4.6 : 2.6, class: p.w ? "dot-war" : "dot-minor" }, cell);
        const hit = el("rect", { x, y: 0, width: cw + gap, height: ch + gap, fill: "transparent" }, cell);
        hit.addEventListener("mousemove", ev => showTip(
          `<b>${s.n}, ${p.y}</b><br>Rainfall ${p.mm.toLocaleString("en")} mm, ${pct(p.r)} vs. previous year<br>` +
          `Growth ${pct(p.g, 1)}<br>${p.w ? "War (1,000+ deaths)" : p.a ? "Civil conflict" : "No civil conflict"}`, ev));
        hit.addEventListener("mouseleave", hideTip);
      });
      rowsG[s.c] = g;
    });

    function order(key) {
      const sorted = [...stats].sort((a, b) =>
        key === "name" ? a.n.localeCompare(b.n) :
        key === "conflict" ? b.conflict - a.conflict || a.n.localeCompare(b.n) :
        b.swing - a.swing);
      sorted.forEach((s, i) => rowsG[s.c].setAttribute("transform", `translate(0,${top + i * (ch + gap)})`));
    }
    order("name");
    radioGroup(document.querySelector(".ledger-figure .seg"), "data-sort", order);
  })();

  // ======================================================================
  // 2. Scatter: rainfall surprise vs growth surprise
  // ======================================================================
  (function scatter() {
    const svg = document.getElementById("scatter");
    const W = 760, H = 420, m = { l: 62, r: 20, t: 16, b: 52 };
    svg.setAttribute("viewBox", `0 0 ${W} ${H}`);
    const xMin = -0.6, xMax = 0.6, yMin = -0.2, yMax = 0.2;
    const sx = v => m.l + (Math.max(xMin, Math.min(xMax, v)) - xMin) / (xMax - xMin) * (W - m.l - m.r);
    const sy = v => m.t + (yMax - Math.max(yMin, Math.min(yMax, v))) / (yMax - yMin) * (H - m.t - m.b);

    const ax = el("g", { class: "axis" }, svg);
    [-0.6, -0.4, -0.2, 0, 0.2, 0.4, 0.6].forEach(v => {
      el("text", { x: sx(v), y: H - m.b + 18, "text-anchor": "middle" }, ax).textContent = v === 0 ? "0" : pct(v);
    });
    [-0.2, -0.1, 0, 0.1, 0.2].forEach(v => {
      el("text", { x: m.l - 10, y: sy(v) + 4, "text-anchor": "end" }, ax).textContent = v === 0 ? "0" : (v > 0 ? "+" : "−") + Math.abs(v * 100) + " pts";
    });
    el("line", { x1: sx(0), x2: sx(0), y1: m.t, y2: H - m.b, class: "zero" }, svg);
    el("line", { x1: m.l, x2: W - m.r, y1: sy(0), y2: sy(0), class: "zero" }, svg);
    el("text", { x: (m.l + W - m.r) / 2, y: H - 10, "text-anchor": "middle", class: "axis-title" }, svg)
      .textContent = "Rainfall change compared with the country's normal";
    el("text", { x: 14, y: (m.t + H - m.b) / 2, "text-anchor": "middle", class: "axis-title",
      transform: `rotate(-90 14 ${(m.t + H - m.b) / 2})` }, svg).textContent = "Growth compared with normal";

    const ptsG = el("g", {}, svg);
    const pts = M.panel.map(p => {
      const c = el("circle", { cx: sx(p.rr), cy: sy(p.gr), r: 3.2, class: "pt" }, ptsG);
      c.__p = p; return c;
    });

    // binned means (10 equal-count bins)
    const sorted = [...M.panel].sort((a, b) => a.rr - b.rr), nb = 10, bins = [];
    for (let k = 0; k < nb; k++) {
      const s = sorted.slice(Math.floor(k * sorted.length / nb), Math.floor((k + 1) * sorted.length / nb));
      bins.push([s.reduce((a, r) => a + r.rr, 0) / s.length, s.reduce((a, r) => a + r.gr, 0) / s.length]);
    }
    el("path", { d: "M" + bins.map(b => sx(b[0]) + "," + sy(b[1])).join("L"), class: "bin-line" }, svg);
    bins.forEach(b => el("circle", { cx: sx(b[0]), cy: sy(b[1]), r: 4.5, class: "bin-pt" }, svg));
    const lb = bins[nb - 1];
    el("text", { x: sx(lb[0]) + 10, y: sy(lb[1]) - 10, class: "fit-label" }, svg).textContent = "Average of each tenth";

    const hitG = el("g", {}, svg);
    el("rect", { x: m.l, y: m.t, width: W - m.l - m.r, height: H - m.t - m.b, fill: "transparent" }, hitG)
      .addEventListener("mousemove", ev => {
        const pt = svg.createSVGPoint(); pt.x = ev.clientX; pt.y = ev.clientY;
        const loc = pt.matrixTransform(svg.getScreenCTM().inverse());
        let best = null, bd = 144;
        pts.forEach(c => {
          if (c.style.display === "none") return;
          const dx = +c.getAttribute("cx") - loc.x, dy = +c.getAttribute("cy") - loc.y, dd = dx * dx + dy * dy;
          if (dd < bd) { bd = dd; best = c; }
        });
        if (!best) return hideTip();
        const p = best.__p;
        showTip(`<b>${p.n}, ${p.y}</b><br>Rainfall ${pct(p.rr)} vs. normal<br>Growth ${(p.gr >= 0 ? "+" : "−") + Math.abs(p.gr * 100).toFixed(1)} pts vs. normal`, ev);
      });
    hitG.addEventListener("mouseleave", hideTip);

    const cap = document.getElementById("scatter-caption");
    const slope10 = M.slope * 0.1 * 100;
    const base = `On average, a year with 10% more rain than usual comes with about ${slope10.toFixed(2)} percentage points more growth. The effect is real but small, and the dots scatter widely: rain explains only a small part of the economy's ups and downs. This is why the instrument is called weak.`;
    cap.textContent = base;

    const pick = document.getElementById("country-pick");
    M.countries.forEach(c => { const o = document.createElement("option"); o.value = c.c; o.textContent = c.n; pick.appendChild(o); });
    pick.addEventListener("change", () => {
      const v = pick.value;
      pts.forEach(c => {
        const on = v && String(c.__p.c) === v;
        c.setAttribute("class", "pt" + (on ? " hl" : v ? " dim" : ""));
        if (on) ptsG.appendChild(c);
      });
      if (!v) { cap.textContent = base; return; }
      const rows = M.panel.filter(p => String(p.c) === v);
      const dry = rows.filter(p => p.rr < 0), wet = rows.filter(p => p.rr >= 0);
      const avg = a => a.reduce((s, p) => s + p.gr, 0) / a.length;
      cap.textContent = `${names[v]}: ${rows.length} years. In drier-than-normal years growth was on average ` +
        `${(avg(dry) >= 0 ? "+" : "−") + Math.abs(avg(dry) * 100).toFixed(1)} points against normal, in wetter years ` +
        `${(avg(wet) >= 0 ? "+" : "−") + Math.abs(avg(wet) * 100).toFixed(1)} points. A single country is a small sample, so expect noise.`;
    });
  })();

  // ======================================================================
  // 3. Results table with outcome toggle and leave-one-country-out
  // ======================================================================
  (function table() {
    const tbody = document.querySelector("#results tbody");
    const read = document.getElementById("table-readout");
    const drop = document.getElementById("drop-pick");
    M.countries.forEach(c => { const o = document.createElement("option"); o.value = c.c; o.textContent = "Without " + c.n; drop.appendChild(o); });
    let outcome = "any_prio", sample = "all";

    function cell(e) {
      return `${fmt(e.b)}${stars(e.p)}<span class="se">[${e.se.toFixed(2)}]</span>`;
    }
    function render() {
      const R = M.loo[sample], E = R[outcome], specs = ["ols", "ivg", "ivl"];
      const fCell = s => "<td>" + (s === "ols" ? "&ndash;" : `<span class="${E[s].F < 10 ? "weak" : ""}">${E[s].F.toFixed(2)}</span>`) + "</td>";
      const arCell = s => "<td>" + (s === "ols" ? "&ndash;" : E[s].ar.toFixed(3)) + "</td>";
      tbody.innerHTML =
        `<tr class="main-row"><td>Growth last year</td>${specs.map(s => `<td>${cell(E[s].coef[1])}</td>`).join("")}</tr>` +
        `<tr><td>Growth this year</td>${specs.map(s => `<td>${cell(E[s].coef[0])}</td>`).join("")}</tr>` +
        `<tr class="sep"><td>How strongly rain predicts growth<span class="th-sub">first-stage F, 10 or more is strong</span></td>${specs.map(fCell).join("")}</tr>` +
        `<tr><td>Robust test, p-value<span class="th-sub">below 0.05 is clear evidence</span></td>${specs.map(arCell).join("")}</tr>` +
        `<tr class="sep"><td>Country-years</td>${specs.map(() => `<td>${R.n}</td>`).join("")}</tr>`;

      const main = outcome === "any_prio" ? E.ivg.coef[1] : E.ivg.coef[0];
      const which = outcome === "any_prio" ? "last year's" : "this year's";
      const risk = Math.abs(main.b * 0.05 * 100).toFixed(1);
      const verdict = main.p < 0.05 ? "statistically clear" : main.p < 0.1 ? "only weakly significant" : "not statistically distinguishable from zero";
      const where = sample === "all" ? "With all 41 countries" : "Without " + names[sample];
      read.innerHTML = `${where}, the paper's method says: when ${which} growth falls by 5 percentage points, the chance of ` +
        `${outcome === "any_prio" ? "civil conflict" : "war"} rises by about <b>${risk} percentage points</b>. ` +
        `This estimate is ${verdict}, and rain predicts growth only weakly (F = ${E.ivg.F.toFixed(1)}), so the robust test gives p = ${E.ivg.ar.toFixed(3)}.`;
    }
    radioGroup(document.querySelector(".table-figure .seg"), "data-outcome", v => { outcome = v; render(); });
    drop.addEventListener("change", () => { sample = drop.value; render(); });
    render();
  })();

  // ======================================================================
  // 4. Sensitivity to a direct effect of rainfall
  // ======================================================================
  (function sensitivity() {
    const svg = document.getElementById("sens"), S = M.sens;
    const W = 760, H = 340, m = { l: 62, r: 24, t: 18, b: 52 };
    svg.setAttribute("viewBox", `0 0 ${W} ${H}`);
    const xMin = -0.15, xMax = 0.05, yMin = -7, yMax = 3;
    const sx = v => m.l + (v - xMin) / (xMax - xMin) * (W - m.l - m.r);
    const sy = v => m.t + (yMax - Math.max(yMin, Math.min(yMax, v))) / (yMax - yMin) * (H - m.t - m.b);

    const ax = el("g", { class: "axis" }, svg);
    [-0.15, -0.1, -0.05, 0, 0.05].forEach(v => {
      el("text", { x: sx(v), y: H - m.b + 18, "text-anchor": "middle" }, ax).textContent =
        v === 0 ? "none" : (v < 0 ? "−" : "+") + Math.abs(v * 10).toFixed(1) + " pts";
    });
    [-6, -4, -2, 0, 2].forEach(v => {
      el("text", { x: m.l - 10, y: sy(v) + 4, "text-anchor": "end" }, ax).textContent = fmt(v, 0);
    });
    el("text", { x: (m.l + W - m.r) / 2, y: H - 10, "text-anchor": "middle", class: "axis-title" }, svg)
      .textContent = "Assumed direct effect of a 10% wetter year on the chance of conflict";
    el("text", { x: 14, y: (m.t + H - m.b) / 2, "text-anchor": "middle", class: "axis-title",
      transform: `rotate(-90 14 ${(m.t + H - m.b) / 2})` }, svg).textContent = "Estimated effect of growth";

    el("path", { class: "band", d:
      "M" + S.map(s => sx(s.d) + "," + sy(s.hi)).join("L") + "L" +
      [...S].reverse().map(s => sx(s.d) + "," + sy(s.lo)).join("L") + "Z" }, svg);
    el("line", { x1: m.l, x2: W - m.r, y1: sy(0), y2: sy(0), class: "zero" }, svg);
    el("text", { x: W - m.r - 4, y: sy(0) - 6, "text-anchor": "end", class: "ref-label" }, svg).textContent = "no effect";
    el("path", { class: "est-line", d: "M" + S.map(s => sx(s.d) + "," + sy(s.b)).join("L") }, svg);
    el("line", { x1: sx(0), x2: sx(0), y1: m.t, y2: H - m.b, class: "zero", "stroke-dasharray": "2 3" }, svg);
    el("text", { x: sx(0) + 6, y: m.t + 10, class: "ref-label" }, svg).textContent = "paper's assumption";

    const mk = el("g", {}, svg);
    const vline = el("line", { y1: m.t, y2: H - m.b, class: "marker-line" }, mk);
    const ci = el("line", { class: "ci-tick" }, mk);
    const dot = el("circle", { r: 5.5, class: "marker-dot" }, mk);

    const input = document.getElementById("delta"), out = document.getElementById("delta-out");
    const read = document.getElementById("sens-readout");
    function update() {
      const v = +input.value;
      const s = S.reduce((a, b) => Math.abs(b.d - v) < Math.abs(a.d - v) ? b : a);
      const x = sx(s.d);
      vline.setAttribute("x1", x); vline.setAttribute("x2", x);
      ci.setAttribute("x1", x); ci.setAttribute("x2", x); ci.setAttribute("y1", sy(s.lo)); ci.setAttribute("y2", sy(s.hi));
      dot.setAttribute("cx", x); dot.setAttribute("cy", sy(s.b));
      const pts = Math.abs(s.d * 10).toFixed(2);
      out.textContent = s.d === 0 ? "none" : (s.d < 0 ? "−" : "+") + pts + " pts";
      const assume = s.d === 0
        ? "With no direct effect, as the paper assumes,"
        : s.d < 0
          ? `If a 10% wetter year lowered the chance of conflict by ${pts} points on its own,`
          : `If a 10% wetter year raised the chance of conflict by ${pts} points on its own,`;
      const zeroIn = s.lo <= 0 && s.hi >= 0;
      read.innerHTML = `${assume} the estimated effect of last year's growth is <b>${fmt(s.b)}</b> ` +
        `(95% range ${fmt(s.lo)} to ${fmt(s.hi)}). ` +
        (zeroIn ? "That range now includes zero: the evidence for an effect is gone."
                : "The range stays below zero, so the effect is still statistically clear.");
    }
    input.addEventListener("input", update);
    update();
  })();
})();
