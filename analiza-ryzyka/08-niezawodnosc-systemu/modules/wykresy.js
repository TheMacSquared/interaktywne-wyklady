// Wykresy wykładu 08 „Niezawodność systemu” liczone w przeglądarce (dawniej ggplot
// na serwerze). Silnik: window.lcSF (shared/lc_stat_figures.js), funkcje kursu:
// window.lcRisk (R/risk_figures.js). Przedrostek s8m_ odróżnia je od rycin
// prototypów punktów stop (modules/proto_*.js).
//
//   s8m_redundancy   — R układu równoległego względem liczby gałęzi
//   s8m_improvement  — Wzrost R szeregu po poprawie jednego elementu (liczby z R)
//
// Funkcje liczące są w window.lcS8Charts (testy: tests/testthat/test-s8-wykresy.R).
(function () {
  "use strict";
  var root = typeof window !== "undefined" ? window : globalThis;
  var R = root.lcRisk;

  // risk_series_reliability() i risk_parallel_reliability().
  function series(r) { return r.reduce(function (a, b) { return a * b; }, 1); }
  function parallel(r) { return 1 - r.reduce(function (a, b) { return a * (1 - b); }, 1); }
  // R elementów i systemu mieszanego w chwili t (MTTF 1800, 2000 i 2500 h, przykład 8.6).
  function timeValues(t) {
    var ra = Math.exp(-t / 1800), rb = Math.exp(-t / 2000), rc = Math.exp(-t / 2500);
    return { a: ra, b: rb, c: rc, system: rc * (1 - (1 - ra) * (1 - rb)) };
  }
  // Układ równoległy n jednakowych gałęzi: R, przyrost od poprzedniej gałęzi i koszt.
  function redundancy(n, r) {
    var now = 1 - Math.pow(1 - r, n);
    return { r: now, gain: n > 1 ? now - (1 - Math.pow(1 - r, n - 1)) : null, cost: n * 100 };
  }
  root.lcS8Charts = { series: series, parallel: parallel, timeValues: timeValues, redundancy: redundancy };

  var C = root.lcCharts, S = root.lcSF;
  if (!C || !S || !R) return;

  var DASH = [6, 5], figures = {};
  function num(el, id) { return Number(el.querySelector("#" + id).value); }
  // Słupki kategorii o szerokości w wokół pozycji 1, 2, 3…
  function bars(values, w) { return values.map(function (y, i) { return [i + 1 - w / 2, i + 1 + w / 2, y]; }); }
  function labels(names) { var out = {}; names.forEach(function (n, i) { out[i + 1] = n; }); return out; }

  figures.s8m_redundancy = {
    draw: function (v, P, k, state, vals) {
      var n = Number(vals.s8_branches), r = Number(vals.s8_branch_r), pts = [];
      for (var i = 1; i <= 6; i++) pts.push([i, redundancy(i, r).r]);
      // Stała oś: suwak R gałęzi zmienia krzywą, nie skalę.
      return { x: [0.75, 6.25], y: [0.5, 1], xTicks: [1, 2, 3, 4, 5, 6],
        layers: [{ type: "line", data: pts, color: P.accent, width: 2.4 },
                 { type: "points", data: pts, color: P.accent, size: 6 },
                 { type: "point", x: n, y: redundancy(n, r).r, color: P.secondary, size: 14 }],
        xName: "Liczba gałęzi", yName: "R systemu", aria: "Krzywa niezawodności równoległej względem liczby gałęzi." };
    },
    update: function (el) {
      var d = redundancy(num(el, "s8_branches"), num(el, "s8_branch_r"));
      S.setValue(el, "red_r", R.fmtP(d.r));
      S.setValue(el, "red_gain", d.gain === null ? "—" : R.fmtP(d.gain));
      S.setValue(el, "red_cost", d.cost + " jedn.");
    }
  };

  figures.s8m_improvement = {
    draw: function (v, P, k, state) {
      var cfg = state.config, layers = [{ type: "bins", data: bars(cfg.gains, 0.55), color: P.secondary, stroke: P.surface }];
      cfg.gains.forEach(function (g, i) { layers.push({ type: "text", x: i + 1, y: g, text: cfg.text[i], color: P.ink, mono: true }); });
      return { x: [0.4, 3.6], y: [0, 0.022], layers: layers, xLabels: labels(cfg.labels),
        xName: "", yName: "Wzrost R systemu",
        aria: "Słupki wzrostu niezawodności szeregu po poprawie każdego z trzech elementów o 0.02." };
    }
  };

  S.register(figures);
})();
