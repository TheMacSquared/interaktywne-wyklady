// Prototypy punktów stop wykładu 08, grupa rg (P19B, P23). Ryciny lcSF
// liczone w przeglądarce; kontenery w R: lc_sf_figure() w stop_proto_rg.R.
//
//   s8_galezie_log — „Ryzyko gałąź po gałęzi” (P19B): ryzyko na osi log10,
//                    niezależne gałęzie na prostej, wspólne zasilanie: podłoga q.
//   s8_poprawa     — „Ta sama poprawa, trzy miejsca” (P23): zysk z poprawy
//                    o 0.02 każdego elementu szeregu (istotność Birnbauma · Δ).
(function () {
  "use strict";
  var C = window.lcCharts, S = window.lcSF, Z = window.lcS8;
  if (!C || !S || !Z) return;
  var U = Z.util;

  var N_MAX = 6;                 // liczba gałęzi na osi (P19B)
  var LOG_FLOOR = -6.3;          // najniższa wartość log10 na osi P19B
  var LOG_GOAL = -4;             // log10(0.0001): cel ryzyka, R* = 0.9999

  function num(vals, id) { return Number(vals[id]); }

  // Ryzyko jednej serii gałęzi niezależnych: (1 − r)^n.
  function nRisk(r, n) { return Math.pow(1 - r, n); }
  // log10 ryzyka przycięty do dolnej granicy osi.
  function logClip(x) { return Math.max(LOG_FLOOR, Math.log10(x)); }
  // Najmniejsze n z (1 − r)^n ≤ 0.0001; zapas 1e-9 na zaokrąglenia.
  function gammaGoal(r) { return Math.ceil(Math.log(0.0001) / Math.log(1 - r) - 1e-9); }

  S.register({
    s8_galezie_log: {
      draw: function (v, P, k, state, vals) {
        var r = num(vals, "s8p19b_r"), q = num(vals, "s8p19b_q");
        state.r = r; state.q = q;
        var ind = [], com = [];
        for (var i = 1; i <= N_MAX; i++) {
          // punkty poniżej zakresu osi pomijamy (linia urywa się na krawędzi, bez sztucznego załamania)
          if (Math.log10(nRisk(r, i)) >= LOG_FLOOR) ind.push([i, logClip(nRisk(r, i))]);
          com.push([i, logClip(1 - (1 - q) * (1 - nRisk(r, i)))]);
        }
        var logQ = Math.log10(q);
        var layers = [
          { type: "line", data: ind, color: P.secondary, width: 2.2, dash: q > 0 ? [5, 4] : null },
          { type: "points", data: ind, color: P.secondary, size: 7 }
        ];
        if (q > 0) {
          layers.push({ type: "line", data: com, color: P.accent, width: 2.8 });
          layers.push({ type: "points", data: com, color: P.accent, size: 8 });
          layers.push({ type: "line", data: [[0.5, logQ], [6.5, logQ]], color: P.accent, width: 1.4, dash: [3, 3] });
          // Napis przy prawym końcu, a dla słabszych gałęzi (r < 0.85) przy lewym: tam krzywe
          // niezależne schodzą w dół przez prawy koniec i zasłaniają napis.
          var floorRight = r >= 0.85;
          layers.push({ type: "text", x: floorRight ? 6.4 : 0.6, y: logQ, text: "podłoga q = " + U.fmt(q, 2),
            color: P.accent, align: floorRight ? "right" : "left", mono: true, halo: true });
        }
        layers.push({ type: "line", data: [[0.5, LOG_GOAL], [6.5, LOG_GOAL]], color: P.ink, width: 1.6, dash: [6, 4] });
        // Napis celu: przy mocnych gałęziach (r ≥ 0.9) prawy koniec, bo krzywa niezależna
          // przecina cel już przy n = 1…2 i zasłania lewy.
        var goalRight = r >= 0.9;
        layers.push({ type: "text", x: goalRight ? 6.4 : 0.6, y: LOG_GOAL, text: "cel: ryzyko 0.0001 (R* = 0.9999)",
          color: P.ink, align: goalRight ? "right" : "left", mono: true, halo: true });
        var legend = [{ text: "niezależne gałęzie", color: P.secondary }];
        if (q > 0) legend.push({ text: "ze wspólnym zasilaniem", color: P.accent });
        return {
          x: [0.5, 6.5], y: [LOG_FLOOR, 0.2],
          xLabels: { 1: "1", 2: "2", 3: "3", 4: "4", 5: "5", 6: "6" }, xName: "Liczba gałęzi",
          yLabels: { 0: "1", "-1": "0.1", "-2": "0.01", "-3": "0.001", "-4": "0.0001", "-5": "0.00001", "-6": "0.000001" },
          yName: "Ryzyko układu (skala log.)",
          legend: legend, layers: layers,
          aria: "Ryzyko układu o gałęziach o niezawodności " + r + " na skali logarytmicznej" +
            (q > 0 ? " ze wspólnym zasilaniem q = " + q : "") + "."
        };
      },
      update: function (root, state) {
        var r = state.r, q = state.q, goal = gammaGoal(r);
        S.setValue(root, "goal", String(goal));
        S.setValue(root, "goalc", q > 0 ? "nieosiągalne" : String(goal));
        var p6 = q > 0 ? 1 - (1 - q) * (1 - nRisk(r, N_MAX)) : nRisk(r, N_MAX);
        // bardzo małe ryzyko: bez ogona zer z fmtP
        S.setValue(root, "risk6", p6 < 1e-6 - 1e-12 ? "< 0.000001" : p6 < 0.01 ? U.fmtP(p6).replace(/0+$/, "") : U.fmtP(p6));
      }
    },

    s8_poprawa: {
      draw: function (v, P, k, state, vals) {
        var R = [num(vals, "s8p23_r1"), num(vals, "s8p23_r2"), num(vals, "s8p23_r3")];
        var names = ["wentylator", "czujnik", "zasilanie"], caps = ["Wentylator", "Czujnik", "Zasilanie"];
        var D = 0.02;
        // Wariant i: R elementu i rośnie o 0.02, pozostałe bez zmian. Zysk szeregu to
        // 0.02 · iloczyn niezawodności pozostałych elementów.
        var rest = R.map(function (_, i) {
          var p = 1;
          R.forEach(function (x, j) { if (j !== i) p *= x; });
          return p;
        });
        var gains = rest.map(function (b) { return D * b; });
        var best = 0;
        gains.forEach(function (g, i) { if (g > gains[best]) best = i; });
        var rs = R[0] * R[1] * R[2];
        state.rs = rs; state.best = best; state.after = rs + gains[best];
        state.names = names;
        var others = [], top = [], texts = [], labels = {};
        gains.forEach(function (g, i) {
          var bin = [i + 1 - 0.4, i + 1 + 0.4, g];
          (i === best ? top : others).push(bin);
          var o = R.filter(function (_, j) { return j !== i; });
          labels[i + 1] = caps[i] + "\n" + U.fmt(R[i], 2) + " → " + U.fmt(R[i] + D, 2);
          texts.push({ type: "text", x: i + 1, y: g, text: "R szeregu +" + U.fmt(g, 4), color: P.ink, bold: i === best, halo: true });
          texts.push({ type: "text", x: i + 1, y: g * 0.62, valign: "middle", text: "pozostałe bez zmian", color: "#fff", size: 0.9, minW: 520 });
          texts.push({ type: "text", x: i + 1, y: g * 0.42, valign: "middle",
            text: U.fmt(o[0], 2) + " · " + U.fmt(o[1], 2) + " = " + U.fmt(rest[i], 3), color: "#fff", bold: true, minW: 520 });
        });
        var layers = [{ type: "bins", data: others, color: P.secondary, alpha: 0.9 }];
        layers.push({ type: "bins", data: top, color: P.accent });
        return {
          x: [0.4, 3.6], y: [0, 0.023],
          xLabels: labels, noXGrid: true,
          xName: "Wariant: R którego elementu rośnie o 0.02",
          yName: "Wzrost R szeregu",
          layers: layers.concat(texts),
          aria: "Trzy warianty poprawy R jednego elementu szeregu o 0.02; najwięcej daje " + names[best] +
            " (wzrost R szeregu o " + U.fmt(gains[best], 4) + ")."
        };
      },
      update: function (root, state) {
        S.setValue(root, "rs", U.fmtP(state.rs));
        S.setValue(root, "best", state.names[state.best]);
        S.setValue(root, "after", U.fmtP(state.after));
      }
    }
  });
})();
