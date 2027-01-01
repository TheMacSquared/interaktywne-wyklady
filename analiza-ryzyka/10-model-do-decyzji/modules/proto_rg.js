// Punkt stop wykładu 10, grupa rg (odnowa). Rycina lcSF liczona
// w przeglądarce; kontenery w R: stop_proto_rg.R. Parametry przychodzą z R w data-config
// (i10p_cfg i pola podane w R); w tym pliku nie ma liczb modelu.
//
//   i10_odnowa — Krzywe sceny „Wymiana wentylatorów w ciągu 3000 h” (P8): G(t) = R(T)^⌊t/T⌋ · R(t − T⌊t/T⌋).
(function () {
  "use strict";
  var C = window.lcCharts, S = window.lcSF, Z = window.lcI10;
  if (!C || !S || !Z) return;
  var U = Z.util;

  // Reguła trzech: p ≈ 3/n (przybliżenie −ln(0.05)/n dla małych p).
  var RULE_OF_THREE = 3;
  // Granica przy zerze wad: trzy cyfry znaczące (0.259, 0.0295, 0.00299). U.fmtP zaokrągla
  // 0.0295 do 0.030, a tu granica ma być czytelna w tym samym rzędzie wielkości co wzór.

  S.register({
    i10_odnowa: {
      draw: function (v, P, k, state, vals) {
        var cfg = state.config, model = v === "exp" ? "exp" : "weibull";
        var T = cfg.time_max, ps = cfg.periods, step = 10;
        // Polityka z okresem wymiany T (null = bez wymiany).
        function G(t, per) {
          if (!per) return U.fanR(cfg, t, model);
          var j = Math.floor(t / per);
          return Math.pow(U.fanR(cfg, per, model), j) * U.fanR(cfg, t - per * j, model);
        }
        function curve(per) {
          var pts = [], t;
          for (t = 0; t <= T; t += step) pts.push([t, G(t, per)]);
          return pts;
        }
        var ends = [G(T, null), G(T, ps[0]), G(T, ps[1])];
        var cols = [P.ink, "#d7633c", "#347789"];  // jak i10p8_cols w stop_proto_rg.R
        var layers = [], x;
        // Pionowe kreski przy wymianach co ps[1].
        for (x = ps[1]; x < T; x += ps[1]) layers.push({ type: "vline", x: x, color: P.subtle, width: 1, dash: [2, 3] });
        layers.push(
          { type: "line", data: curve(null), color: cols[0], width: 2.4 },
          { type: "line", data: curve(ps[0]), color: cols[1], width: 2.4 },
          { type: "line", data: curve(ps[1]), color: cols[2], width: 2.4 });
        state.ends = ends;
        return {
          x: [0, T], y: [0, 1], xLabelEvery: ps[1],
          xName: "Łączny czas pracy (" + cfg.unit + ")", yName: "P(bez awarii do tej chwili)",
          layers: layers,
          legend: [{ text: "bez wymiany", color: cols[0] },
                   { text: "wymiana co " + ps[0] + " " + cfg.unit, color: cols[1] },
                   { text: "wymiana co " + ps[1] + " " + cfg.unit, color: cols[2] }],
          aria: "Trzy polityki odnowy, model " + (model === "exp" ? "wykładniczy" : "Weibulla") +
                ", czas pracy " + T + " " + cfg.unit + ": bez wymiany " + U.fmtP(ends[0]) +
                ", wymiana co " + ps[0] + " " + cfg.unit + " " + U.fmtP(ends[1]) +
                ", wymiana co " + ps[1] + " " + cfg.unit + " " + U.fmtP(ends[2]) + "."
        };
      },
      update: function (root, state) {
        S.setValue(root, "a", U.fmtP(state.ends[0]));
        S.setValue(root, "b", U.fmtP(state.ends[1]));
        S.setValue(root, "c", U.fmtP(state.ends[2]));
      }
    }
  });
})();
