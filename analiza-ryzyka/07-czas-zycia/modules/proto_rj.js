// Prototypy punktów stop wykładu 07, grupa rj (P25A): hazard przez styczną.
// Ryciny lcSF liczone w przeglądarce; kontenery w R: lc_sf_figure() w stop_proto_rj.R.
//
//   c7_styczna   — „Styczna do F(t) aż do jedynki” (P25A): styczna do F(t) w t ma
//                  nachylenie f(t) i dochodzi do F = 1 po R(t)/f(t) = 1/h(t) godzinach.
(function () {
  "use strict";
  var C = window.lcCharts, S = window.lcSF, Z = window.lcC7;
  if (!C || !S || !Z) return;
  var U = Z.util;

  // Model z przełącznika: oferta A (β = 1, η = MTTF) albo oferta B.
  function model(cfg, offer) {
    var b = offer === "b";
    return { beta: b ? cfg.beta : 1, eta: b ? cfg.eta : cfg.mttf, b: b };
  }
  function hours(x) { return U.fmtH(Math.round(x)); }

  S.register({
    // ---- P25A: styczna do F(t) aż do jedynki ------------------------------------
    c7_styczna: {
      draw: function (v, P, k, state, vals) {
        var cfg = state.config, t = Number(vals.c7p25a_t), m = model(cfg, vals.c7p25a_offer);
        var X = cfg.tmax, col = m.b ? P.bursztyn : P.niebo;
        var F = U.wF(t, m.beta, m.eta), f = U.wf(t, m.beta, m.eta), gap = 1 / U.wh(t, m.beta, m.eta);
        var end = t + gap, inside = end <= X, xe = Math.min(end, X), ye = inside ? 1 : F + f * (X - t);
        var yb = 1.08;  // poziom klamry nad linią F = 1
        state.t = t; state.m = m;
        var gapText = "1/h(t) ≈ " + hours(gap) + (inside ? "" : " →");
        return {
          handles: [{id:"c7p25a_t",x:t,y:F,color:col}], x: [0, X], y: [0, 1.2], xLabelEvery: 1000, yInterval: 0.25,
          layers: [
            { type: "segs", items: [{ from: [0, 1], to: [X, 1] }], color: P.subtle, width: 1.2, dash: [4, 4] },
            { type: "segs", items: [{ from: [t, 0], to: [t, F] }], color: P.subtle, width: 1.2, dash: [3, 3] },
            { type: "line", data: U.fcurve(function (x) { return U.wF(x, m.beta, m.eta); }, 0, X, 200), color: col, width: 2.6 },
            { type: "segs", items: [{ from: [t, F], to: [t, 1] }], color: P.szalwia, width: 3.2 },
            { type: "segs", items: [{ from: [t, F], to: [xe, ye] }], color: P.accent, width: 2.4 },
            { type: "segs", items: [{ from: [t, 1], to: [t, yb] }, { from: [xe, ye], to: [xe, yb] }], color: P.subtle, width: 1.1, dash: [2, 3] },
            { type: "segs", items: [{ from: [t, yb], to: [xe, yb] }], color: P.ink, width: 2.4 },
            { type: "point", x: t, y: F, color: col, size: 11 },
            inside ? { type: "point", x: end, y: 1, color: P.accent, size: 9 } : { type: "arrow", from: [X - 1, yb], to: [X, yb], color: P.ink, width: 2.4 },
            // Napis nad środkiem klamry; gdy klamra sięga prawej części osi, wyrównany do jej prawego końca.
            (t + xe) / 2 > 2600
              ? { type: "text", x: xe, y: yb, text: gapText, color: P.ink, mono: true, bold: true, align: "right" }
              : { type: "text", x: (t + xe) / 2, y: yb, text: gapText, color: P.ink, mono: true, bold: true, fit: true },
            // Napis R(t) po lewej od odcinka; blisko osi y (małe t) po prawej, gdzie przy małym t jest pusto.
            { type: "text", x: t, y: (F + 1) / 2, text: "R(t)", color: P.szalwia, align: t < 700 ? "left" : "right", valign: "middle", halo: true, bold: true }
          ],
          legend: [
            { text: (m.b ? "F(t) oferty B" : "F(t) oferty A"), color: col },
            { text: "styczna: nachylenie f(t)", color: P.accent },
            { text: "do jedynki brakuje R(t)", color: P.szalwia }
          ],
          xName: "Czas pracy (h)", yName: "F(t)",
          aria: "Dystrybuanta " + (m.b ? "oferty B" : "oferty A") + " ze styczną w chwili " + t +
            " godzin; styczna dochodzi do jedynki po " + Math.round(gap) + " godzinach."
        };
      },
      update: function (root, state) {
        var t = state.t, m = state.m, gap = 1 / U.wh(t, m.beta, m.eta);
        S.setValue(root, "F", U.fmtP(U.wF(t, m.beta, m.eta)));
        S.setValue(root, "f", U.fmt(U.wf(t, m.beta, m.eta), 6));
        S.setValue(root, "h", U.fmt(U.wh(t, m.beta, m.eta), 6));
        S.setValue(root, "gap", hours(gap));
        S.setValue(root, "gap2", hours(gap));
      }
    }
  });
})();
