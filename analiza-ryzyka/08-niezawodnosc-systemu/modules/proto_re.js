// Prototypy punktów stop wykładu 08, grupa RE (ryciny lcSF) — ECharts liczony w przeglądarce.
// Kontenery w R: lc_sf_figure() w stop_proto_re.R.
//
//   s8_architektury — Piaskownica „Te same R, dwa systemy” (P9B): elementy, szereg i układ równoległy.
//   s8_czas         — Piaskownica „System pod najsłabszym szeregiem” (P11A): wentylatory 1, 2 i sterownik C.
(function () {
  "use strict";
  var C = window.lcCharts, S = window.lcSF, Z = window.lcS8;
  if (!C || !S || !Z) return;
  var U = Z.util;

  // Krzywa jako [[x, f(x)]…] co krok (stała siatka, bez wygładzania).
  function curve(f, a, b, step) {
    var out = [];
    for (var x = a; x <= b + 1e-9; x += step) out.push([x, f(x)]);
    return out;
  }
  // Punkt na krzywej w chwili t.
  function dot(x, y, color, size) { return { type: "point", x: x, y: y, color: color, size: size || 8 }; }

  // Modele P11 (przykład 8.6): MTTF 1800, 2000 i 2500 h.
  function ra(t) { return U.expR(t, 1800); }
  function rb(t) { return U.expR(t, 2000); }
  function rc(t) { return U.expR(t, 2500); }
  function rsys(t) { return rc(t) * (1 - (1 - ra(t)) * (1 - rb(t))); }

  S.register({
    // P9B — te same R w dwóch systemach: słupki elementów, szeregu i równoległego.
    s8_architektury: {
      draw: function (v, P, k, state, vals) {
        var r1 = Number(vals.s8p9b_r1), r2 = Number(vals.s8p9b_r2);
        var ser = r1 * r2, par = 1 - (1 - r1) * (1 - r2);
        var lo = Math.min(r1, r2), hi = Math.max(r1, r2), w = 0.32;
        state.ser = ser; state.par = par;
        return {
          x: [0.4, 4.6], y: [0, 1.12], noXGrid: true,
          xLabels: { 1: "Element 1", 2: "Element 2", 3: "Szereg", 4: "Równoległy" },
          layers: [
            { type: "bins", data: [[1 - w, 1 + w, r1], [2 - w, 2 + w, r2]], color: P.secondary, alpha: 0.75 },
            { type: "bins", data: [[3 - w, 3 + w, ser]], color: P.accent },
            { type: "bins", data: [[4 - w, 4 + w, par]], color: P.szalwia },
            { type: "line", data: [[0.4, lo], [4.6, lo]], color: P.ref, width: 1.4, dash: [6, 4] },
            { type: "line", data: [[0.4, hi], [4.6, hi]], color: P.ref, width: 1.4, dash: [6, 4] },
            { type: "text", x: 1, y: r1, text: U.fmt(r1, 3), color: P.ink, mono: true, halo: true },
            { type: "text", x: 2, y: r2, text: U.fmt(r2, 3), color: P.ink, mono: true, halo: true },
            { type: "text", x: 3, y: ser, text: U.fmt(ser, 3), color: P.ink, mono: true, halo: true },
            { type: "text", x: 4, y: par, text: U.fmt(par, 3), color: P.ink, mono: true, halo: true }
          ],
          yName: "Niezawodność",
          aria: "Elementy " + U.fmt(r1, 3) + " i " + U.fmt(r2, 3) + "; szereg " + U.fmt(ser, 3) + ", układ równoległy " + U.fmt(par, 3) + "."
        };
      },
      update: function (root, state) {
        S.setValue(root, "r_ser", U.fmtP(state.ser));
        S.setValue(root, "k_ser", U.fmtP(1 - state.ser));
        S.setValue(root, "r_par", U.fmtP(state.par));
        S.setValue(root, "k_par", U.fmtP(1 - state.par));
      }
    },

    // P11A — system mieszany: sterownik C leży na każdej drodze sukcesu.
    s8_czas: {
      draw: function (v, P, k, state, vals) {
        var t = Number(vals.s8p11a_t);
        // Widok: niezawodność R(t) albo prawdopodobieństwo awarii 1 − R(t).
        var fail = vals.s8p11a_view === "f";
        function g(f) { return fail ? function (x) { return 1 - f(x); } : f; }
        var fa = g(ra), fb = g(rb), fc = g(rc), fs = g(rsys);
        state.t = t; state.fail = fail;
        var b = 3000, step = 50;
        // pole między krzywą sterownika (w przód) a krzywą systemu (w tył)
        var upper = curve(fc, 0, b, step), lower = curve(fs, 0, b, step).reverse();
        return {
          x: [0, b], y: [0, 1.05], xLabelEvery: 500,
          handles: [{id:"s8p11a_t",x:t,y:fs(t)}],
          layers: [
            { type: "polygon", points: upper.concat(lower), fill: C.alpha(P.accent, 0.12) },
            { type: "line", data: curve(fa, 0, b, step), color: P.niebo, width: 1.8 },
            { type: "line", data: curve(fb, 0, b, step), color: P.szalwia, width: 1.8 },
            { type: "line", data: curve(fc, 0, b, step), color: P.secondary, width: 2.2 },
            { type: "line", data: curve(fs, 0, b, step), color: P.accent, width: 3.2 },
            { type: "vline", x: t, color: P.ink, width: 1.5, dash: "dashed" },
            dot(t, fa(t), P.niebo, 8),
            dot(t, fb(t), P.szalwia, 8),
            dot(t, fc(t), P.secondary, 8),
            dot(t, fs(t), P.accent, 9)
          ],
          legend: [
            { text: "wentylator 1", color: P.niebo },
            { text: "wentylator 2", color: P.szalwia },
            { text: "sterownik C", color: P.secondary },
            { text: "system", color: P.accent }
          ],
          xName: "Czas (h)", yName: fail ? "Prawdopodobieństwo awarii 1 − R(t)" : "R(t)",
          aria: (fail ? "Prawdopodobieństwo awarii do chwili " : "Niezawodność w chwili ") + t + " h: wentylator 1 " + U.fmt(fa(t), 3) + ", wentylator 2 " + U.fmt(fb(t), 3) +
            ", C " + U.fmt(fc(t), 3) + ", system " + U.fmt(fs(t), 3) + "."
        };
      },
      update: function (root, state) {
        var t = state.t;
        function show(r) { return U.fmtP(state.fail ? 1 - r : r); }
        S.setValue(root, "ra", show(ra(t)));
        S.setValue(root, "rb", show(rb(t)));
        S.setValue(root, "rc", show(rc(t)));
        S.setValue(root, "rs", show(rsys(t)));
      }
    }
  });
})();
