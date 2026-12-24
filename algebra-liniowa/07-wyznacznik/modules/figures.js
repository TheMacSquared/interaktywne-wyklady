// Ryciny wykładu „Wyznacznik i macierz odwrotna” (obliczenia i rysunek: algebra-liniowa/R/plane.js).
(function () {
  "use strict";
  var A = window.alPlane, fig = A.figure, i = A.it, INV = i("A") + "<sup>−1</sup>";

  var pole = fig(function (s, v, vals, root) {
    s.A = A.read(vals, "m5", 2);
    s.det = A.det2(s.A);
    A.formula(root, "wzor", ["det " + i("A") + " = " + A.num(s.det, 3), "|det " + i("A") + "| = " + A.num(Math.abs(s.det), 3)]);
  }, function (s, P) {
    return { grid: s.A, aria: "Równoległobok o polu równym wartości bezwzględnej wyznacznika",
      polygon: { points: A.square(s.A), color: s.det < 0 ? P.terakota : P.wrzos },
      vectors: [{ to: A.apply(s.A, [1, 0]), color: P.niebo, label: "A·e₁" }, { to: A.apply(s.A, [0, 1]), color: P.szalwia, label: "A·e₂" }] };
  });
  pole.noteKey = function (vals, s) { return s.det === 0 ? "zero" : s.det < 0 ? "minus" : "plus"; };

  var odwrotna = fig(function (s, v, vals, root) {
    s.A = A.readFields(root, "m6", 2);
    s.det = A.det2(s.A);
    var parts = ["det " + i("A") + " = " + A.num(s.det, 3)];
    if (s.det !== 0) {
      var inv = [[s.A[1][1] / s.det, -s.A[0][1] / s.det], [-s.A[1][0] / s.det, s.A[0][0] / s.det]];
      parts.push(INV + " = " + A.macierz(inv), i("A") + "·" + INV + " = " + A.macierz(A.mul(s.A, inv)));
    }
    A.formula(root, "wzor", parts);
  }, function (s, P) {
    return { grid: s.A, aria: "Kwadrat jednostkowy po przekształceniu macierzą A",
      polygon: { points: A.square(s.A), color: P.wrzos } };
  });
  odwrotna.noteKey = function (vals, s) { return s.det === 0 ? "zero" : "ok"; };

  // Sarrus: macierz z dopisanymi dwiema kolumnami i sześć przekątnych.
  function sarrusTerms(M) {
    var out = { plus: [], minus: [] };
    for (var j = 0; j < 3; j++) {
      out.plus.push(M[0][j] * M[1][(j + 1) % 3] * M[2][(j + 2) % 3]);
      out.minus.push(M[0][(j + 2) % 3] * M[1][(j + 1) % 3] * M[2][j]);
    }
    return out;
  }
  var sarrus = {
    init: function (s, root) { A.fields(root); },
    prepare: function (s, v, vals, root) {
      s.M = A.readFields(root, "m7", 3);
      var t = sarrusTerms(s.M), sum = function (a) { return a.reduce(function (x, y) { return x + y; }, 0); };
      var list = function (a) { return a.map(function (x) { return x < 0 ? "(" + A.num(x, 0) + ")" : A.num(x, 0); }).join(" + "); };
      A.formula(root, "wzor", ['<span class="al-wrap">det ' + i("A") + " = " + list(t.plus) + " − [" + list(t.minus) + "]</span>", "det " + i("A") + " = " + A.num(sum(t.plus) - sum(t.minus), 0)]);
    },
    draw: function (v, P, k, s) {
      var layers = [], down = [], up = [], r, c;
      for (c = 0; c < 3; c++) {
        // Przekątna z przerwami na liczby.
        [[-0.4, -0.2], [0.2, 0.8], [1.2, 1.8], [2.2, 2.4]].forEach(function (t) {
          down.push({ from: [c + t[0], 2 - t[0]], to: [c + t[1], 2 - t[1]] });
          up.push({ from: [c + t[0], t[0]], to: [c + t[1], t[1]] });
        });
      }
      layers.push({ type: "segs", items: down, color: P.niebo, width: 2.5 });
      layers.push({ type: "segs", items: up, color: P.accent, width: 2.5, dash: [6, 5] });
      for (r = 0; r < 3; r++) for (c = 0; c < 5; c++)
        layers.push({ type: "text", x: c, y: 2 - r, text: A.num(s.M[r][c % 3], 0), color: c < 3 ? P.ink : P.subtle,
                      valign: "middle", align: "center", size: 1.5, bold: c < 3 });
      layers.push({ type: "vline", x: 2.5, color: P.rule, width: 1.5 });
      return { x: [-0.6, 4.6], y: [-0.6, 2.6], xLabels: {}, noYGrid: true, hideY: true, layers: layers,
               legend: [{ text: "iloczyny z plusem", color: P.niebo }, { text: "iloczyny z minusem", color: P.accent, dash: true }],
               aria: "Schemat Sarrusa: macierz z dopisanymi dwiema pierwszymi kolumnami i sześcioma przekątnymi" };
    }
  };

  window.lcSF.register({ al_pole: pole, al_odwrotna: odwrotna, al_sarrus: sarrus });
  window.alMacierze = { sarrusTerms: sarrusTerms };
})();
