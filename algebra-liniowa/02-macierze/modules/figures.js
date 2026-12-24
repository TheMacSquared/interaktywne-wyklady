// Ryciny wykładu „Macierz jako przekształcenie”. Figura liczy macierze w prepare(),
// rysunek składa alPlane.plane() (algebra-liniowa/R/plane.js).
(function () {
  "use strict";
  var A = window.alPlane, C = window.lcCharts;
  function fig(prepare, view) {
    return {
      init: function (s, root) { s.root = root; s.els = root.querySelectorAll(".lc-ec"); A.fields(root); },
      prepare: prepare,
      draw: view && function (v, P, k, s) {
        P.wrzos = C.token("--upwr-cat-wrzos", "#7a5a9a");
        return A.plane(s.els[k], P, C.axisFontSize(s.root), view(s, P, k));
      }
    };
  }
  var i = function (s) { return "<i>" + s + "</i>"; }, INV = i("A") + "<sup>−1</sup>";

  var wektor = fig(function (s, v, vals, root) {
    s.A = A.readFields(root, "m1", 2);
    s.x = [Number(vals.m1_x1), Number(vals.m1_x2)];
    s.Ax = A.apply(s.A, s.x);
    var col = function (p) { return A.macierz([[p[0]], [p[1]]]); };
    A.formula(root, "wzor", [A.macierz(s.A) + " " + col(s.x) + " = " + col(s.Ax)]);
  }, function (s, P) {
    return { grid: s.A, aria: "Wektor x i jego obraz Ax na siatce przekształconej macierzą A",
      vectors: [{ to: s.x, color: P.niebo, label: "x" }, { to: s.Ax, color: P.accent, label: "Ax" }] };
  });

  var kolumny = fig(function (s, v, vals, root) {
    s.A = A.read(vals, "m2", 2);
    A.formula(root, "wzor", [i("A") + " = " + A.macierz(s.A)]);
  }, function (s, P) {
    return { grid: s.A, aria: "Obraz kwadratu jednostkowego i wektorów bazowych",
      polygon: { points: A.square(s.A), color: P.wrzos },
      vectors: [{ to: A.apply(s.A, [1, 0]), color: P.niebo, label: "A·e₁" }, { to: A.apply(s.A, [0, 1]), color: P.accent, label: "A·e₂" }] };
  });

  var skladanie = fig(function (s, v, vals, root) {
    var M = A.readFields(root, "m3a", 2), N = A.readFields(root, "m3b", 2);
    s.both = [A.mul(M, N), A.mul(N, M)];
    s.domain = A.domain(A.square(s.both[0]).concat(A.square(s.both[1])));
    A.formula(root, "wzor", [i("A") + "·" + i("B") + " = " + A.macierz(s.both[0]), i("B") + "·" + i("A") + " = " + A.macierz(s.both[1])]);
  }, function (s, P, k) {
    return { grid: s.both[k], domain: s.domain, aria: k ? "Kwadrat po przekształceniu BA" : "Kwadrat po przekształceniu AB",
      polygon: { points: A.square(s.both[k]), color: k ? P.szalwia : P.wrzos } };
  });

  var obrot = fig(function (s, v, vals, root) {
    var t = Number(vals.m4_deg) * Math.PI / 180;
    s.R = [[Math.cos(t), -Math.sin(t)], [Math.sin(t), Math.cos(t)]];
    s.x = [2, 1];
    s.Rx = A.apply(s.R, s.x);
    A.formula(root, "wzor", [i("R") + "<sub>θ</sub> = " + A.macierz(s.R),
      A.macierz(s.R) + " " + A.macierz([[2], [1]]) + " = " + A.macierz([[s.Rx[0]], [s.Rx[1]]])]);
  }, function (s, P) {
    return { grid: s.R, aria: "Siatka, kwadrat i wektor obrócone o kąt θ",
      polygon: { points: A.square(s.R), color: P.wrzos },
      vectors: [{ to: s.x, color: P.niebo, label: "x" }, { to: s.Rx, color: P.accent, label: "R·x" }] };
  });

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

  window.lcSF.register({ al_wektor: wektor, al_kolumny: kolumny, al_skladanie: skladanie, al_obrot: obrot,
                         al_pole: pole, al_odwrotna: odwrotna, al_sarrus: sarrus });
  window.alMacierze = { sarrusTerms: sarrusTerms };
})();
