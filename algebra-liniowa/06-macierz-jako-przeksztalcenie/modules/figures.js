// Ryciny wykładu „Macierz jako przekształcenie” (obliczenia i rysunek: algebra-liniowa/R/plane.js).
(function () {
  "use strict";
  var A = window.alPlane, fig = A.figure, i = A.it;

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

  window.lcSF.register({ al_wektor: wektor, al_kolumny: kolumny, al_skladanie: skladanie, al_obrot: obrot });
})();
