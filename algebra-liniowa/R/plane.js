// Płaszczyzna i macierze dla wykładów algebry. Rysuje silnik lcSF
// (shared/lc_stat_figures.js); tu powstaje tylko opis rysunku: warstwy liczone z macierzy.
(function () {
  "use strict";
  var C = window.lcCharts, SF = window.lcSF;
  // Zakresy osi (od -D do D) i odstępy podziałek.
  var DOMAINS = [[4, 1], [6, 1], [12, 2], [24, 4], [60, 10], [120, 20], [400, 100]];
  var PATCH = 10;    // przekształcana siatka: linie całkowite od -10 do 10

  function mul(A, B) {
    return A.map(function (r) {
      return B[0].map(function (_, j) { return r.reduce(function (s, a, k) { return s + a * B[k][j]; }, 0); });
    });
  }
  function apply(A, p) { return [A[0][0] * p[0] + A[0][1] * p[1], A[1][0] * p[0] + A[1][1] * p[1]]; }
  // Bez resztek zmiennoprzecinkowych: 0.1 * 3 - 0.3 ma dać zero.
  function det2(A) { return Math.round((A[0][0] * A[1][1] - A[0][1] * A[1][0]) * 1e9) / 1e9 + 0; }  // + 0: bez −0
  function square(A) { return [[0, 0], [1, 0], [1, 1], [0, 1]].map(function (p) { return apply(A, p); }); }

  // Liczba wpisana przez studenta: przecinek albo kropka, minus z klawiatury albo „−”.
  // null, gdy zapis jest niepełny ("", "-") albo spoza zakresu.
  function parse(text, min, max) {
    var t = String(text).trim().replace(",", ".").replace("−", "-");
    if (!/^[+-]?(\d+\.?\d*|\.\d+)$/.test(t)) return null;
    var x = Number(t);
    return x < min || x > max ? null : x;
  }
  // Pola al_matrix_input(): data-value trzyma ostatnią poprawną liczbę, więc rysunek
  // nie znika w trakcie wpisywania; po wyjściu z pola niepoprawny zapis wraca do niej.
  function fields(root) {
    root.querySelectorAll(".al-field").forEach(function (f) {
      var min = Number(f.dataset.min), max = Number(f.dataset.max), step = Number(f.dataset.step);
      function show(x) { f.value = String(x).replace("-", "−").replace(".", ","); }
      function take() {
        var x = parse(f.value, min, max);
        if (x !== null) f.dataset.value = x;
        f.setAttribute("aria-invalid", x === null);
      }
      take();
      show(Number(f.dataset.value));
      f.addEventListener("input", take);   // przed przerysowaniem: silnik słucha na kontenerze pól
      f.addEventListener("focus", function () { f.select(); });
      f.addEventListener("blur", function () { show(Number(f.dataset.value)); take(); });
      f.addEventListener("keydown", function (e) {
        e.stopPropagation();               // strzałki nie przełączają rozdziału
        if (e.key === "Enter") { f.blur(); return; }
        if (e.key !== "ArrowUp" && e.key !== "ArrowDown") return;
        e.preventDefault();
        var x = Number(f.dataset.value) + (e.key === "ArrowUp" ? step : -step);
        show(Math.round(Math.max(min, Math.min(max, x)) * 1e6) / 1e6);
        f.dispatchEvent(new Event("input", { bubbles: true }));
      });
    });
  }
  function readFields(root, prefix, n) {
    var M = [];
    for (var i = 1; i <= n; i++) {
      M.push([]);
      for (var j = 1; j <= n; j++) M[i - 1].push(Number(root.querySelector("#" + prefix + "_" + i + j).dataset.value));
    }
    return M;
  }

  // Macierz z suwaków al_matrix_sliders(prefix, …).
  function read(vals, prefix, n) {
    var M = [];
    for (var i = 1; i <= n; i++) {
      M.push([]);
      for (var j = 1; j <= n; j++) M[i - 1].push(Number(vals[prefix + "_" + i + j]));
    }
    return M;
  }

  // Najmniejszy zakres, w którym mieści się figura. Skala skacze rzadko, więc zmianę
  // pola i długości widać przy ruchu suwaka.
  function domain(points) {
    var far = 0;
    points.forEach(function (p) { far = Math.max(far, Math.abs(p[0]), Math.abs(p[1])); });
    var fit = DOMAINS.filter(function (d) { return far <= d[0] * 0.95; })[0] || DOMAINS[DOMAINS.length - 1];
    return fit[0];
  }

  // Odcinek przycięty do okna (Liang–Barsky); null, gdy cały poza oknem.
  function clip(a, b, X, Y) {
    var t0 = 0, t1 = 1, dx = b[0] - a[0], dy = b[1] - a[1];
    var tests = [[-dx, a[0] + X], [dx, X - a[0]], [-dy, a[1] + Y], [dy, Y - a[1]]];
    for (var i = 0; i < 4; i++) {
      var p = tests[i][0], q = tests[i][1];
      if (Math.abs(p) < 1e-12) { if (q < 0) return null; continue; }
      if (p < 0) t0 = Math.max(t0, q / p); else t1 = Math.min(t1, q / p);
    }
    if (t0 >= t1) return null;
    return { from: [a[0] + t0 * dx, a[1] + t0 * dy], to: [a[0] + t1 * dx, a[1] + t1 * dy] };
  }

  // opts: grid (macierz), polygon {points, color}, vectors [{to, color, label}],
  // domain (wspólny zakres kilku rysunków), aria.
  function plane(el, P, fs, opts) {
    var vectors = opts.vectors || [], poly = opts.polygon;
    var D = opts.domain || domain(vectors.map(function (v) { return v.to; }).concat(poly ? poly.points : []));
    // Jednakowa skala obu osi: marginesy wykresu są stałe (alignLeft w lcSF), więc
    // z wymiarów pola wynika zakres dłuższej osi.
    var w = Math.max(50, el.clientWidth - Math.round(fs * 6) - 16);
    var h = Math.max(50, el.clientHeight - 12 - Math.round(fs * 3.4));
    var unit = Math.min(w, h) / (2 * D), X = w / unit / 2, Y = h / unit / 2;
    // Podpisy na wielokrotnościach odstępu; na małym wykresie co drugi.
    var step = DOMAINS.filter(function (d) { return d[0] === D; })[0][1], yLabels = {};
    if (step * unit < fs * 1.8) step *= 2;
    for (var y = -Math.floor(Y / step) * step; y <= Y; y += step) yLabels[y] = SF.fmt(y, 0);
    var layers = [], lines = [];
    for (var k = -PATCH; k <= PATCH; k++) {
      [[[-PATCH, k], [PATCH, k]], [[k, -PATCH], [k, PATCH]]].forEach(function (s) {
        var c = clip(apply(opts.grid, s[0]), apply(opts.grid, s[1]), X, Y);
        if (c) lines.push(c);
      });
    }
    layers.push({ type: "segs", items: lines, color: P.ref, width: 1, alpha: 0.5, z: 1 });
    layers.push({ type: "segs", items: [{ from: [-X, 0], to: [X, 0] }, { from: [0, -Y], to: [0, Y] }], color: P.soft, width: 1.4, z: 2 });
    if (poly) {
      layers.push({ type: "polygon", points: poly.points, fill: C.alpha(poly.color, 0.3) });
      layers.push({ type: "line", data: poly.points.concat([poly.points[0]]), color: poly.color, width: 2 });
    }
    vectors.forEach(function (v) {
      var zero = Math.abs(v.to[0]) < 1e-9 && Math.abs(v.to[1]) < 1e-9;
      layers.push(zero ? { type: "point", x: 0, y: 0, color: v.color, size: 10 }
                       : { type: "arrow", from: [0, 0], to: v.to, color: v.color, width: 3 });
      layers.push({ type: "text", x: v.to[0], y: v.to[1], text: v.label, color: v.color, bold: true, halo: true,
                    valign: "middle", align: v.to[0] < 0 ? "right" : "left" });
    });
    return { x: [-X, X], y: [-Y, Y], xLabelEvery: step, yLabels: yLabels, noXGrid: true, noYGrid: true,
             alignLeft: true, layers: layers, aria: opts.aria };
  }

  // ---- Wzory składane w przeglądarce ------------------------------------------
  function num(x, d) { return SF.fmt(x, d == null ? 2 : d).replace("-", "−"); }
  function macierz(M) {
    var label = "macierz, wiersze: " + M.map(function (r) { return r.map(function (x) { return num(x); }).join(", "); }).join("; ");
    return '<span class="al-mat" role="img" aria-label="' + label + '" style="--al-cols:' + M[0].length + '">' +
      M.map(function (r) { return r.map(function (x) { return "<span>" + num(x) + "</span>"; }).join(""); }).join("") + "</span>";
  }
  // Każdy argument to osobny wzór; na wąskim ekranie przechodzą do następnego wiersza.
  function formula(root, key, parts) {
    root.querySelector('[data-al="' + key + '"]').innerHTML = parts.map(function (h) {
      return '<span class="lc-hmath">' + h + "</span>";
    }).join("");
  }

  // Rycina płaszczyzny: prepare() liczy macierze i wzory, view() zwraca opcje plane().
  function figure(prepare, view) {
    return {
      init: function (s, root) { s.root = root; s.els = root.querySelectorAll(".lc-ec"); fields(root); },
      prepare: prepare,
      draw: view && function (v, P, k, s) {
        P.wrzos = C.token("--upwr-cat-wrzos", "#7a5a9a");
        return plane(s.els[k], P, C.axisFontSize(s.root), view(s, P, k));
      }
    };
  }
  function it(s) { return "<i>" + s + "</i>"; }

  window.alPlane = { mul: mul, apply: apply, det2: det2, square: square, read: read, parse: parse, fields: fields, readFields: readFields, domain: domain, clip: clip,
                     plane: plane, num: num, macierz: macierz, formula: formula, figure: figure, it: it };
})();
