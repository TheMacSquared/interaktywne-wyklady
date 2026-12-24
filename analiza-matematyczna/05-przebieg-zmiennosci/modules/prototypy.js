// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, seq, ln, pt, tx, circ, rc, fn, pn, ax, tb, card, who, drag, hit, space, sl,
    seg, btn, steps } = lcProto;
  const { sin, cos, exp, sqrt, abs, floor, hypot, PI, min, max, pow } = Math;

  const dn = (g, x, h = 1e-4) => (g(x + h) - g(x - h)) / 2 / h, d2 = (g, x, h = 1e-3) => (g(x + h) - 2 * g(x) + g(x - h)) / h / h;

  add("Pudełko z kartonu", {
    s: { v: [] }, ui: { x: sl("wycięcie x, cm", 0, 15, 0.5, 2) },
    draw: s => { const V = x => x * (30 - 2 * x) ** 2, x = s.x, k = 5, c = x * k, S = space(s, [290, 170], 4.4, 160), b = 15 - x, P = (i, j, z) => [i * b, j * b, z]; if (!s.v.includes(x)) s.v.push(x); return [rc(16, 34, 150, 150, "g", "g", 0.2), [[0, 0], [1, 0], [0, 1], [1, 1]].map(([i, j]) => rc(16 + i * (150 - c), 34 + j * (150 - c), c, c, "a", "a", 0.45, 1)), ln(16 + c, 34, 16 + c, 184, "g", 1.5, true), ln(166 - c, 34, 166 - c, 184, "g", 1.5, true), ln(16, 34 + c, 166, 34 + c, "g", 1.5, true), ln(16, 184 - c, 166, 184 - c, "g", 1.5, true), tx(91, 210, "arkusz 30 × 30", "m"), S.orbit(), b > 0 && S.faces([[[-1, -1], [1, -1]], [[1, -1], [1, 1]], [[1, 1], [-1, 1]], [[-1, 1], [-1, -1]]].map(([p, q]) => ({ pts: [P(...p, 0), P(...q, 0), P(...q, x), P(...p, x)], col: "g", op: 0.35 })).concat([{ pts: [P(-1, -1, 0), P(1, -1, 0), P(1, 1, 0), P(-1, 1, 0)], col: "a", op: 0.25 }])),
      ax([0, 15.6, 0, 2300], { at: [425, 10, 200, 178], tk: [5, 1000], xl: "x" }, s.v.map(u => pt(u, V(u), "r", 3)), pt(x, V(x), "a", 7)), tx(525, 236, `${f(V(x), 0)} cm³`, "a", { b: true, size: 22 }), tx(290, 248, `${f(30 - 2 * x)} × ${f(30 - 2 * x)} × ${f(x)}`, "i", { size: 16 })]; },
    msg: s => s.x === 5 ? "Tu wykres przestaje rosnąć i zaczyna maleć: największa objętość to 2000 cm³." : "Zmieniaj wycięcie. Wykres powstaje z pudełek, które sprawdzisz."
  });

  const EK = [["gładki szczyt", x => 1.2 - x * x, 0, "f ′ = 0, znak + na −", 1], ["ostrze", x => 1.2 - 1.3 * abs(x), 0, "f ′ nie istnieje, znak + na −", 1], ["kraniec", x => x > 1.6 || x < -1.6 ? NaN : 0.8 * x, 1.6, "koniec dziedziny", 1], ["x³", x => x ** 3, 0, "f ′ = 0, znak + i +", 0]];
  add("Gdzie szukać ekstremum", {
    s: { k: 0, x: [-0.9, -0.9, -0.9, -0.9], g: [-1, -1, -1, -1] },
    draw: s => [EK.map(([t, g, c, w, y], i) => { const [x, , W] = pn(i + 1, 4), u = s.x[i], e = 0.35, sg = v => { const q = g(v + 1e-4) - g(v - 1e-4); return Number.isFinite(q) ? q > 0 ? "+" : "−" : "brak"; }; return [ax([-2, 2, -2, 2], { at: [x, 6, W, 150], ti: t }, fn(g), [-e, e].map(d => { const v = u + d, m = dn(g, v); return Number.isFinite(m) && ln(v - 0.3, g(v) - 0.3 * m, v + 0.3, g(v) + 0.3 * m, d < 0 ? "n" : "s", 4); }), drag(u, g(u), q => { s.x[i] = clamp(rnd(q, 0.1), -1.6, 1.6); }, "g", { step: 0.1, lab: `punkt na wykresie: ${t}` })), tx(x + W / 2, 178, `znaki: ${sg(u - e)} i ${sg(u + e)}`, "i", { size: 14 }), ["ekstremum", "nie ma"].map((q, j) => hit(`${t}: ${q}`, () => { if (abs(u - c) < 0.06) s.g[i] = j; s.k = i; }, card(x + W / 2 * j + 1, 190, W / 2 - 3, 30, null, q, { on: s.g[i] === j, col: s.g[i] === j ? (j === 0) === !!y ? "s" : "a" : "i", size: 12.5 }))), s.g[i] >= 0 && tx(x + W / 2, 244, w, "m", { size: 11.5 })]; })],
    msg: s => abs(s.x[s.k] - EK[s.k][2]) > 0.06 && s.g[s.k] < 0 ? "Najpierw ustaw punkt w podejrzanym miejscu: zero pochodnej, ostrze albo kraniec. Potem odpowiedz." : "Niebieska i zielona kreska pokazują pochodną przed punktem i za nim. Ekstremum rozstrzyga zmiana znaku."
  });

  add("Gdy druga pochodna milczy", {
    ui: { x: sl("punkt x", -1, 1, 0.05, -0.6) },
    draw: s => { const x = s.x, D = [["x³", v => v ** 3, 3 * x * x, 6 * x, "przegięcie", "a"], ["x⁴", v => v ** 4, 4 * x ** 3, 12 * x * x, "minimum", "s"], ["−x⁴", v => -(v ** 4), -4 * x ** 3, -12 * x * x, "maksimum", "n"]]; return D.map(([t, g, a, b, w, c], i) => { const [X, , W] = pn(i + 1, 3); return [ax([-1.4, 1.4, -1.8, 1.8], { at: [X, 6, W, 168], ti: t }, fn(g, { col: c }), fn(v => g(x) + a * (v - x), { a: x - 0.4, b: x + 0.4, col: "g" }), pt(x, g(x), "g", 7)), tx(X + W / 2, 200, `f ′ = ${f(a)}   f ″ = ${f(b)}`, "i", { size: 16 }), x === 0 && tx(X + W / 2, 236, w, c, { b: true, size: 19 })]; }); },
    msg: s => s.x === 0 ? "Wszędzie f ′ = 0 i f ″ = 0, a za każdym razem dzieje się co innego. Rozstrzyga zmiana znaku f ′." : "Przesuń punkt do zera i porównaj liczby pod wykresami."
  });

  add("Ratownik", {
    s: { x: 5 }, ui: { v: sl("prędkość w wodzie, m/s", 1, 6, 0.5, 2) },
    draw: s => { const A = [8, 20], B = [72, 20], x = s.x * 8, T = u => hypot(u - A[0], A[1]) / 6 + hypot(B[0] - u, B[1]) / s.v, k = 5, X = u => 14 + k * u, best = seq(0, 80, 0.5).reduce((a, b) => T(b) < T(a) ? b : a), P = [X(x), 128]; s.ok = abs(x - best) < 1.1; const S = seq(8, 72, 1).map(T), lo = min(...S), hi = max(...S); return [rc(14, 6, 400, 122, "n", null, 0.25, 0), rc(14, 128, 400, 122, "g", null, 0.25, 0), tx(24, 28, `woda: ${f(s.v)} m/s`, "n", { an: "start" }), tx(404, 240, "piasek: 6 m/s", "g", { an: "end" }), ln(X(A[0]), 228, X(B[0]), 28, "m", 1.5, true), ln(X(A[0]), 228, ...P, "a", 4), ln(...P, X(B[0]), 28, "a", 4), who(X(A[0]), 236, "a", 0.8), circ(X(B[0]), 28, 8, "i", "i", 0.6), drag(...P, u => { s.x = clamp(rnd((u - 14) / k, 1), 0, 80) / 8; }, "a", { step: 5, lab: "wejście do wody" }), tx(530, 40, `${f(T(x), 2)} s`, s.ok ? "s" : "a", { b: true, size: 26 }), tx(530, 64, `droga ${f(hypot(x - 8, 20) + hypot(72 - x, 20), 1)} m`, "m"), ax([0, 80, lo - (hi - lo) * 0.15, hi], { at: [445, 90, 180, 130] }, fn(T, { col: "r" }), pt(x, T(x), s.ok ? "s" : "a", 7)), tx(530, 246, "czas a miejsce wejścia", "m", { size: 14 })]; },
    msg: s => s.ok ? "Dno wykresu: tu pochodna czasu jest zerem. Najkrótsza droga jest gdzie indziej." : "Przeciągnij miejsce wejścia do wody i szukaj najkrótszego czasu. Zmień też prędkość w wodzie."
  });

  const EP = ["Coraz więcej nowych przypadków każdego dnia.", "Szczyt: nowych przypadków przestaje przybywać.", "Nowych przypadków ubywa, chorych nadal przybywa."];
  add("Krzywa epidemii", {
    s: { g: -1 }, ui: { d: sl("dzień", 0, 120, 1, 35) },
    draw: s => { const F = x => 1 / (1 + exp(-x)), G = [F, x => F(x) * (1 - F(x)), x => F(x) * (1 - F(x)) * (1 - 2 * F(x))], x = (s.d - 60) / 10, z = abs(s.d - 60) <= 2 ? 1 : s.d < 60 ? 0 : 2; if (s.od !== s.d) { s.od = s.d; s.g = -1; } s.z = z; return [G.map((g, i) => ax([-6, 6, [0, 0, -0.12][i], [1.1, 0.29, 0.12][i]], { at: [20, [6, 92, 176][i], 330, 72] }, fn(g, { col: "ans"[i] }), pt(x, g(x), "ans"[i], 6))), ln(20 + 330 * (x + 6) / 12, 6, 20 + 330 * (x + 6) / 12, 250, "g", 2, true), [["wszyscy chorzy", F(x) * 10000], ["nowi dziennie", G[1](x) * 1000], ["zmiana nowych", G[2](x) * 100]].map(([t, v], i) => tx(362, [26, 48, 70][i], `${t}: ${f(v, 0)}`, "ans"[i], { an: "start", b: true, size: 16 })), EP.map((t, i) => hit(t, () => { s.g = i; }, card(362, 92 + 54 * i, 270, 46, null, t.length > 34 ? [t.slice(0, t.lastIndexOf(" ", 32)), t.slice(t.lastIndexOf(" ", 32) + 1)] : t, { on: s.g === i, col: s.g === i ? i === z ? "s" : "a" : "i", size: 14 })))]; },
    msg: s => s.g < 0 ? "Wybierz dzień i zdanie z komunikatu, które do niego pasuje." : s.g === s.z ? "Zgadza się. Zmianę widać na zielonym wykresie, zanim pojawi się w łącznej liczbie." : "Sprawdź znak zmiany nowych przypadków na dolnym wykresie."
  });

  const NG = [["Ceny rosną", "coraz szybciej", x => 0.3 * x * x + 0.2, "+", "+"], ["Ceny rosną,", "inflacja spada", x => 1.6 * sqrt(x) + 0.1, "+", "−"], ["Ceny spadają", "coraz szybciej", x => 2.9 - 0.3 * x * x, "−", "−"], ["Ceny spadają", "coraz wolniej", x => 2.9 - 1.6 * sqrt(x), "−", "+"]], NO = [3, 0, 1, 2];
  add("Cztery nagłówki", {
    s: { q: 0, m: [-1, -1, -1, -1] },
    draw: s => [NG.map(([a, b], i) => hit(`${a} ${b}`, () => { s.q = i; }, card(12 + 157 * i, 4, 146, 56, null, [a, b], { on: s.q === i, size: 15 }))), NO.map((k, i) => { const x = 12 + 157 * i, r = s.m[k] === i; return [hit(`wykres ${i + 1}`, () => { s.m[s.q] = i; }, rc(x, 98, 146, 120, "w", "r", 1, 1.5, 6), ax([0, 3, 0, 3], { at: [x + 20, 108, 106, 100] }, fn(NG[k][2], { col: "n", w: 4 }))), r && tx(x + 73, 246, `f ′: ${NG[k][3]}   f ″: ${NG[k][4]}`, "s", { b: true, size: 17 })]; }), s.m.map((v, i) => v >= 0 && ln(85 + 157 * i, 61, 85 + 157 * v, 97, NO[v] === i ? "s" : "a", 4, NO[v] !== i))],
    msg: s => { const v = s.m[s.q]; return v < 0 ? "Zaznacz nagłówek, a potem wykres cen, który do niego pasuje." : NO[v] === s.q ? "Zgadza się. Znaki obu pochodnych słychać w samym zdaniu." : "Jeszcze nie. Czy zmiana przyspiesza, czy zwalnia?"; }
  });

  add("Styczna pod wykresem i nad nim", {
    s: { x: -1.2 }, ui: { k: seg("Funkcja", ["x³ − 2x", "x⁴ − 2x²", "sin 2x"]) },
    draw: s => { const g = [x => 0.55 * (x ** 3 - 2 * x), x => x ** 4 - 2 * x * x, x => 1.5 * sin(2 * x)][s.k], x = s.x, m = dn(g, x), c = d2(g, x), z = abs(c) < 0.12, k = z ? "g" : c > 0 ? "s" : "a"; s.z = z; s.c = c; return [ax([-2.2, 2.2, -2.4, 2.4], { at: [20, 6, 420, 246], tk: 1 }, fn(g, { col: "i" }), fn(u => g(x) + m * (u - x), { a: x - 1, b: x + 1, col: k, w: 4 }), drag(x, g(x), u => { s.x = clamp(rnd(u, 0.05), -1.9, 1.9); }, k, { step: 0.05, lab: "punkt styczności" })), tx(545, 90, `f ″ = ${f(c, 1)}`, k, { b: true, size: 24 }), tx(545, 128, z ? "przechodzi na drugą stronę" : c > 0 ? "styczna pod wykresem" : "styczna nad wykresem", k, { b: true, size: 15 })]; },
    msg: s => s.z ? "Punkt przegięcia: styczna przecina wykres." : "Przesuwaj punkt styczności, aż styczna zmieni stronę."
  });

  // Wykresy z odpowiedziami, które z kolejnych poszlak spełniają.
  const PO = [["f(0) = 2"], ["f ′ < 0 dla 0 < x < 1"], ["f ′ > 0 dla x > 1"], ["granica w ∞ to 1"]];
  const PW = [[x => x < 1 ? 0.4 + 1.6 * (1 - x) ** 2 : 1 - 0.6 * exp(-0.8 * (x - 1) ** 2), [1, 1, 1, 1]], [x => 1 + exp(-x), [1, 1, 0, 1]], [x => 0.6 + 1.4 * (x - 1) ** 2, [1, 1, 1, 0]],
    [x => 1 + exp(-0.45 * x) * sin(2.2 * x), [0, 0, 0, 1]], [x => 1 + cos(PI * x / 2) / (1 + 0.2 * x), [1, 1, 0, 1]], [x => 2.4 - 0.4 * x, [0, 1, 0, 0]]];
  add("Wykres z poszlak", {
    s: { n: 1, x: [0, 0, 0, 0, 0, 0], bad: -1 }, ui: { b: btn("Następna poszlaka", s => { s.n = min(4, s.n + 1); s.bad = -1; }), r: btn("Od nowa", s => { s.n = 1; s.x = [0, 0, 0, 0, 0, 0]; s.bad = -1; }) },
    draw: s => { s.left = PW.filter((p, i) => !s.x[i]).length; s.good = PW.every((p, i) => !!s.x[i] === p[1].slice(0, s.n).some(v => !v)); return [PO.map(([t], i) => card(12, 8 + 62 * i, 190, 50, null, i < s.n ? t : "?", { on: i < s.n, size: 16 })), PW.map(([g], i) => { const x = 220 + 140 * (i % 3), y = 8 + 126 * floor(i / 3); return hit(`wykres ${i + 1}`, () => { if (s.x[i]) s.x[i] = 0; else if (PW[i][1].slice(0, s.n).some(v => !v)) { s.x[i] = 1; s.bad = -1; } else s.bad = i; }, rc(x, y, 130, 116, "w", s.bad === i ? "a" : s.x[i] ? "r" : "s", 1, s.x[i] ? 1.5 : 3, 6), ax([0, 6, 0, 3], { at: [x + 10, y + 8, 110, 98] }, ln(0, 1, 6, 1, "r", 1.2, true), ln(0, 2, 6, 2, "r", 1.2, true), fn(g, { a: 0, col: s.x[i] ? "r" : "i" })), s.x[i] && [ln(x + 12, y + 12, x + 118, y + 104, "a", 2.5), ln(x + 118, y + 12, x + 12, y + 104, "a", 2.5)]); })]; },
    msg: s => s.bad >= 0 ? "Ten wykres pasuje do wszystkich odkrytych poszlak." : s.good ? s.n === 4 ? "Został jeden wykres: poszlaki razem ustaliły kształt." : `Dobrze, zostało ${s.left}. Odkryj następną poszlakę.` : "Kliknij wykresy, które przeczą odkrytym poszlakom. Kreski przerywane to wysokości 1 i 2."
  });

  add("Stężenie leku po tabletce", {
    ui: { n: steps(6), t: sl("godzina", 0, 7, 0.1, 0.5) },
    draw: s => { const g = t => t * exp(-t), n = s.n, col = ["t", "0–1", "1", "1–2", "2", "2–∞"]; return [ax([0, 7, 0, 0.42], { at: [40, 8, 330, 222], tk: [1, 0.1], xl: "godz." }, n === 0 && pt(0, 0, "a", 7), n > 0 && ln(5, 0.004, 7, 0.004, "g", 3, true), n > 1 && [ln(1, 0, 1, g(1), "s", 1.5, true), ln(0.4, g(1), 1.6, g(1), "s", 3), pt(1, g(1), "s", 8)], n > 2 && fn(g, { a: 0, b: 1.4 }), n > 3 && [ln(2, 0, 2, g(2), "g", 1.5, true), pt(2, g(2), "g", 8), fn(g, { a: 0, b: 2.6 })], n > 4 && [fn(g, { a: 0 }), pt(s.t, g(s.t), "n", 7)]), tb(392, 26, [col, ["f ′", ...["+", "0", "−", "−", "−"].map(v => n > 1 ? v : "?")], ["f ″", ...["−", "−", "−", "0", "+"].map(v => n > 3 ? v : "?")], ["f", ...["↗", "max", "↘", "p.p.", "↘"].map(v => n > 3 ? v : n > 1 && v !== "p.p." ? v : "?")]], { cw: [32, 42, 42, 42, 42, 44], rh: 36, size: 14 }), tx(514, 200, ["f(t) = t e⁻ᵗ,  t ≥ 0", "granica w ∞: 0", "f ′ = (1 − t) e⁻ᵗ", "wartość w szczycie: 1/e ≈ 0,37", "f ″ = (t − 2) e⁻ᵗ", `f(${f(s.t)}) = ${f(g(s.t), 3)}`][n], "a", { b: true, size: 17 }), n > 4 && tx(514, 232, `tempo ${f((1 - s.t) * exp(-s.t), 3)}`, "n", { size: 16 })]; },
    msg: s => ["Dziedzina zaczyna się w chwili połknięcia, f(0) = 0.", "Po długim czasie lek znika.", "Zero pochodnej w t = 1 ze zmianą znaku: szczyt.", "Przed szczytem funkcja rośnie.", "W t = 2 zmienia się wygięcie. Tu lek ubywa najszybciej.", "Gotowy wykres. Przesuń godzinę i sprawdź, gdzie tempo jest najmniejsze."][s.n]
  });

  add("Czego nie widać w oknie", {
    s: { c: 0 }, ui: { z: sl("powiększenie", 0, 1.3, 0.02, 0) },
    draw: s => { const g = x => x * x / 12 + 0.004 * sin(30 * x), w = 6 / pow(10, s.z), c = s.c, y = g(c), k = w / 6, dy = max(3.4 * k * k, 0.012), y0 = s.z < 0.3 ? 0 : y - dy * 0.3, d = seq(c - w, c + w, w / 150).filter((x, i, a) => i && dn(g, x) * dn(g, a[i - 1]) < 0).length; s.d = d; return [ax([-6, 6, 0, 3.4], { at: [16, 20, 190, 150] }, fn(g), rc(c - w, max(0, y0), 2 * w, min(3.4, dy), null, "g", 0, 2.5), drag(c, g(c), x => { s.c = clamp(rnd(x, 0.1), -5, 5); }, "g", { step: 0.1, lab: "środek okna" })), tx(110, 200, "cały wykres", "m"), rc(226, 6, 400, 246, "w", "g", 1, 2.5, 6), ax([c - w, c + w, y0, y0 + max(dy, s.z < 0.3 ? 3.4 : 0)], { at: [234, 14, 384, 230], axes: false }, fn(g, { n: 900 })), tx(110, 234, s.z < 0.6 ? "gładka parabola" : `ekstremów w oknie: ${d}`, "g", { b: true, size: 16 })]; },
    msg: s => s.z < 0.6 ? "f(x) = x²/12 + 0,004 sin 30x. Powiększaj okolicę zera i przesuwaj środek okna." : s.d > 1 ? "Pochodna x/6 + 0,12 cos 30x zeruje się kilka razy. Rachunek to znajduje, okno programu ukrywa." : "Tu wykres jest spokojny. Wróć bliżej zera."
  });

  add("Trzy wykresy, jedna kreska", {
    s: { x: -1.6 }, ui: { b: btn("Następna ważna cecha", s => { const C = [-0.873, 0, 0.873]; s.x = C.find(c => c > s.x + 0.01) ?? C[0]; }) },
    draw: s => { const G = [x => 0.7 * x ** 3 - 1.6 * x, x => 2.1 * x * x - 1.6, x => 4.2 * x], x = s.x, m = G[1](x), c = G[2](x), z0 = abs(m) < 0.09, z1 = abs(c) < 0.12, X = 20 + 380 * (x + 2.2) / 4.4; return [G.map((g, i) => ax([-2.2, 2.2, -[3, 3, 5][i], [3, 3, 5][i]], { at: [20, [6, 90, 174][i], 380, 76] }, fn(g, { col: "ans"[i] }), i === 0 && fn(u => g(x) + m * (u - x), { a: x - 0.5, b: x + 0.5, col: "g" }), pt(x, g(x), "ans"[i], 6))), ln(X, 4, X, 254, "g", 2), drag(X, 252, u => { const v = (u - 20) * 4.4 / 380 - 2.2, C = [-0.873, 0, 0.873].find(q => abs(q - v) < 0.05); s.x = C ?? clamp(rnd(v, 0.05), -2.1, 2.1); }, "g", { step: 8, lab: "kreska" }), [["f", z0 ? c < 0 ? "szczyt" : "dołek" : z1 ? "przegięcie" : m > 0 ? "rośnie" : "maleje", "a", 50], ["f ′", z0 ? "= 0" : z1 ? "najmniejsza" : m > 0 ? "> 0" : "< 0", "n", 134], ["f ″", z1 ? "= 0" : c > 0 ? "> 0" : "< 0", "s", 218]].map(([t, w, k, y]) => tx(425, y, `${t}: ${w}`, k, { an: "start", b: true, size: 21 }))]; },
    msg: () => "Przeciągaj kreskę za uchwyt na dole. Każda cecha wykresu ma swój ślad w pochodnych."
  });
})();
