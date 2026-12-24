// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, lin, map, ln, ar, pt, tx, poly, pl, circ, rc, fn, area, ax, card, drag, hit,
    sl, num, seg, btn, steps } = lcProto;
  const { sin, cos, atan, exp, log, abs, min, max, pow } = Math;

  add("Skąd ruszył samochód", {
    s: { C: [0, 1.5, 3] }, ui: { t: sl("czas, h", 0, 5, 0.1, 0) },
    draw: s => { const F = t => t + 0.8 * (1 - cos(t)), X = v => 20 + 34 * v; return [s.C.map((c, i) => { const y = 48 + 70 * i, x = X(c + F(s.t)), k = "ans"[i]; return [ln(16, y + 14, 400, y + 14, "r", 3), rc(x - 4, y - 12, 44, 14, k, k, 0.7, 1, 4), circ(x + 6, y + 5, 5, "i", "i", 1), circ(x + 30, y + 5, 5, "i", "i", 1), drag(X(c), y + 14, u => { s.C[i] = clamp(rnd((u - 20) / 34, 0.25), 0, 4.5); }, k, { step: 8.5, lab: `start samochodu ${i + 1}` }), tx(X(c) + 14, y + 34, `C = ${f(c)}`, k, { an: "start" })]; }), ax([0, 5.2, 0, 2.2], { at: [440, 24, 185, 70], ti: "prędkość" }, fn(t => 1 + 0.8 * sin(t), { col: "i" }), pt(s.t, 1 + 0.8 * sin(s.t), "g", 6)), ax([0, 5.2, 0, 11], { at: [440, 114, 185, 134], ti: "położenie" }, s.C.map((c, i) => [fn(t => c + F(t), { a: 0, b: 5, col: "ans"[i] }), pt(s.t, c + F(s.t), "ans"[i], 5)]))]; },
    msg: () => "Przeciągaj miejsca startu i przesuwaj czas. Prędkości są te same, a wykresy położenia różnią się przesunięciem."
  });

  add("Rodzina przesuniętych krzywych", {
    s: { p: [1.5, 1.2] }, ui: { k: seg("Funkcja f", ["x", "cos x", "eˣ/2"]) },
    draw: s => { const F = [x => x * x / 2, sin, x => exp(x) / 2][s.k], g = [x => x, cos, x => exp(x) / 2][s.k], [a, b] = s.p, C = b - F(a), m = g(a); return [ax([-3, 3, -3, 4], { at: [24, 6, 390, 246], tk: 1 }, map(11, i => [fn(x => F(x) + i - 6, { col: "r", w: 1.5 }), ln(a - 0.3, F(a) + i - 6 - 0.3 * m, a + 0.3, F(a) + i - 6 + 0.3 * m, "n", 2.5)]), fn(x => F(x) + C, { w: 4 }), drag(a, b, (x, y) => { s.p = [clamp(rnd(x, 0.1), -2.8, 2.8), clamp(rnd(y, 0.1), -2.8, 3.8)]; }, "g", { step: 0.1, lab: "punkt" })), tx(530, 60, `F(${f(a)}) = ${f(b)}`, "g", { b: true, size: 20 }), tx(530, 100, `F(x) = ${["x²/2", "sin x", "eˣ/2"][s.k]} ${C < 0 ? "−" : "+"} ${f(abs(C))}`, "a", { b: true, size: 19 }), tx(530, 150, `nachylenie w x = ${f(a)}:`, "m"), tx(530, 176, f(m), "n", { b: true, size: 20 })]; },
    msg: () => "Przeciągaj punkt: przez każdy przechodzi dokładnie jedna krzywa z rodziny, a niebieskie styczne są równoległe."
  });

  add("Dwie stałe", {
    ui: { a: sl("stała z lewej", -2.5, 2.5, 0.1, 1.4), b: sl("stała z prawej", -2.5, 2.5, 0.1, -0.6) }, s: { x: 1.5 },
    draw: s => { const x = s.x, C = x < 0 ? s.a : s.b, F = u => log(abs(u)) + (u < 0 ? s.a : s.b), m = 1 / x; return [ax([-4, 4, -3.6, 3.8], { at: [24, 6, 390, 246], tk: 1 }, fn(u => log(abs(u)), { col: "r", w: 1.5, dash: true }), fn(F, { b: -0.001, col: "n" }), fn(F, { a: 0.001 }), ln(x - 0.7, F(x) - 0.7 * m, x + 0.7, F(x) + 0.7 * m, "g", 4), drag(x, F(x), u => { const v = clamp(rnd(u, 0.1), -3.8, 3.8); s.x = abs(v) < 0.2 ? (v < 0 ? -0.2 : 0.2) : v; }, "g", { step: 0.1, lab: "punkt" })), tx(530, 56, `ln|x| ${s.a < 0 ? "−" : "+"} ${f(abs(s.a))} dla x < 0`, "n", { b: true, size: 17 }), tx(530, 86, `ln|x| ${s.b < 0 ? "−" : "+"} ${f(abs(s.b))} dla x > 0`, "a", { b: true, size: 17 }), tx(530, 140, `nachylenie w x = ${f(x)}: ${f(m)}`, "g", { size: 16 }), tx(530, 168, `1/x = ${f(1 / x)}`, "i", { size: 16 })]; },
    msg: s => s.a === s.b ? "Ta sama stała po obu stronach to tylko szczególny przypadek." : "Pochodna wszędzie wynosi 1/x, choć stałe są różne: przerwa w zerze rozdziela kawałki."
  });

  const ZG = [["∫ x³ dx", "x³", ["x⁴", "x⁴/4", "3x²"], ["4x³", "x³", "6x"], 1], ["∫ cos 2x dx", "cos 2x", ["sin 2x", "2 sin 2x", "sin 2x / 2"], ["2 cos 2x", "4 cos 2x", "cos 2x"], 2], ["∫ e⁻ˣ dx", "e⁻ˣ", ["e⁻ˣ", "−e⁻ˣ", "−x e⁻ˣ"], ["−e⁻ˣ", "e⁻ˣ", "(x − 1) e⁻ˣ"], 1]];
  add("Zgadnij i sprawdź", {
    s: { g: [-1, -1, -1] },
    draw: s => ZG.map(([t, w, O, D, r], i) => { const y = 12 + 82 * i, c = s.g[i], ok = c === r; return [tx(16, y + 32, t, "i", { an: "start", b: true, size: 19 }), O.map((o, j) => hit(`${t}: ${o}`, () => { s.g[i] = j; }, card(140 + 98 * j, y + 6, 90, 42, null, o, { on: c === j, col: c === j ? ok ? "s" : "a" : "i", size: 16 }))), c >= 0 && [ar(438, y + 27, 468, y + 27, "m"), tx(478, y + 25, `pochodna: ${D[c]}`, ok ? "s" : "a", { an: "start", b: true, size: 15 }), tx(478, y + 46, ok ? "to jest to" : `miało wyjść ${w}`, "m", { an: "start", size: 14 })]]; }),
    msg: s => s.g.every((v, i) => v === ZG[i][4]) ? "Każdą całkę sprawdza jedno różniczkowanie." : "Wybierz odpowiedź, a pochodna od razu pokaże, czego brakuje. Często tylko stałego mnożnika."
  });

  add("Dwa pola w prostokącie", {
    ui: { k: sl("wygięcie krzywej", 0.3, 4, 0.1, 1.8) }, s: { u: 0.8 },
    draw: s => { const g = u => pow(u, s.k), U = s.u, V = g(U), A = U * V / (s.k + 1), B = U * V - A, P = lin(0, U, 80); return [ax([-0.08, 1.12, -0.08, 1.1], { at: [20, 6, 360, 246] }, poly([...P.map(u => [u, g(u)]), [U, 0]], "n", { op: 0.35 }), poly([...P.map(u => [u, g(u)]), [0, V]], "a", { op: 0.35 }), rc(0, 0, U, V, null, "i", 0, 2.5), fn(g, { a: 0, b: 1, col: "i" }), tx(U * 0.72, V * 0.16, "∫ v du", "n", { b: true, size: 17 }), tx(U * 0.24, V * 0.78, "∫ u dv", "a", { b: true, size: 17 }), drag(U, V, u => { s.u = clamp(rnd(u, 0.02), 0.2, 1); }, "g", { step: 0.02, lab: "koniec krzywej" })), tx(515, 50, `prostokąt u · v = ${f(U * V, 4)}`, "i", { b: true, size: 17 }), tx(515, 84, `∫ v du = ${f(A, 4)}`, "n", { b: true, size: 18 }), tx(515, 114, `∫ u dv = ${f(B, 4)}`, "a", { b: true, size: 18 }), tx(515, 170, "∫ u dv = u · v − ∫ v du", "g", { b: true, size: 18 }), tx(515, 200, `${f(B, 4)} = ${f(U * V, 4)} − ${f(A, 4)}`, "m", { size: 16 })]; },
    msg: () => "Przeciągaj koniec krzywej i zmieniaj wygięcie. Dwa pola zawsze składają się na prostokąt."
  });

  const WU = [["∫ x eˣ dx", ["u = x", "u = eˣ"], ["x eˣ − ∫ eˣ dx", "x² eˣ/2 − ∫ x² eˣ/2 dx"], 0, "x eˣ − eˣ + C"], ["∫ x ln x dx", ["u = x", "u = ln x"], ["wymaga ∫ ln x dx", "x² ln x / 2 − ∫ x/2 dx"], 1, "x² ln x / 2 − x²/4 + C"], ["∫ ln x dx", ["u = 1", "u = ln x"], ["wymaga tej samej całki", "x ln x − ∫ 1 dx"], 1, "x ln x − x + C"]];
  add("Co wybrać za u?", {
    s: { g: [-1, -1, -1] },
    draw: s => WU.map(([t, O, N, r, w], i) => { const x = 12 + 208 * i, c = s.g[i], ok = c === r; return [card(x, 8, 200, 46, null, t, { size: 19 }), O.map((o, j) => hit(`${t}: ${o}`, () => { s.g[i] = j; }, card(x + 104 * j, 66, 96, 44, null, o, { on: c === j, col: c === j ? ok ? "s" : "a" : "i", size: 16 }))), c >= 0 && [ar(x + 48 + 104 * c, 114, x + 100, 138, ok ? "s" : "a"), tx(x + 100, 160, N[c], ok ? "s" : "a", { b: true, size: 14.5 }), tx(x + 100, 190, ok ? "nowa całka jest prostsza" : "nowa całka nie jest prostsza", "m", { size: 14 }), ok && tx(x + 100, 228, w, "i", { b: true, size: 14.5 })]]; }),
    msg: () => "Wybierz u i zobacz, jaka całka zostaje. Dobre u po zróżniczkowaniu staje się prostsze."
  });

  add("Całka, która wraca", {
    ui: { n: steps(5) },
    draw: s => { const n = s.n, R = [["I = ∫ eˣ sin x dx", "u = sin x, dv = eˣ dx"], ["I = eˣ sin x − ∫ eˣ cos x dx", "jeszcze raz: u = cos x"], ["I = eˣ sin x − eˣ cos x − ∫ eˣ sin x dx", "ostatnia całka to znowu I"], ["I = eˣ (sin x − cos x) − I", "dodaj I do obu stron"], ["I = eˣ (sin x − cos x) / 2 + C", ""]]; return R.slice(0, n + 1).map(([a, b], i) => [card(40, 6 + 50 * i, 360, 40, null, a, { on: i === n, size: 17, col: i === 4 ? "s" : "i" }), tx(420, 31 + 50 * i, b, "m", { an: "start" }), i === 2 && n > 1 && [ln(24, 126, 24, 26, "a", 3), ln(24, 126, 38, 126, "a", 3), ar(24, 26, 39, 26, "a")]]); },
    msg: s => ["Całkuj przez części.", "Nowa całka wygląda tak samo trudno.", "Po drugim kroku wraca całka z początku (bordowa pętla).", "To zwykłe równanie z niewiadomą I.", "Powrót pozwolił wyliczyć całkę."][s.n]
  });

  add("Ta sama całka w dwóch zmiennych", {
    ui: { g: seg("Podstawienie", ["u = x²", "u = 2x", "u = x³"]), n: sl("słupków", 2, 24, 1, 8), i: sl("który słupek", 1, 24, 1, 5) },
    draw: s => { const [G, D, U] = [[x => x * x, x => 2 * x, 4], [x => 2 * x, () => 2, 4], [x => x ** 3, x => 3 * x * x, 8]][s.g], F = u => exp(-0.3 * u), h = 2 / s.n, k = min(s.i, s.n) - 1, X = map(s.n, i => i * h), M = max(...lin(0, 2, 100).map(x => F(G(x)) * D(x))) * 1.15, col = i => i === k ? "a" : "n", m = X.map(x => x + h / 2), a = h * F(G(m[k])) * D(m[k]), w = G(X[k] + h) - G(X[k]); return [ax([0, 2.05, 0, M], { at: [30, 24, 275, 160], tk: [0.5, 0], xl: "x", ti: "f(g(x)) · g ′(x)" }, X.map((x, i) => rc(x, 0, h, F(G(m[i])) * D(m[i]), col(i), col(i), i === k ? 0.7 : 0.25, 1)), fn(x => F(G(x)) * D(x), { a: 0, b: 2, col: "i", w: 2 })), ax([0, U * 1.03, 0, 1.15], { at: [345, 24, 275, 160], tk: [U / 4, 0], xl: "u", ti: "f(u)" }, X.map((x, i) => rc(G(x), 0, G(x + h) - G(x), F(G(m[i])), col(i), col(i), i === k ? 0.7 : 0.25, 1)), fn(F, { a: 0, b: U, col: "i", w: 2 })), tx(168, 226, `${f(h, 3)} × ${f(F(G(m[k])) * D(m[k]), 3)} = ${f(a, 4)}`, "a", { b: true, size: 17 }), tx(482, 226, `${f(w, 3)} × ${f(F(G(m[k])), 3)} = ${f(w * F(G(m[k])), 4)}`, "a", { b: true, size: 17 }), tx(320, 252, "szerokość × wysokość = pole", "m", { size: 14 })]; },
    msg: () => "Wybierz słupek i porównaj oba wykresy: szerokość i wysokość się zmieniają, a pole prawie nie. Przy wielu słupkach jest takie samo."
  });

  add("Zapomniane granice", {
    ui: { a: num("dolna granica dla u", 0, 9, 1, 0), b: num("górna granica dla u", 0, 9, 1, 2), t: sl("koniec na osi x", 0, 2, 0.05, 2) },
    draw: s => { const T = exp(4) - 1, V = exp(s.b) - exp(s.a), ok = s.a === 0 && s.b === 4; s.ok = ok; return [card(12, 8, 290, 44, null, "∫ 2x · e^(x²) dx,  x od 0 do 2", { size: 17 }), ar(157, 56, 157, 78, "m"), card(12, 82, 290, 44, null, `∫ eᵘ du,  u od ${s.a} do ${s.b}`, { size: 17, on: true, col: ok ? "s" : "a" }), tx(157, 160, `wychodzi ${f(V, 2)}`, ok ? "s" : "a", { b: true, size: 20 }), tx(157, 188, `prostokąty dla x dają ${f(T, 2)}`, "m"), ln(20, 218, 180, 218, "n", 2), pt(20 + 80 * s.t, 218, "n", 7), tx(100, 246, `x = ${f(s.t)}`, "n"), tx(240, 224, `u = ${f(s.t * s.t)}`, "g", { b: true, size: 18 }), ax([0, 4.6, 0, 60], { at: [350, 10, 275, 222], tk: [1, 20], xl: "u" }, V > 0 && area(exp, s.a, min(s.b, 4.6), ok ? "s" : "a"), fn(exp, { col: "i" }), ln(s.t * s.t, 0, s.t * s.t, exp(s.t * s.t), "g", 2, true))]; },
    msg: s => s.ok ? "Granice zmieniły się razem ze zmienną i wyniki się zgadzają." : "Stare granice dają zły wynik. Przesuń x od 0 do 2, odczytaj u i wpisz właściwe granice."
  });

  const FW = [["2x · cos(x²)", ["2x", "cos", "x²"], 2, "2x", ["u = x², du = 2x dx", "∫ cos u du = sin u", "sin(x²) + C"]], ["(ln x)² / x", ["ln x", "( )²", "1/x"], 0, "1/x", ["u = ln x, du = dx / x", "∫ u² du = u³/3", "(ln x)³/3 + C"]], ["3 / (3x + 1)", ["3", "3x + 1", "x"], 1, "3", ["u = 3x + 1, du = 3 dx", "∫ du/u = ln|u|", "ln|3x + 1| + C"]]];
  add("Znajdź funkcję w środku", {
    s: { p: -1, c: 0 }, ui: { k: seg("Całka", ["1", "2", "3"]), b: btn("Następny krok", s => { if (s.p === FW[s.k][2]) s.c = min(3, s.c + 1); }) },
    draw: s => { if (s.o !== s.k) { s.o = s.k; s.p = -1; s.c = 0; } const [t, O, r, d, L] = FW[s.k], ok = s.p === r; return [tx(320, 36, `∫ ${t} dx`, "i", { b: true, size: 25 }), tx(116, 88, "funkcja w środku:", "m", { size: 16 }), O.map((o, i) => hit(o, () => { s.p = i; s.c = 0; }, card(206 + 136 * i, 62, 124, 42, null, o, { on: s.p === i, col: s.p === i ? ok ? "s" : "a" : "i", size: 18 }))), ok && tx(320, 134, `jej pochodna ${d} stoi obok`, "g", { b: true, size: 17 }), ok && L.slice(0, s.c).map((v, i) => tx(320, 172 + 34 * i, v, i === 2 ? "a" : "i", { b: i === 2, size: 19 }))]; },
    msg: s => s.p < 0 ? "Wskaż funkcję, której pochodna też występuje we wzorze." : s.p === FW[s.k][2] ? "Dobrze. Odsłaniaj rachunek." : "Policz pochodną tej części. Czy widać ją we wzorze?"
  });

  add("Suma dwóch hiperbol", {
    ui: { A: num("licznik nad x − 1", -5, 5, 1, 1), B: num("licznik nad x + 1", -5, 5, 1, -1), k: seg("Cel", ["2x / (x² − 1)", "(x + 3) / (x² − 1)", "(5x − 1) / (x² − 1)"]) },
    draw: s => { const [p, q] = [[2, 0], [1, 3], [5, -1]][s.k], T = x => (p * x + q) / (x * x - 1), S = x => s.A / (x - 1) + s.B / (x + 1), ok = s.A + s.B === p && s.A - s.B === q; s.ok = ok; const L = s.k === 2 ? 9 : 4; return [ax([-4, 4, -L, L], { at: [24, 6, 390, 246], tk: [1, L / 4] }, [-1, 1].map(x => ln(x, -L, x, L, "m", 1.3, true)), fn(x => s.A / (x - 1), { col: "n", w: 1.6, n: 800 }), fn(x => s.B / (x + 1), { col: "s", w: 1.6, n: 800 }), fn(T, { col: "g", w: 7, n: 800 }), fn(S, { col: "a", w: 3, n: 800 })), tx(530, 54, `cel: ${["2x", "(x + 3)", "(5x − 1)"][s.k]} / (x² − 1)`, "g", { b: true, size: 17 }), tx(530, 94, `${f(s.A)}/(x − 1) ${s.B < 0 ? "−" : "+"} ${f(abs(s.B))}/(x + 1)`, "a", { b: true, size: 17 }), tx(530, 122, `= (${f(s.A + s.B)}x ${s.A - s.B < 0 ? "−" : "+"} ${f(abs(s.A - s.B))}) / (x² − 1)`, "m", { size: 16 }), ok && tx(530, 168, "wykresy się pokryły", "s", { b: true, size: 18 })]; },
    msg: s => s.ok ? "Teraz każdy składnik całkuje się do logarytmu." : "Wpisz liczniki tak, żeby bordowa suma nakryła złoty wykres."
  });

  const RK = [["1 / (x² − 1)", ["A/(x − 1) + B/(x + 1)", "A/(x − 1) + B/(x − 1)²", "Ax + B"], 0, ["1 = A(x + 1) + B(x − 1)", "x = 1: A = 1/2;  x = −1: B = −1/2", "½ ln|x − 1| − ½ ln|x + 1| + C"]], ["x / (x − 2)²", ["A/(x − 2) + B/(x + 2)", "A/(x − 2) + B/(x − 2)²", "A/(x − 2)²"], 1, ["x = A(x − 2) + B", "x = 2: B = 2;  przy x: A = 1", "ln|x − 2| − 2/(x − 2) + C"]], ["x³ / (x² − 1)", ["A/(x − 1) + B/(x + 1)", "A/x³ + B/(x² − 1)", "x + A/(x − 1) + B/(x + 1)"], 2, ["x³ = x(x² − 1) + x", "x/(x² − 1): A = 1/2, B = 1/2", "x²/2 + ½ ln|x² − 1| + C"]]];
  add("Rozkład krok po kroku", {
    s: { p: -1, c: 0 }, ui: { k: seg("Funkcja", ["1", "2", "3"]), b: btn("Następny krok", s => { if (s.p === RK[s.k][2]) s.c = min(3, s.c + 1); }) },
    draw: s => { if (s.o !== s.k) { s.o = s.k; s.p = -1; s.c = 0; } const [t, O, r, L] = RK[s.k], ok = s.p === r; return [tx(320, 34, t, "i", { b: true, size: 25 }), O.map((o, i) => hit(o, () => { s.p = i; s.c = 0; }, card(12 + 208 * i, 58, 200, 46, null, o, { on: s.p === i, col: s.p === i ? ok ? "s" : "a" : "i", size: 15 }))), ok && tx(320, 134, ["dwa różne pierwiastki mianownika", "pierwiastek podwójny", "najpierw podziel, bo licznik ma wyższy stopień"][s.k], "g", { b: true, size: 16 }), ok && L.slice(0, s.c).map((v, i) => tx(320, 172 + 34 * i, v, i === 2 ? "a" : "i", { b: i === 2, size: 18 }))]; },
    msg: s => s.p < 0 ? "Obejrzyj mianownik i stopień licznika, potem wybierz postać rozkładu." : s.p === RK[s.k][2] ? "Dobra postać. Odsłaniaj kolejne kroki." : "Ta postać nie wystarczy albo nie pasuje do pierwiastków mianownika."
  });

  const CW = [["1/(x − a)", x => 1 / x, "ln|x − a|", x => log(abs(x))], ["1/(x − a)²", x => 0.5 / x / x, "−1/(x − a)", x => -0.5 / x], ["1/(x² + 1)", x => 2 / (x * x + 1), "arctg x", x => 2 * atan(x)], ["x/(x² + 1)", x => 2.4 * x / (x * x + 1), "½ ln(x² + 1)", x => 1.2 * log(x * x + 1)]], CP = [2, 3, 1, 0];
  add("Co wyjdzie z całki?", {
    s: { q: 0, m: [-1, -1, -1, -1] },
    draw: s => { const B = [-3, 3, -3, 3]; return [CW.map(([t, g], i) => { const x = 12 + 157 * i; return hit(t, () => { s.q = i; }, rc(x, 4, 146, 106, s.q === i ? "g" : "w", s.q === i ? "g" : "r", 0.2, 1.5, 6), ax(B, { at: [x + 10, 9, 126, 66] }, fn(g, { col: "n" })), tx(x + 73, 102, t, "n", { b: true })); }), CP.map((k, i) => { const x = 12 + 157 * i; return hit(CW[k][2], () => { s.m[s.q] = i; }, rc(x, 150, 146, 106, "w", "r", 1, 1.5, 6), ax(B, { at: [x + 10, 155, 126, 66] }, fn(CW[k][3])), tx(x + 73, 248, CW[k][2], "a", { b: true })); }), s.m.map((v, i) => v >= 0 && ln(85 + 157 * i, 111, 85 + 157 * v, 149, CP[v] === i ? "s" : "a", 4, CP[v] !== i))]; },
    msg: s => { const v = s.m[s.q]; return v < 0 ? "Zaznacz ułamek, a potem jego funkcję pierwotną. Wykresy podpowiadają nachylenie." : CP[v] === s.q ? ["Pierwsza potęga w mianowniku: logarytm.", "Wyższa potęga: znów funkcja wymierna.", "Mianownik bez pierwiastków i stały licznik: arcus tangens.", "Licznik jest połową pochodnej mianownika: logarytm."][s.q] : "Jeszcze nie. Zróżniczkuj wybraną funkcję."; }
  });

  const BW = [["e^(−x²)", x => exp(-x * x), [-3, 3, 0, 1.2], 0], ["sin x / x", x => x ? sin(x) / x : 1, [0, 14, -0.4, 1.2], 0], ["1 / ln x", x => x > 1 ? 1 / log(x) : NaN, [1, 9, 0, 6], 2]];
  add("Całki bez wzoru", {
    ui: { k: seg("Funkcja", BW.map(b => b[0])), b: sl("koniec przedziału", 0, 1, 0.01, 0.4) },
    draw: s => { const [t, g, L, a] = BW[s.k], b = a + 0.02 + s.b * (L[1] - a - 0.05), F = u => { const h = (u - a) / 300; let q = 0; for (let i = 0; i < 300; i++) q += g(a + (i + 0.5) * h); return q * h; }, P = lin(a, L[1], 60).map(u => [u, F(u)]), M = max(...P.map(p => p[1])) * 1.12; return [ax(L, { at: [30, 24, 280, 180], tk: [s.k === 1 ? 4 : 1, 0], ti: t }, area(g, a, b, "s"), fn(g, { col: "i" })), ax([L[0], L[1], 0, M], { at: [345, 24, 280, 180], tk: [s.k === 1 ? 4 : 1, 0], ti: "pole do punktu b" }, pl(P, "r", 2), pl(P.filter(p => p[0] <= b).concat([[b, F(b)]]), "s", 4), pt(b, F(b), "s", 6)), tx(170, 244, `od ${f(a)} do ${f(b)}`, "m", { size: 16 }), tx(485, 244, `pole ${f(F(b), 5)}`, "s", { b: true, size: 20 })]; },
    msg: () => "Pole istnieje i daje się policzyć z dowolną dokładnością. Zielona krzywa to funkcja pierwotna, która nie ma zwykłego wzoru."
  });

  const OD = [["∫ x eˣ dx", 2], ["∫ cos x dx", 0], ["∫ 2x / (x² + 1) dx", 1], ["∫ 1 / (x² − 4) dx", 3], ["∫ x² ln x dx", 2], ["∫ sin³x · cos x dx", 1]];
  add("Od czego zacząć?", {
    s: { q: 0, m: [-1, -1, -1, -1, -1, -1] },
    draw: s => [OD.map(([t, r], i) => hit(t, () => { s.q = i; }, card(12, 6 + 42 * i, 200, 35, null, t, { on: s.q === i, size: 16, col: s.m[i] < 0 ? "i" : s.m[i] === r ? "s" : "a" }))), [["Jest w tablicy?", "odczytaj"], ["Funkcja w środku i jej pochodna?", "podstaw"], ["Iloczyn różnych funkcji?", "przez części"], ["Ułamek wielomianów?", "rozłóż"]].map(([a, b], i) => [hit(a, () => { s.m[s.q] = i; }, card(250, 6 + 63 * i, 250, 52, null, a, { on: s.m[s.q] === i, size: 15 })), ar(503, 32 + 63 * i, 527, 32 + 63 * i, "s"), tx(580, 38 + 63 * i, b, "s", { b: true, size: 16 })])],
    msg: s => { const v = s.m[s.q], r = OD[s.q][1]; return v < 0 ? "Wybierz całkę i pierwsze pytanie, na które odpowiedź brzmi „tak”." : v === r ? "Dobry początek." : "Obejrzyj budowę wzoru jeszcze raz."; }
  });
})();
