// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, seq, map, ln, ar, pt, tx, rc, fn, bars, pn, ax, card, flow, drag, hit, sl,
    seg, tog, btn, steps } = lcProto;
  const { sin, cos, exp, log, sqrt, abs, PI, min, max, pow } = Math;

  add("Dwie kamery", {
    s: { p: [[1, 1], [2, 3.5], [3, 6], [4, 8.5]] },
    draw: s => { const P = [[0, 0], ...s.p, [5, 10]], V = map(5, i => (P[i + 1][1] - P[i][1]) / (P[i + 1][0] - P[i][0]) * 60), m = max(...V); s.over = m > 100; const n = V.indexOf(m); return [ax([0, 5.2, 0, 10.6], { at: [40, 8, 330, 230], tk: [1, 2], xl: "min", yl: "km" }, ln(0, 0, 5, 10, "g", 1.5, true), map(5, i => ln(...P[i], ...P[i + 1], V[i] > 120.01 ? "a" : V[i] > 119.9 ? "g" : V[i] > 100 ? "v" : "n", 4)), pt(0, 0, "i", 7), pt(5, 10, "i", 7), s.p.map((p, i) => drag(...p, (x, y) => { s.p[i][1] = clamp(rnd(y, 0.25), P[i][1], P[i + 2][1]); }, "n", { step: 0.25, lab: `położenie po ${i + 1} min` }))), ax([-0.6, 5, 0, 300], { at: [410, 26, 220, 130] }, bars(seq(0, 4), V, 0.8, v => v > 100 ? "a" : "n"), ln(-1, 100, 5, 100, "i", 1.5, true)), tx(520, 16, "prędkość w kolejnych minutach, km/h", "m", { size: 13 }), V.map((v, i) => tx(410 + 220 * (i + 1) / 5.6, 174, f(v, 0), v > 100 ? "a" : "n", { size: 14 })), tx(520, 210, "średnia: 120 km/h", "g", { b: true, size: 18 }), tx(520, 238, `najszybciej: ${f(m, 0)} km/h`, "a", { b: true, size: 18 })]; },
    msg: () => "Przeciągaj punkty i spróbuj przejechać 10 km w 5 minut, nie przekraczając 100 km/h. Czarna linia to limit."
  });

  const LG = x => 0.06 * (x - 0.5) * (x - 3) * (x - 5.5) + 0.4 * x + 1, LD = x => (LG(x + 1e-5) - LG(x - 1e-5)) / 2e-5;
  add("Styczna równoległa do siecznej", {
    s: { a: 0.5, b: 5.5, c: 2.4 }, ui: { h: tog("Pokaż wszystkie c") },
    draw: s => { const m = (LG(s.b) - LG(s.a)) / (s.b - s.a), d = LD(s.c), ok = abs(d - m) < 0.03, c0 = seq(s.a + 0.01, s.b - 0.02, 0.01).filter(x => (LD(x) - m) * (LD(x + 0.01) - m) <= 0), set = q => x => { const v = rnd(x, 0.1); if (q === "a") s.a = clamp(v, 0, s.b - 1); else if (q === "b") s.b = clamp(v, s.a + 1, 6); else s.c = v; s.c = clamp(s.c, s.a, s.b); }; s.ok = ok; return [ax([-0.1, 6.2, -0.8, 5.4], { at: [30, 6, 400, 246], tk: 1 }, fn(LG, { a: s.a, b: s.b }), fn(LG, { col: "r", w: 1.5 }), ln(s.a, LG(s.a), s.b, LG(s.b), "n", 2.5), s.h && c0.map(x => [ln(x - 0.7, LG(x) - 0.7 * m, x + 0.7, LG(x) + 0.7 * m, "s", 3), pt(x, LG(x), "s", 5)]), ln(s.c - 1, LG(s.c) - d, s.c + 1, LG(s.c) + d, ok ? "s" : "g", 4), drag(s.a, LG(s.a), set("a"), "n", { step: 0.1, lab: "początek a" }), drag(s.b, LG(s.b), set("b"), "n", { step: 0.1, lab: "koniec b" }), drag(s.c, LG(s.c), set("c"), ok ? "s" : "g", { step: 0.1, lab: "punkt c" })), tx(540, 80, `sieczna: ${f(m)}`, "n", { b: true, size: 19 }), tx(540, 112, `styczna: ${f(d)}`, ok ? "s" : "g", { b: true, size: 19 }), s.h && tx(540, 160, `takich punktów: ${c0.length}`, "s", { size: 17 })]; },
    msg: s => s.ok ? "Równoległe. Czy w tym przedziale jest jeszcze drugi taki punkt?" : "Przesuwaj złoty punkt, aż styczna będzie równoległa do niebieskiej siecznej. Końce też można przesuwać."
  });

  add("Wyprostuj wykres", {
    ui: { t: sl("odejmij sieczną", 0, 1, 0.02, 0), m: sl("nachylenie siecznej", -0.8, 0.8, 0.1, 0.6) },
    draw: s => { const k = s.m * (1 - s.t), g = x => 1.5 * sin(x * PI / 4) + 0.35 * sin(x * PI / 2) + k * x + 1.2, d = x => 1.5 * PI / 4 * cos(x * PI / 4) + 0.35 * PI / 2 * cos(x * PI / 2), c = seq(0.01, 3.98, 0.01).find(x => d(x) * d(x + 0.01) <= 0); s.fl = abs(k) < 0.001; return [ax([-0.2, 4.2, -2.2, 5.6], { at: [30, 6, 420, 240], tk: 1 }, fn(x => g(x) - k * x + s.m * x, { a: 0, b: 4, col: "r", w: 1.5 }), fn(g, { a: 0, b: 4 }), ln(0, 1.2, 4, 1.2 + 4 * k, "n", 2.5), pt(0, 1.2, "n", 6), pt(4, 1.2 + 4 * k, "n", 6), ln(c - 0.9, g(c) - 0.9 * k, c + 0.9, g(c) + 0.9 * k, "g", 4), pt(c, g(c), "g", 7), ln(c, 0, c, g(c), "g", 1.3, true)), tx(550, 90, s.fl ? "Rolle" : "Lagrange", s.fl ? "s" : "a", { b: true, size: 25 }), tx(550, 124, `f ′(c) = ${f(k)}`, "g", { b: true, size: 18 }), tx(550, 152, `c = ${f(c)}`, "i", { size: 17 })]; },
    msg: s => s.fl ? "Końce są na tej samej wysokości, a punkt c nie drgnął. To jest twierdzenie Rolle’a." : "Odejmuj sieczną stopniowo i pilnuj punktu c."
  });

  add("Gdy brakuje założenia", {
    s: { c: 0.8 }, ui: { k: seg("Wykres", ["ostrze", "skok na końcu"]), z: tog("Napraw wykres") },
    draw: s => { const g = s.k ? s.z ? x => 0.1 + 0.9 * (4 - x * x) / 2 : x => x >= 2 ? 0.1 : 0.55 * x + 1.2 : s.z ? x => sqrt(x * x + 0.25) : abs, y0 = s.k ? 0.1 : g(2), h = 1e-5, L = (g(s.c) - g(s.c - h)) / h, R = s.c > 1.99 ? NaN : (g(s.c + h) - g(s.c)) / h, sm = abs(L - R) < 0.01, ok = sm && abs(L) < 0.03; s.ok = ok; return [ax([-2.3, 2.3, -0.4, 2.7], { at: [30, 6, 400, 240], tk: 1 }, fn(g, { a: -2, b: s.k && !s.z ? 1.9999 : 2 }), s.k && !s.z && [pt(2, 2.3, "a", 6, true), pt(2, 0.1, "a", 6)], ln(-2, y0, 2, y0, "n", 2, true), sm ? ln(s.c - 0.7, g(s.c) - 0.7 * L, s.c + 0.7, g(s.c) + 0.7 * L, ok ? "s" : "g", 4) : [ln(s.c - 0.6, g(s.c) - 0.6 * L, s.c, g(s.c), "g", 4), Number.isFinite(R) && ln(s.c, g(s.c), s.c + 0.6, g(s.c) + 0.6 * R, "g", 4)], drag(s.c, g(s.c), x => { s.c = clamp(rnd(x, 0.05), -1.95, 1.95); }, ok ? "s" : "g", { step: 0.05, lab: "punkt c" })), tx(540, 100, "sieczna: 0", "n", { b: true, size: 19 }), tx(540, 134, sm ? `styczna: ${f(L)}` : "brak stycznej", ok ? "s" : "a", { b: true, size: 19 })]; },
    msg: s => s.ok ? "Po naprawie punkt c istnieje." : s.z ? "Teraz założenia są spełnione. Znajdź poziomą styczną." : "Szukaj poziomej stycznej, przesuwając punkt. Potem napraw wykres."
  });

  const CG = t => 3 * (t - 2) ** 3 / 8 - 1.4 * (t - 2) + 0.4, CD = t => 9 * (t - 2) ** 2 / 8 - 1.4, Z1 = 2 - sqrt(11.2 / 9), Z2 = 2 + sqrt(11.2 / 9);
  add("Funkcja i pochodna jedna pod drugą", {
    s: { a: 1.5, b: 2.4 }, ui: { t: sl("czas", 0, 4, 0.05, 0.5), c: btn("Sprawdź przedział", s => { s.chk = true; }) },
    draw: s => { const ok = abs(s.a - Z1) < 0.11 && abs(s.b - Z2) < 0.11, t = s.t, d = CD(t), X = v => 40 + 580 / 4 * v; s.ok = ok; const e = q => x => { s.chk = false; if (q) s.b = clamp(rnd(x, 0.05), s.a + 0.1, 4); else s.a = clamp(rnd(x, 0.05), 0, s.b - 0.1); }; return [rc(X(s.a), 6, X(s.b) - X(s.a), 246, "a", null, s.chk && ok ? 0.2 : 0.08, 0), ax([0, 4, -1.4, 2.4], { at: [40, 8, 580, 108], tk: [1, 1], yl: "położenie" }, fn(CG), fn(x => CG(t) + d * (x - t), { a: t - 0.4, b: t + 0.4, col: "g" }), pt(t, CG(t), "n", 7)), ax([0, 4, -2, 3.2], { at: [40, 138, 580, 112], tk: [1, 1], yl: "prędkość" }, fn(CD, { col: "n" }), ln(t, 0, t, d, "g", 3), pt(t, d, "n", 7), drag(s.a, 0, e(0), "a", { step: 0.05, lab: "początek cofania" }), drag(s.b, 0, e(1), "a", { step: 0.05, lab: "koniec cofania" }))]; },
    msg: s => s.chk ? s.ok ? "Zgadza się: samochód cofa się dokładnie tam, gdzie prędkość jest ujemna." : "Jeszcze nie. Cofanie trwa, dopóki dolny wykres jest pod osią." : `Teraz ${CD(s.t) > 0.02 ? "jedzie do przodu" : CD(s.t) < -0.02 ? "cofa się" : "stoi"}. Ustaw bordowe punkty na początku i końcu cofania.`
  });

  add("Trzy pułapki", {
    s: { g: [-1, -1, -1] },
    draw: s => { const T = [["f ′(0) = 0, więc f", "nie jest rosnąca"], ["f ′ < 0 wszędzie, więc", "f jest malejąca"], ["f ′ = 0 wszędzie, więc", "f jest stała"]]; return T.map((t, i) => { const [x, , w] = pn(i + 1, 3), c = s.g[i]; return [ax([-2, 2, -2, 2], { at: [x, 4, w, 138] }, [[fn(x => x ** 3), pt(0, 0, "g", 7), c >= 0 && [pt(-0.8, -0.51, "n", 5), pt(0.9, 0.73, "n", 5)]], [fn(x => 0.5 / x), c >= 0 && [pt(-1, -0.5, "n", 6), pt(1, 0.5, "n", 6), ln(-1, -0.5, 1, 0.5, "n", 1.5, true)]], [ln(-2, -0.8, -0.3, -0.8, "a", 4), ln(0.3, 0.9, 2, 0.9, "a", 4), c >= 0 && [pt(-1, -0.8, "n", 6), pt(1, 0.9, "n", 6)]]][i]), t.map((q, j) => tx(x + w / 2, 164 + 20 * j, q, "i", { size: 15 })), ["prawda", "fałsz"].map((q, j) => hit(q, () => { s.g[i] = j; }, card(x + 6 + (w - 4) / 2 * j, 200, (w - 20) / 2, 34, null, q, { on: c === j, col: c === j ? j ? "s" : "a" : "i", size: 15 })))]; }); },
    msg: s => { const L = ["Jedno zero pochodnej nie psuje wzrostu.", "Punkt po prawej leży wyżej niż po lewej: dziedzina jest przerwana w zerze.", "Na każdym kawałku stała, ale kawałki są dwa."].filter((_, i) => s.g[i] >= 0); return L.length ? L.join(" ") : "Oceń każde zdanie, patrząc na wykres."; }
  });

  add("Nierówność z pochodnej", {
    ui: { x: sl("x", -2, 1.7, 0.05, 1), k: steps(4) },
    draw: s => { const r = x => exp(x) - 1 - x, x = s.x; return [ax([-2.2, 1.9, -1.3, 5.5], { at: [24, 6, 290, 216], tk: 1 }, fn(exp), fn(x => 1 + x, { col: "n" }), ln(x, 1 + x, x, exp(x), "s", 4), pt(0, 1, "g", 6), tx(1.15, 4.6, "eˣ", "a", { b: true, size: 18, an: "end" }), tx(1.5, 1.6, "1 + x", "n", { b: true, size: 16 })), ax([-2.2, 1.9, -1, 2.9], { at: [340, 6, 280, 150], tk: 1, yl: "różnica" }, s.k > 0 && [fn(x => exp(x) - 1, { col: "g", w: 2, dash: true })], fn(r, { col: "s" }), ln(x, 0, x, r(x), "s", 4), pt(x, r(x), "s", 6)), tx(480, 184, `eˣ − 1 − x = ${f(r(x), 4)}`, "s", { b: true, size: 18 }), s.k > 0 && tx(480, 208, `pochodna eˣ − 1 = ${f(exp(x) - 1, 3)}`, "g"), s.k > 1 && tx(480, 230, "ujemna przed zerem, dodatnia po nim", "i"), s.k > 2 && tx(320, 254, "więc eˣ ≥ 1 + x dla każdego x", "a", { b: true, size: 18 })]; },
    msg: s => ["Różnica wygląda na nieujemną. Wykres to jednak nie dowód: przejdź dalej.", "Złota przerywana to pochodna różnicy.", "Różnica maleje, potem rośnie, więc najmniejsza jest w zerze i wynosi 0.", "Jedno sprawdzenie znaku pochodnej rozstrzyga dla wszystkich x naraz."][s.k]
  });

  add("Dwa zbiorniki", {
    ui: { a: sl("wypływ z pierwszego, l/min", 0.5, 4, 0.5, 2), b: sl("wypływ z drugiego, l/min", 0.5, 4, 0.5, 1), t: sl("minut do opróżnienia", 0, 10, 0.1, 8) },
    draw: s => { const A = s.a * s.t, B = s.b * s.t; return [[[60, s.a, A, "n"], [240, s.b, B, "s"]].map(([x, v, q, c]) => [rc(x, 26, 120, 164, null, "i", 0, 3), rc(x + 2, 189 - 4 * q, 116, 4 * q, c, null, 0.45, 0), tx(x + 60, 18, `${f(v)} l/min`, c, { b: true, size: 17 }), q > 0 && ar(x + 60, 194, x + 60, 206 + 7 * v, c, 1 + 1.5 * v), tx(x + 60, 254, `${f(q)} l`, c, { b: true, size: 18 })]), tx(510, 76, `${f(A)} / ${f(B)}`, "i", { size: 21 }), tx(510, 116, s.t ? `= ${f(A / B, 3)}` : "= ?", "a", { b: true, size: 28 }), tx(510, 168, "stosunek temp", "m"), tx(510, 196, `${f(s.a)} / ${f(s.b)} = ${f(s.a / s.b, 3)}`, "g", { b: true, size: 19 })]; },
    msg: s => s.t ? "Zbliżaj się do chwili opróżnienia: obie ilości maleją, a ich stosunek stoi." : "Dzielenie 0/0 nic nie mówi, ale tempa podpowiadają odpowiedź."
  });

  add("Iloraz krzywych, iloraz stycznych", {
    ui: { z: sl("powiększenie", 0, 2, 0.05, 0), x: sl("położenie x w oknie", 0.05, 1, 0.05, 0.8) },
    draw: s => { const w = 2 / pow(10, s.z), g = x => 1.8 * x - 0.35 * x * x, h = x => 0.7 * x + 0.3 * x * x, x = s.x * w; return [ax([-0.08 * w, 1.05 * w, -0.1 * w, 1.9 * w], { at: [30, 6, 390, 246] }, fn(x => 1.8 * x, { col: "a", w: 1.5, dash: true }), fn(x => 0.7 * x, { col: "n", w: 1.5, dash: true }), fn(g), fn(h, { col: "n" }), ln(x, 0, x, g(x), "r", 1.5, true), pt(x, g(x), "a", 6), pt(x, h(x), "n", 6), pt(0, 0, "g", 6)), tx(535, 44, `x = ${f(x, 4)}`, "i", { size: 18 }), tx(535, 90, "iloraz funkcji", "m"), tx(535, 120, f(g(x) / h(x), 4), "a", { b: true, size: 25 }), tx(535, 164, "iloraz nachyleń", "m"), tx(535, 194, "1,8 / 0,7 = 2,5714", "g", { b: true, size: 20 })]; },
    msg: s => s.z > 1.4 ? "W tym powiększeniu krzywe pokrywają się ze stycznymi, więc ilorazy też." : "Powiększaj okolicę zera i porównuj oba ilorazy."
  });

  const HQ = [["sin x / x,  x → 0", [1, 1, 1], "cos x / 1, granica 1"], ["(x + 1) / (x + 2),  x → 0", [0], "podstaw: 1/2"], ["(x + sin x) / x,  x → ∞", [1, 1, 0], "reguła milczy, a granica to 1"], ["ln x / x,  x → ∞", [1, 1, 1], "(1/x) / 1, granica 0"]];
  add("Zanim użyjesz reguły", {
    s: { q: 0, n: 0, err: false }, ui: { b: btn("Następna granica", s => { s.q = (s.q + 1) % 4; s.n = 0; s.err = false; }) },
    draw: s => { const [t, A, w] = HQ[s.q], stop = s.n > 0 && !A[s.n - 1], end = stop || s.n === 3, Q = [["Czy to 0/0", "albo ∞/∞?"], ["Czy są", "pochodne?"], ["Czy granica", "f ′/g ′ istnieje?"], ["użyj", "reguły"]], go = v => { if (v === A[s.n]) { s.n++; s.err = false; } else s.err = true; }; s.end = end; return [tx(320, 32, t, "i", { b: true, size: 23 }), flow(Q, { y: 56, h: 74, on: stop ? s.n - 1 : s.n, size: 15 }), map(min(s.n, 3), i => tx(75 + 162 * i, 154, A[i] ? "tak" : "nie", A[i] ? "s" : "a", { b: true, size: 18 })), end ? tx(320, 210, w, stop ? "a" : "s", { b: true, size: 21 }) : ["tak", "nie"].map((v, i) => hit(v, () => go(1 - i), card(210 + 115 * i, 182, 105, 42, null, v, { size: 18 })))]; },
    msg: s => s.err ? "Sprawdź jeszcze raz: podstaw albo policz pochodne." : s.end ? "Przejdź do następnej granicy." : "Odpowiadaj na kolejne pytania. Jedno „nie” zatrzymuje regułę."
  });

  const RF = [["(x + 1) / (x + 2), x → 0", x => (x + 1) / (x + 2), () => 1, [-1, 1, 0, 1.4], "1/2", "to nie jest 0/0"], ["(x + sin x) / x, x → ∞", x => (x + sin(x)) / x, x => 1 + cos(x), [0.5, 40, 0, 2.3], "1", "pochodne drgają"], ["√(x² + 1) / x, x → ∞", x => sqrt(x * x + 1) / x, x => x / sqrt(x * x + 1), [0.3, 20, 0, 2.3], "1", "wraca odwrotność"]];
  add("Kiedy reguła zawodzi", {
    ui: { d: tog("Zastosuj regułę") }, s: { k: 0 },
    draw: s => { const [t, g, d, L, w, c] = RF[s.k]; return [RF.map(([q], i) => hit(q, () => { s.k = i; s.d = false; }, card(12 + 208 * i, 4, 200, 38, null, q, { on: s.k === i, size: 13.5 }))), ax(L, { at: [34, 56, 400, 178], tk: [s.k ? 10 : 0.5, 0.5] }, fn(g, { n: 800 }), s.d && fn(d, { col: "n", w: 2, n: 800 }), s.k === 0 && pt(0, 0.5, "g", 7), s.k > 0 && ln(0, 1, 50, 1, "g", 1.5, true)), tx(540, 96, `wynik: ${w}`, "g", { b: true, size: 23 }), s.d && [tx(540, 140, ["pochodne: 1/1 = 1", "pochodne: 1 + cos x", "pochodne: x / √(x² + 1)"][s.k], "n", { size: 16 }), tx(540, 176, c, "a", { b: true, size: 18 })]]; },
    msg: s => s.d ? ["Reguła dała złą odpowiedź, bo licznik i mianownik nie dążą do zera.", "Iloraz pochodnych nie ma granicy, a wyjściowy iloraz ma.", "Iloraz pochodnych to odwrotność wyjściowego, więc druga próba wraca do początku. Wystarczy wyłączyć x."][s.k] : "Wybierz granicę i sprawdź założenia, a dopiero potem zastosuj regułę."
  });

  add("Wyścig z dowodem", {
    ui: { x: sl("x", 1, 30, 0.5, 4), k: seg("Dowód", ["ln x / x²", "x² / eˣ"]), n: steps(3) },
    draw: s => { const V = [["ln x", log(s.x), "n"], ["x²", s.x * s.x, "s"], ["eˣ", exp(s.x), "a"]], M = max(...V.map(v => v[1])), D = [["ln x / x²  (∞/∞)", "(1/x) / 2x = 1 / 2x²", "granica 0"], ["x² / eˣ  (∞/∞)", "2x / eˣ  (nadal ∞/∞)", "2 / eˣ, granica 0"]][s.k]; return [V.map(([t, v, c], i) => [tx(16, 32 + 38 * i, t, c, { an: "start", b: true, size: 19 }), rc(70, 12 + 38 * i, max(1, 380 * v / M), 28, c, c, 0.35, 1), tx(620, 32 + 38 * i, v > 1e6 ? v.toExponential(1).replace(".", ",").replace(/e\+(\d+)/, (_, e) => " · 10" + e.replace(/\d/g, q => "⁰¹²³⁴⁵⁶⁷⁸⁹"[q])) : f(v, 2), c, { an: "end", size: 16 })]), D.slice(0, s.n + 1).map((t, i) => [card(12 + 212 * i, 156, 192, 54, null, t, { on: i === s.n, size: 14.5 }), i > 0 && ar(12 + 212 * i - 18, 183, 12 + 212 * i - 2, 183, "m", 2)]), tx(320, 244, `przy x = ${f(s.x)} iloraz wynosi ${f(s.k ? V[1][1] / V[2][1] : V[0][1] / V[1][1], 6)}`, "g", { b: true, size: 17 })]; },
    msg: () => "U góry wyścig, na dole rachunek. Każde użycie reguły zaczyna się od sprawdzenia symbolu."
  });
})();
