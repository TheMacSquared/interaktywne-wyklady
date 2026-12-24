// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, seq, lin, map, sum, ln, ar, pt, tx, pl, rc, fn, area, bars, ax, im, card,
    drag, hit, sl, num, seg, tog, btn } = lcProto;
  const { sin, cos, exp, sqrt, abs, floor, PI, E, min, max, random } = Math;

  const integ = (g, a, b, n = 400) => { const h = (b - a) / n; let t = 0; for (let i = 0; i < n; i++) t += g(a + (i + 0.5) * h); return t * h; };

  add("Droga z prędkości", {
    ui: { d: seg("Zapis co", ["20 min", "10 min", "5 min", "1 min"], 1), v: tog("Pokaż prawdziwą prędkość") },
    draw: s => { const g = x => 88 * exp(-(((x - 28) / 24) ** 2)) + 8, d = [20, 10, 5, 1][s.d], X = map(60 / d, i => i * d), V = X.map(g), S = sum(V) * d / 60, T = integ(g, 0, 60) / 60; return [ax([0, 60, 0, 105], { at: [44, 8, 380, 228], tk: [10, 20], xl: "minuty", yl: "km/h" }, bars(X, V, d, "n"), s.v && fn(g, { w: 2.5 }), X.map((x, i) => pt(x, V[i], "n", d > 1 ? 4 : 2))), tx(535, 50, `zapisów: ${X.length}`, "i", { size: 18 }), tx(535, 88, `jeden słupek: ${f(d)} min · prędkość`, "m", { size: 13.5 }), tx(535, 134, `razem ${f(S, 2)} km`, "n", { b: true, size: 22 }), s.v && tx(535, 172, `naprawdę ${f(T, 2)} km`, "a", { b: true, size: 18 }), s.v && tx(535, 200, `błąd ${f(abs(S - T), 2)} km`, "g", { size: 17 })]; },
    msg: () => "Każdy słupek to prędkość razy czas, czyli kawałek drogi. Zapisuj częściej i sprawdź, co się dzieje z sumą."
  });

  const RP = [["km/h", "h", "km", "droga", "n", 80, 2, 120, 4], ["kW", "h", "kWh", "energia", "g", 2, 3, 4, 8], ["l/min", "min", "l", "woda", "s", 12, 5, 20, 10]];
  add("Co znaczy prostokąt", {
    s: { v: [[80, 2], [2, 3], [12, 5]], g: [-1, -1, -1] },
    draw: s => { const O = [["km", "l", "kWh"], ["kWh", "km", "kW"], ["l/min", "km", "l"]]; return RP.map(([a, b, u, w, c, , , M, N], i) => { const X = 20 + 208 * i, [p, q] = s.v[i], W = 160 * q / N, H = 130 * p / M, ok = s.g[i] >= 0 && O[i][s.g[i]] === u; return [ln(X, 160, X + 175, 160, "m", 1.3), ln(X, 160, X, 14, "m", 1.3), rc(X, 160 - H, W, H, c, c, 0.35), drag(X + W, 160 - H, (x, y) => { s.v[i] = [clamp(rnd((160 - y) / 130 * M, M / 20), M / 20, M), clamp(rnd((x - X) / 160 * N, N / 20), N / 20, N)]; }, c, { step: 8, lab: w }), tx(X + 88, 184, `${f(p)} ${a} · ${f(q)} ${b}`, "i", { size: 16 }), O[i].map((o, j) => hit(`${w}: ${o}`, () => { s.g[i] = j; }, card(X + 60 * j, 194, 55, 28, null, o, { on: s.g[i] === j, col: s.g[i] === j ? ok ? "s" : "a" : "i", size: 13.5 }))), ok && tx(X + 88, 246, `${w}: ${f(p * q)} ${u}`, "s", { b: true, size: 17 })]; }); },
    msg: s => s.g.includes(-1) ? "Wybierz jednostkę pola każdego prostokąta. Rogi można przeciągać." : "Jednostka wysokości razy jednostka szerokości mówi, co zsumowano."
  });

  add("Coraz węższe prostokąty", {
    ui: { n: sl("prostokątów", 1, 100, 1, 4), k: seg("Funkcja", ["rosnąca", "z górką"]) },
    draw: s => { const g = s.k ? x => 0.6 + 2.6 * exp(-((x - 1.3) ** 2) * 1.6) : x => 0.3 * x * x + 0.6, n = s.n, h = 3 / n, X = map(n, i => i * h), E = X.map(x => { const q = lin(x, x + h, 25).map(g); return [min(...q), max(...q)]; }), L = sum(E.map(e => e[0])) * h, U = sum(E.map(e => e[1])) * h; return [ax([0, 3.1, 0, 3.6], { at: [30, 8, 390, 230], tk: 1 }, bars(X, E.map(e => e[1]), h, "a", 0.25), bars(X, E.map(e => e[0]), h, "n", 0.4), fn(g, { a: 0, b: 3, col: "i" })), tx(535, 60, `górna ${f(U, 4)}`, "a", { b: true, size: 21 }), tx(535, 96, `dolna ${f(L, 4)}`, "n", { b: true, size: 21 }), tx(535, 146, `różnica ${f(U - L, 4)}`, "g", { b: true, size: 18 }), rc(450, 180, 170, 12, "n", "n", 0.35, 1), rc(450, 180, 170 * (U - L) / U, 12, "a", "a", 0.7, 1)]; },
    msg: () => "Zwiększaj liczbę prostokątów: sumy dolna i górna ściskają pole z obu stron."
  });

  const shoot = (s, n) => { while (n--) { const u = random(), v = random(); s.N++; const h = v < s.G(u); if (h) s.H++; if (s.P.length < 1500) s.P.push([u, v, h]); if (s.N % 10 === 0) s.E.push(s.H / s.N); } }, clear = s => { s.P = []; s.E = []; s.N = s.H = 0; };
  add("Losowe punkty", {
    init: s => { s.G = u => sin(PI * u); clear(s); shoot(s, 100); s.o = 0; }, ui: { k: seg("Wykres", ["sin πx", "x²", "ćwiartka koła"]), a: btn("100 punktów", s => shoot(s, 100)), b: btn("1000 punktów", s => shoot(s, 1000)), r: btn("Od nowa", clear) },
    draw: s => { s.G = [u => sin(PI * u), u => u * u, u => sqrt(1 - u * u)][s.k]; if (s.o !== s.k) { s.o = s.k; clear(s); shoot(s, 100); } const T = [2 / PI, 1 / 3, PI / 4][s.k], e = s.N ? s.H / s.N : 0; return [ax([0, 1, 0, 1], { at: [20, 10, 290, 236] }, s.P.map(([u, v, h]) => pt(u, v, h ? "a" : "r", s.P.length > 600 ? 1.2 : 2)), fn(s.G, { col: "i" })), ax([0, max(10, s.E.length), T - 0.2, T + 0.2], { at: [350, 96, 275, 120], ti: "oszacowanie w miarę losowania" }, ln(0, T, 1e5, T, "g", 2, true), pl(s.E.map((v, i) => [i + 1, v]), "a", 2)), tx(487, 34, `${s.H} z ${s.N} pod wykresem`, "i", { size: 18 }), tx(487, 70, `pole ≈ ${f(e, 4)}`, "a", { b: true, size: 23 }), tx(487, 246, `dokładnie ${f(T, 4)}, błąd ${f(abs(e - T), 4)}`, "g", { size: 16 })]; },
    msg: () => "Dorzucaj punkty. Sto razy więcej punktów daje mniej więcej dziesięć razy mniejszy błąd."
  });

  add("Sumy, które się nie spotkają", {
    ui: { n: sl("prostokątów", 1, 60, 1, 4), k: seg("Funkcja", ["1 dla wymiernych, 0 dla reszty", "zwykła: x²"]) },
    draw: s => { const n = s.n, h = 1 / n, X = map(n, i => i * h), L = s.k ? sum(X.map(x => x * x)) * h : 0, U = s.k ? sum(X.map(x => (x + h) ** 2)) * h : 1; return [ax([-0.02, 1.02, -0.12, 1.2], { at: [20, 8, 400, 240] }, bars(X, X.map(x => s.k ? (x + h) ** 2 : 1), h, "a", 0.22), s.k && bars(X, X.map(x => x * x), h, "n", 0.4), s.k ? fn(x => x * x, { a: 0, b: 1, col: "i" }) : [map(70, i => pt((i + 0.5) / 70, 1, "a", 2.2)), map(70, i => pt(i / 70, 0, "n", 2.2)), ln(0, 0, 1, 0, "n", 5)]), tx(530, 70, `suma górna ${f(U, 4)}`, "a", { b: true, size: 19 }), tx(530, 106, `suma dolna ${f(L, 4)}`, "n", { b: true, size: 19 }), tx(530, 160, s.k ? `odstęp ${f(U - L, 4)}` : "odstęp zawsze 1", "g", { b: true, size: 19 })]; },
    msg: s => s.k ? "Dla zwykłej funkcji sumy się schodzą." : "W każdym, nawet najwęższym przedziale są liczby wymierne i niewymierne, więc sumy ani drgną."
  });

  add("Bilans doby", {
    ui: { p: seg("Pogoda", ["słońce", "chmury", "deszcz"]), z: sl("pobór domu, kW", 0.2, 3, 0.1, 1), t: sl("godzina", 0, 24, 0.5, 24) },
    draw: s => { const g = x => [5, 2.5, 1][s.p] * exp(-(((x - 13) / 3.6) ** 2)) - s.z, P = integ(x => max(0, g(x)), 0, s.t, 1200), M = integ(x => max(0, -g(x)), 0, s.t, 1200), B = P - M; s.b = B; return [ax([0, 24, -3.2, 5], { at: [36, 6, 390, 246], tk: [6, 1], xl: "godz.", yl: "kW" }, area(x => max(0, g(x)), 0, max(s.t, 0.01), "s", undefined, 0.4), area(x => min(0, g(x)), 0, max(s.t, 0.01), "a", undefined, 0.35), fn(g, { col: "i" }), s.t < 24 && ln(s.t, -3.2, s.t, 5, "g", 2, true)), tx(535, 60, `oddane +${f(P, 1)} kWh`, "s", { b: true, size: 18 }), tx(535, 92, `pobrane −${f(M, 1)} kWh`, "a", { b: true, size: 18 }), ln(455, 108, 615, 108, "m", 1.5), tx(535, 142, `bilans ${f(B, 1)} kWh`, B < 0 ? "a" : "s", { b: true, size: 21 }), tx(535, 180, `razem przepłynęło ${f(P + M, 1)}`, "m")]; },
    msg: s => abs(s.b) < 0.4 ? "Bilans bliski zera nie znaczy, że nic się nie działo." : "Zmień pogodę i pobór. Całka odejmuje pole pod osią od pola nad osią."
  });

  add("Wyrównaj poziom", {
    s: { m: 1 }, ui: { k: seg("Funkcja", ["fala", "górka", "schodki"]) },
    draw: s => { const g = [x => 1.6 + sin(x) + 0.25 * x, x => 0.5 + 3 * exp(-((x - 2) ** 2)), x => [1, 3, 2][min(2, floor(x / 2))]][s.k], A = integ(x => max(0, g(x) - s.m), 0, 6, 1200), B = integ(x => max(0, s.m - g(x)), 0, 6, 1200), ok = abs(A - B) < 0.12; s.ok = ok; return [ax([0, 6.3, 0, 4.2], { at: [30, 6, 590, 176], tk: 1 }, rc(0, 0, 6, s.m, "g", null, 0.12, 0), area(x => max(g(x), s.m), 0, 6, "s", () => s.m, 0.45), area(x => min(g(x), s.m), 0, 6, "a", () => s.m, 0.3), fn(g, { a: 0, b: 5.999, col: "i" }), ln(0, s.m, 6, s.m, "g", 3), drag(6, s.m, (x, y) => { s.m = clamp(rnd(y, 0.05), 0, 4); }, "g", { step: 0.05, lab: "poziom" })), tx(130, 226, `nadmiar ${f(A)}`, "s", { b: true, size: 18 }), tx(320, 226, `poziom ${f(s.m)}`, ok ? "s" : "g", { b: true, size: 20 }), tx(510, 226, `braki ${f(B)}`, "a", { b: true, size: 18 })]; },
    msg: s => s.ok ? s.k === 2 ? "Poziom to średnia, ale ta funkcja nigdzie jej nie przyjmuje, bo nie jest ciągła." : "Nadmiar wypełnia braki: to jest średnia wartość funkcji. Ciągła funkcja gdzieś ją przyjmuje." : "Przeciągnij złotą linię, aż nadmiar i braki będą równe."
  });

  add("Między krzywymi", {
    s: { x: 1.3 }, ui: { a: tog("Sumuj paski z wartością bezwzględną") },
    draw: s => { const g = x => 2.5 * x - 0.5 * x * x, h = x => 0.5 * x * x, x = s.x, d = g(x) - h(x), S = integ(u => s.a ? abs(g(u) - h(u)) : g(u) - h(u), 0, max(x, 0.001)); s.d = d; return [ax([-0.4, 4.2, -0.6, 7], { at: [24, 6, 390, 246], tk: 1 }, map(floor(x / 0.1 + 1e-9), i => { const u = i * 0.1 + 0.05; return rc(i * 0.1, min(g(u), h(u)), 0.1, abs(g(u) - h(u)), g(u) > h(u) ? "s" : "a", null, 0.35, 0); }), fn(g), fn(h, { col: "n" }), pt(0, 0, "g", 6), pt(2.5, 3.125, "g", 7), ln(x, g(x), x, h(x), d >= 0 ? "s" : "a", 8), drag(x, (g(x) + h(x)) / 2, u => { s.x = clamp(rnd(u, 0.1), 0, 4); }, "i", { step: 0.1, lab: "pasek" })), tx(530, 60, d >= 0 ? "wyżej jest bordowa" : "wyżej jest niebieska", d >= 0 ? "a" : "n", { b: true, size: 17 }), tx(530, 100, `bordowa − niebieska = ${f(d)}`, "i", { size: 16 }), tx(530, 156, `od 0 do ${f(x)}`, "m"), tx(530, 186, `suma ${f(S, 3)}`, "g", { b: true, size: 22 })]; },
    msg: s => s.d < 0 && !s.a ? "Za punktem przecięcia różnica jest ujemna i pole się odejmuje. Włącz wartość bezwzględną." : "Przesuwaj pasek w prawo, także za złoty punkt przecięcia."
  });

  add("Pole w ruchu", {
    s: { x: 1 }, ui: { k: seg("Funkcja", ["1 + sin x", "stała", "sin x"]) },
    draw: s => { const [g, F, lo, hi, Lo, Hi] = [[x => 1 + sin(x), x => x + 1 - cos(x), 0, 2.4, 0, 8], [() => 1, x => x, 0, 2.4, 0, 8], [sin, x => 1 - cos(x), -1.3, 1.3, -0.5, 2.6]][s.k], x = s.x, m = g(x); return [ax([0, 7, lo, hi], { at: [30, 6, 440, 104], tk: [1, 1] }, area(g, 0, x, m < 0 ? "a" : "n"), fn(g), ln(x, 0, x, m, "g", 4), drag(x, m, u => { s.x = clamp(rnd(u, 0.05), 0.05, 7); }, "g", { step: 0.05, lab: "prawy koniec" })), ax([0, 7, Lo, Hi], { at: [30, 134, 440, 104], tk: [1, 0] }, fn(F, { a: 0, col: "r", w: 1.5, dash: true }), fn(F, { a: 0, b: x, col: "n", w: 4 }), ln(x - 0.7, F(x) - 0.7 * m, x + 0.7, F(x) + 0.7 * m, "g", 3), pt(x, F(x), "n", 7)), tx(560, 60, `wysokość ${f(m)}`, "g", { b: true, size: 18 }), tx(560, 186, `pole ${f(F(x))}`, "n", { b: true, size: 18 }), tx(560, 214, `nachylenie ${f(m)}`, "g", { b: true, size: 18 })]; },
    msg: s => Math.sin(s.x) < 0 && s.k === 2 ? "Funkcja jest ujemna, więc pole ze znakiem maleje." : "Przeciągaj prawy koniec: im wyższa funkcja, tym szybciej rośnie pole na dole."
  });

  add("Cienki pasek", {
    s: { x: 2.5 }, ui: { h: sl("h", 0.01, 1.5, 0.01, 1) },
    draw: s => { const g = x => 0.22 * x * x + 1, F = x => 0.22 * x ** 3 / 3 + x, x = s.x, h = s.h, d = F(x + h) - F(x); return [ax([0, 5, 0, 6.2], { at: [24, 6, 390, 238], tk: 1 }, area(g, 0, x, "n"), area(g, x, x + h, "a", () => 0, 0.5), rc(x, 0, h, g(x), "g", "g", 0.45), fn(g, { col: "i" }), drag(x, g(x), u => { s.x = clamp(rnd(u, 0.1), 0.2, 3.5); }, "g", { step: 0.1, lab: "punkt x" })), tx(530, 48, `przyrost pola ${f(d, 4)}`, "a", { b: true, size: 17 }), tx(530, 76, `prostokąt ${f(h * g(x), 4)}`, "g", { b: true, size: 17 }), tx(530, 128, "przyrost / h", "m"), tx(530, 158, f(d / h, 4), "a", { b: true, size: 25 }), tx(530, 200, `f(x) = ${f(g(x), 4)}`, "g", { b: true, size: 20 })]; },
    msg: s => s.h < 0.06 ? "Pasek jest prawie prostokątem: pochodna pola to wysokość funkcji." : "Zmniejszaj h. Bordowy rożek nad prostokątem znika szybciej niż sam pasek."
  });

  const NL = [["∫ x² dx od 0 do 3", x => x * x, 0, 3, ["2x", "x³/3", "x³"], 1, ["6 − 0 = 6", "9 − 0 = 9", "27 − 0 = 27"], ["2", "x²", "3x²"]], ["∫ sin x dx od 0 do π", sin, 0, PI, ["−cos x", "cos x", "sin²x"], 0, ["1 − (−1) = 2", "−1 − 1 = −2", "0 − 0 = 0"], ["sin x", "−sin x", "2 sin x cos x"]], ["∫ 1/x dx od 1 do e", x => 1 / x, 1, Math.E, ["−1/x²", "x⁰/0", "ln x"], 2, ["−0,14 + 1 = 0,86", "nie istnieje", "1 − 0 = 1"], ["2/x³", "–", "1/x"]]];
  add("Dwie wartości zamiast tysiąca prostokątów", {
    s: { g: [-1, -1, -1] }, ui: { k: seg("Całka", ["1", "2", "3"]), n: num("prostokątów", 1, 5000, 1, 10) },
    draw: s => { const [t, g, a, b, O, r, R, D] = NL[s.k], h = (b - a) / s.n, L = sum(map(s.n, i => g(a + i * h))) * h, c = s.g[s.k], ok = c === r; return [tx(20, 30, t, "i", { an: "start", b: true, size: 21 }), ax([min(0, a), b * 1.05, 0, [9.5, 1.1, 1.1][s.k]], { at: [20, 46, 250, 160] }, s.n <= 120 ? bars(map(s.n, i => a + i * h), map(s.n, i => g(a + i * h)), h, "n") : area(g, a, b, "n"), fn(g, { col: "i" })), tx(145, 238, `suma: ${f(L, 6)}`, "n", { b: true, size: 19 }), tx(455, 30, "funkcja pierwotna F:", "m"), O.map((o, i) => hit(o, () => { s.g[s.k] = i; }, card(310 + 108 * i, 46, 98, 44, null, o, { on: c === i, col: c === i ? ok ? "s" : "a" : "i", size: 17 }))), c >= 0 && [tx(465, 130, `sprawdzenie: pochodna to ${D[c]}`, ok ? "s" : "a", { size: 16 }), tx(465, 176, `F(b) − F(a): ${R[c]}`, ok ? "s" : "m", { b: true, size: 20 }), tx(465, 214, ok ? "zgadza się z sumą" : "nie zgadza się z sumą", ok ? "s" : "a", { b: true, size: 17 })]]; },
    msg: () => "Wybierz funkcję pierwotną i sprawdź ją pochodną. Potem zwiększ liczbę prostokątów i porównaj wyniki."
  });

  const LP = [["droga", "prędkość", "km", "km/h"], ["zużycie energii", "moc", "kWh", "kW"], ["ilość wody", "przepływ", "l", "l/min"]];
  add("Licznik i prędkościomierz", {
    s: { v: [1, 2.5, 1.5, 0, 2, 3], F0: 0 }, ui: { k: seg("Para", ["droga", "energia", "woda"]), d: seg("Kierunek", ["całka", "pochodna"]) },
    draw: s => { const [A, B, u, w] = LP[s.k], S = [0]; s.v.forEach(v => S.push(S[S.length - 1] + v)); const M = max(6, S[6]) * 1.08, L = [ax([0, 6.2, 0, 4.2], { at: [36, 30, 250, 180], tk: 1, ti: `${B}, ${w}` }, bars(seq(0, 5), s.v, 1, "a"), !s.d && s.v.map((v, i) => drag(i + 0.5, v, (x, y) => { s.v[i] = clamp(rnd(y, 0.25), 0, 4); }, "a", { step: 0.25, lab: `${B}, odcinek ${i + 1}` }))), ax([0, 6.2, 0, M], { at: [374, 30, 250, 180], tk: [1, M > 12 ? 5 : 2], ti: `${A}, ${u}` }, pl(S.map((v, i) => [i, v]), "n", 4), S.map((v, i) => s.d && i ? drag(i, v, (x, y) => { const t = clamp(rnd(y, 0.25), S[i - 1], min(S[i - 1] + 4, i < 6 ? S[i + 1] : 99)), q = t - S[i]; s.v[i - 1] += q; if (i < 6) s.v[i] -= q; }, "n", { step: 0.25, lab: `${A} po ${i}` }) : pt(i, v, "n", 5)))]; return [L, s.d ? ar(362, 120, 300, 120, "a") : ar(300, 120, 362, 120, "n"), tx(331, 104, s.d ? "pochodna" : "całka", s.d ? "a" : "n", { b: true, size: 13 }), tx(320, 246, s.d ? "nachylenie prawego wykresu to wysokość lewego" : "pole lewego wykresu to wysokość prawego", s.d ? "a" : "n", { b: true, size: 17 })]; },
    msg: s => s.d ? "Przeciągaj punkty licznika i patrz, co pokazuje prędkościomierz." : "Przeciągaj słupki tempa i patrz, jak zbiera się licznik."
  });
})();
