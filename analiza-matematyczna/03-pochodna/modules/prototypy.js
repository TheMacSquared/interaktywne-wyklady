// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, seq, map, ln, ar, pt, tx, poly, circ, rc, fn, par, pn, ax, card, drag, hit,
    sl, seg, tog, btn } = lcProto;
  const { sin, cos, exp, log, sqrt, abs, sign, floor, PI, min, max, pow } = Math;

  const sq2 = x => x * x;

  add("Dwa kadry z nagrania", {
    ui: { d: seg("Odstęp kadrów", ["1 s", "0,5 s", "0,1 s", "0,01 s", "0,001 s"]), t: sl("pierwszy kadr, s", 0, 2, 0.1, 1) },
    draw: s => { const h = [1, 0.5, 0.1, 0.01, 0.001][s.d], X = t => 10 * t + 2 * t * t, a = s.t, dx = X(a + h) - X(a), car = (x, y, c, op) => [rc(x - 22, y - 26, 48, 15, c, c, op, 1, 4), poly([[x - 12, y - 26], [x - 5, y - 37], [x + 12, y - 37], [x + 18, y - 26]], c, { op: op * 0.7 }), circ(x - 11, y - 8, 6, "i", "i", 1), circ(x + 14, y - 8, 6, "i", "i", 1)], P = t => 40 + 13.2 * X(t);
      return [[0, 1].map(i => { const q = 12 + 314 * i, t = a + i * h; return [rc(q, 6, 302, 84, "w", "i", 1, 2.5, 6), ln(q + 2, 80, q + 300, 80, "m", 3), car(q + 40 + 5.2 * X(t), 80, i ? "a" : "n", 0.6), tx(q + 12, 26, `${f(t, 3)} s`, "i", { an: "start", b: true })]; }), ln(20, 158, 620, 158, "m", 2), pt(P(a) * 0.92, 158, "n", 7), pt(P(a + h) * 0.92, 158, "a", 7), ln(P(a) * 0.92, 148, P(a + h) * 0.92, 148, "g", 4), tx(320, 126, `droga ${f(dx, 6)} m w czasie ${f(h, 3)} s`, "g", { b: true, size: 18 }), tx(320, 206, `${f(dx, 6)} / ${f(h, 3)} = ${f(dx / h, 3)} m/s`, "a", { b: true, size: 24 }), tx(320, 238, `czyli około ${f(dx / h * 3.6, 0)} km/h`, "m", { size: 16 })]; },
    msg: () => "Bierz kadry coraz bliżej siebie. Droga i czas znikają, a ich iloraz się ustala."
  });

  add("Sieczna staje się styczną", {
    s: { x: 1.2, h: 2 }, ui: { b: btn("h o połowę mniejsze", s => { s.h /= 2; }), m: btn("h z drugiej strony", s => { s.h = -s.h; }), r: btn("h = 2", s => { s.h = 2; }) },
    draw: s => { const g = x => 0.22 * x * x + 0.4, x = s.x, h = s.h, m = (g(x + h) - g(x)) / h, d = 0.44 * x; s.dif = abs(m - d); return [ax([-1, 5, -0.6, 6], { at: [20, 6, 400, 238], tk: 1 }, fn(g, { col: "i" }), fn(u => g(x) + d * (u - x), { col: "a", w: 1.5, dash: true }), fn(u => g(x) + m * (u - x), { col: "n" }), ln(x, g(x), x + h, g(x), "m", 1.5, true), ln(x + h, g(x), x + h, g(x + h), "m", 1.5, true), drag(x + h, g(x + h), u => { const v = clamp(rnd(u, 0.05), -1, 5) - s.x; s.h = abs(v) < 0.02 ? 0.05 : v; }, "n", { step: 0.05, lab: "drugi punkt" }), drag(x, g(x), u => { s.x = clamp(rnd(u, 0.1), -0.5, 3); }, "g", { step: 0.1, lab: "punkt styczności" })), tx(535, 60, `h = ${f(h, 5)}`, "i", { size: 19 }), tx(535, 104, "nachylenie siecznej", "m"), tx(535, 134, f(m, 5), "n", { b: true, size: 24 }), tx(535, 176, "nachylenie stycznej", "m"), tx(535, 204, f(d, 3), "a", { b: true, size: 22 })]; },
    msg: s => s.dif < 0.01 ? "Sieczna i styczna prawie się pokrywają." : "Przeciągaj niebieski punkt do złotego albo zmniejszaj h przyciskiem. Złoty też można przesuwać."
  });

  add("Piłka w najwyższym punkcie", {
    ui: { t: sl("czas, s", 0, 4, 0.05, 1) },
    draw: s => { const H = t => 4.9 * t * (4 - t), v = 19.6 - 9.8 * s.t, y = t => 226 - 9.6 * H(t), top = abs(v) < 1e-6; return [ln(20, 236, 230, 236, "m", 3), map(floor(s.t / 0.25 + 1e-9), i => circ(130, y(i * 0.25), 8, "r", "r", 0.4)), circ(130, y(s.t), 12, "a", "a", 0.8), !top && ar(165, y(s.t), 165, y(s.t) - 2.6 * v, "n", 4), tx(180, y(s.t) + 5, `v = ${f(v, 1)}`, "n", { an: "start", b: true, size: 17 }), ax([0, 4, 0, 23], { at: [290, 8, 330, 210], tk: [1, 5], xl: "czas", yl: "wysokość" }, fn(H), fn(t => H(s.t) + v * (t - s.t), { a: s.t - 0.7, b: s.t + 0.7, col: "g" }), pt(s.t, H(s.t), "a", 7)), tx(455, 252, `przyspieszenie: −9,8 m/s²`, "m", { size: 16 })]; },
    msg: s => abs(s.t - 2) < 0.01 ? "v = 0, a mimo to za chwilę piłka będzie niżej: prędkość właśnie zmienia znak." : "Zatrzymaj piłkę w najwyższym punkcie i porównaj chwilę przed z chwilą po."
  });

  const NF = [["sin x", sin, cos], ["x³/9 − x", x => (x - 3.3) ** 3 / 9 - (x - 3.3), x => (x - 3.3) ** 2 / 3 - 1], ["|x|", x => abs(x - 3.3) / 2 - 0.8, x => x > 3.3 ? 0.5 : x < 3.3 ? -0.5 : NaN]];
  add("Nachylenie rysuje nowy wykres", {
    s: { x: 0.8, v: [] }, ui: { k: seg("Funkcja", ["fala", "sześcienna", "ostrze"]), c: btn("Zmaż ślad", s => { s.v = []; }) },
    draw: s => { if (s.old !== s.k) { s.old = s.k; s.v = []; } const [, g, d] = NF[s.k], x = s.x, go = u => { const n = clamp(rnd(u, 0.05), 0, 6.6); for (const q of seq(min(n, s.x), max(n, s.x), 0.05)) { const w = rnd(q, 0.05); if (!s.v.includes(w)) s.v.push(w); } s.x = n; }; return [ax([0, 6.6, -1.5, 1.5], { at: [30, 6, 570, 116], tk: [1, 1] }, fn(g), Number.isFinite(d(x)) && fn(u => g(x) + d(x) * (u - x), { a: x - 1, b: x + 1, col: "g" }), drag(x, g(x), go, "a", { step: 0.05, lab: "punkt na wykresie" })), ax([0, 6.6, -1.5, 1.5], { at: [30, 136, 570, 114], tk: [1, 1] }, s.v.map(u => pt(u, d(u), "n", 2)), ln(x, 0, x, d(x) || 0, "n", 2, true), pt(x, d(x), "n", 7)), tx(618, 24, "f", "a", { b: true, size: 19 }), tx(618, 156, "f ′", "n", { b: true, size: 19 })]; },
    msg: s => s.v.length > 110 ? "Dolny wykres jest gotowy: pochodna też jest funkcją." : s.k === 2 && abs(s.x - 3.3) < 0.01 ? "W ostrzu nie ma jednej stycznej, więc na dole nie ma punktu." : "Prowadź punkt po górnym wykresie. Dolny powstaje z nachylenia złotej stycznej."
  });

  const UN = [["km", "godziny", "km/h", x => 0.3 * pow(x, 1.7), x => 0.51 * pow(x, 0.7), 100, "prędkość"], ["zł", "sztuki", "zł za sztukę", x => 1.9 * sqrt(x), x => 0.95 / sqrt(x), 1, "koszt kolejnej sztuki"], ["°C", "minuty", "°C na minutę", x => 3.6 * exp(-0.6 * x) + 0.3, x => -2.16 * exp(-0.6 * x), 20, "tempo stygnięcia"]];
  add("Jednostka mówi wszystko", {
    s: { g: [-1, -1, -1], x: [2, 2, 2] },
    draw: s => { const O = ["zł za sztukę", "°C na minutę", "km/h"], R = [2, 0, 1]; return UN.map(([y, x, u, g, d, k, w], i) => { const [X, , W] = pn(i + 1, 3), ok = s.g[i] === R[i], t = s.x[i]; return [ax([0, 4, 0, 4.2], { at: [X, 8, W, 120], xl: x, yl: y }, fn(g), fn(q => g(t) + d(t) * (q - t), { a: t - 1, b: t + 1, col: "g" }), drag(t, g(t), q => { s.x[i] = clamp(rnd(q, 0.1), 0.4, 3.8); }, "a", { step: 0.1, lab: w })), O.map((o, j) => hit(o, () => { s.g[i] = j; }, card(X, 140 + 28 * j, W, 24, null, o, { on: s.g[i] === j, col: s.g[i] === j ? j === R[i] ? "s" : "a" : "i", size: 13 }))), tx(X + W / 2, 246, ok ? `${w}: ${f(d(t) * k, 1)}` : "", "s", { b: true, size: 14 })]; }); },
    msg: s => s.g.includes(-1) ? "Do każdego wykresu dobierz jednostkę pochodnej. Potem przesuwaj punkty." : "Jednostka osi pionowej przez jednostkę osi poziomej mówi, co znaczy pochodna."
  });

  const DF = [["x²", sq2, x => 2 * x], ["x³", x => x ** 3, x => 3 * x * x], ["sin x", sin, cos], ["eˣ", exp, exp], ["ln x", x => x > 0 ? log(x) : NaN, x => x > 0 ? 1 / x : NaN]], DO = [2, 0, 4, 3, 1];
  add("Dopasuj pochodną", {
    s: { q: 0, m: [-1, -1, -1, -1, -1] },
    draw: s => { const X = i => 10 + 125 * i, B = [-2.5, 2.5, -2.5, 2.5]; return [DF.map(([t, g], i) => hit(t, () => { s.q = i; }, rc(X(i), 4, 118, 104, s.q === i ? "g" : "w", s.q === i ? "g" : "r", 0.2, 1.5, 6), ax(B, { at: [X(i) + 8, 10, 102, 74] }, fn(g, { col: "a" })), tx(X(i) + 59, 102, t, "a", { b: true }))), DO.map((k, i) => hit(`pochodna ${i + 1}`, () => { s.m[s.q] = i; }, rc(X(i), 158, 118, 98, "w", "r", 1, 1.5, 6), ax(B, { at: [X(i) + 8, 164, 102, 86] }, fn(DF[k][2], { col: "n" })))), s.m.map((v, i) => v >= 0 && ln(X(i) + 59, 109, X(v) + 59, 157, DO[v] === i ? "s" : "a", 4, DO[v] !== i))]; },
    msg: s => { const v = s.m[s.q]; return v < 0 ? "Zaznacz funkcję u góry, a potem wykres jej pochodnej na dole." : DO[v] === s.q ? "Zgadza się. Znak i wielkość nachylenia pasują." : "Jeszcze nie. Gdzie funkcja maleje, a gdzie jest pozioma?"; }
  });

  add("Funkcja, która jest swoją pochodną", {
    ui: { a: sl("podstawa a", 1.2, 5, 0.02, 2), e: btn("a = e", s => { s.a = Math.E; }) },
    draw: s => { const a = s.a, k = log(a), x = 0.8; s.ok = abs(k - 1) < 0.008; return [ax([-2.2, 2.2, 0, 7], { at: [24, 8, 400, 230], tk: [1, 1] }, fn(x => pow(a, x), { w: s.ok ? 8 : 4 }), fn(x => k * pow(a, x), { col: "n", w: 3 }), ln(x, pow(a, x), x, k * pow(a, x), "g", 3, true)), tx(535, 46, `a = ${f(a, 3)}`, "i", { b: true, size: 21 }), tx(535, 86, `f(x) = aˣ`, "a", { b: true, size: 19 }), tx(535, 116, `f ′(x) = ${f(k, 3)} · aˣ`, "n", { b: true, size: 19 }), tx(535, 170, s.ok ? "jeden wykres" : k < 1 ? "pochodna jest niżej" : "pochodna jest wyżej", s.ok ? "s" : "g", { b: true, size: 19 })]; },
    msg: s => s.ok ? "Dla podstawy e funkcja i jej pochodna to ten sam wykres." : "Ustaw podstawę tak, żeby niebieski wykres nakrył bordowy."
  });

  add("Rosnący prostokąt", {
    ui: { u: sl("du", 0.01, 1, 0.01, 0.6), v: sl("dv", 0.01, 1, 0.01, 0.5) },
    draw: s => { const U = 4, V = 2.5, k = 62, W = U * k, H = V * k, a = s.u * k, b = s.v * k, X = 50, Y = 232 - H, P = V * s.u + U * s.v, N = s.u * s.v; return [rc(X, Y, W, H, "n", "n", 0.25), rc(X + W, Y, a, H, "a", "a", 0.4), rc(X, Y - b, W, b, "s", "s", 0.4), rc(X + W, Y - b, a, b, "g", "g", 0.8), tx(X + W / 2, Y + H / 2 + 6, "u · v", "n", { b: true, size: 23 }), tx(X + W / 2, 252, "u = 4", "i"), tx(X + W + a / 2, 252, "du", "a", { b: true }), tx(24, Y + H / 2, "v", "i", { b: true }), tx(28, Y - b / 2 + 5, "dv", "s", { b: true }), [["v · du", V * s.u, "a"], ["u · dv", U * s.v, "s"], ["du · dv", N, "g"]].map(([t, q, c], i) => [tx(410, 60 + 36 * i, t, c, { an: "start", b: true, size: 19 }), tx(620, 60 + 36 * i, f(q, 4), c, { an: "end", b: true, size: 19 })]), tx(515, 186, "narożnik to", "m"), tx(515, 216, `${f(100 * N / (P + N), 2)}% przyrostu`, "g", { b: true, size: 21 })]; },
    msg: s => s.u * s.v < 0.005 ? "Paski też zmalały, ale narożnik zniknął dużo szybciej: zostaje v · du + u · dv." : "Zmniejszaj oba przyrosty i patrz na udział narożnika."
  });

  const RZ = [["x² · sin x + 3eˣ", 0, ["ostatnie działanie: dodawanie", "(x² · sin x)′ + (3eˣ)′", "iloczyn: 2x · sin x + x² · cos x", "razem: 2x sin x + x² cos x + 3eˣ"]], ["(x² + 1) · ln x", 1, ["ostatnie działanie: mnożenie", "(x² + 1)′ · ln x + (x² + 1) · (ln x)′", "2x · ln x + (x² + 1) · 1/x", "razem: 2x ln x + x + 1/x"]], ["sin x / (x + 2)", 2, ["ostatnie działanie: dzielenie", "(u′ · v − u · v′) / v²", "u′ = cos x, v′ = 1", "razem: (cos x · (x + 2) − sin x) / (x + 2)²"]]];
  add("Rozbierz wzór na części", {
    s: { p: -1, c: 0 }, ui: { k: seg("Funkcja", ["1", "2", "3"]), b: btn("Następny krok", s => { if (s.p === RZ[s.k][1]) s.c = min(3, s.c + 1); }) },
    draw: s => { if (s.old !== s.k) { s.old = s.k; s.p = -1; s.c = 0; } const [t, r, L] = RZ[s.k]; return [tx(320, 34, t, "i", { b: true, size: 25 }), ["suma", "iloczyn", "iloraz"].map((q, i) => hit(q, () => { s.p = i; s.c = 0; }, card(120 + 140 * i, 56, 126, 38, null, q, { on: s.p === i, col: s.p === i ? r === i ? "s" : "a" : "i", size: 17 }))), s.p === r && L.slice(0, s.c + 1).map((v, i) => tx(320, 134 + 34 * i, v, ["m", "n", "i", "a"][i], { b: i === 3, size: i === 3 ? 20 : 18 }))]; },
    msg: s => s.p < 0 ? "Które działanie wykonałoby się na samym końcu? Od niego zależy reguła." : s.p === RZ[s.k][1] ? "Dobrze. Odsłaniaj kolejne kroki." : "To działanie jest w środku wzoru. Szukaj ostatniego."
  });

  add("Przełożenie", {
    ui: { t: sl("obrót korby, stopnie", 0, 720, 10, 0), g: seg("Bieg", ["1 : 1", "2 : 1", "3 : 1"], 1) },
    draw: s => { const r = s.g + 1, a = s.t * PI / 180, b = a * r, R = 62, q = R / r, C = [130, 122], K = [350, 122], sp = (c, l, A, col, w) => ln(c[0], c[1], c[0] + l * sin(A), c[1] - l * cos(A), col, w), o = s.t / 360; return [circ(...C, R, "a", null, 0, 4), circ(...K, q, "n", null, 0, 4), ln(C[0], C[1] - R, K[0], K[1] - q, "m", 2), ln(C[0], C[1] + R, K[0], K[1] + q, "m", 2), circ(...K, 84, "i", null, 0, 3), map(6, i => sp(K, 84, b + i * PI / 3, i ? "r" : "n", i ? 1.3 : 3)), sp(C, 74, a, "a", 6), sp(C, -74, a, "a", 3), ln(20, 207, 620, 207, "m", 3), tx(130, 238, `korba: ${f(o)} obr.`, "a", { b: true, size: 17 }), tx(350, 238, `koło: ${f(o * r)} obr.`, "n", { b: true, size: 17 }), tx(545, 238, `droga: ${f(o * r * 2.1)} m`, "g", { b: true, size: 17 }), tx(545, 80, `× ${r}, potem × 2,1`, "i", { size: 18 }), tx(545, 116, `${f(2.1 * r)} m`, "g", { b: true, size: 24 }), tx(545, 142, "na jeden obrót korby", "m")]; },
    msg: () => "Kręć korbą i zmieniaj bieg. Tempo korby mnoży się przez przełożenie, a potem przez obwód koła."
  });

  add("Trzy osie", {
    ui: { d: sl("długość odcinka na osi x", 0.02, 0.8, 0.02, 0.5), k: seg("Złożenie", ["u = x², y = 3u", "u = 2x, y = u²/2"]) }, s: { x: 1 },
    draw: s => { const [U, Y, dU, dY] = s.k ? [x => 2 * x, u => u * u / 2, () => 2, u => u] : [x => x * x, u => 3 * u, x => 2 * x, () => 3], x = s.x, d = s.d, P = [x, x + d], Q = P.map(U), Z = Q.map(Y), k = [150, 58, 19], L = 70, H = [44, 130, 216], row = (v, i, n) => [ln(L, H[i], 620, H[i], "m", 2), tx(34, H[i] + 6, n, "i", { b: true, size: 21 }), ln(L + k[i] * v[0], H[i], L + k[i] * v[1], H[i], "a", 9), tx(610, H[i] - 12, `odcinek ${f(v[1] - v[0], 3)}`, "a", { an: "end", size: 15 })], lk = (v, w, i) => [0, 1].map(j => ln(L + k[i] * v[j], H[i] + 5, L + k[i + 1] * w[j], H[i + 1] - 5, "r", 2, true)); return [lk(P, Q, 0), lk(Q, Z, 1), row(P, 0, "x"), row(Q, 1, "u"), row(Z, 2, "y"), drag(L + 150 * x, H[0], q => { s.x = clamp(rnd((q - L) / 150, 0.05), 0.2, 2); }, "n", { step: 7.5, lab: "punkt x" }), tx(560, 92, `× ${f((Q[1] - Q[0]) / d, 2)}   (u′ = ${f(dU(x))})`, "g", { b: true, size: 16 }), tx(560, 178, `× ${f((Z[1] - Z[0]) / (Q[1] - Q[0]), 2)}   (y′ = ${f(dY(U(x)))})`, "g", { b: true, size: 16 }), tx(320, 250, `razem × ${f((Z[1] - Z[0]) / d, 3)}, a iloczyn pochodnych: ${f(dU(x) * dY(U(x)), 3)}`, "a", { b: true, size: 17 })]; },
    msg: () => "Przesuwaj punkt x i skracaj odcinek: mnożniki zbliżają się do pochodnych w kolejnych punktach."
  });

  const OF = [["eˣ i ln x", exp, x => x > 0 ? log(x) : NaN, exp, -1, 1.35], ["x³ i ∛x", x => x ** 3, x => sign(x) * pow(abs(x), 1 / 3), x => 3 * x * x, -1.4, 1.5]];
  add("Odbicie w prostej y = x", {
    s: { x: [0.6, 0.8] }, ui: { k: seg("Para", ["eˣ i ln x", "x³ i ∛x"], 1) },
    draw: s => { const [, g, h, d, lo, hi] = OF[s.k], x = s.x[s.k], y = g(x), m = d(x), n = sqrt(1 + m * m), T = 1.1; return [ax([-3, 5, -2.2, 4], { at: [12, 6, 400, 248], eq: true, tk: 1 }, ln(-9, -9, 9, 9, "m", 1.3, true), fn(g, { b: hi + 0.4 }), fn(h, { col: "n" }), ln(x - T / n, y - T * m / n, x + T / n, y + T * m / n, "g", 5), ln(y - T * m / n, x - T / n, y + T * m / n, x + T / n, "g", 5), ln(x, y, y, x, "r", 1.5, true), pt(y, x, "n", 7), drag(x, y, u => { s.x[s.k] = clamp(rnd(u, 0.05), lo, hi); }, "a", { step: 0.05, lab: "punkt na wykresie" })), tx(530, 90, `nachylenie ${f(m, 3)}`, "a", { b: true, size: 19 }), tx(530, 126, m ? `nachylenie ${f(1 / m, 3)}` : "styczna pionowa", "n", { b: true, size: 19 }), tx(530, 174, m ? "iloczyn: 1" : "0 nie ma odwrotności", m ? "g" : "a", { size: 18 })]; },
    msg: s => s.k === 1 && s.x[1] === 0 ? "Pozioma styczna po odbiciu staje się pionowa: pochodna odwrotnej tu nie istnieje." : s.k ? "Przeciągnij punkt do zera." : "Przeciągaj punkt: obie styczne odbijają się w prostej y = x."
  });

  add("Próg podatkowy", {
    ui: { x: sl("dochód, tys. zł", 0, 200, 1, 100), b: btn("Złotówka więcej na progu", s => { s.x = 120; }) },
    draw: s => { const T = x => x <= 120 ? 0.12 * x : 14.4 + 0.32 * (x - 120), x = s.x, r = x < 120 ? "12 gr" : x > 120 ? "32 gr" : "z lewej 12, z prawej 32 gr"; return [ax([0, 200, 0, 42], { at: [50, 8, 370, 108], tk: [40, 20], ti: "podatek, tys. zł" }, ln(0, 0, 120, 14.4, "a", 4), ln(120, 14.4, 200, 40, "a", 4), pt(120, 14.4, "g", 6), ln(x, 0, x, T(x), "n", 1.5, true), pt(x, T(x), "n", 8)), ax([0, 200, 0, 40], { at: [50, 146, 370, 92], tk: [40, 20], ti: "od kolejnej złotówki, %" }, ln(0, 12, 120, 12, "n", 4), ln(120, 32, 200, 32, "n", 4), ln(120, 12, 120, 32, "r", 2, true), x === 120 ? [pt(x, 12, "g", 6, true), pt(x, 32, "g", 6, true)] : pt(x, x < 120 ? 12 : 32, "n", 8)), tx(535, 60, `${f(x)} tys. zł`, "i", { b: true, size: 20 }), tx(535, 94, `podatek ${f(T(x))} tys. zł`, "a", { b: true, size: 18 }), tx(535, 160, "kolejna złotówka:", "m"), tx(535, 190, r, "n", { b: true, size: x === 120 ? 15 : 22 })]; },
    msg: s => s.x === 120 ? "Podatek jest ten sam z obu stron, ale tempo inne: w progu pochodnej nie ma." : "Przesuń dochód przez 120 tysięcy. Czy podatek przeskakuje?"
  });

  add("Wykres pod lupą", {
    ui: { z: sl("powiększenie", 0, 3, 0.1, 0), k: seg("Gładka krzywa", ["parabola", "sinus"]) },
    draw: s => { const w = 2 / pow(10, s.z), G = [s.k ? sin : x => 0.5 * x * x + 0.3 * x, abs]; return [0, 1].map(i => { const X = 16 + 312 * i, g = G[i]; return [rc(X, 28, 296, 200, "w", "g", 1, 3, 10), ax([-w, w, -w * 0.67, w * 0.67], { at: [X + 6, 34, 284, 188], tk: rnd(w / 2, 1e-4) }, fn(g, { col: i ? "a" : "n", w: 4 }), pt(0, 0, "g", 5)), tx(X + 148, 18, i ? "|x|" : ["x²/2 + 0,3x", "sin x"][s.k], "i", { b: true, size: 16 }), tx(X + 148, 250, i ? "ostrze" : s.z > 1.2 ? "prawie prosta" : "krzywa", i ? "a" : "s", { b: true, size: 16 })]; }); },
    msg: s => `Okno od −${f(2 / pow(10, s.z), 4)} do ${f(2 / pow(10, s.z), 4)}. ${s.z > 1.2 ? "Lewy wykres się wyprostował, prawy ani trochę." : "Powiększaj oba wykresy naraz."}`
  });

  add("Cztery powody", {
    ui: { k: seg("Powód", ["ostrze", "pionowa styczna", "skok", "drgania"]), h: sl("jak blisko zera", 0, 1, 0.01, 0.1), m: tog("h ujemne") },
    draw: s => { const G = [abs, x => sign(x) * pow(abs(x), 1 / 3), x => 0.4 * x + (x > 0 ? 0.6 : -0.6), x => x ? x * sin(4 / x) : 0][s.k], h = (s.m ? -1 : 1) * 1.4 * pow(0.02, s.h), y0 = G(0), m = (G(h) - y0) / h; return [ax([-1.5, 1.5, -1.5, 1.5], { at: [20, 6, 400, 248], tk: 1 }, s.k === 3 && [ln(-2, -2, 2, 2, "r", 1.3, true), ln(-2, 2, 2, -2, "r", 1.3, true)], s.k === 2 ? [fn(G, { b: 0 }), fn(G, { a: 1e-6 }), pt(0, 0.6, "a", 6, true)] : fn(G, { n: 1600, w: s.k === 3 ? 2 : 3 }), ln(-9 * h, y0 - 9 * h * m, 99 * h, y0 + 99 * h * m, "n", 2.5), pt(0, y0, "g", 7), pt(h, G(h), "n", 7)), tx(535, 80, `h = ${f(h, 3)}`, "i", { size: 18 }), tx(535, 118, "nachylenie siecznej", "m"), tx(535, 150, f(m, 2), "n", { b: true, size: 26 })]; },
    msg: s => ["Z prawej zawsze 1, z lewej zawsze −1: dwie różne odpowiedzi.", "Nachylenie rośnie bez końca, sieczna staje się pionowa.", "Z prawej nachylenie ucieka do nieskończoności, bo wykres jest rozerwany.", "Nachylenie skacze między −1 i 1 i nigdy się nie ustala."][s.k]
  });

  add("Trzy twarze pochodnej", {
    ui: { t: sl("chwila t, s", 0.5, 3, 0.1, 1.5), h: sl("mała zmiana dt, s", 0.05, 0.5, 0.05, 0.2) },
    draw: s => { const X = t => 2 * t * t, v = 4 * s.t, a = PI - PI * v / 14, bx = i => 12 + 208 * i; return [["prędkość", "nachylenie", "mnożnik"].map((t, i) => [rc(bx(i), 6, 200, 248, "w", "r", 1, 1.5, 6), tx(bx(i) + 100, 30, t, "m", { b: true })]), par(q => 112 + 68 * cos(q), q => 140 - 68 * sin(q), { b: PI, col: "i", w: 4 }), ar(112, 140, 112 + 58 * cos(a), 140 - 58 * sin(a), "a", 4), tx(112, 186, `${f(v, 1)} m/s`, "a", { b: true, size: 22 }), ax([0, 3.6, 0, 20], { at: [bx(1) + 22, 44, 160, 120], xl: "t" }, fn(X, { col: "i" }), fn(q => X(s.t) + v * (q - s.t), { a: s.t - 0.8, b: s.t + 0.8, col: "a", w: 4 }), pt(s.t, X(s.t), "g", 6)), tx(320, 186, f(v, 1), "a", { b: true, size: 22 }), ln(450, 74, 610, 74, "m", 2), ln(450, 140, 610, 140, "m", 2), ln(455, 74, 455 + 20 * s.h, 74, "a", 9), ln(455, 140, 455 + 20 * s.h * v, 140, "a", 9), tx(600, 64, `dt = ${f(s.h)}`, "i", { an: "end" }), tx(600, 164, `droga ≈ ${f(v * s.h)}`, "i", { an: "end" }), tx(528, 113, `× ${f(v, 1)}`, "g", { b: true, size: 20 }), tx(528, 196, `naprawdę ${f(X(s.t + s.h) - X(s.t), 3)}`, "m"), tx(320, 232, "ta sama liczba", "s", { b: true, size: 16 })]; },
    msg: () => "Zmień chwilę: licznik, styczna i mnożnik zmieniają się razem. Przy małym dt mnożnik jest dokładniejszy."
  });
})();
