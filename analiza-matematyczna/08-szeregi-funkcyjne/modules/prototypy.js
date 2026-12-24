// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, seq, map, sum, ln, ar, pt, tx, circ, rc, fn, pn, ax, card, who, drag, hit,
    sl, num, seg, tog, btn } = lcProto;
  const { sin, cos, atan, exp, log, log10, abs, floor, ceil, hypot, PI, E, min, max, pow } = Math;

  const geo = n => x => sum(map(n + 1, k => pow(x, k))), pq = (y, t, col, o) => tx(535, y, t, col, o);

  add("Punkt po punkcie", {
    s: { x: [0.5, 0.8, 1] }, ui: { n: sl("n", 1, 100, 1, 2) },
    draw: s => { const n = s.n; return [ax([0, 1.08, 0, 1.1], { at: [34, 8, 380, 228], tk: [0.2, 0.5] }, map(n > 1 ? min(n - 1, 12) : 0, i => fn(x => pow(x, 1 + floor(i * (n - 1) / min(n - 1, 12))), { b: 1, col: "r", w: 1.2 })), fn(x => pow(x, n), { b: 1, n: 900 }), s.x.map((x, i) => [ln(x, 0, x, pow(x, n), "gns"[i], 1.5, true), drag(x, pow(x, n), u => { s.x[i] = clamp(rnd(u, 0.01), 0, 1); }, "gns"[i], { step: 0.01, lab: `punkt ${i + 1}` })])), pq(40, `fₙ(x) = xⁿ, n = ${n}`, "i", { b: true, size: 18 }), s.x.map((x, i) => [pq(84 + 50 * i, `x = ${f(x)}: ${f(pow(x, n), 5)}`, "gns"[i], { b: true, size: 18 }), pq(104 + 50 * i, x === 1 ? "granica 1" : "granica 0", "m")])]; },
    msg: () => "Zwiększaj n i przesuwaj punkty. Im bliżej jedynki, tym wolniej wartość schodzi do zera."
  });

  add("Pas wokół całego wykresu", {
    ui: { k: seg("Ciąg", ["xⁿ", "xⁿ / n"]), e: sl("ε", 0.05, 0.5, 0.05, 0.2), n: sl("n", 1, 60, 1, 3) },
    draw: s => { const g = x => pow(x, s.n) / (s.k ? s.n : 1), xb = pow(s.e * (s.k ? s.n : 1), 1 / s.n), ok = s.k && 1 / s.n < s.e; s.ok = ok; return [ax([0, 1.06, -0.6, 1.15], { at: [30, 6, 390, 246], tk: [0.2, 0.5] }, rc(0, -s.e, 1.06, 2 * s.e, "g", "g", 0.22, 1.5), ln(0, 0, 1, 0, "i", 2), fn(g, { b: 1, col: "n", n: 900 }), !ok && xb < 1 && fn(g, { a: xb, b: 1, col: "a", w: 5 }), !s.k && [pt(1, 0, "i", 5, true), pt(1, 1, "i", 5)]), pq(80, `największa odległość`, "m"), pq(112, s.k ? f(1 / s.n, 3) : "bliska 1", ok ? "s" : "a", { b: true, size: 25 }), pq(160, ok ? "cały w pasie" : `wystaje od x = ${f(xb, 3)}`, ok ? "s" : "a", { b: true, size: 17 })]; },
    msg: s => s.ok ? "Dla tego ciągu do każdego pasa znajdzie się n dobre dla wszystkich x naraz." : s.k ? "Zwiększ n, aż cały wykres wejdzie do pasa." : "Wystający kawałek robi się węższy, ale tuż przed jedynką zawsze zostaje. Porównaj z drugim ciągiem."
  });

  add("Gra w dwóch wersjach", {
    s: { msg: 0 }, ui: { v: seg("Wersja", ["punkt po punkcie", "dla wszystkich naraz"]), x: sl("punkt x przeciwnika", 0.5, 0.99, 0.01, 0.8), n: num("Twoje N", 1, 1000, 1, 5), b: btn("Punkt przeciwko mojemu N", s => { s.v = 1; s.x = rnd(ceil(100 * pow(0.1, 1 / (s.n + 1))) / 100, 0.01); s.x = min(0.999, max(s.x, pow(0.12, 1 / (s.n + 1)))); }) },
    draw: s => { const y = pow(s.x, s.n + 1), ok = y < 0.1; s.ok = ok; return [who(60, 76, "a", 1.4), who(580, 76, "n", 1.4), tx(60, 112, "przeciwnik", "a"), tx(580, 112, "Ty", "n"), s.v ? [card(110, 14, 130, 48, null, "1. ε = 0,1", { on: true, size: 17 }), card(255, 14, 130, 48, null, `2. N = ${s.n}`, { size: 17 }), card(400, 14, 130, 48, null, `3. x = ${f(s.x, 3)}`, { on: true, size: 17 })] : [card(110, 14, 200, 48, null, `1. ε = 0,1 i x = ${f(s.x, 3)}`, { on: true, size: 17 }), card(330, 14, 200, 48, null, `2. N = ${s.n}`, { size: 17 })], ax([0, 1.04, 0, 1.05], { at: [130, 76, 380, 138], tk: [0.2, 0.5] }, rc(0, 0, 1.04, 0.1, "g", "g", 0.25, 1), fn(x => pow(x, s.n + 1), { b: 1, col: "n", n: 900 }), pt(s.x, y, ok ? "s" : "a", 7)), tx(320, 250, `x do potęgi N + 1 = ${f(y, 4)}: ${ok ? "w pasie" : "poza pasem"}`, ok ? "s" : "a", { b: true, size: 18 })]; },
    msg: s => s.v ? "Tu N pada pierwsze, a przeciwnik dobiera x na końcu. Przycisk pokazuje jego odpowiedź na każde Twoje N." : s.ok ? "Znasz x, więc zawsze znajdziesz N. Przesuń x bliżej 1, a N urośnie." : "Zwiększ N: dla danego x zawsze się da."
  });

  add("Syntezator", {
    s: { a: [1, 0, 0, 0, 0, 0] }, ui: { p: btn("Dołóż następną falę", s => { const i = s.a.findIndex(v => v === 0); if (i >= 0) s.a[i] = rnd(1 / (2 * i + 1), 0.01); }), r: btn("Tylko pierwsza", s => { s.a = [1, 0, 0, 0, 0, 0]; }) },
    draw: s => { const n = i => 2 * i + 1, F = x => sum(s.a.map((a, i) => a * sin(n(i) * x))); return [ax([0, 13, -1.6, 1.6], { at: [20, 6, 600, 142] }, map(5, i => ln(i * PI, i % 2 ? -PI / 4 : PI / 4, (i + 1) * PI, i % 2 ? -PI / 4 : PI / 4, "g", 1.5, true)), s.a.map((a, i) => a > 0 && fn(x => a * sin(n(i) * x), { col: "r", w: 1.3 })), fn(F, { n: 900, w: 3.5 })), s.a.map((a, i) => { const x = 60 + 104 * i; return [ln(x, 166, x, 232, "r", 6), drag(x, 232 - 66 * a, (_, y) => { s.a[i] = clamp(rnd((232 - y) / 66, 0.01), 0, 1); }, "nsgvai"[i], { step: 3.3, lab: `głośność fali ${n(i)}` }), tx(x, 254, `${n(i)}×`, "i"), tx(x + 16, 204, f(a), "m", { an: "start", size: 13 })]; })]; },
    msg: () => "Przeciągaj suwaki fal. Głośności 1, 1/3, 1/5, … składają gładkie fale w kształt ze skokami (przerywany)."
  });

  add("Uparty ząbek", {
    ui: { n: sl("liczba fal", 1, 60, 1, 5), z: tog("Lupa przy skoku") },
    draw: s => { const n = s.n, F = x => 4 / PI * sum(map(n, k => sin((2 * k + 1) * x) / (2 * k + 1))), m = PI / 2 / n, h = F(m), W = s.z ? [-0.1, 1.2, 0.6, 1.4] : [-0.6, 3.7, -1.5, 1.5]; return [ax(W, { at: [24, 8, 400, 236], tk: s.z ? [0.5, 0.2] : [1, 1] }, ln(0, 1, PI, 1, "g", 2, true), ln(PI, -1, 5, -1, "g", 2, true), ln(-2, -1, 0, -1, "g", 2, true), fn(F, { n: 1400, w: 2.5 }), pt(m, h, "n", 6), ln(0, h, m, h, "n", 1.5, true)), pq(70, `fal: ${n}`, "i", { b: true, size: 20 }), pq(116, `wysokość ${f(h, 4)}`, "n", { b: true, size: 19 }), pq(146, `ponad skok: ${f(50 * (h - 1), 1)}% skoku`, "a", { b: true, size: 16 }), pq(190, `odległość od skoku ${f(m, 4)}`, "s", { size: 16 })]; },
    msg: () => "Dokładaj fale: ząbek podchodzi do skoku, ale jego wysokość ustala się na około 9% skoku i nie maleje."
  });

  add("Wspólny ogranicznik", {
    ui: { p: seg("Składniki", ["cos kx / k²", "cos kx / k", "cos kx / 2ᵏ"]), n: sl("ile składników", 1, 30, 1, 3) },
    draw: s => { const M = [k => 1 / k / k, k => 1 / k, k => pow(2, -k)][s.p], L = [PI * PI / 6, Infinity, 1][s.p], n = s.n, T = sum(map(n, k => M(k + 1))), H = s.p === 1 ? 4.2 : 1.8; let y = 0; return [ax([0, 6.4, -1.8, 1.8], { at: [20, 6, 360, 246] }, map(min(n, 5), k => [ln(0, M(k + 1), 6.4, M(k + 1), "ansgv"[k], 1.5, true), fn(x => cos((k + 1) * x) * M(k + 1), { col: "ansgv"[k], w: 1.6 })]), fn(x => sum(map(n, k => cos((k + 1) * x) * M(k + 1))), { col: "i", w: 3.5, n: 700 })), ax([0, 3, 0, H], { at: [430, 16, 120, 196], tk: [0, 1] }, map(n, k => { const v = M(k + 1), r = rc(0.7, y, 1.5, v, "ansgv"[k % 5], "w", 0.6, 0.6); y += v; return r; }), L < 9 && ln(0, L, 3, L, "g", 3, true)), tx(490, 236, `suma poziomów ${f(T, 3)}`, "i", { b: true, size: 16 }), tx(595, 110, L < 9 ? "skończona" : "bez końca", L < 9 ? "s" : "a", { b: true, size: 15 })]; },
    msg: s => s.p === 1 ? "Poziomy 1/k dają sumę bez końca, więc to kryterium nic tu nie gwarantuje." : "Każdy składnik mieści się pod swoim poziomem, a suma poziomów jest skończona: zbieżność jest jednostajna."
  });

  add("Szukaj granicy", {
    ui: { k: seg("Szereg", ["Σ xᵏ", "Σ (x/2)ᵏ", "Σ xᵏ/k"]), x: sl("x", -3, 3, 0.05, 0.7), n: sl("wyrazów", 1, 60, 1, 8) },
    draw: s => { const c = [k => 1, k => pow(2, -k), k => k ? 1 / k : 0][s.k], F = n => x => sum(map(n, k => c(k) * pow(x, k))), v = F(s.n)(s.x), R = s.k === 1 ? 2 : 1, w = F(400)(s.x), conv = abs(s.x) < R || (s.k === 2 && s.x === -1), X = x => 20 + 100 * (x + 3); s.v = s.v || {}; s.v[s.k] = s.v[s.k] || {}; s.v[s.k][s.x] = conv; return [ax([-3, 3, -4, 8], { at: [20, 6, 600, 166], tk: [1, 2] }, fn(F(s.n), { n: 700 }), ln(s.x, -4, s.x, 8, "n", 1.5, true), pt(s.x, clamp(v, -4, 8), "n", 7)), ln(20, 194, 620, 194, "m", 2), Object.entries(s.v[s.k]).map(([x, q]) => pt(X(+x), 194, q ? "s" : "a", 5)), seq(-3, 3).map(q => tx(X(q), 216, f(q), "m", { size: 13 })), tx(320, 248, `x = ${f(s.x)}, wyrazów ${s.n}: suma ${abs(v) > 1e5 ? "ogromna" : f(v, 4)}`, conv ? "s" : "a", { b: true, size: 18 })]; },
    msg: () => "Przesuwaj x: zielone ślady to punkty zbieżności, bordowe rozbieżności. Dodawaj wyrazy, żeby zobaczyć, dokąd idzie suma."
  });

  add("Trzy promienie", {
    s: { g: [-1, -1, -1] }, ui: { x: sl("x", 0.1, 5, 0.1, 0.5), n: sl("n", 1, 30, 1, 5) },
    draw: s => { const T = [["Σ n! xⁿ", (n, x) => sum(map(n, i => log10(i + 1))) + n * log10(x), 0], ["Σ xⁿ", (n, x) => n * log10(x), 1], ["Σ xⁿ/n!", (n, x) => n * log10(x) - sum(map(n, i => log10(i + 1))), 2]], O = ["R = 0", "R = 1", "R = ∞"]; return T.map(([t, g, r], i) => { const [x, , w] = pn(i + 1, 3), v = g(s.n, s.x), Q = map(30, j => g(j + 1, s.x)); return [tx(x + w / 2, 22, t, "i", { b: true, size: 19 }), ax([0, 31, -4, 4], { at: [x, 32, w, 122] }, Q.map((q, j) => pt(j + 1, clamp(q, -4.2, 4.2), j + 1 === s.n ? "a" : "n", j + 1 === s.n ? 6 : 2.5))), tx(x + w / 2, 180, `wyraz: ${v > 5 ? "ponad 100 000" : f(pow(10, v), 5)}`, v > 0 ? "a" : "s", { size: 15 }), O.map((o, j) => hit(`${t} ${o}`, () => { s.g[i] = j; }, card(x + (w + 5) / 3 * j, 200, (w - 10) / 3, 36, null, o, { on: s.g[i] === j, size: 13.5, col: s.g[i] === j ? j === r ? "s" : "a" : "i" })))]; }); },
    msg: () => "Wykres pokazuje, ile zer mają kolejne wyrazy: punkty poniżej osi to wyrazy gasnące. Zmieniaj x i typuj promień."
  });

  const EN = [["Σ xⁿ", ["wyrazy nie dążą do 0", 0], ["wyrazy nie dążą do 0", 0]], ["Σ xⁿ/n", ["naprzemienny, zbieżny", 1], ["harmoniczny, rozbieżny", 0]], ["Σ xⁿ/n²", ["zbieżny bezwzględnie", 1], ["porównanie: p = 2, zbieżny", 1]]];
  add("Co na końcach?", {
    s: { g: [[-1, -1], [-1, -1], [-1, -1]], q: [0, 0] },
    draw: s => { const nx = v => (v + 2) % 3 - 1; return [EN.map(([t, ...E], i) => { const y = 34 + 72 * i, g = s.g[i]; return [tx(20, y + 6, t, "i", { an: "start", b: true, size: 20 }), ln(150, y, 520, y, "m", 2), ln(235, y, 435, y, "s", 8), [0, 1].map(j => hit(`${t}, x = ${j ? 1 : -1}`, () => { g[j] = nx(g[j]); s.q = [i, j]; }, circ(235 + 200 * j, y, 18, "w", "w", 0.01, 0), g[j] < 0 ? [circ(235 + 200 * j, y, 11, "m", "w", 1, 2), tx(235 + 200 * j, y + 6, "?", "m", { b: true })] : circ(235 + 200 * j, y, 10, g[j] === E[j][1] ? "s" : "a", g[j] ? (g[j] === E[j][1] ? "s" : "a") : "w", 1, 3), tx(235 + 200 * j, y + 32, j ? "1" : "−1", "m", { size: 13 }))), g.every((v, j) => v === E[j][1]) && tx(622, y + 6, (E[0][1] ? "[" : "(") + "−1; 1" + (E[1][1] ? "]" : ")"), "s", { an: "end", b: true, size: 20 })]; }), (() => { const [i, j] = s.q, v = s.g[i][j], e = EN[i][1 + j]; return v >= 0 && tx(320, 250, v === e[1] ? `x = ${j ? 1 : "−1"}: ${e[0]}` : "sprawdź jeszcze raz: podstaw koniec do szeregu", v === e[1] ? "s" : "a", { b: true, size: 17 }); })()]; },
    msg: () => "Klikaj końce: puste kółko oznacza rozbieżność, pełne zbieżność."
  });

  add("Wszędzie albo na odcinku", {
    ui: { k: seg("Funkcja", ["eˣ", "1 / (1 + x²)"]), n: sl("stopień", 0, 40, 2, 4) },
    draw: s => { const g = s.k ? x => 1 / (1 + x * x) : exp, P = x => { let t = 1, r = 1; for (let k = 1; k <= (s.k ? s.n / 2 : s.n); k++) { t *= s.k ? -x * x : x / k; r += t; } return r; }, W = s.k ? [-2.2, 2.2, -0.6, 1.8] : [-8, 4, -4, 12]; let r = 0; while (r < 8 && abs(P(r) - g(r)) < 0.1 && abs(P(-r) - g(-r)) < 0.1) r += 0.01; return [ax(W, { at: [24, 6, 420, 238], tk: s.k ? [1, 0.5] : [2, 4] }, rc(-r, W[2], 2 * r, W[3] - W[2], "s", null, 0.15, 0), s.k && [ln(-1, -1, -1, 2, "g", 2, true), ln(1, -1, 1, 2, "g", 2, true)], fn(g, { col: "i", w: 5 }), fn(P, { n: 900, w: 2.5 })), tx(545, 90, `stopień ${s.n}`, "i", { b: true, size: 20 }), tx(545, 130, "trzyma się dla", "m"), tx(545, 160, r >= 8 ? "|x| < 8 i dalej" : `|x| < ${f(r, 2)}`, "s", { b: true, size: 21 })]; },
    msg: s => s.k ? "Obie funkcje są gładkie wszędzie, a tu szereg nie przekroczy złotych linii w −1 i 1." : "Zwiększaj stopień: zielony pas rośnie bez końca."
  });

  add("Przeszkoda na płaszczyźnie", {
    s: { c: 0.5 }, ui: { r: sl("promień koła", 0.1, 2.5, 0.05, 0.4) },
    draw: s => { const R = hypot(s.c, 1), ok = s.r <= R + 1e-9, hitR = abs(s.r - R) < 0.05; s.ok = ok; s.h = hitR; return [ax([-2.9, 2.9, -1.8, 1.8], { at: [12, 6, 400, 248], eq: true, tk: 1 }, circ(s.c, 0, s.r, ok ? "s" : "a", ok ? "s" : "a", 0.18, 3), ln(s.c - s.r, 0, s.c + s.r, 0, ok ? "s" : "a", 7), ln(s.c, 0, 0, 1, "g", 1.5, true), ln(s.c, 0, 0, -1, "g", 1.5, true), pt(0, 1, "a", 9), pt(0, -1, "a", 9), tx(0, 1, "i", "a", { b: true, size: 21, dx: 14, dy: -4 }), tx(0, -1, "−i", "a", { b: true, size: 21, dx: 16, dy: 18 }), drag(s.c, 0, x => { s.c = clamp(rnd(x, 0.1), -2, 2); }, "n", { step: 0.1, lab: "środek szeregu" })), pq(60, "1 / (1 + x²)", "i", { b: true, size: 21 }), pq(98, `środek ${f(s.c)}`, "n", { size: 17 }), pq(126, `do i oraz −i: ${f(R, 3)}`, "g", { size: 17 }), pq(174, !ok ? "za duże koło" : hitR ? "promień zbieżności" : "można powiększyć", ok ? "s" : "a", { b: true, size: 19 })]; },
    msg: s => s.ok ? s.h ? "Koło dotknęło najbliższej przeszkody. Przesuń środek i sprawdź nowy promień." : "Powiększaj koło, aż dotknie bordowych punktów." : "Wewnątrz koła jest punkt, w którym mianownik jest zerem."
  });

  add("Szereg z samych zer", {
    ui: { z: sl("przybliżenie do zera", 0, 1, 0.02, 0), n: seg("Funkcja", ["e^(−1/x²)", "cos x"]) },
    draw: s => { const w = 3 * pow(0.1, s.z), g = s.n ? cos : x => x ? exp(-1 / x / x) : 0, h = s.n ? 1.1 : 1.1, v = g(w), P = s.n ? x => 1 - x * x / 2 + x ** 4 / 24 - x ** 6 / 720 + x ** 8 / 40320 : () => 0; return [ax([-w, w, s.n ? -1.1 : -0.2, h], { at: [30, 6, 390, 240], tk: [rnd(w / 2, 0.05) || 0.1, 0.5] }, fn(g, { w: 5, n: 700 }), fn(P, { col: "n", w: 2.5 }), pt(0, g(0), "g", 7)), pq(60, "funkcja", "a", { b: true, size: 18 }), pq(94, s.n ? "1 − x²/2 + x⁴/24 − …" : "0 + 0 · x + 0 · x² + …", "n", { b: true, size: 17 }), pq(146, `w x = ${f(w, 2)}`, "m"), pq(174, `f(x) = ${v !== 0 && abs(v) < 1e-6 ? `10 do ${f(log10(v), 0)}` : f(v, 6)}`, "a", { size: 18 }), pq(204, `szereg: ${f(P(w), 6)}`, "n", { size: 18 })]; },
    msg: s => s.n ? "Dla cosinusa szereg oddaje funkcję." : "Wszystkie pochodne w zerze są zerami, więc szereg jest zbieżny wszędzie, a zgadza się z funkcją tylko w jednym punkcie."
  });

  const NS = [["podstaw −x²", "1/(1 + x²)", "1 − x² + x⁴ − …", x => 1 / (1 + x * x), n => x => sum(map(n, k => pow(-x * x, k)))], ["zróżniczkuj", "1/(1 − x)²", "1 + 2x + 3x² + …", x => 1 / (1 - x) ** 2, n => x => sum(map(n, k => (k + 1) * pow(x, k)))], ["podstaw −x, scałkuj", "ln(1 + x)", "x − x²/2 + x³/3 − …", x => log(1 + x), n => x => sum(map(n, k => -pow(-x, k + 1) / (k + 1)))], ["podstaw −x², scałkuj", "arctg x", "x − x³/3 + x⁵/5 − …", atan, n => x => sum(map(n, k => (k % 2 ? -1 : 1) * pow(x, 2 * k + 1) / (2 * k + 1)))]];
  add("Nowy szereg ze starego", {
    s: { k: 0 }, ui: { n: sl("wyrazów", 1, 30, 1, 4), x: sl("x", -0.95, 0.95, 0.05, 0.5) },
    draw: s => { const [, t, r, g, P] = NS[s.k]; return [card(12, 6, 300, 46, null, "1/(1 − x) = 1 + x + x² + …", { on: true, size: 17 }), NS.map(([q], i) => hit(q, () => { s.k = i; }, card(12, 62 + 48 * i, 180, 40, null, q, { on: s.k === i, size: 15 }))), ar(196, 82 + 48 * s.k, 218, 82 + 48 * s.k, "a"), tx(330, 100, t, "i", { b: true, size: 20 }), tx(330, 134, r, "a", { b: true, size: 17 }), tx(330, 180, `funkcja: ${f(g(s.x), 5)}`, "i", { size: 16 }), tx(330, 206, `szereg: ${f(P(s.n)(s.x), 5)}`, "a", { size: 16 }), ax([-1.6, 1.6, -2, 4], { at: [440, 10, 186, 230], tk: 1 }, rc(-1, -2, 2, 6, "s", null, 0.13, 0), fn(x => s.k === 2 && x <= -1 ? NaN : g(x), { col: "i", w: 4 }), fn(P(s.n), { w: 2.2 }), pt(s.x, g(s.x), "g", 5))]; },
    msg: () => "Wybierz działanie na szeregu geometrycznym. W zielonym przedziale nowy szereg zgadza się z nową funkcją."
  });

  const DR = [["ciąg", "aₙ = 1/2ⁿ", "dokąd zmierza?", n => pow(2, -n), 0], ["szereg", "Σ 1/2ⁿ", "ile razem?", n => 2 - pow(2, -n), 2], ["ciąg funkcyjny", "xⁿ na [0; 1/2]", "czy cały wykres?", n => pow(0.5, n), 0], ["szereg potęgowy", "Σ xⁿ, |x| < 1", "jaki promień?", n => (1 - pow(0.6, n + 1)) / 0.4, 2.5], ["szereg Taylora", "eˣ dla x = 1", "czy to ta funkcja?", n => sum(map(n + 1, k => 1 / [1, 1, 2, 6, 24, 120, 720, 5040, 40320, 362880, 3628800, 39916800, 479001600][k])), Math.E]];
  add("Od ciągu do szeregu Taylora", {
    s: { k: 0 }, ui: { n: sl("n", 0, 12, 1, 2) },
    draw: s => { const [t, w, q, g, L] = DR[s.k]; return [DR.map(([a, , c], i) => [hit(a, () => { s.k = i; }, card(12 + 126 * i, 6, 112, 58, null, a.split(" "), { on: s.k === i, size: 14.5 })), i < 4 && ar(125 + 126 * i, 35, 137 + 126 * i, 35, "m", 2)]), ax([-0.5, 12.6, 0, 3], { at: [34, 84, 370, 154], tk: [2, 1], xl: "n" }, map(13, i => ln(i, g(i), i, L, i === s.n ? "g" : "r", i === s.n ? 5 : 2)), ln(-1, L, 13, L, "s", 2, true), map(13, i => pt(i, g(i), i === s.n ? "a" : "n", i === s.n ? 7 : 4))), tx(530, 110, w, "i", { b: true, size: 18 }), tx(530, 142, q, "m", { size: 16 }), tx(530, 190, `ogon ${f(abs(L - g(s.n)), 6)}`, "g", { b: true, size: 20 })]; },
    msg: () => "Klikaj kolejne pojęcia. Złota kreska to ogon: za każdym razem pytanie brzmi, czy robi się dowolnie mały."
  });
})();
