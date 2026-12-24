// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, lin, map, sum, ln, pt, tx, poly, circ, rc, fn, par, area, ax, card, drag,
    hit, sl, seg, tog } = lcProto;
  const { sin, cos, exp, log, sqrt, abs, floor, PI, E, min, max, pow } = Math;

  add("Ucieczka z Ziemi", {
    ui: { r: sl("odległość (promieni Ziemi)", 1, 60, 0.5, 2), q: seg("Siła maleje jak", ["1/r²", "1/r"]) },
    draw: s => { const g = s.q ? r => 1 / r : r => 1 / r / r, E = s.q ? log(s.r) : 1 - 1 / s.r, W = max(8, s.r * 1.1), y = 170 - 130 * min(1, log(s.r) / log(60)), p = s.q ? min(1, E / 4.2) : E; return [circ(76, 290, 100, "n", "n", 0.4), poly([[63, y], [76, y - 30], [89, y]], "a", { op: 0.8 }), rc(65, y, 22, 26, "i", "i", 0.2), poly([[68, y + 28], [76, y + 46], [84, y + 28]], "g", { op: 0.8, w: 0 }), ax([1, W, 0, 1.1], { at: [190, 10, 290, 180], tk: [W > 20 ? 10 : 2, 0], xl: "odległość", yl: "siła" }, area(g, 1, s.r, "a"), fn(g), ln(s.r, 0, s.r, 1.1, "g", 1.5, true)), tx(335, 232, s.q ? "energia bez granicy" : "do ucieczki wystarczy energia 1", s.q ? "a" : "s", { b: true, size: 17 }), rc(540, 20, 40, 190, null, "i", 0, 2), rc(540, 210 - 190 * p, 40, 190 * p, "a", null, 0.5, 0), !s.q && ln(530, 20, 590, 20, "s", 4), tx(560, 236, `energia ${f(E, 3)}`, "a", { b: true, size: 16 })]; },
    msg: s => s.q ? "Gdyby siła malała tylko jak 1/r, żadna energia by nie wystarczyła." : "Oddalaj rakietę: licznik energii zbliża się do 1, choć droga nie ma końca."
  });

  add("Dwa ogony", {
    ui: { b: sl("b: ile zer ma koniec", 0.1, 6, 0.1, 0.9), p: sl("wykładnik p lewej krzywej", 1.1, 3, 0.1, 2) },
    draw: s => { const b = pow(10, s.b), p = s.p, A = (1 - pow(b, 1 - p)) / (p - 1), B = log(b), L = 1 / (p - 1), M = max(L, 14) * 1.05, W = min(12, max(4, b * 1.2)); return [[[x => pow(x, -p), `1/xᵖ, p = ${f(p)}`, "s"], [x => 1 / x, "1/x", "a"]].map(([g, t, c], i) => ax([0, W, 0, 1.3], { at: [24 + 312 * i, 8, 285, 130], ti: t, tk: [2, 0] }, area(g, 1, min(b, W), c), fn(g, { col: "i" }), b < W && ln(b, 0, b, 1, "g", 3))), tx(320, 180, `koniec b = ${b < 1000 ? f(b, 1) : `10 do potęgi ${f(s.b, 1)}`}`, "g", { b: true, size: 17 }), [[A, "s", L], [B, "a", null]].map(([v, c, l], i) => [rc(24, 192 + 30 * i, 430, 20, null, "r", 0, 1), rc(24, 192 + 30 * i, 430 * v / M, 20, c, c, 0.5, 1), l && ln(24 + 430 * l / M, 188, 24 + 430 * l / M, 216, "s", 3), tx(470, 208 + 30 * i, `pole ${f(v, 4)}`, c, { an: "start", b: true, size: 17 })])]; },
    msg: s => `Zielone pole nie przekroczy ${f(1 / (s.p - 1))}. Bordowe rośnie wolno, ale przy każdym dziesięciokrotnym wydłużeniu dokłada tyle samo.`
  });

  add("Trąbka", {
    ui: { b: sl("długość: ile zer", 0.3, 6, 0.1, 1), k: seg("Co mierzysz", ["farba w środku", "malowanie z wierzchu"]) },
    draw: s => { const b = pow(10, s.b), V = PI * (1 - 1 / b), S = 2 * PI * log(b), w = min(b, 14), X = x => 30 + 42 * (x - 1), R = x => 90 / x, P = lin(1, w, 120); return [poly([...P.map(x => [X(x), 104 - R(x)]), ...P.slice().reverse().map(x => [X(x), 104 + R(x)])], s.k ? "a" : "g", { op: s.k ? 0.12 : 0.45, w: s.k ? 5 : 2 }), par(t => 30 + 18 * cos(t), t => 104 + 90 * sin(t), { col: s.k ? "a" : "g", w: 2.5, fill: s.k ? null : "g", op: 0.3 }), map(4, i => { const x = [2, 3.5, 6, 10][i]; return x < w && par(t => X(x) + 18 / x * cos(t), t => 104 + R(x) * sin(t), { a: -PI / 2, b: PI / 2, col: "m", w: 1 }); }), b > 14 && tx(610, 92, "→", "m", { size: 24 }), tx(170, 236, `objętość ${f(V, 4)}`, "g", { b: !s.k, size: 21 }), tx(170, 256, "nigdy więcej niż π", "m", { size: 13 }), tx(470, 236, `powierzchnia ponad ${f(S, 2)}`, "a", { b: !!s.k, size: 21 }), tx(470, 256, "bez granicy", "m", { size: 13 })]; },
    msg: () => "Wydłużaj trąbkę dziesięć razy, sto razy, tysiąc razy. Farby do wypełnienia prawie nie przybywa, a powierzchnia rośnie bez końca."
  });

  add("Zdradliwa symetria", {
    s: { b: 3, a: 5 }, ui: { k: seg("Końce przedziału", ["od −b do b", "od −b do 2b", "każdy osobno"]), g: seg("Funkcja", ["x", "2x/(1 + x²)"]) },
    draw: s => { const L = s.k === 2 ? s.a : s.b, R = s.k === 1 ? 2 * s.b : s.b, g = s.g ? x => 2 * x / (1 + x * x) : x => x, F = s.g ? x => log(1 + x * x) : x => x * x / 2, W = 10.6, H = s.g ? 1.3 : W; return [ax([-W, W, -H, H], { at: [24, 6, 390, 246], tk: [5, 0] }, area(g, -L, 0, "n"), area(g, 0, R, "a"), fn(g, { col: "i" }), drag(-L, 0, x => { const v = clamp(rnd(-x, 0.5), 0.5, s.k === 1 ? 5 : 10); s[s.k === 2 ? "a" : "b"] = v; }, "n", { step: 0.5, lab: "lewy koniec" }), drag(R, 0, x => { s.b = s.k === 1 ? clamp(rnd(x / 2, 0.5), 0.5, 5) : clamp(rnd(x, 0.5), 0.5, 10); }, "a", { step: 0.5, lab: "prawy koniec" })), tx(530, 60, `z lewej −${f(F(L), 2)}`, "n", { b: true, size: 19 }), tx(530, 92, `z prawej +${f(F(R), 2)}`, "a", { b: true, size: 19 }), ln(455, 108, 605, 108, "m", 1.5), tx(530, 144, `razem ${f(F(R) - F(L), 2)}`, "i", { b: true, size: 23 })]; },
    msg: s => s.k === 0 ? "Rozsuwaj końce: przy równych zawsze wychodzi 0. Potem zmień sposób rozsuwania." : "Wynik zależy od tego, jak rozsuwasz końce, więc całka po całej osi nie istnieje."
  });

  add("Dwa kominy", {
    ui: { e: sl("ε: ile zer po przecinku", 0.2, 8, 0.1, 1), p: sl("p lewej funkcji 1/xᵖ", 0.1, 0.9, 0.1, 0.5) },
    draw: s => { const e = pow(10, -s.e), A = (1 - pow(e, 1 - s.p)) / (1 - s.p), B = -log(e); return [[[x => pow(x, -s.p), `1/xᵖ, p = ${f(s.p)}`, "s", A, `granica ${f(1 / (1 - s.p))}`], [x => 1 / x, "1/x", "a", B, "bez granicy"]].map(([g, t, c, v, q], i) => [ax([0, 1.2, 0, 10], { at: [24 + 312 * i, 6, 285, 180], ti: t, tk: [0.5, 5] }, area(x => min(20, g(max(x, 1e-9))), e, 1, c), fn(x => x > 0 ? g(x) : NaN, { col: "i" }), ln(e, 0, e, 10, "g", 2, true)), tx(166 + 312 * i, 226, `pole ${f(v, 4)}`, c, { b: true, size: 20 }), tx(166 + 312 * i, 250, q, "m")])]; },
    msg: s => `ε = ${f(pow(10, -s.e), 8)}. Oba kominy są nieskończenie wysokie, ale lewy zwęża się dość szybko.`
  });

  add("Dwa progi", {
    ui: { p: sl("p we wzorze 1/xᵖ", 0.2, 3, 0.1, 0.5) },
    draw: s => { const p = s.p, g = x => pow(x, -p), z = p < 1, w = p > 1; return [ax([0, 5, 0, 4], { at: [24, 6, 390, 230], tk: 1 }, area(x => min(9, g(max(x, 1e-6))), 0.001, 1, z ? "s" : "a"), area(g, 1, 5, w ? "s" : "a"), fn(x => x > 0 ? 1 / x : NaN, { col: "r", w: 1.5, dash: true }), fn(x => x > 0 ? g(x) : NaN, { col: "i" }), ln(1, 0, 1, 4, "m", 1.5, true), pt(1, 1, "g", 7)), tx(530, 44, `p = ${f(p)}`, "i", { b: true, size: 23 }), tx(530, 92, "przy zerze", "m"), tx(530, 120, z ? `skończone: ${f(1 / (1 - p))}` : "nieskończone", z ? "s" : "a", { b: true, size: 19 }), tx(530, 168, "przy nieskończoności", "m"), tx(530, 196, w ? `skończone: ${f(1 / (p - 1))}` : "nieskończone", w ? "s" : "a", { b: true, size: 19 })]; },
    msg: s => s.p === 1 ? "p = 1 zawodzi w obu miejscach." : s.p < 1 ? "Małe p pomaga przy zerze, ale ogon jest za gruby." : "Duże p pomaga w nieskończoności, ale komin przy zerze jest za szeroki."
  });

  add("Ujemne pole dodatniej funkcji", {
    s: { e: 0.5 }, ui: { d: tog("Podziel w zerze") },
    draw: s => { const e = s.e, V = 1 / e - 1; return [ax([-1.3, 1.3, 0, 14], { at: [24, 8, 380, 226], tk: [0.5, 5] }, area(x => 1 / x / x, -1, s.d ? -e : -0.05, "a"), area(x => 1 / x / x, s.d ? e : 0.05, 1, "a"), fn(x => 1 / x / x, { col: "i", n: 800 }), s.d ? [ln(-e, 0, -e, 14, "g", 2, true), ln(e, 0, e, 14, "g", 2, true), drag(e, 0, x => { s.e = clamp(rnd(x, 0.01), 0.01, 0.9); }, "g", { step: 0.01, lab: "odstęp od zera" })] : ln(0, 0, 0, 14, "r", 1.5)), !s.d ? [tx(525, 60, "[−1/x] od −1 do 1", "i", { size: 18 }), tx(525, 96, "= −1 − 1 = −2", "a", { b: true, size: 23 }), tx(525, 146, "funkcja jest dodatnia,", "m", { size: 16 }), tx(525, 168, "a pole wyszło ujemne", "m", { size: 16 })] : [tx(525, 54, `od −1 do −${f(e)}: ${f(V)}`, "a", { b: true, size: 18 }), tx(525, 84, `od ${f(e)} do 1: ${f(V)}`, "a", { b: true, size: 18 }), tx(525, 134, `razem ${f(2 * V)}`, "a", { b: true, size: 25 }), tx(525, 176, e < 0.05 ? "rośnie bez końca" : "przeciągnij punkt do zera", "g", { b: true, size: 17 })]]; },
    msg: s => s.d ? "Każda część osobno ucieka do nieskończoności, więc ta całka nie istnieje." : "Wzór Newtona–Leibniza dał wynik bez sensu. Podziel przedział w miejscu, gdzie funkcja ucieka."
  });

  const OG = [["e⁻ˣ", x => exp(-x), "0,3679", 1], ["1/x²", x => 1 / x / x, "1", 1], ["1/x", x => 1 / x, "∞", 2], ["e^(−2x)", x => exp(-2 * x), "0,0677", 0]];
  add("Schowaj ogon pod znaną krzywą", {
    s: { k: -1 }, ui: { b: sl("koniec okna", 3, 12, 0.5, 4) },
    draw: s => { const G = x => exp(-x * x), o = OG[s.k]; return [ax([0, s.b, 0, 1.1], { at: [24, 6, 390, 230], tk: [s.b > 6 ? 2 : 1, 0.5] }, o && area(o[1], 1, s.b, o[3] === 1 ? "s" : "n", G, 0.3), area(G, 1, s.b, "a", () => 0, 0.5), o && fn(x => x > 0 ? o[1](x) : NaN, { col: o[3] === 1 ? "s" : "n" }), fn(G, { w: 4 }), ln(1, 0, 1, 1.1, "m", 1.5, true)), tx(530, 26, "e^(−x²), ogon od 1", "a", { b: true, size: 17 }), OG.map((q, i) => hit(q[0], () => { s.k = i; }, card(438 + 96 * (i % 2), 44 + 52 * floor(i / 2), 88, 42, null, q[0], { on: s.k === i, size: 17 }))), o && [tx(530, 176, o[3] ? "leży nad ogonem" : "leży za nisko", o[3] ? "s" : "a", { b: true, size: 17 }), o[3] > 0 && tx(530, 204, `jej pole od 1: ${o[2]}`, "i", { size: 17 }), tx(530, 234, o[3] === 1 ? "ogon jest skończony" : "nic nie wynika", o[3] === 1 ? "s" : "a", { b: true, size: 18 })]]; },
    msg: s => s.k < 0 ? "Wybierz krzywą, pod którą zmieści się bordowy ogon." : ["Dobre i proste ograniczenie: e⁻ˣ umiemy scałkować.", "Też wystarczy, choć jest mniej dokładne.", "Leży nad ogonem, ale samo ma pole nieskończone.", "Tuż za x = 1 ogon wystaje ponad tę krzywą, więc nie jest ograniczeniem."][s.k]
  });

  add("Słupki i krzywa", {
    ui: { p: sl("p", 0.5, 3, 0.1, 1), m: sl("przesuń słupki", 0, 1, 0.05, 0), n: sl("ile słupków", 5, 1000, 5, 10) },
    draw: s => { const p = s.p, g = x => pow(x, -p), n = s.n, S = sum(map(n, i => g(i + 1))), I = p === 1 ? log(n + 1) : (1 - pow(n + 1, 1 - p)) / (p - 1), N = 9; return [ax([0, 10, 0, 1.2], { at: [24, 6, 390, 226], tk: [1, 0.5] }, map(N, i => rc(i + 1 - s.m, 0, 1, g(i + 1), s.m === 1 ? "n" : s.m === 0 ? "a" : "m", s.m === 1 ? "n" : s.m === 0 ? "a" : "m", 0.3, 1.3)), fn(x => x > 0.6 ? g(x) : NaN, { col: "i", w: 3.5 })), tx(530, 48, `suma ${n} słupków`, "m"), tx(530, 76, f(S, 4), "a", { b: true, size: 23 }), tx(530, 116, `całka od 1 do ${n + 1}`, "m"), tx(530, 144, f(I, 4), "n", { b: true, size: 23 }), tx(530, 196, p > 1 ? "obie skończone" : "obie nieskończone", p > 1 ? "s" : "a", { b: true, size: 19 })]; },
    msg: s => s.m === 1 ? "Słupki od drugiego są pod krzywą: suma nie przekroczy pierwszego słupka plus całka." : s.m === 0 ? "Słupki wystają nad krzywą: suma jest większa od całki." : "Przesuń słupki do końca o jeden w lewo."
  });

  const QS = [["∫ dx / √|x − 2|, od 0 do 4", x => 0.8 / sqrt(abs(x - 2)), [0, 4], 2, true, "1/√t przy zerze", "zbieżna"], ["∫ dx / (x − 1), od 0 do 3", x => 0.8 / (x - 1), [0, 3], 1, true, "1/t przy zerze", "rozbieżna"], ["∫ dx / (x³ + 1), od 0 do ∞", x => 3 / (x ** 3 + 1), [0, 6], 6, false, "1/x³ w nieskończoności", "zbieżna"], ["∫ dx / √x, od 1 do ∞", x => 2 / sqrt(x), [1, 7], 7, false, "1/√x w nieskończoności", "rozbieżna"]];
  add("Trzy pytania", {
    s: { x: 3, d: -1, r: -1 }, ui: { k: seg("Całka", ["1", "2", "3", "4"]) },
    draw: s => { if (s.o !== s.k) { s.o = s.k; s.x = 0.5 * (QS[s.k][2][0] + QS[s.k][2][1]) + 0.5; s.d = s.r = -1; } const [t, g, [a, b], c, div, w, res] = QS[s.k], a1 = abs(s.x - c) < 0.11, a2 = s.d >= 0 && (s.d === 0) === div, ok3 = s.r >= 0 && ["zbieżna", "rozbieżna"][s.r] === res, YN = (y, q, key, L) => [tx(445, y, q, "i", { an: "start", b: true, size: 14.5 }), L.map((l, i) => hit(`${q} ${l}`, () => { s[key] = i; }, card(445 + 92 * i, y + 8, 84, 30, null, l, { on: s[key] === i, col: s[key] === i ? (key === "d" ? a2 : ok3) ? "s" : "a" : "i", size: 13.5 })))]; return [tx(215, 24, t, "i", { b: true, size: 18 }), ax([a, b, s.k === 1 ? -4 : 0, 4], { at: [20, 36, 390, 200], tk: [1, 0] }, fn(g, { col: "n", n: 900 }), a1 && a2 && div && ln(c, -4, c, 4, "g", 3, true), a1 && rc(c === b ? b - 0.6 : c - 0.25, -4, c === b ? 0.6 : 0.5, 8, "g", null, 0.25, 0), drag(s.x, 0, u => { s.x = clamp(rnd(u, 0.1), a, b); }, a1 ? "s" : "g", { step: 0.1, lab: "miejsce kłopotu" })), tx(445, 34, "1. Gdzie jest kłopot?", "i", { an: "start", b: true, size: 14.5 }), tx(445, 56, a1 ? c === b ? "w nieskończoności" : `w x = ${f(c)}` : "przesuń punkt", a1 ? "s" : "g", { an: "start", b: true }), a1 && YN(90, "2. Podzielić przedział?", "d", ["tak", "nie"]), a1 && a2 && YN(160, "3. Porównaj i rozstrzygnij", "r", ["zbieżna", "rozbieżna"]), a1 && a2 && tx(445, 226, `wzór: ${w}`, "m", { an: "start", size: 13.5 })]; },
    msg: s => s.r >= 0 && ["zbieżna", "rozbieżna"][s.r] === QS[s.k][6] ? "Rozstrzygnięte bez liczenia całki. Weź następną." : "Przeciągnij punkt po osi do miejsca, w którym całka jest niewłaściwa. Prawy brzeg oznacza nieskończoność, gdy przedział jej sięga."
  });
})();
