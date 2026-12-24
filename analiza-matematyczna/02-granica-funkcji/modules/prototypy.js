// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, map, ln, pt, tx, poly, pl, rc, fn, par, ax, tb, card, drag, hit, sl, seg,
    tog, btn, steps } = lcProto;
  const { sin, cos, tan, atan, log, sqrt, abs, floor, ceil, PI, min, max, pow } = Math;

  const st = (x, y0, y1) => ln(x, y0, x, y1, "g", 2, true);

  add("Dziura w wykresie", {
    s: { x: 2 }, ui: { b: btn("Połowa drogi do zera", s => { s.x = s.x / 2; }), m: btn("Druga strona", s => { s.x = -s.x; }), r: btn("Wróć", s => { s.x = 2; }) },
    draw: s => { const g = x => x ? sin(x) / x : NaN, z = max(abs(s.x) * 1.6, 0.02) < 1 ? max(abs(s.x) * 5, 0.05) : 9, R = [1, 0.5, 0.25, 0.125].map(k => s.x * k); return [ax([-9, 9, -0.4, 1.25], { at: [12, 8, 400, 236], tk: [3, 0.5] }, fn(g), ln(s.x, 0, s.x, g(s.x), "n", 1.5, true), pt(0, 1, "g", 8, true), drag(s.x, g(s.x), x => { const v = clamp(rnd(x, 0.1), -8.5, 8.5); s.x = v || 0.1; }, "n", { step: 0.1, lab: "x" })), tb(430, 26, [["x", "sin x / x"], ...R.map(x => [f(x, 5), f(g(x), 7)]), ["0", "?"]], { cw: [85, 115], rh: 34, size: 16, hl: [1] })]; },
    msg: s => abs(s.x) < 0.05 ? "Wartości zbliżają się do 1, choć w samym zerze wzór nic nie daje." : "Przeciągnij punkt albo skracaj drogę do zera o połowę, z obu stron."
  });

  add("Skąd jedynka", {
    ui: { x: sl("kąt x", 0.05, 1.1, 0.05, 0.75), k: seg("Pole", ["mały trójkąt", "wycinek", "duży trójkąt", "wszystkie"], 3) },
    draw: s => { const x = s.x, a = map(25, i => [cos(x * i / 24), sin(x * i / 24)]), on = i => s.k === 3 || s.k === i, T = tan(x); return [ax([-0.1, 1.7, -0.1, max(1.15, min(2, T + 0.1))], { at: [12, 6, 370, 248], eq: true }, on(2) && poly([[0, 0], [1, 0], [1, T]], "n", { op: 0.25 }), par(t => cos(t), t => sin(t), { b: PI / 2, col: "i", w: 2 }), on(1) && poly([[0, 0], ...a], "g", { op: 0.45 }), on(0) && poly([[0, 0], [1, 0], [cos(x), sin(x)]], "a", { op: 0.45 })), [["mały trójkąt: sin x / 2", sin(x) / 2, "a"], ["wycinek: x / 2", x / 2, "g"], ["duży trójkąt: tg x / 2", T / 2, "n"]].map(([t, v, c], i) => [tx(400, 44 + 32 * i, t, c, { an: "start", b: true, size: 16 }), tx(630, 44 + 32 * i, f(v, 4), c, { an: "end", size: 16 })]), tx(515, 160, "cos x < sin x / x < 1", "i", { size: 18 }), tx(515, 196, `${f(cos(x), 4)} < ${f(sin(x) / x, 4)} < 1`, "a", { b: true, size: 19 })]; },
    msg: s => s.x < 0.15 ? "Trzy pola są już prawie równe, a iloraz jest ściśnięty między liczbami bliskimi 1." : "Zmniejszaj kąt i patrz, jak trzy pola zbliżają się do siebie."
  });

  add("Dwa pasy", {
    ui: { e: sl("ε (podany)", 0.1, 1.5, 0.1, 0.6), d: sl("δ (szukany)", 0.02, 1, 0.02, 0.6) },
    draw: s => { const g = x => 0.5 * x * x + 1, bad = x => abs(g(x) - 3) >= s.e, ok = !bad(2 + s.d - 1e-9) && !bad(2 - s.d + 1e-9), R = sqrt(2 * (2 + s.e)), L = sqrt(max(0, 2 * (2 - s.e))); s.ok = ok; return [ax([0, 4, 0, 6], { at: [30, 6, 400, 230], tk: 1 }, rc(0, 3 - s.e, 4, 2 * s.e, "g", "g", 0.2, 1.5), rc(2 - s.d, 0, 2 * s.d, 6, "n", "n", 0.18, 1.5), fn(g, { col: "r" }), fn(g, { a: 2 - s.d, b: 2 + s.d, col: "a", w: 4 }), fn(g, { a: max(2 - s.d, L), b: min(2 + s.d, R), col: "s", w: 5 }), pt(2, 3, "i", 6)), tx(540, 80, ok ? "mieści się" : "wystaje", ok ? "s" : "a", { b: true, size: 24 }), tx(540, 112, `ε = ${f(s.e)}`, "g", { size: 18 }), tx(540, 138, `δ = ${f(s.d)}`, "n", { size: 18 }), ok && tx(540, 176, "teraz zwęź złoty pas", "m")]; },
    msg: s => s.ok ? "Dla tego ε jest dobre δ. Granica istnieje, gdy odpowiedź znajdzie się dla każdego ε." : "Zwężaj niebieski pas, aż wykres nad nim zmieści się w złotym."
  });

  add("Różne drogi do zera", {
    ui: { k: seg("Droga", ["x = 1/(π/2 + 2kπ)", "x = 1/(kπ)", "x = 1/(3π/2 + 2kπ)"]), n: sl("kroków", 1, 12, 1, 3) },
    draw: s => { const X = map(s.n, k => 1 / [PI / 2 + 2 * PI * k, PI * (k + 1), 1.5 * PI + 2 * PI * k][s.k]), c = "asn"[s.k], v = [1, 0, -1][s.k]; return [ax([-0.02, 0.66, -1.25, 1.25], { at: [20, 8, 450, 236], tk: [0.1, 1] }, pl(map(3000, i => { const u = 1.5 + i * 0.03; return [1 / u, sin(u)]; }), "r", 1.4), ln(0, v, 1, v, c, 1.5, true), X.map((x, i) => pt(x, v, c, i === s.n - 1 ? 8 : 5))), tx(550, 90, `x = ${f(X[s.n - 1], 4)}`, "i", { size: 18 }), tx(550, 128, `sin(1/x) = ${v < 0 ? "−1" : v}`, c, { b: true, size: 20 })]; },
    msg: () => "Każda droga dochodzi do zera, a wartości na niej mają inną granicę. Dwie takie drogi wystarczą, żeby granicy nie było."
  });

  add("Koszt jednej ulotki", {
    ui: { n: sl("rząd wielkości nakładu", 1, 5, 0.05, 2) },
    draw: s => { const n = Math.round(pow(10, s.n)), c = 0.2 + 300 / n, W = max(500, 1.3 * n), H = n < 60 ? 32 : 6; return [ax([0, W, 0, H], { at: [44, 4, 390, 230], tk: [0, H > 6 ? 10 : 1], ti: "zł za sztukę w zależności od nakładu" }, fn(x => 0.2 + 300 / x, { a: 5 }), ln(0, 0.2, W, 0.2, "g", 2, true), ln(n, 0, n, c, "n", 1.5, true), pt(n, c, "n", 8)), tx(540, 60, `${n.toLocaleString("pl-PL")} sztuk`, "i", { b: true, size: 20 }), tx(540, 100, `${f(c, 4)} zł`, "a", { b: true, size: 25 }), tx(540, 140, `projekt: ${f(300 / n, 4)} zł`, "n"), tx(540, 166, "druk: 0,2 zł", "g")]; },
    msg: s => s.n < 1.8 ? "Mały nakład: 300 zł za projekt dzieli się na garstkę ulotek i koszt ucieka w górę." : s.n > 3.7 ? "Koszt projektu na sztukę prawie zniknął, zostaje sam druk." : "Przesuwaj nakład od kilkunastu sztuk do stu tysięcy."
  });

  const AS = [["pionowa z jednej strony", "lim x→0⁺ = −∞"], ["pionowa z obu stron", "lim x→0± = ±∞"], ["pozioma", "lim x→±∞ = ±1,6"], ["ukośna", "f(x) − 0,7x → 0"]], AO = [2, 3, 0, 1];
  add("Zachowania przy krańcach", {
    s: { q: 0, m: [-1, -1, -1, -1] },
    draw: s => { const W = k => [() => [fn(x => log(x), { a: 0.01 }), s.sh.has(0) && st(0, -3, 3)], () => [fn(x => 0.5 / x), s.sh.has(1) && st(0, -3, 3)], () => [fn(x => 1.6 * atan(2 * x) / 1.57), s.sh.has(2) && [ln(-3, 1.6, 3, 1.6, "g", 2, true), ln(-3, -1.6, 3, -1.6, "g", 2, true)]], () => [fn(x => 0.7 * x + 0.3 / x), s.sh.has(3) && ln(-3, -2.1, 3, 2.1, "g", 2, true)]][k](); s.sh = new Set(AO.filter((k, i) => s.m[k] === i));
      return [AS.map(([t, u], i) => hit(t, () => { s.q = i; }, card(12 + 157 * i, 4, 146, 56, null, [t, u], { on: s.q === i, size: 12.5 }))), AO.map((k, i) => { const x = 12 + 157 * i; return hit(`wykres ${i + 1}`, () => { s.m[s.q] = i; }, rc(x, 98, 146, 156, "w", "r", 1, 1.5, 6), ax([-3, 3, -3, 3], { at: [x + 8, 104, 130, 144] }, W(k))); }), s.m.map((v, i) => v >= 0 && ln(85 + 157 * i, 61, 85 + 157 * v, 97, AO[v] === i ? "s" : "a", 4, AO[v] !== i))]; },
    msg: s => { const v = s.m[s.q]; return v < 0 ? "Zaznacz opis granicy, a potem wykres, który do niego pasuje." : AO[v] === s.q ? "Zgadza się: złota kreska to rysunek tej granicy." : "Jeszcze nie. Gdzie dokładnie wykres zbliża się do prostej?"; }
  });

  add("Cztery rodzaje granic", {
    s: { k: 0 }, ui: { t: sl("jak blisko", 0, 1, 0.02, 0.4) },
    draw: s => { const u = s.t, K = [["x → 2, wartości → 1,8", x => 0.4 * x + 1, 2 - 1.9 * (1 - u) - 0.01], ["x → ∞, wartości → 2,5", x => 2.5 - 2 / (x + 0.4), 0.2 + 3.7 * u], ["x → 2, wartości → ∞", x => 0.35 / abs(x - 2), 2 - 1.9 * (1 - u) - 0.08], ["x → ∞, wartości → ∞", x => 0.25 * x * x, 0.2 + 3.7 * u]]; return K.map(([t, g, x], i) => { const X = i % 2 ? 326 : 12, Y = i > 1 ? 134 : 4, v = g(x); return hit(t, () => { s.k = i; }, rc(X, Y, 302, 122, s.k === i ? "g" : "w", s.k === i ? "g" : "r", s.k === i ? 0.12 : 1, 1.5, 6), tx(X + 151, Y + 20, t, "i", { b: true }), ax([0, 4, 0, 4], { at: [X + 14, Y + 28, 274, 84] }, i === 0 && [ln(0, 1.8, 4, 1.8, "g", 1.5, true), pt(2, 1.8, "g", 6, true)], i === 1 && ln(0, 2.5, 4, 2.5, "g", 1.5, true), i === 2 && st(2, 0, 4), fn(g, { col: "n", w: 2.5 }), ln(x, 0, x, v, "a", 1.5, true), pt(x, min(v, 3.95), "a", 6))); }); },
    msg: s => ["Blisko liczby na obu osiach: ε i δ.", "„Blisko” na osi x znaczy: dalej niż pewna liczba A. Wartości mieszczą się w pasie ε.", "x jest blisko liczby, a wartości przekraczają każdy próg.", "I x, i wartości przekraczają każdy próg."][s.k]
  });

  add("Oddal wykres", {
    ui: { k: seg("Funkcja", ["(x² + 1) / x", "(x³ + 2x) / (x² + 1)", "x + sin x"]), L: sl("oddalenie", 0.3, 2.5, 0.05, 0.5), a: tog("Pokaż prostą") },
    draw: s => { const G = [x => x + 1 / x, x => (x * x * x + 2 * x) / (x * x + 1), x => x + sin(x)][s.k], L = pow(10, s.L), d = max(...map(63, i => abs(G(L + i / 10) - L - i / 10))); return [ax([-L, L, -L, L], { at: [30, 6, 400, 248], tk: [rnd(L / 2, L > 20 ? 10 : 1) || 1, rnd(L / 2, L > 20 ? 10 : 1) || 1] }, s.a && ln(-L, -L, L, L, "g", 2, true), fn(G, { n: 1200 })), tx(535, 90, `okno od −${f(L, 0)} do ${f(L, 0)}`, "i", { size: 17 }), tx(535, 130, "różnica na brzegu i dalej:", "m"), tx(535, 158, f(d, 3), d < 0.05 ? "s" : "a", { b: true, size: 24 })]; },
    msg: s => s.k === 2 ? "Z daleka też wygląda jak prosta, ale różnica nie gaśnie: wykres stale faluje, więc to nie jest asymptota." : "Oddalaj okno. Różnica między wykresem a prostą y = x dąży do zera."
  });

  add("Parking", {
    ui: { t: sl("czas postoju, godz.", 0.05, 4, 0.05, 0.8), b: seg("Minuta", ["wcześniej", "równo", "później"], 1) },
    draw: s => { const t = s.t + (s.b - 1) / 60, h = max(1, ceil(t - 1e-9)), c = 3 * h, m = Math.round(t * 60); return [rc(40, 14, 120, 150, "i", "i", 0.85, 2, 10), rc(52, 30, 96, 46, "s", null, 0.6, 0), tx(100, 62, `${c} zł`, "w", { b: true, size: 25 }), tx(100, 132, "P", "w", { b: true, size: 42 }), rc(90, 164, 20, 70, "i", "i", 0.85), tx(100, 254, `${floor(m / 60)} h ${m % 60} min`, "a", { b: true, size: 18 }), ax([0, 4.3, 0, 16], { at: [230, 8, 390, 228], tk: [1, 3], xl: "godziny", yl: "zł" }, map(5, k => [ln(k, 3 * k + 3, k + 1, 3 * k + 3, "a", 4), pt(k, 3 * k + 3, "a", 6, true), pt(k + 1, 3 * k + 3, "a", 6), k > 0 && ln(k, 3 * k, k, 3 * k + 3, "r", 1.5, true)]), ln(t, 0, t, c, "n", 2, true), pt(t, c, "n", 8))]; },
    msg: () => "Ustaw równą godzinę i porównaj minutę wcześniej z minutą później: czas zmienia się prawie wcale, opłata o 3 zł."
  });

  add("Jak pęka wykres", {
    s: { k: 0, y: [-1.5, 0, 0, 0] },
    draw: s => { const D = [["dziura", [fn(x => 0.5 * x + 0.5), pt(0, 0.5, "g", 7, true)]], ["skok", [fn(x => 0.4 * x - 0.8, { b: 0 }), fn(x => 0.4 * x + 0.9, { a: 0 }), pt(0, -0.8, "a", 5, true), pt(0, 0.9, "a", 5, true)]], ["ucieczka", [fn(x => 0.25 / x / x - 0.5)]], ["drgania", [pl(map(2400, i => { const u = 1 + i * 0.03; return [2 / u, 1.3 * sin(u)]; }), "a", 1.4), pl(map(2400, i => { const u = 1 + i * 0.03; return [-2 / u, -1.3 * sin(u)]; }), "a", 1.4)]]]; s.ok = s.k === 0 && abs(s.y[0] - 0.5) < 0.06;
      return [D.map(([t, g], i) => hit(t, () => { s.k = i; }, rc(12, 4 + 63 * i, 170, 58, s.k === i ? "g" : "w", s.k === i ? "g" : "r", 0.2, 1.5, 6), ax([-2, 2, -2, 2], { at: [20, 8 + 63 * i, 70, 50], axes: false }, g), tx(136, 38 + 63 * i, t, "i", { size: 14 }))), ax([-2, 2, -2, 2], { at: [205, 8, 300, 240], tk: 1 }, D[s.k][1], drag(0, s.y[s.k], (x, y) => { s.y[s.k] = clamp(rnd(y, 0.1), -1.9, 1.9); }, s.ok ? "s" : "n", { step: 0.1, lab: "wartość w zerze" })), tx(572, 100, s.ok ? "sklejone" : "pęknięte", s.ok ? "s" : "a", { b: true, size: 20 }), tx(572, 130, `f(0) = ${f(s.y[s.k])}`, "n", { size: 16 })]; },
    msg: s => s.k === 0 ? s.ok ? "Dziurę naprawia jeden punkt, bo granica istnieje i jest liczbą." : "Przeciągnij punkt w zerze tak, żeby skleił wykres." : ["", "Punkt może pasować tylko do jednej strony: granice jednostronne są różne.", "Żaden punkt nie dogoni nieskończoności.", "Wykres przy zerze stale przebiega od −1,3 do 1,3, więc żadna wartość nie pasuje."][s.k]
  });

  add("Sklej dwa kawałki", {
    ui: { x: sl("miejsce sklejenia", -1, 2, 0.25, 1), a: sl("a", -1, 6, 0.25, 3.5) },
    draw: s => { const L = s.x * s.x, P = s.a - s.x / 2, ok = abs(L - P) < 0.01, c = v => ok ? "s" : v; s.ok = ok; return [ax([-2, 3, -1, 6], { at: [30, 6, 390, 248], tk: 1 }, fn(x => x * x, { b: s.x, col: "n" }), fn(x => s.a - x / 2, { a: s.x, col: "a" }), !ok && ln(s.x, L, s.x, P, "g", 3, true), pt(s.x, P, c("a"), 7, !ok), pt(s.x, L, c("n"), 7)), tx(530, 50, `x² dla x ≤ ${f(s.x)}`, "n", { size: 18 }), tx(530, 78, `a − x/2 dla x > ${f(s.x)}`, "a", { size: 18 }), tx(530, 126, `z lewej: ${f(L)}`, "n", { b: true, size: 18 }), tx(530, 152, `z prawej: ${f(P)}`, "a", { b: true, size: 18 }), tx(530, 204, ok ? "ciągła" : `skok ${f(abs(P - L))}`, c("g"), { b: true, size: 22 })]; },
    msg: s => s.ok ? "Granice z obu stron i wartość w punkcie są równe. Teraz przesuń miejsce sklejenia." : "Zmieniaj a, aż kawałki się zejdą. Potem spróbuj wyliczyć a bez suwaka."
  });

  add("Brakujący zapis temperatury", {
    s: { p: [[7.5, -1.5], [11, 1], [14.5, 4]] }, ui: { j: tog("Oderwij rękę") },
    draw: s => { const P = [[4, -4], ...s.p, [18, 7]], cut = s.j ? 2 : -1, zer = []; for (let i = 0; i < 4; i++) { const [a, b] = P[i], [c, d] = P[i + 1]; if (i !== cut && b * d < 0) zer.push(a + (c - a) * b / (b - d)); else if (i !== cut && d === 0) zer.push(c); } s.z = zer.length; return [ax([0, 24, -6, 10], { at: [30, 6, 590, 220], tk: [4, 2], xl: "godzina", yl: "°C" }, rc(4, -6, 14, 16, "r", null, 0.25, 0), ln(0, 0, 24, 0, "g", 3), map(4, i => i !== cut && ln(...P[i], ...P[i + 1], "n", 3)), zer.map(x => pt(x, 0, "g", 8)), pt(4, -4, "a", 8), pt(18, 7, "a", 8), s.p.map((p, i) => drag(...p, (x, y) => { s.p[i] = [clamp(rnd(x, 0.5), P[i][0] + 0.5, P[i + 2][0] - 0.5), clamp(rnd(y, 0.5), -5.5, 9.5)]; }, "n", { step: 0.5, lab: `punkt ${i + 1}` }))), tx(330, 252, s.z ? `0 °C pojawia się tyle razy: ${s.z}` : "zera nie ma", s.z ? "g" : "a", { b: true, size: 18 })]; },
    msg: s => s.j ? s.z ? "Wykres jest przerwany, ale zero jeszcze jest. Ustaw punkty przed przerwą poniżej zera, a za nią powyżej." : "Z przerwą da się przeskoczyć zero. Temperatura tak nie skacze." : "Przeciągaj punkty i spróbuj ominąć zero bez odrywania ręki."
  });

  const BG = x => 0.35 * x * x - 2;
  add("Połowienie przedziału", {
    s: { h: [[0, 4]], w: 0 }, ui: { r: btn("Od nowa", s => { s.h = [[0, 4]]; s.w = 0; }) },
    draw: s => { const [a, b] = s.h[s.h.length - 1], m = (a + b) / 2, d = b - a, X = x => 20 + 150 * x, pick = l => () => { const good = l ? BG(a) * BG(m) < 0 : BG(m) * BG(b) < 0; s.w = good ? 0 : 1; if (good && s.h.length < 18) s.h = [...s.h, l ? [a, m] : [m, b]]; }, H = s.h.slice(-4);
      return [ax([0, 4, -2.6, 4], { at: [20, 4, 600, 120], tk: [1, 0] }, rc(a, -2.6, d, 6.6, "n", "n", 0.15, 1), fn(BG), pt(a, BG(a), "n", 5), pt(b, BG(b), "n", 5), pt(m, BG(m), "g", 6)), H.map(([p, q], i) => [ln(X(p), 136 + 13 * i, max(X(q), X(p) + 2), 136 + 13 * i, i === H.length - 1 ? "a" : "n", 6)]),
        hit("lewa połowa", pick(true), card(20, 196, 190, 56, null, [`${f(a, 5)} do ${f(m, 5)}`, `znaki: ${BG(a) < 0 ? "−" : "+"} i ${BG(m) < 0 ? "−" : "+"}`])), hit("prawa połowa", pick(false), card(225, 196, 190, 56, null, [`${f(m, 5)} do ${f(b, 5)}`, `znaki: ${BG(m) < 0 ? "−" : "+"} i ${BG(b) < 0 ? "−" : "+"}`])), tx(530, 216, `kroków: ${s.h.length - 1}`, "i", { size: 17 }), tx(530, 244, `niepewność ${f(d, 5)}`, "a", { b: true, size: 17 })]; },
    msg: s => s.w ? "W tej połowie znak się nie zmienia, więc zera można nie znaleźć." : s.h.length > 10 ? "Dziesięć kroków zmniejsza niepewność około tysiąca razy." : "Wybierz połowę, na której końcach są różne znaki."
  });

  add("Połowienie, które zawodzi", {
    ui: { k: seg("Funkcja", ["1/x", "x²"]), n: steps(9) },
    draw: s => { const g = s.k ? x => x * x : x => 0.6 / x; let a = -1.5, b = s.k ? 1.4 : 1.8, stop = false; for (let i = 0; i < s.n && !stop; i++) { const m = (a + b) / 2; if (g(a) * g(m) < 0) b = m; else if (g(m) * g(b) < 0) a = m; else stop = true; } stop = stop || s.k === 1; s.stop = stop; return [ax([-2, 2, -4, 4], { at: [30, 6, 400, 248], tk: [1, 2] }, rc(a, -4, max(b - a, 0.015), 8, "n", "n", 0.2, 1.2), fn(g), s.k && pt(0, 0, "g", 8), pt(a, g(a), "n", 6), pt(b, g(b), "n", 6)), tx(535, 60, `od ${f(a, 4)}`, "n", { size: 17 }), tx(535, 84, `do ${f(b, 4)}`, "n", { size: 17 }), tx(535, 124, `znaki: ${g(a) < 0 ? "−" : "+"} i ${g(b) < 0 ? "−" : "+"}`, "i", { b: true, size: 18 }), tx(535, 172, s.k ? "metoda nie rusza" : `wartość: ${f(g(b), 1)}`, "a", { b: true, size: 18 })]; },
    msg: s => s.k ? "Zero jest w środku, ale na końcach są te same znaki, więc metoda go nie widzi." : s.n > 5 ? "Przedział zbiega do zera, a tam nie ma miejsca zerowego, tylko przerwa. Wartości uciekają." : "Znak się zmienia, więc metoda działa dalej. Wykonuj kolejne kroki."
  });

  add("Gdzie znika maksimum", {
    s: { x: [1, 1, 1] }, ui: { k: seg("Wykres", ["przedział otwarty", "skok", "bez końca"]), z: tog("Napraw założenie") },
    draw: s => { const k = s.k, z = s.z, W = k === 2 ? (z ? 4.2 : 40) : 4.2, dom = [[0.5, 3.5], [0.3, 3.8], [0, z ? 4 : 40]][k], g = [x => 0.9 * x, x => x < 3 || (z && x === 3) ? 1.1 * x : z ? 3.3 - 2 * (x - 3) : 1 - 0.2 * (x - 3), x => 3.3 - 3 / (x + 1)][k], open = k === 0 && !z, x = clamp(s.x[k], dom[0] + (open ? 0.01 : 0), dom[1] - (open ? 0.01 : 0)), M = [3.15, 3.3, z ? 2.7 : 3.3][k], v = g(x), hitM = z && abs(v - M) < 1e-9; s.hm = hitM;
      return [ax([0, W, 0, 4], { at: [30, 8, 420, 228], tk: [k === 2 && !z ? 10 : 1, 1] }, ln(0, M, W, M, "g", 1.5, true), k === 1 ? [fn(g, { a: 0.3, b: 2.9999 }), fn(g, { a: 3.0001, b: 3.8 }), pt(3, z ? 3.3 : 1, "a", 5), !z && pt(3, 3.3, "a", 6, true)] : fn(g, { a: dom[0], b: dom[1] }), k === 0 && [pt(0.5, 0.45, "a", 6, !z), pt(3.5, 3.15, "a", 6, !z)], k === 2 && z && pt(4, 2.7, "a", 6), drag(x, v, q => { const r = rnd(q, k === 2 && !z ? 0.5 : 0.01); s.x[k] = k === 1 && abs(r - 3) < 0.03 ? 3 : clamp(r, ...dom); }, "n", { step: 0.05, lab: "miejsce" })), tx(545, 90, `f(x) = ${f(v, 4)}`, "n", { b: true, size: 19 }), tx(545, 124, `do złotej: ${f(M - v, 4)}`, "g", { size: 17 }), tx(545, 172, hitM ? "to maksimum" : "można wyżej", hitM ? "s" : "a", { b: true, size: 19 })]; },
    msg: s => s.z ? s.hm ? "Funkcja ciągła na przedziale domkniętym osiąga największą wartość." : "Założenia są naprawione. Znajdź najwyższy punkt." : ["Brzeg nie należy do przedziału: zawsze można podejść bliżej.", "Tuż przed skokiem jest coraz wyżej, a w samym punkcie wartość spada.", "Im dalej, tym wyżej, i nigdy nie ma końca."][s.k]
  });

  const GW = [["ciągła na [a, b], zmienia znak", "ma miejsce zerowe", "1/x przeskakuje zero"], ["ciągła na [a, b]", "ma maksimum i minimum", "1/x na (0, 1] rośnie bez końca"], ["ciągła na [a, b]", "przyjmuje wartości pośrednie", "opłata parkingowa: nigdy 4 zł"]];
  add("Co gwarantuje ciągłość", {
    s: { k: 0 }, ui: { z: seg("Funkcja", ["ciągła", "bez założenia"]) },
    draw: s => [GW.map(([a, b], i) => hit(b, () => { s.k = i; }, card(12, 8 + 82 * i, 270, 72, b, [a], { on: s.k === i }))),
      ax([0, 4, -2.4, 4], { at: [310, 10, 310, 190] }, s.k === 0 && (s.z ? [fn(x => 1.2 / (x - 2)), pt(0.6, -0.857, "n", 6), pt(3.4, 0.857, "n", 6)] : [fn(x => 0.3 * x * x - 1.5, { a: 0.4, b: 3.7 }), pt(0.4, -1.45, "n", 6), pt(3.7, 2.6, "n", 6), pt(sqrt(5), 0, "g", 8)]),
        s.k === 1 && (s.z ? [fn(x => 0.8 / x, { a: 0.05, b: 3.6 }), pt(0, 3.9, "g", 6, true)] : [fn(x => 1 + 1.6 * sin(1.7 * x), { a: 0.4, b: 3.7 }), pt(PI / 3.4, 2.6, "g", 8), pt(3 * PI / 3.4, -0.6, "g", 8)]),
        s.k === 2 && [ln(0, 1.5, 4, 1.5, "g", 2, true), s.z ? map(3, i => [ln(i * 1.3, i, i * 1.3 + 1.3, i, "a", 4), pt(i * 1.3 + 1.3, i, "a", 5), pt(i * 1.3, i, "a", 5, true)]) : [fn(x => 0.8 * x, { a: 0.3, b: 3.7 }), pt(1.875, 1.5, "g", 8)]]), tx(465, 236, s.z ? GW[s.k][2] : GW[s.k][1], s.z ? "a" : "s", { b: true, size: 17 })],
    msg: s => s.z ? "Bez założenia twierdzenie nic nie obiecuje." : "Wybierz gwarancję, a potem odbierz funkcji ciągłość albo domknięty przedział."
  });
})();
