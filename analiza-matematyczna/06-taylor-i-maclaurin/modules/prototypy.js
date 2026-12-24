// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, lin, map, sum, ln, ar, pt, tx, pl, circ, rc, fn, par, area, ax, tb, card,
    drag, hit, sl, num, seg, tog, btn, steps } = lcProto;
  const { sin, cos, atan2, exp, log, sqrt, abs, PI, E, min, max, pow } = Math;

  const fac = n => n < 2 ? 1 : n * fac(n - 1), SU = "⁰¹²³⁴⁵⁶⁷⁸⁹", up = n => String(n).replace(/\d/g, d => SU[d]);
  // Wielomian Taylora funkcji sin o środku c, stopnia n.
  const sinT = (c, n) => x => sum(map(n + 1, k => sin(c + k * PI / 2) * pow(x - c, k) / fac(k)));

  add("Styczna zamiast pierwiastka", {
    s: { x: 5 }, ui: { c: seg("Punkt styczności", ["1", "4", "9"], 1) },
    draw: s => { const c = [1, 4, 9][s.c], r = sqrt(c), T = x => r + (x - c) / 2 / r, x = s.x, e = T(x) - sqrt(x); s.e = e; return [ax([0, 16.5, 0, 5], { at: [30, 8, 390, 230], tk: [2, 1] }, fn(sqrt, { col: "i" }), fn(T), pt(c, r, "g", 7), ln(x, sqrt(x), x, T(x), "g", 6), drag(x, sqrt(x), u => { s.x = clamp(rnd(u, 0.1), 0, 16); }, "n", { step: 0.1, lab: "x" })), tx(530, 50, `x = ${f(x)}`, "i", { b: true, size: 19 }), tx(530, 92, `√x = ${f(sqrt(x), 5)}`, "i", { size: 18 }), tx(530, 122, `styczna: ${f(T(x), 5)}`, "a", { b: true, size: 18 }), tx(530, 172, `błąd ${f(e, 5)}`, "g", { b: true, size: 21 })]; },
    msg: s => s.e < 0.001 ? "Tuż przy punkcie styczna myli się o mniej niż tysięczną." : "Odsuwaj x od punktu styczności: dwa razy dalej to mniej więcej cztery razy większy błąd."
  });

  add("Wahadło", {
    s: { a: 0.45 }, ui: { u: btn("Porównaj okres ze wzorem", s => { s.t = s.t ? 0 : 1; }) },
    draw: s => { const a = s.a, P = [140 + 170 * sin(a), 22 + 170 * cos(a)], T = 1 + a * a / 16 + 11 * a ** 4 / 3072 + 173 * a ** 6 / 737280; return [ln(60, 22, 220, 22, "m", 5), ln(140, 22, 140, 200, "m", 1.5, true), par(t => 140 + 170 * sin(t), t => 22 + 170 * cos(t), { a: -abs(a), b: abs(a), col: "r", w: 2 }), par(t => 140 + 60 * sin(t), t => 22 + 60 * cos(t), { a: 0, b: a, col: "g" }), ln(140, 22, ...P, "i", 3), circ(...P, 15, "a", "a", 0.6), drag(...P, (x, y) => { s.a = clamp(rnd(atan2(x - 140, max(1, y - 22)), 0.02), 0.02, 1.4); }, "a", { step: 6, lab: "ciężarek" }), ax([0, 1.6, 0, 1.7], { at: [340, 8, 285, 160], tk: 0.5, xl: "wychylenie" }, fn(sin), fn(x => x, { col: "n" }), ln(a, sin(a), a, a, "g", 6)), tx(480, 206, `${f(a * 180 / PI, 0)}°: x = ${f(a)}, sin x = ${f(sin(a), 4)}`, "i", { size: 17 }), tx(480, 238, s.t ? `prawdziwy okres dłuższy o ${f(100 * (T - 1), 1)}%` : `różnica ${f(100 * (a / sin(a) - 1), 1)}%`, "g", { b: true, size: 18 })]; },
    msg: s => s.a < 0.3 ? "Dla małych wychyleń sin x ≈ x i prosty wzór na okres wystarcza." : "Wychyl wahadło mocniej, przeciągając ciężarek, i patrz na złotą różnicę."
  });

  add("Dołóż wygięcie", {
    ui: { k: seg("Funkcja", ["eˣ", "cos x", "ln(1 + x)"]), c: sl("współczynnik przy x²", -1.5, 1.5, 0.1, 0), z: tog("Powiększ") },
    draw: s => { const [g, a, b, best] = [[exp, 1, 1, 0.5], [cos, 1, 0, -0.5], [x => x > -1 ? log(1 + x) : NaN, 0, 1, -0.5]][s.k], P = x => a + b * x + s.c * x * x, L = s.z ? 0.5 : 2, W = lin(-0.5, 0.5, 41), e = max(...W.map(x => abs(P(x) - g(x)))), ok = abs(s.c - best) < 0.01; s.ok = ok; return [ax([-L, L, a - 1.3 * L, a + 1.3 * L], { at: [24, 6, 400, 232], tk: L / 2 }, fn(g, { col: "i", w: 5 }), fn(x => a + b * x, { col: "n", w: 1.5, dash: true }), fn(P, { col: ok ? "s" : "a", w: 3 }), pt(0, a, "g", 7)), tx(535, 70, `${a ? "1" : ""}${b ? a ? " + x" : "x" : ""} ${s.c < 0 ? "−" : "+"} ${f(abs(s.c))}x²`, ok ? "s" : "a", { b: true, size: 22 }), tx(535, 116, "największy błąd", "m"), tx(535, 138, "dla |x| ≤ 0,5", "m"), tx(535, 172, f(e, 4), ok ? "s" : "g", { b: true, size: 24 }), ok && tx(535, 212, `f ″(0) / 2 = ${f(best)}`, "s", { b: true, size: 17 })]; },
    msg: s => s.ok ? "Ta parabola ma w zerze tę samą wartość, nachylenie i wygięcie." : "Dobierz współczynnik, żeby parabola przylgnęła do czarnego wykresu."
  });

  add("Kolejne stopnie", {
    s: { c: 0 }, ui: { n: num("stopień", 0, 15, 1, 1) },
    draw: s => { const P = sinT(s.c, s.n); let r = 0; while (r < 12 && abs(P(s.c + r) - sin(s.c + r)) < 0.1 && abs(P(s.c - r) - sin(s.c - r)) < 0.1) r += 0.05; return [ax([-9.5, 9.5, -2.2, 2.2], { at: [20, 6, 600, 206], tk: [2, 1] }, rc(s.c - r, -2.2, 2 * r, 4.4, "s", null, 0.15, 0), fn(sin, { col: "i", w: 4 }), fn(P, { n: 900 }), drag(s.c, sin(s.c), x => { s.c = clamp(rnd(x, 0.1), -6, 6); }, "g", { step: 0.1, lab: "środek" })), tx(320, 246, `stopień ${s.n}: błąd poniżej 0,1 w odległości do ${f(r, 1)} od środka`, "s", { b: true, size: 17 })]; },
    msg: () => "Zwiększaj stopień i patrz na zielony pas. Złoty punkt to środek, można go przeciągać."
  });

  add("Skąd silnia", {
    ui: { n: seg("Potęga", ["x²", "x³", "x⁴", "x⁵"], 1), k: steps(6) },
    draw: s => { const n = s.n + 2, k = min(s.k, n), W = [`c·x${up(n)}`]; for (let i = 1; i <= n; i++) { const m = map(i, j => n - j).join("·"), p = n - i; W.push(`${m}·c${p > 1 ? "·x" + up(p) : p ? "·x" : ""}`); } const w = (616 - 26 * n) / (n + 1); return [W.slice(0, k + 1).map((t, i) => [card(12 + i * (w + 26), 34, w, 60, null, t, { on: i === n, size: n > 4 ? 13 : 16 }), i > 0 && tx(12 + i * (w + 26) - 13, 72, "′", "a", { b: true, size: 26 })]), k === n && [tx(320, 146, `pochodna rzędu ${n} w zerze: ${map(n, j => n - j).join(" · ")} · c = ${fac(n)}c`, "i", { b: true, size: 19 }), tx(320, 212, `c = f⁽${up(n)}⁾(0) / ${n}!`, "a", { b: true, size: 26 })]]; },
    msg: s => min(s.k, s.n + 2) === s.n + 2 ? "Dzielenie przez silnię usuwa mnożnik, który nazbierał się po drodze." : "Różniczkuj krok po kroku i patrz, co zbiera się przed c."
  });

  const RT = [["eˣ", exp, x => 1 + x + x * x / 2 + x ** 3 / 6, "1 + x + x²/2 + x³/6", [-3, 3, -1, 8], "wszystkie potęgi, same plusy"], ["sin x", sin, x => x - x ** 3 / 6 + x ** 5 / 120, "x − x³/6 + x⁵/120", [-5, 5, -2, 2], "nieparzysta, więc nieparzyste potęgi"], ["cos x", cos, x => 1 - x * x / 2 + x ** 4 / 24, "1 − x²/2 + x⁴/24", [-5, 5, -2, 2], "parzysta, więc parzyste potęgi"], ["ln(1 + x)", x => x > -1 ? log(1 + x) : NaN, x => x - x * x / 2 + x ** 3 / 3, "x − x²/2 + x³/3", [-1.5, 3, -2.5, 2], "w zerze 0, mianowniki bez silni"]], RO = [2, 3, 0, 1];
  add("Cztery rozwinięcia", {
    s: { q: 0, m: [-1, -1, -1, -1] },
    draw: s => [RT.map(([t, g, p, w, L], i) => { const x = 12 + 157 * i, r = s.m[i] >= 0; return hit(t, () => { s.q = i; }, rc(x, 4, 146, 142, s.q === i ? "g" : "w", s.q === i ? "g" : "r", 0.15, 1.5, 6), ax(L, { at: [x + 8, 10, 130, 106] }, fn(g, { col: "i", w: 4 }), r && fn(RT[RO[s.m[i]]][2], { col: RO[s.m[i]] === i ? "s" : "a" })), tx(x + 73, 138, t, "i", { b: true, size: 16 })); }), RO.map((k, i) => hit(RT[k][3], () => { s.m[s.q] = i; }, card(12 + 157 * i, 200, 146, 46, null, RT[k][3], { size: 13.5 }))), s.m.map((v, i) => v >= 0 && ln(85 + 157 * i, 147, 85 + 157 * v, 199, RO[v] === i ? "s" : "a", 4, RO[v] !== i))],
    msg: s => { const v = s.m[s.q]; return v < 0 ? "Zaznacz funkcję, a potem wielomian. Podpowiedź: wartość w zerze i parzystość." : RO[v] === s.q ? `Zgadza się: ${RT[s.q][5]}.` : "Ten wielomian nie przylega w zerze. Spróbuj innego."; }
  });

  add("Więcej znaczy gorzej", {
    ui: { x: sl("x", -0.9, 2, 0.05, 2), n: sl("stopień", 1, 14, 1, 4) },
    draw: s => { const P = n => x => sum(map(n, k => (k % 2 ? -1 : 1) * pow(x, k + 1) / (k + 1))), V = map(14, k => P(k + 1)(s.x)), T = log(1 + s.x), M = min(60, max(...V.map(v => abs(v - T))) * 1.15 + 0.02); return [ax([-1, 2.4, -4, 4], { at: [24, 6, 310, 246], tk: 1 }, rc(-1, -4, 2, 8, "s", null, 0.12, 0), fn(x => x > -1 ? log(1 + x) : NaN, { col: "i", w: 4 }), fn(P(s.n)), ln(s.x, -4, s.x, 4, "m", 1.5, true), pt(s.x, V[s.n - 1], "a", 6)), ax([0, 15, T - M, T + M], { at: [380, 30, 245, 160] }, ln(0, T, 15, T, "i", 2, true), pl(V.map((v, i) => [i + 1, v]), "r", 1.5), V.map((v, i) => pt(i + 1, v, i + 1 === s.n ? "a" : "n", i + 1 === s.n ? 7 : 3.5))), tx(500, 20, "wartość przy kolejnych stopniach", "m", { size: 13 }), tx(500, 216, `wielomian: ${f(V[s.n - 1], 4)}`, "a", { b: true, size: 17 }), tx(500, 242, `ln(1 + x) = ${f(T, 4)}`, "i", { size: 17 })]; },
    msg: s => s.x > 1 ? "Poza zielonym pasem kolejne wyrazy oddalają od celu." : "W pasie kolejne stopnie pomagają. Przesuń x poza 1."
  });

  add("Sterownik bez sinusa", {
    ui: { a: sl("kąt, stopnie", 0, 180, 1, 63), n: seg("Ostatni wyraz", ["x", "x³", "x⁵", "x⁷", "x⁹"], 1) },
    draw: s => { const a = s.a * PI / 180, n = 2 * s.n + 1, y = sinT(0, n)(a), e = abs(y - sin(a)) * 1000, R = 170, X = 180 + R * cos(a), Y = v => 226 - R * v; return [ln(20, 228, 360, 228, "m", 4), par(t => 180 + R * cos(t), t => 226 - R * sin(t), { b: PI, col: "r", w: 1.5 }), ln(180, 226, X, Y(sin(a)), "r", 5), ln(180, 226, X, clamp(Y(y), 8, 250), "i", 8), circ(180, 226, 9, "i", "w", 1), circ(X, Y(sin(a)), 13, "s", null, 0, 3), circ(X, Y(sin(a)), 3, "s", "s", 1), pt(X, clamp(Y(y), 8, 250), "a", 7), tx(505, 50, `sin x ≈ ${["x", "x − x³/6", "… + x⁵/120", "… − x⁷/5040", "… + x⁹/362880"][s.n]}`, "i", { size: 18 }), tx(505, 86, `wyrazów: ${s.n + 1}`, "m", { size: 16 }), tx(505, 140, e < 0.01 ? "poniżej 0,01 mm" : `odchyłka ${f(e, e > 10 ? 0 : 2)} mm`, e < 1 ? "s" : "a", { b: true, size: 21 }), tx(505, 172, "ramię 1 m, tolerancja 1 mm", "m"), tx(505, 206, e < 1 ? "mieści się" : "chwytak nie trafia", e < 1 ? "s" : "a", { b: true, size: 18 })]; },
    msg: () => "Dodawaj wyrazy, aż chwytak trafi w zielony cel. Potem zwiększ kąt i sprawdź, czy nadal wystarczy."
  });

  add("Korytarz błędu", {
    ui: { n: seg("Stopień wielomianu", ["1", "3", "5", "7"], 1), r: sl("przedział do", 0.2, 3.4, 0.1, 2) },
    draw: s => { const n = 2 * s.n + 1, P = sinT(0, n), E = x => pow(abs(x), n + 2) / fac(n + 2), g = x => abs(x) <= s.r ? P(x) : NaN, b = E(s.r), t = abs(P(s.r) - sin(s.r)); return [ax([-3.5, 3.5, -2, 2], { at: [20, 6, 600, 192], tk: 1 }, area(x => P(x) + E(x), -s.r, s.r, "g", x => P(x) - E(x), 0.35), fn(sin, { col: "i", w: 4 }), fn(g), ln(s.r, -2, s.r, 2, "m", 1.2, true), ln(-s.r, -2, -s.r, 2, "m", 1.2, true)), tx(170, 232, `gwarancja: ${f(b, 6)}`, "g", { b: true, size: 18 }), tx(480, 232, `prawdziwy błąd: ${f(t, 6)}`, "a", { b: true, size: 18 })]; },
    msg: s => `Korytarz ma szerokość |x|${up(2 * s.n + 3)}/${2 * s.n + 3}! w obie strony. Czarny sinus nigdy z niego nie wychodzi.`
  });

  const TW = [["gra komputerowa", 0.5, 0.01], ["nawigacja", 1.6, 0.000001], ["silnik krokowy", 1, 0.001]];
  add("Tolerancja i liczba wyrazów", {
    s: { n: [1, 1, 1], k: 0 }, ui: { m: btn("Mniej wyrazów", s => { s.n[s.k] = max(1, s.n[s.k] - 1); }), p: btn("Więcej wyrazów", s => { s.n[s.k] = min(8, s.n[s.k] + 1); }) },
    draw: s => { const E = (i, n) => pow(TW[i][1], 2 * n + 1) / fac(2 * n + 1), e = (v => v < 1e-7 ? "poniżej 0,0000001" : f(v, 7)); return [tx(320, 22, "sin x liczony wielomianem, |błąd| ≤ |x|²ⁿ⁺¹ / (2n + 1)!", "m"), tb(12, 34, [["sytuacja", "|x| ≤", "dopuszczalny", "wyrazów", "gwarancja"], ...TW.map(([t, r, d], i) => [t, r, f(d, 6), s.n[i], e(E(i, s.n[i]))])], { cw: [150, 70, 120, 90, 186], rh: 42, size: 16, hl: [s.k + 1], hit: i => { s.k = i - 1; } }), TW.map(([, , d], i) => { const ok = E(i, s.n[i]) <= d, best = ok && (s.n[i] === 1 || E(i, s.n[i] - 1) > d); return tx(116 + 204 * i, 236, `${["gra", "nawigacja", "silnik"][i]}: ${best ? "w sam raz" : ok ? "za dużo" : "za mało"}`, best ? "s" : ok ? "g" : "a", { b: true, size: 16 }); })]; },
    msg: () => "Kliknij wiersz i dobierz najmniejszą liczbę wyrazów, przy której gwarancja mieści się w tolerancji."
  });

  add("Co zostaje w granicy", {
    ui: { k: steps(4), x: sl("x", 0.05, 2, 0.05, 1) },
    draw: s => { const k = s.k, x = s.x, fr = (cx, y, a, c, col) => [tx(cx, y - 10, a, col, { size: 20 }), ln(cx - 120, y, cx + 120, y, col, 2), tx(cx, y + 24, c, col, { size: 20 })]; return [fr(150, 44, "sin x − x", "x³", "i"), k > 0 && [ar(285, 44, 325, 44, "m"), fr(470, 44, "x − x³/6 + x⁵/120 − x", "x³", "i")], k > 1 && [ln(368, 40, 384, 16, "a", 3), ln(556, 40, 572, 16, "a", 3), ar(470, 82, 470, 106, "m"), tx(470, 130, "(−x³/6 + x⁵/120) / x³", "n", { size: 20 })], k > 2 && [ar(345, 124, 300, 124, "m"), tx(160, 132, "−1/6 + x²/120", "a", { b: true, size: 24 })], tx(320, 188, `x = ${f(x)}: iloraz ${f((sin(x) - x) / x ** 3, 5)}`, "i", { b: true, size: 18 }), k > 2 && tx(320, 216, `z rozwinięcia: ${f(-1 / 6 + x * x / 120, 5)}`, "a", { size: 18 }), k > 2 && tx(320, 246, "granica −1/6 = −0,16667", "g", { b: true, size: 18 })]; },
    msg: s => ["To symbol 0/0. Zmniejszaj x i patrz na iloraz.", "Wstaw rozwinięcie sinusa.", "Główne wyrazy x znoszą się.", "Po skróceniu x³ zostaje liczba i wyraz, który gaśnie."][s.k]
  });

  add("Środek, stopień, przedział", {
    s: { c: 0 }, ui: { n: num("stopień", 0, 9, 1, 1), r: sl("przedział: tyle w obie strony od x = 1", 0.2, 3, 0.1, 1.5) },
    draw: s => { const g = x => sin(x) + 0.3 * x, P = x => sinT(s.c, s.n)(x) + (s.n ? 0.3 * x : 0.3 * s.c), a = 1 - s.r, b = 1 + s.r, e = max(...lin(a, b, 121).map(x => abs(P(x) - g(x)))), ok = e < 0.05; s.ok = ok; return [ax([-3, 5, -2.2, 3], { at: [24, 6, 410, 236], tk: 1 }, rc(a, -2.2, b - a, 5.2, "g", "g", 0.15, 1.5), fn(g, { col: "i", w: 4 }), fn(P), drag(s.c, g(s.c), x => { s.c = clamp(rnd(x, 0.1), -2, 4); }, "a", { step: 0.1, lab: "środek" })), tx(540, 60, `środek ${f(s.c)}`, "a", { size: 18 }), tx(540, 86, `stopień ${s.n}`, "i", { size: 18 }), tx(540, 112, `przedział ${f(a)} do ${f(b)}`, "g", { size: 17 }), tx(540, 160, "największy błąd", "m"), tx(540, 190, f(e, 4), ok ? "s" : "a", { b: true, size: 25 }), tx(540, 220, ok ? "poniżej 0,05" : "cel: poniżej 0,05", ok ? "s" : "m", { b: ok })]; },
    msg: s => s.ok ? "Cel osiągnięty. Spróbuj tego samego przy niższym stopniu: przesuń środek albo zwęź przedział." : "Zejdź z błędem poniżej 0,05. Masz trzy możliwości: środek, stopień i przedział."
  });
})();
