// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, lin, map, ln, ar, pt, tx, poly, pl, circ, rc, fn, par, ax, grid, card, drag,
    hit, sl, seg, tog, btn, steps } = lcProto;
  const { sin, cos, atan2, exp, sqrt, abs, round, floor, hypot, PI, min, max } = Math;

  // Liczby zespolone jako pary [a, b].
  const cm = (z, w) => [z[0] * w[0] - z[1] * w[1], z[0] * w[1] + z[1] * w[0]], ca = (z, w) => [z[0] + w[0], z[1] + w[1]], pol = (r, t) => [r * cos(t), r * sin(t)];
  const cs = z => { const a = f(z[0]), b = f(abs(z[1])); return b === "0" ? a : (a === "0" ? (z[1] < 0 ? "−" : "") : a + (z[1] < 0 ? " − " : " + ")) + (b === "1" ? "" : b) + "i"; };
  const arg = z => atan2(z[1], z[0]), arg0 = z => (arg(z) + 2 * PI) % (2 * PI), dg = t => f(t * 180 / PI, 0) + "°";
  const arc = (r, t, col, w = 3, a = 0) => par(s => r * cos(s), s => r * sin(s), { a, b: t, col, w });

  add("Równania bez rozwiązań", {
    s: { q: 0, w: -1 },
    draw: s => { const Q = [["x + 3 = 1", 1, "x = −2"], ["2x = 1", 2, "x = 1/2"], ["x² = 2", 3, "x = √2 albo −√2"], ["x² = −1", 4, "x = i albo −i"]], S = ["ℕ", "ℤ", "ℚ", "ℝ", "ℂ"], C = "nvsga", need = Q[s.q][1];
      return [[4, 3, 2, 1, 0].map(i => { const cx = [120, 142, 166, 192, 214][i], r = [34, 58, 82, 102, 122][i]; return hit("zbiór " + S[i], () => { s.w = i; }, circ(cx, 130, r, C[i], s.w >= i ? C[i] : "w", s.w >= i ? 0.16 : 1, s.w === i ? 4 : 2), tx(cx + r - (i ? 12 : 34), 136, S[i], C[i], { b: true, size: 20 })); }),
        Q.map(([t], i) => hit(t, () => { s.q = i; s.w = -1; }, card(380, 14 + 46 * i, 240, 38, null, t, { on: s.q === i, size: 18 }))),
        s.w >= 0 && tx(500, 222, s.w < need ? "tu nie ma rozwiązania" : Q[s.q][2], s.w < need ? "a" : "s", { b: true, size: 18 }), s.w > need && tx(500, 246, "wystarczy mniejszy zbiór", "m", { size: 14 })]; },
    msg: () => "Wybierz równanie, a potem kliknij najmniejszy zbiór, w którym ma ono rozwiązanie."
  });

  add("Bombelli nie rezygnuje", {
    ui: { k: steps(6) }, s: { stop: -1 },
    draw: s => { const T = ["x³ = 15x + 4", "x = ∛(2 + √(−121)) + ∛(2 − √(−121))", "√(−121) = 11i, więc x = ∛(2 + 11i) + ∛(2 − 11i)", "(2 + i)³ = 8 + 12i − 6 − i = 2 + 11i", "x = (2 + i) + (2 − i) = 4", "4³ = 64 = 15 · 4 + 4"], N = ["równanie", "wzór Cardana", "nowy znak i", "sprawdzenie", "części z i się znoszą", "naprawdę działa"];
      return T.map((t, i) => i <= s.k && hit("poddaję się tutaj: " + N[i], () => { s.stop = i; }, rc(12, 6 + 42 * i, 616, 36, i === 1 ? "a" : i >= 4 ? "s" : "w", s.stop === i ? "a" : "r", i === 1 || i >= 4 ? 0.14 : 1, s.stop === i ? 3 : 1.2, 5), tx(24, 29 + 42 * i, N[i], "m", { an: "start", size: 14 }), tx(400, 30 + 42 * i, t, "i", { size: 17, b: i === s.k }))); },
    msg: s => s.stop === 1 && s.k > 1 ? "Pierwiastek z liczby ujemnej: tu wielu przerwało rachunek. Bombelli liczył dalej." : s.k < 5 ? "Idź dalej i kliknij wiersz, w którym można by się poddać." : "Droga przez „niemożliwe” liczby prowadzi do zwykłej czwórki."
  });

  add("Rachunki na a + bi", {
    ui: { k: seg("Działanie", ["suma", "iloczyn", "iloraz"]) }, s: { st: [0, 0, 0], bad: -1 },
    init: s => { s.st = [0, 0, 0]; },
    draw: s => { const P = [["(2 + 3i) + (1 − i)", [["(2 + 1) + (3i − i)", "2 · 1 + 3i · (−i)"], ["3 + 2i", "3 + 4i"]]], ["(2 + 3i)(1 − i)", [["2 + 3i²", "2 − 2i + 3i − 3i²"], ["2 + i + 3", "2 + i − 3"], ["5 + i", "−1 + i"]]], ["(2 + 3i) / (1 − i)", [["razy (1 − i)/(1 − i)", "razy (1 + i)/(1 + i)"], ["(2 + 2i + 3i + 3i²) / (1 + 1)", "(2 + 5i + 3) / (1 − 1)"], ["(−1 + 5i)/2", "(5 + 5i)/2"]]]][s.k], G = [[0, 0], [1, 0, 0], [1, 0, 0]][s.k], n = s.st[s.k];
      return [tx(150, 40, P[0], "i", { size: 20, b: true }), map(n, i => tx(150, 84 + 44 * i, "= ".repeat(!(s.k === 2 && i === 0)) + P[1][i][G[i]], i === P[1].length - 1 ? "a" : "i", { size: 18, b: i === P[1].length - 1 })),
        n < P[1].length ? [tx(470, 34, "następny krok", "m"), P[1][n].map((t, j) => hit(t, () => { if (j === G[n]) { s.st[s.k]++; s.bad = -1; } else s.bad = j; }, card(330, 50 + 64 * j, 295, 52, null, t, { size: 17, col: s.bad === j ? "a" : "i" })))] : card(330, 60, 295, 90, "gotowe", "wystarczyły zwykłe reguły i i² = −1", { on: true }), tx(470, 215, "i² = −1", "g", { size: 22, b: true })]; },
    msg: s => s.bad >= 0 ? (s.k === 2 && s.st[2] === 0 ? "Ten mnożnik zostawi i w mianowniku: (1 − i)² = −2i." : "Sprawdź, co dzieje się z częścią z i oraz z i².") : "Wybierz następny krok."
  });

  add("Dodawanie to przesunięcie", {
    s: { z: [4, 1], w: [1, 3] },
    draw: s => { const u = ca(s.z, s.w), set = k => (x, y) => { s[k] = [clamp(rnd(x, 0.5), -2, 3.5), clamp(rnd(y, 0.5), -1, 2.5)]; };
      return [ax([-5, 8, -2.6, 6], { at: [12, 6, 400, 248], eq: true, tk: 2 }, grid(undefined, "r", 12), poly([[0, 0], s.z, u, s.w], "g", { op: 0.16, col: null }), ar(0, 0, ...s.z, "n"), ar(0, 0, ...s.w, "s"), ar(...s.z, ...u, "s", 2, true), ar(...s.w, ...u, "n", 2, true), ar(0, 0, ...u, "a", 4), tx(...u, "z + w", "a", { b: true, dx: 8, an: "start", size: 17, halo: true }), drag(...s.z, set("z"), "n", { step: 0.5 }), drag(...s.w, set("w"), "s", { step: 0.5 })),
        [["z", s.z, "n"], ["w", s.w, "s"], ["z + w", u, "a"]].map(([n, v, c], i) => tx(430, 80 + 45 * i, `${n} = ${cs(v)}`, c, { an: "start", size: 19, b: true }))]; },
    msg: () => "Przeciągnij z albo w. Suma to z przesunięte o wektor w."
  });

  add("Dwa adresy jednego punktu", {
    ui: { k: seg("Opis", ["a + bi", "r i φ"]) }, s: { z: [3, 2] },
    draw: s => { const [a, b] = s.z, r = hypot(a, b), t = arg(s.z); return [ax([-4.4, 4.4, -2.9, 2.9], { at: [12, 6, 390, 248], eq: true, tk: 1 }, s.k ? [circ(0, 0, r, "r", null, 0, 1.5, true), ar(0, 0, a, b), arc(min(0.9, r), t, "g", 4), tx(1.25 * cos(t / 2), 1.25 * sin(t / 2), "φ", "g", { b: true, size: 18, dy: 5 })] : [ln(0, b, a, b, "n", 2, true), ln(a, 0, a, b, "n", 2, true), ln(0, 0, a, 0, "n", 5), ln(0, 0, 0, b, "s", 5)], drag(a, b, (x, y) => { s.z = [rnd(x, 0.1), rnd(y, 0.1)]; }, "i", { step: 0.1 })),
        card(420, 40, 208, 90, cs(s.z), [`a = ${f(a)}`, `b = ${f(b)}`], { on: !s.k, size: 16 }), card(420, 144, 208, 90, `${f(r)} · (cos φ + i sin φ)`, [`r = ${f(r)}`, `φ = ${dg(t)}`], { on: !!s.k, size: 16 })]; },
    msg: () => "Przeciągnij punkt i przełącz opis. Przy opisie r i φ spróbuj poruszać się po okręgu."
  });

  add("Lustro", {
    s: { z: [2, 1.5] },
    draw: s => { const [a, b] = s.z, m = a * a + b * b; return [ax([-6.5, 7, -3, 3], { at: [12, 8, 440, 244], eq: true, tk: 1 }, ln(-9, 0, 9, 0, "g", 4), ln(a, b, a, -b, "m", 1.5, true), ar(0, 0, a, b), ar(0, 0, a, -b, "n"), ln(a, b, 2 * a, 0, "r", 1.5), ln(a, -b, 2 * a, 0, "r", 1.5), pt(2 * a, 0, "s", 7), tx(2 * a, 0, "z + z̄", "s", { b: true, dy: -14, halo: true }), pt(a, -b, "n", 6), drag(a, b, (x, y) => { s.z = [clamp(rnd(x, 0.5), -3, 3), clamp(rnd(y, 0.5), -2.5, 2.5)]; }, "a", { step: 0.5 })),
        [["z = " + cs(s.z), "a"], ["z̄ = " + cs([a, -b]), "n"], ["z + z̄ = " + f(2 * a), "s"], [`z · z̄ = ${f(m)}`, "i"]].map(([t, c], i) => tx(470, 60 + 46 * i, t, c, { an: "start", b: true, size: 17 }))]; },
    msg: s => s.z[1] === 0 ? "z leży na lustrze, czyli jest rzeczywiste, i odbicie niczego nie zmienia." : "Przeciągnij z. Suma i iloczyn z odbiciem zawsze lądują na osi rzeczywistej."
  });

  add("Pół drogi do −1", {
    ui: { m: btn("Pomnóż przez i", s => { s.n = min(8, s.n + 1); }), r: btn("Od nowa", s => { s.n = 0; }) }, s: { n: 0, z: [1, 0] },
    draw: s => { const r = hypot(...s.z), t0 = arg(s.z), P = map(s.n + 1, k => pol(r, t0 + k * PI / 2)), L = P[s.n]; return [ax([-2.4, 2.4, -1.7, 1.7], { at: [12, 6, 400, 248], eq: true, tk: 1 }, circ(0, 0, r, "r"), map(s.n, k => k >= s.n - 4 && par(u => r * cos(u), u => r * sin(u), { a: t0 + k * PI / 2 + 0.12 / r, b: t0 + (k + 1) * PI / 2 - 0.12 / r, col: k % 4 < 2 ? "a" : "n", w: 4 })), P.slice(-4).map(p => pt(...p, "m", 4)), ar(0, 0, ...L, "a"), s.n === 0 ? drag(...s.z, (x, y) => { const q = [rnd(x, 0.1), rnd(y, 0.1)]; if (hypot(...q) > 0.4 && hypot(...q) < 1.6) s.z = q; }, "a", { step: 0.1 }) : pt(...L, "a", 8)),
        tx(430, 70, "start: " + cs(s.z), "m", { an: "start", size: 17 }), tx(430, 110, `po ${s.n} mnożeniach:`, "i", { an: "start", size: 17 }), tx(430, 146, cs(L), "a", { an: "start", size: 24, b: true }), s.n % 4 === 2 && tx(430, 190, "to samo co · (−1)", "s", { an: "start", b: true, size: 17 }), s.n % 4 === 0 && s.n > 0 && tx(430, 190, "powrót na start", "s", { an: "start", b: true, size: 17 })]; },
    msg: s => s.n < 2 ? "Każde mnożenie przez i to obrót o 90°. Gdzie będzie punkt po dwóch?" : "Dwa obroty o 90° to pół obrotu, więc i · i = −1. Dla innego punktu startowego kliknij „Od nowa” i przeciągnij go."
  });

  add("Iloczyn obraca i skaluje", {
    s: { z: pol(2, 0.5), w: pol(1.5, 1.1) },
    draw: s => { const p = cm(s.z, s.w), a = arg0(s.z), b = arg0(s.w), R = max(3.3, hypot(...p) * 1.2), k = R / 3.3, set = q => (x, y) => { const v = [rnd(x, 0.1), rnd(y, 0.1)], h = hypot(...v); if (h > 0.2) s[q] = h > 2.4 ? v.map(u => u * 2.4 / h) : v; };
      return [ax([-R * 1.5, R * 1.5, -R, R], { at: [10, 6, 400, 248], eq: true, tk: R > 4 ? 2 : 1 }, circ(0, 0, 1, "r"), arc(0.6 * k, a, "n", 4), arc(0.8 * k, b, "s", 4), arc(1.0 * k, a, "n", 4), arc(1.0 * k, a + b, "s", 4, a), ar(0, 0, ...p, "a", 4), ar(0, 0, ...s.z, "n"), ar(0, 0, ...s.w, "s"), tx(...p, "zw", "a", { b: true, dx: 10, dy: -8, halo: true, size: 17 }), drag(...s.z, set("z"), "n", { step: 0.1 }), drag(...s.w, set("w"), "s", { step: 0.1 })),
        tx(520, 50, "długości się mnożą", "m"), tx(520, 78, `${f(hypot(...s.z))} · ${f(hypot(...s.w))} = ${f(hypot(...p))}`, "a", { b: true, size: 18 }), tx(520, 130, "kąty się dodają", "m"), tx(520, 158, `${dg(a)} + ${dg(b)} = ${dg(a + b)}`, "a", { b: true, size: 18 }), a + b > 2 * PI && tx(520, 184, `czyli ${dg(a + b - 2 * PI)}`, "m")]; },
    msg: () => "Przeciągnij z (niebieskie) i w (zielone). Ustaw w na okręgu jednostkowym: zostaje sam obrót."
  });

  add("Spirala potęg", {
    s: { z: pol(0.9, 0.6) }, ui: { n: sl("liczba potęg", 1, 40, 1, 14), c: btn("Na okrąg", s => { s.z = pol(1, arg(s.z)); }) },
    draw: s => { const P = [[1, 0]]; for (let k = 0; k < s.n; k++) P.push(cm(P[k], s.z)); const r = hypot(...s.z), col = abs(r - 1) < 0.005 ? "s" : r < 1 ? "n" : "a";
      return [ax([-2.9, 2.9, -1.8, 1.8], { at: [12, 6, 410, 248], eq: true, tk: 1 }, circ(0, 0, 1, "r", null, 0, 3), pl(P, "m", 1.3), P.map((p, i) => i > 1 && pt(...p, col, 4)), drag(...s.z, (x, y) => { s.z = [rnd(x, 0.02), rnd(y, 0.02)]; const h = hypot(...s.z); if (h > 1.4) s.z = s.z.map(v => v * 1.4 / h); }, col, { step: 0.02 }), tx(...s.z, "z", col, { b: true, dx: 14, dy: -10, size: 18, halo: true })),
        tx(530, 90, `|z| = ${f(r, 3)}`, "i", { size: 20, b: true }), tx(530, 130, `|z|^${s.n} = ${f(r ** s.n, 3)}`, col, { size: 20, b: true }), tx(530, 175, col === "s" ? "krąży po okręgu" : col === "n" ? "zbiega do zera" : "ucieka", col, { size: 18 })]; },
    msg: () => "Przeciągnij z do środka okręgu, na okrąg i poza niego."
  });

  add("Jeden punkt, wiele kątów", {
    ui: { k: steps(4), n: seg("Podziel przez", ["2", "3", "4"], 1) }, s: { t: 1 },
    draw: s => { const n = s.n + 2, full = s.t + 2 * PI * s.k, q = full / n, C = "ansg";
      return [ax([-1.4, 1.4, -1.25, 1.25], { at: [10, 26, 250, 225], eq: true }, circ(0, 0, 1, "r"), par(u => (0.35 + u * 0.02) * cos(u), u => (0.35 + u * 0.02) * sin(u), { b: full, col: C[s.k], w: 3, n: 400 }), ar(0, 0, cos(s.t), sin(s.t), "i"), drag(cos(s.t), sin(s.t), (x, y) => { s.t = rnd((atan2(y, x) + 2 * PI) % (2 * PI), 0.02); }, "i", { step: 0.05 })),
        ax([-1.4, 1.4, -1.25, 1.25], { at: [380, 26, 250, 225], eq: true }, circ(0, 0, 1, "r"), map(s.k + 1, j => { const a = (s.t + 2 * PI * j) / n; return [ar(0, 0, cos(a), sin(a), C[j], j === s.k ? 4 : 2), pt(cos(a), sin(a), C[j], 7)]; }), arc(0.35, q, C[s.k], 3)),
        tx(135, 18, "jeden punkt", "i", { b: true }), tx(505, 18, `kąty podzielone przez ${n}`, "i", { b: true }), map(s.k + 1, j => tx(320, 70 + 28 * j, dg(s.t + 2 * PI * j), C[j], { b: j === s.k, size: 17 })), ar(278, 200, 362, 200, "m", 2), tx(320, 222, `: ${n}`, "m")]; },
    msg: s => s.k < s.n + 2 ? `Dodaj kolejny pełny obrót. Punkt po lewej stoi, a po prawej jest już różnych pierwiastków: ${s.k + 1}.` : "Ten pierwiastek pokrył się z pierwszym: wszystkich jest dokładnie " + (s.n + 2) + "."
  });

  add("Wierzchołki wielokąta", {
    ui: { n: sl("n", 2, 8, 1, 3) }, s: { w: [1, 0] },
    draw: s => { const n = s.n, r = hypot(...s.w), t = arg(s.w), R = r ** (1 / n), P = map(n, k => pol(R, (t + 2 * PI * k) / n));
      return [ax([-2.3, 2.3, -1.6, 1.6], { at: [12, 6, 390, 248], eq: true, tk: 1 }, circ(0, 0, 1, "r"), poly(P, "g"), P.map(p => pt(...p, "a", 6)), drag(...s.w, (x, y) => { const v = [rnd(x, 0.1), rnd(y, 0.1)]; if (hypot(...v) > 0.15) s.w = v; }, "n", { step: 0.1 }), tx(...s.w, "w", "n", { b: true, dx: 14, dy: -10, size: 18, halo: true })),
        tx(420, 40, `z${"  ²³⁴⁵⁶⁷⁸"[n]} = ${cs(s.w)}`, "i", { an: "start", b: true, size: 20 }), P.map((p, k) => tx(420, 74 + 22 * k, cs(p), "a", { an: "start", size: 16 }))]; },
    msg: () => "Zmień n, a potem przeciągnij prawą stronę równania w. Wielokąt obraca się n razy wolniej niż w."
  });

  add("Pętla wokół zera", {
    ui: { r: sl("promień okręgu r", 0, 2, 0.02, 0.4), k: seg("Wielomian", ["z² + z + 2", "z³ + 0,6z + 1,7", "z⁴ − 2z + 1"], 1) }, s: { t: 0.6 },
    draw: s => { const co = [[2, 1, 1], [1.7, 0.6, 0, 1], [1, -2, 0, 0, 1]][s.k], n = co.length - 1, W = z => co.reduceRight((v, c) => ca(cm(v, z), [c, 0]), [0, 0]), pts = lin(0, 2 * PI, 361).map(t => W(pol(s.r, t))), R = max(2.6, ...pts.map(p => hypot(...p))) * 1.1; let w = 0; pts.forEach((p, i) => { if (i) { let d = arg(p) - arg(pts[i - 1]); if (d > PI) d -= 2 * PI; if (d < -PI) d += 2 * PI; w += d; } }); s.w = round(w / 2 / PI); s.near = min(...pts.map(p => hypot(...p))) < 0.06 * max(1, s.r ** n); s.nn = n;
      return [ax([-2.1, 2.1, -2.1, 2.1], { at: [10, 32, 250, 220], eq: true, tk: 1, ti: "z na okręgu" }, circ(0, 0, s.r, "n", null, 0, 3), drag(...pol(s.r, s.t), (x, y) => { s.t = atan2(y, x); s.r = clamp(rnd(hypot(x, y), 0.02), 0, 2); }, "n")), ax([-R, R, -R, R], { at: [300, 32, 330, 220], eq: true, tk: R > 12 ? 5 : R > 6 ? 2 : 1, ti: "wartość wielomianu" }, poly(pts, "a", { w: 3, op: 0.1 }), pt(...W(pol(s.r, s.t)), "n", 6), pt(0, 0, "g", 8))]; },
    msg: s => s.near ? "Pętla przechodzi przez zero: na tym okręgu leży pierwiastek." : `Pętla ${s.w === 0 ? "nie okrąża zera" : s.w === 1 ? "okrąża zero raz" : `okrąża zero ${s.w} razy`}. ${s.w === s.nn ? "Tyle, ile wynosi stopień." : "Zwiększaj promień i pilnuj złotego punktu."}`
  });

  add("Rozkład na czynniki", {
    ui: { k: seg("Stopień", ["3", "4"]), h: tog("Pokaż wszystkie pierwiastki") }, s: { z: [0.8, 1.2], g: [-1, -0.5] },
    draw: s => { const [a, b] = s.z, real = abs(b) < 0.05, R = s.k ? [[a, b], [a, -b], [-1, 0.9], [-1, -0.9]] : [[-1.2, 0], [a, b], [a, -b]], show = s.h || hypot(s.g[0] - a, s.g[1] + b) < 0.12; s.ok = show;
      return [ax([-2.6, 2.6, -1.9, 1.9], { at: [12, 6, 380, 248], eq: true, tk: 1 }, R.map((p, i) => i !== (s.k ? 1 : 2) && pt(...p, p[1] === 0 ? "s" : "a", 7)), show && [ln(a, b, a, -b, "a", 1.5, true), pt(a, -b, "a", 7)], drag(a, b, (x, y) => { s.z = [rnd(x, 0.1), max(0.1, rnd(y, 0.1))]; }, "a", { step: 0.1, lab: "znany pierwiastek" }), !show && [drag(...s.g, (x, y) => { s.g = [rnd(x, 0.1), rnd(y, 0.1)]; }, "g", { step: 0.1, lab: "brakujący pierwiastek" }), tx(...s.g, "?", "g", { b: true, size: 20, dx: 16, dy: 6 })]),
        tx(420, 60, "para daje czynnik", "m", { an: "start" }), tx(420, 90, `x² ${a > 0 ? "− " : "+ "}${f(abs(2 * a))}x + ${f(a * a + b * b)}`, "a", { an: "start", b: true, size: 19 }), tx(420, 135, s.k ? "druga para: x² + 2x + 1,81" : "rzeczywisty: x + 1,2", "s", { an: "start", size: 17 })]; },
    msg: s => s.ok ? "Brakujący pierwiastek to odbicie znanego w osi rzeczywistej." : "Współczynniki są rzeczywiste, jednego pierwiastka brakuje. Przeciągnij złoty punkt tam, gdzie musi leżeć."
  });

  add("Dwa kołki i sznurek", {
    ui: { c: sl("odległość kołków", 0, 10, 0.5, 6), L: sl("długość sznurka", 5, 13, 0.5, 9) }, s: { t: 1, seen: [] },
    draw: s => { const L = max(s.L, s.c + 0.5), a = L / 2, c = s.c / 2, b = sqrt(a * a - c * c), x = a * cos(s.t), y = b * sin(s.t), d1 = hypot(x + c, y), d2 = hypot(x - c, y);
      return [ax([-7, 7, -4, 4], { at: [10, 6, 430, 248], eq: true, axes: false }, par(t => a * cos(t), t => b * sin(t), { col: "r" }), map(63, i => s.seen[i] && par(t => a * cos(t), t => b * sin(t), { a: i / 10, b: i / 10 + 0.1, col: "a", w: 4, n: 4 })), ln(-c, 0, x, y, "g", 3), ln(c, 0, x, y, "n", 3), pt(-c, 0, "i", 7), pt(c, 0, "i", 7), drag(x, y, (u, v) => { const t = (atan2(v / b, u / a) + 2 * PI) % (2 * PI); if (abs(t - s.t) < 0.6) for (let i = floor(min(t, s.t) * 10); i <= t * 10 || i <= s.t * 10; i++) s.seen[i] = 1; s.t = t; }, "a", { lab: "ołówek" })),
        tx(455, 80, `do lewego: ${f(d1, 1)}`, "g", { an: "start", size: 18 }), tx(455, 112, `do prawego: ${f(d2, 1)}`, "n", { an: "start", size: 18 }), tx(455, 154, `razem: ${f(L, 1)}`, "a", { an: "start", size: 20, b: true })]; },
    msg: s => s.c === 0 ? "Kołki w jednym miejscu: elipsa staje się okręgiem." : "Przeciągaj ołówek dookoła. Obie odległości się zmieniają, a suma stoi."
  });

  const locus = (x, y, t) => { const d = sqrt(x * x + y * y), l = hypot(x + 1.5, y), r = hypot(x - 1.5, y); return [d - 1.8, l - r, l + r - 4.4, abs(l - r) - 1.8, hypot(x, y - 0.8) - abs(y + 0.8)][t]; };
  add("Warunek i kształt", {
    ui: { k: seg("Warunek", ["odległość od a równa 1,8", "równo do obu punktów", "suma odległości 4,4", "różnica odległości 1,8", "równo do punktu i prostej"]), n: btn("Rzuć 300 punktów", s => { s.N = min(3000, s.N + 300); }), o: tog("Pokaż krzywą") }, s: { N: 0, z: [0.7, 1.1] },
    draw: s => { let q = 7; const R = () => (q = (q * 16807) % 2147483647) / 2147483647, P = map(s.N, () => [R() * 7 - 3.5, R() * 4.4 - 2.2]).filter(p => abs(locus(...p, s.k)) < 0.18), v = locus(...s.z, s.k), F = s.k === 0 ? [[0, 0]] : s.k === 4 ? [[0, 0.8]] : [[-1.5, 0], [1.5, 0]];
      const curve = [() => circ(0, 0, 1.8, "a", null, 0, 3), () => ln(0, -3, 0, 3, "a", 3), () => par(t => 2.2 * cos(t), t => sqrt(4.84 - 2.25) * sin(t)), () => [1, -1].map(g => par(t => g * 0.9 * cosh(t), t => 1.2 * sinh(t), { a: -2, b: 2 })), () => fn(x => x * x / 3.2)][s.k];
      return [ax([-3.5, 3.5, -2.2, 2.2], { at: [12, 6, 410, 248], eq: true, axes: false }, P.map(p => pt(...p, "g", 1.6)), s.o && curve(), s.k === 4 && ln(-6, -0.8, 6, -0.8, "n", 3), F.map(p => [pt(...p, "n", 6), ln(...p, ...s.z, "m", 1.5, true)]), s.k === 4 && ln(s.z[0], -0.8, ...s.z, "m", 1.5, true), drag(...s.z, (x, y) => { s.z = [rnd(x, 0.05), rnd(y, 0.05)]; }, abs(v) < 0.08 ? "s" : "a", { step: 0.05 })),
        card(440, 50, 190, 80, abs(v) < 0.08 ? "warunek spełniony" : v < 0 ? "za mało" : "za dużo", `brakuje: ${f(abs(v))}`, { on: abs(v) < 0.08 }), tx(535, 180, s.o ? ["okrąg", "symetralna", "elipsa", "hiperbola", "parabola"][s.k] : "jaki to kształt?", "i", { b: true, size: 20 })]; },
    msg: () => "Szukaj punktów spełniających warunek: przeciągaj punkt albo rzuć ich wiele. Zostają tylko te bliskie krzywej."
  });
  function cosh(t) { return (exp(t) + exp(-t)) / 2; } function sinh(t) { return (exp(t) - exp(-t)) / 2; }

  add("Od krzywej do obszaru", {
    ui: { a: seg("Pierwszy warunek |z| ? 2", ["<", "=", ">"], 1), b: seg("Drugi warunek", ["brak", "Im z ≥ 0", "Re z < 1"]) }, s: { z: [1, 1] },
    draw: s => { const A = (x, y) => { const r = hypot(x, y); return s.a === 0 ? r < 2 : s.a === 2 ? r > 2 : abs(r - 2) < 0.06; }, B = (x, y) => s.b === 0 || (s.b === 1 ? y >= 0 : x < 1), cells = [], d = 0.1;
      if (s.a !== 1) for (let x = -4.45; x < 4.5; x += d) for (let y = -2.85; y < 2.85; y += d) if (A(x, y) && B(x, y)) cells.push(rc(x - d / 2, y - d / 2, d, d, "a", null, 0.3, 0)); const ok = A(...s.z) && B(...s.z);
      return [ax([-4.5, 4.5, -2.8, 2.8], { at: [12, 6, 420, 248], eq: true, tk: 1 }, cells, s.a === 1 ? par(t => 2 * cos(t), t => 2 * sin(t), s.b === 1 ? { b: PI } : s.b === 2 ? { a: PI / 3, b: 5 * PI / 3 } : {}) : circ(0, 0, 2, "a", null, 0, 2.5, true), s.b === 1 && ln(-9, 0, 9, 0, "n", 3), s.b === 2 && ln(1, -9, 1, 9, "n", 3, true), drag(...s.z, (x, y) => { s.z = [rnd(x, 0.1), rnd(y, 0.1)]; }, ok ? "s" : "i", { step: 0.1 })),
        card(446, 60, 184, 120, `z = ${cs(s.z)}`, [`|z| = ${f(hypot(...s.z))}`, `pierwszy: ${A(...s.z) ? "tak" : "nie"}`, s.b ? `drugi: ${B(...s.z) ? "tak" : "nie"}` : ""], { on: ok })]; },
    msg: () => "Zmień znak nierówności, a punktem próbnym sprawdź, po której stronie krzywej leżą rozwiązania."
  });

  add("Działanie to ruch", {
    ui: { k: seg("Działanie", ["z + w", "z · w", "sprzężenie z", "|z − w|"]) , t: sl("ruch", 0, 1, 0.02, 0) }, s: { w: [1, 1] },
    draw: s => { const F = [[0.5, 0], [0.7, 0], [0.7, 0.5], [1.2, 0.5], [1.2, 0.7], [0.7, 0.7], [0.7, 1], [1.3, 1], [1.3, 1.2], [0.5, 1.2]], r = hypot(...s.w), a = arg(s.w), T = z => s.k === 0 ? ca(z, s.w.map(v => v * s.t)) : s.k === 1 ? cm(z, pol(1 + (r - 1) * s.t, a * s.t)) : [z[0], z[1] * (1 - 2 * s.t)];
      return [ax([-4.4, 4.4, -2.7, 2.7], { at: [12, 6, 430, 248], eq: true, tk: 1 }, s.k < 3 && poly(F, "r", { op: 0.5 }), s.k < 3 ? poly(F.map(T), "a", { op: 0.5 }) : [ln(1.3, 1.2, ...s.w, "g", 4), pt(1.3, 1.2, "a", 7), tx(1.3, 1.2, "z", "a", { b: true, dy: -12, size: 17 })], s.k === 2 && ln(-9, 0, 9, 0, "g", 4), s.k !== 2 && [s.k < 2 && ar(0, 0, ...s.w, "n"), drag(...s.w, (x, y) => { s.w = [rnd(x, 0.1), rnd(y, 0.1)]; if (!s.w[0] && !s.w[1]) s.w = [0.1, 0]; }, "n", { step: 0.1 }), tx(...s.w, "w", "n", { b: true, dx: 14, dy: -8, size: 17 })]),
        card(455, 70, 175, 100, ["przesunięcie", "obrót i skala", "odbicie", "odległość"][s.k], [[`o ${cs(s.w)}`], [`obrót o ${dg(a)}`, `skala ${f(r)}`], ["w osi rzeczywistej"], [f(hypot(1.3 - s.w[0], 1.2 - s.w[1]))]][s.k], { on: true, size: 16 })]; },
    msg: s => s.k === 3 ? "Przeciągnij w." : "Przesuń suwak „ruch”, a potem przeciągnij w."
  });
})();
