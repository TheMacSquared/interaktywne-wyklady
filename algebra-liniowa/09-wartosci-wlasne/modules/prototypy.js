// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, seq, map, sum, ln, ar, pt, tx, poly, pl, circ, rc, fn, par, bars, pn, ax, im,
    mul, grid, sq, mx, card, flow, drag, hit, space, sl, seg, tog, btn, steps } = lcProto;
  const { sin, cos, acos, atan2, sqrt, abs, floor, hypot, PI, E, min, max, random, pow } = Math;

  const sup = n => String(n).replace(/\d/g, d => "⁰¹²³⁴⁵⁶⁷⁸⁹"[d]);
  const deg = PI / 180, A0 = [2, 1, 1, 2], id = l => [A0[0] - l, 1, 1, A0[3] - l], unit = t => [cos(t), sin(t)];
  const setv = (s, q, st, r) => (x, y) => { const v = [clamp(rnd(x, st), -r, r), clamp(rnd(y, st), -r, r)]; if (hypot(...v) > 0.2) s[q] = v; };
  const Q = M => [[0, 0], [1, 0], [1, 1], [0, 1]].map(p => im(M, ...p));

  add("Dwaj operatorzy", {
    ui: { p: sl("udział A na początku, %", 0, 100, 5, 90), n: sl("miesiąc", 0, 12, 1, 0) },
    draw: s => { const X = [s.p / 100]; for (let k = 1; k <= 12; k++) X.push(0.8 * X[k - 1] + 0.3 * (1 - X[k - 1])); const x = X[s.n];
      return [ax([0, 1.08, 0, 1.08], { at: [30, 10, 230, 220], xl: "A", yl: "B" }, ln(0, 1, 1, 0, "r", 2), ln(0, 0, 0.9, 0.6, "g", 1.5, true), map(s.n, k => ar(0, 0, X[k], 1 - X[k], "n", 1.3)), ar(0, 0, x, 1 - x, "a", 5)), ax([-0.6, 12.6, 0, 1], { at: [310, 40, 310, 165], tk: [2, 0], xl: "miesiąc" }, bars(seq(0, s.n), X.slice(0, s.n + 1), 0.7, "a"), ln(-0.6, 0.6, 12.6, 0.6, "g", 1.5, true)), tx(465, 24, `A: ${f(100 * x, 1)}%   B: ${f(100 - 100 * x, 1)}%`, "a", { b: true, size: 18 })]; },
    msg: () => "Co miesiąc A zatrzymuje 80% klientów i przejmuje 30% klientów B. Zmień start i zobacz, dokąd dochodzi strzałka."
  });

  const month = (s, n) => { while (n--) { s.K = s.K.map(a => a ? random() < 0.8 : random() < 0.3); s.H.push(s.K.filter(Boolean).length); } };
  add("Tysiąc klientów", {
    init: s => { s.K = map(1000, i => i < 900); s.H = [900]; month(s, 5); },
    ui: { m: btn("Następny miesiąc", s => month(s, 1)), y: btn("Rok", s => month(s, 12)), r: btn("Od nowa", s => { s.K = map(1000, i => i < 900); s.H = [900]; }) },
    draw: s => { const n = s.H.length, W = max(24, n); return [map(1000, i => rc(14 + 7 * (i % 40), 24 + 7.6 * floor(i / 40), 5.4, 5.8, s.K[i] ? "a" : "n", null, 0.85, 0)), tx(154, 236, "każda kratka to jeden klient", "m"), ax([1, W, 400, 950], { at: [350, 30, 270, 170], tk: [W > 60 ? 24 : 6, 100], xl: "miesiąc" }, pl(s.H.map((h, i) => [i + 1, h]), "a", 2.5), pt(n, s.H[n - 1], "a", 5), ln(1, 600, W, 600, "g", 2, true)), tx(485, 236, `u A: ${s.H[n - 1]} klientów`, "a", { b: true, size: 18 })]; },
    msg: () => "Pojedyncze kratki wciąż zmieniają kolor, a liczba klientów A waha się wokół 600."
  });

  add("Znajdź strzałkę, która nie skręca", {
    s: { t: 20 },
    draw: s => { const x = unit(s.t * deg), y = im(A0, ...x), c = x[0] * y[1] - x[1] * y[0], ok = abs(c) < 0.03, k = x[0] * y[0] + x[1] * y[1], turn = atan2(c, k) / deg; s.ok = ok; s.k = k;
      return [ax([-4.4, 4.4, -3, 3], { at: [12, 6, 400, 248], eq: true, tk: 1 }, circ(0, 0, 1, "r"), ok && ln(-6 * x[0], -6 * x[1], 6 * x[0], 6 * x[1], "g", 2, true), ar(0, 0, ...y, "a", 4), ar(0, 0, ...x, "n", 5), tx(...y, "Ax", "a", { b: true, size: 18, dx: 14, dy: -8, halo: true }), drag(...x, (a, b) => { if (hypot(a, b) > 0.05) s.t = rnd(atan2(b, a) / deg, 1); }, "n", { step: 0.03, lab: "wektor x" })), tx(525, 90, ok ? "nie skręca" : `skręca o ${f(abs(turn), 0)}°`, ok ? "s" : "a", { b: true, size: 22 }), ok && tx(525, 126, `Ax = ${f(k, 0) === "1" ? "" : f(k, 0)}x`, "g", { b: true, size: 26 })]; },
    msg: s => s.ok ? `Na tym kierunku macierz działa jak mnożenie przez ${f(s.k, 0)}. Są jeszcze inne takie kierunki.` : "Obracaj x po okręgu, aż Ax znajdzie się na tej samej prostej."
  });

  add("Co mówi λ", {
    ui: { l: sl("λ", -2, 2.5, 0.1, 1.9), n: sl("ile razy zastosować", 1, 5, 1, 1) },
    draw: s => { const u = [0.85, 0.53], l = s.l, k = pow(l, s.n), w = l > 1 ? "wydłuża" : l === 1 ? "zostawia" : l > 0 ? "skraca" : l === 0 ? "zgniata do zera" : l === -1 ? "odwraca" : l > -1 ? "odwraca i skraca" : "odwraca i wydłuża"; return [ax([-3.4, 3.4, -2, 2], { at: [12, 6, 400, 248], eq: true }, ln(-9 * u[0], -9 * u[1], 9 * u[0], 9 * u[1], "r", 1.5), map(s.n - 1, i => pt(pow(l, i + 1) * u[0], pow(l, i + 1) * u[1], "g", 5)), ar(0, 0, ...u, "n", 8), k === 0 ? pt(0, 0, "a", 7) : ar(0, 0, k * u[0], k * u[1], "a", 4)), tx(525, 80, `λ = ${f(l)}`, "i", { b: true, size: 26 }), tx(525, 116, w, "a", { b: true, size: 20 }), tx(525, 165, s.n > 1 ? `po ${s.n} krokach: ${f(k)} · x` : `Ax = ${f(l)} · x`, "g", { size: 18 })]; },
    msg: () => "Niebieska strzałka to x, bordowa obraz. Ustaw λ większe od 1, ułamek, zero i liczbę ujemną."
  });

  add("Dla jakiego λ figura się zapada", {
    s: { l: 0.2 },
    draw: s => { const l = s.l, M = id(l), d = (2 - l) * (2 - l) - 1, ok = abs(d) < 0.001; s.ok = ok; return [ax([-2.6, 3.4, -2.2, 3.2], { at: [12, 10, 260, 230], eq: true, tk: 1 }, sq(M, ok ? "g" : "a"), ok && ln(0, 0, 2 - l + 1, 3 - l, "g", 5)), ax([-0.4, 4.4, -1.6, 3.6], { at: [320, 14, 300, 190], tk: 1, xl: "λ", yl: "det(A − λI)" }, fn(x => (2 - x) * (2 - x) - 1, { col: "r" }), pt(1, 0, "g", ok && l < 2 ? 9 : 4), pt(3, 0, "g", ok && l > 2 ? 9 : 4), ln(l, 0, l, d, "a", 4), drag(l, d, x => { s.l = clamp(rnd(x, 0.05), 0, 4); }, "a", { step: 0.05, lab: "λ" })), mx(330, 210, [[2 - l, 1], [1, 2 - l]], { cw: 56, name: "A − λI" }), tx(560, 242, `pole ${f(abs(d))}`, ok ? "g" : "i", { b: true, size: 18 })]; },
    msg: s => s.ok ? `λ = ${f(s.l, 0)} to wartość własna: kwadrat zapadł się na odcinek.` : "Przeciągnij punkt po wykresie, aż pole spadnie do zera."
  });

  const TR = [["rozciąganie", [2, 0, 0, 1.2]], ["ścinanie", [1, 1, 0, 1]], ["obrót o 90°", [0, -1, 1, 0]]], CH = [2, 0, 1];
  add("Trzy macierze, trzy wykresy", {
    s: { q: 0, m: [-1, -1, -1] },
    draw: s => { const pol = i => x => { const M = TR[i][1]; return (M[0] - x) * (M[3] - x) - M[1] * M[2]; }; return [map(3, i => { const at = pn(i + 1, 3, 126, 0), W = pn(i + 1, 3, 126, 128); return [hit(TR[i][0], () => { s.q = i; }, rc(at[0], 4, at[2], 116, s.q === i ? "g" : "w", s.q === i ? "g" : "r", 0.18, 1.5, 6), ax([-1.3, 2.3, -0.3, 1.5], { at: [at[0], 8, at[2], 88], eq: true }, sq(TR[i][1], "n")), tx(at[0] + at[2] / 2, 113, TR[i][0], "i", { b: true })), hit(`wykres ${i + 1}`, () => { s.m[s.q] = i; }, rc(W[0], 150, W[2], 106, "w", "r", 1, 1.5, 6), ax([-1.5, 3.5, -0.8, 3], { at: [W[0] + 8, 156, W[2] - 16, 94], xl: "λ" }, fn(pol(CH[i])))) ]; }),
      s.m.map((v, i) => { if (v < 0) return null; const a = pn(i + 1, 3), b = pn(v + 1, 3), ok = CH[v] === i; return ln(a[0] + a[2] / 2, 121, b[0] + b[2] / 2, 149, ok ? "s" : "a", 5, !ok); })]; },
    msg: s => { const v = s.m[s.q]; return v < 0 ? "Zaznacz przekształcenie, a potem jego wykres det(A − λI)." : CH[v] !== s.q ? "Jeszcze nie. Policz strzałki, które nie skręcają: tyle jest miejsc zerowych." : ["Dwa kierunki stoją, więc są dwa miejsca zerowe.", "Jeden kierunek stoi, a miejsce zerowe jest podwójne.", "Obrót skręca każdą strzałkę: wykres nie dotyka osi."][s.q]; }
  });

  add("Podwójna λ, dwa obrazy", {
    ui: { b: sl("wpis nad przekątną", 0, 1, 0.1, 0), t: sl("kierunek x, stopnie", 0, 180, 5, 35) },
    draw: s => { const M = [2, s.b, 0, 2], x = unit(s.t * deg), y = im(M, ...x), c = x[0] * y[1] - x[1] * y[0], ok = abs(c) < 1e-3; return [ax([-3.6, 3.6, -2.3, 2.6], { at: [12, 6, 400, 248], eq: true }, map(24, i => { const u = unit(i * PI / 12), w = im(M, ...u), g = abs(u[0] * w[1] - u[1] * w[0]) < 1e-3; return [ln(...u, ...w, g ? "g" : "r", g ? 4 : 1.5), pt(...w, g ? "g" : "m", 3)]; }), circ(0, 0, 1, "m", null, 0, 1), ar(0, 0, ...y, "a", 4), ar(0, 0, ...x, "n", 5)), mx(470, 40, [[2, s.b], [0, 2]], { cw: 46 }), tx(520, 136, ok ? "x nie skręca" : "x skręca", ok ? "g" : "a", { b: true, size: 20 }), tx(520, 180, s.b ? "jeden kierunek własny" : "każdy kierunek własny", "i", { b: true, size: 17 }), tx(520, 206, "λ = 2 podwójna", "m")]; },
    msg: s => s.b ? "Złote kreski zostały tylko na osi poziomej, choć λ = 2 nadal jest podwójna." : "Każda strzałka tylko się podwaja. Dodaj niewielki wpis nad przekątną."
  });

  add("Oś i równik", {
    ui: { t: sl("obrót kuli, stopnie", 0, 360, 5, 0), k: seg("Zaznacz", ["oś", "równik", "płaszczyzna pionowa", "prosta ukośna"], 1) },
    draw: s => { const S = space(s, [210, 135], 90, 420), a = s.t * deg, r = v => [cos(a) * v[0] - sin(a) * v[1], sin(a) * v[0] + cos(a) * v[1], v[2]], ring = (g, n = 48) => map(n + 1, i => g(i * 2 * PI / n)), ok = s.k < 2 || (s.k === 2 ? s.t % 180 === 0 : s.t % 360 === 0);
      return [S.orbit(), circ(210, 135, 90, "n", "n", 0.08), map(4, i => S.pl(ring(t => r([cos(t) * cos(i * PI / 4), cos(t) * sin(i * PI / 4), sin(t)])), "r", 1.3)), s.k === 1 && [S.poly(ring(t => [cos(t), sin(t), 0]), "s", { op: 0.25 }), S.ar([0, 0, 0], r([1, 0, 0]), "a", 4)], S.ln([0, 0, -1.3], [0, 0, 1.3], s.k ? "m" : "g", s.k ? 1.5 : 5), s.k === 2 && [S.poly(ring(t => [cos(t), 0, sin(t)]), "r", { op: 0.3 }), S.poly(ring(t => r([cos(t), 0, sin(t)])), "s", { op: 0.3 })], s.k === 3 && [S.ln([-0.8, 0, -0.8], [0.8, 0, 0.8], "r", 3), S.ln(r([-0.8, 0, -0.8]), r([0.8, 0, 0.8]), "a", 5)], S.pt(r([0.8, 0, 0.6]), "g", 6),
        tx(530, 90, ok ? "na swoim miejscu" : "przesunięta", ok ? "s" : "a", { b: true, size: 21 }), tx(530, 126, ["jej punkty stoją", "jej punkty się poruszają", "zależy od kąta", "zależy od kąta"][s.k], "m", { size: 16 })]; },
    msg: s => ["Oś to kierunek własny z λ = 1.", "Równik zostaje jako całość, choć strzałka w nim się kręci: to podprzestrzeń niezmiennicza.", "Płaszczyzna pionowa wraca na miejsce dopiero po pół obrotu.", "Prosta ukośna zatacza stożek."][s.k]
  });

  add("Ta sama macierz w lepszych osiach", {
    ui: { k: seg("Siatka", ["zwykła", "własna"]), t: sl("działanie macierzy", 0, 1, 0.02, 0) },
    draw: s => { const P = s.k ? [1, -1, 1, 1].map(v => v * 0.7) : [1, 0, 0, 1], t = s.t, M = [1 + t, t, t, 1 + t], G = mul(M, P); return [ax([-4.4, 4.4, -2.9, 2.9], { at: [12, 6, 380, 248], eq: true }, grid(P, "r", 9), grid(G, "n", 6, 1), poly(Q(P), "m", { op: 0.15 }), poly(Q(G), "a", { op: 0.35 }), ar(0, 0, G[0], G[2], "a", 4), ar(0, 0, G[1], G[3], "a", 4)), s.k ? mx(450, 50, [[3, 0], [0, 1]], { col: "a", name: "D", cw: 44 }) : mx(450, 50, [[2, 1], [1, 2]], { name: "A", cw: 44 }), tx(520, 150, s.k ? "każda oś osobno" : "osie się mieszają", s.k ? "s" : "a", { b: true, size: 20 }), tx(520, 178, s.k ? "razy 3 i razy 1" : "kratka skręca i się pochyla", "m", { size: 16 })]; },
    msg: () => "Przesuń działanie macierzy, potem przełącz siatkę i powtórz to samo przekształcenie."
  });

  add("Setna potęga", {
    s: { x: [-1, 1.6] }, ui: { n: sl("powtórzenia", 0, 12, 1, 1), h: btn("100 razy", s => { s.n = 12; s.far = true; }) },
    draw: s => { const n = s.far && s.n === 12 ? 100 : s.n; if (s.n < 12) s.far = false; const [a, b] = s.x, u = (a + b) / 2, v = (a - b) / 2, X = k => [u * pow(1.5, k) + v * pow(0.5, k), u * pow(1.5, k) - v * pow(0.5, k)], y = X(n), L = hypot(...y), z = L > 4 ? 4 / L : 1, x3 = X(n).map(q => q * z); s.u = u;
      return [ax([-5.6, 5.6, -3.6, 3.6], { at: [12, 6, 400, 248], eq: true }, ln(-9, -9, 9, 9, "g", 1.5, true), ln(-9, 9, 9, -9, "s", 1.5, true), map(min(n, 12), k => { const p = X(k); return hypot(...p) < 6 && ar(0, 0, ...p, "n", 1.5); }), ar(0, 0, ...x3, "a", 5), drag(a, b, setv(s, "x", 0.1, 2.5), "n", { step: 0.1, lab: "wektor początkowy" })), tx(525, 44, `liczba kroków: ${n}`, "i", { b: true, size: 20 }), tx(525, 84, "wzdłuż złotej osi (λ = 1,5)", "g"), tx(525, 108, `${f(u)} · 1,5${sup(n)} = ${n > 40 && u ? "ogromnie" : f(u * pow(1.5, n))}`, "g", { b: true, size: 16 }), tx(525, 146, "wzdłuż zielonej osi (λ = 0,5)", "s"), tx(525, 170, `${f(v * pow(0.5, n), 4)}`, "s", { b: true, size: 17 }), z < 1 && tx(525, 220, "strzałka pokazana w skrócie", "m", { size: 14 })]; },
    msg: s => abs(s.u) < 1e-9 ? "Start dokładnie na zielonej osi: złotej składowej nie ma i wektor gaśnie." : "Przeciągnij wektor początkowy i powtarzaj macierz: wygrywa kierunek o największym |λ|."
  });

  add("Cztery kroki diagonalizacji", {
    ui: { n: steps(5) },
    draw: s => { const n = s.n; return [flow([["wielomian", "(2 − λ)² − 1"], ["wartości", "3 i 1"], ["wektory", "(1, 1), (1, −1)"], ["macierze", "P i D"]].map((c, i) => i <= n ? c : [c[0], "?"]), { y: 14, h: 66, on: min(n, 3), size: 15 }), mx(56, 112, [[2, 1], [1, 2]], { name: "A", hl: n === 0 && [1, 1, 2, 2] }), tx(180, 145, "=", "i", { size: 22 }), mx(205, 112, n > 1 ? [[1, 1], [1, -1]] : [["?", "?"], ["?", "?"]], { col: "n", name: "P" }), mx(322, 112, n > 0 ? [[3, 0], [0, 1]] : [["?", 0], [0, "?"]], { col: "a", name: "D" }), mx(440, 112, n > 3 ? [["½", "½"], ["½", "−½"]] : [["?", "?"], ["?", "?"]], { col: "n", name: "P⁻¹", cw: 40 }), n > 3 && tx(320, 212, "A¹⁰⁰ = P D¹⁰⁰ P⁻¹: do potęgi podnosi się tylko 3 i 1", "g", { b: true, size: 18 })]; },
    msg: s => ["Wyznacznik A − λI daje wielomian λ² − 4λ + 3.", "Miejsca zerowe to wartości własne. Trafią na przekątną D.", "Dla λ = 3 kierunek (1, 1), dla λ = 1 kierunek (1, −1). To kolumny P.", "P zmienia osie, D rozciąga każdą z nich osobno.", "Zmiana osi, proste działanie i powrót."][s.n]
  });

  add("Cień cienia", {
    ui: { k: seg("Przedmiot", ["dom", "piłka", "drzewo"]), a: sl("kierunek światła", -1, 1, 0.1, 0), n: seg("Rzutów", ["0", "1", "2", "3"], 1) },
    draw: s => { const G = 212, p = ([x, y]) => x + s.a * (G - y), P = [[[180, 140], [180, 90], [225, 50], [270, 90], [270, 140]], map(32, i => [225 + 42 * cos(i * PI / 16), 95 + 42 * sin(i * PI / 16)]), [[215, 145], [215, 115], [175, 115], [225, 35], [275, 115], [235, 115], [235, 145]]][s.k], X = P.map(p), a = min(...X), b = max(...X); return [map(5, i => ar(165 + 30 * i - 40 * s.a, 6, 165 + 30 * i, 34, "g", 1.6)), ln(20, G, 620, G, "m", 3), poly(P, "n", { op: 0.35 }), s.n > 0 && [P.filter((_, i) => X[i] === a || X[i] === b).map(q => ln(...q, p(q), G, "m", 1.3, true)), ln(a, G, b, G, "a", 9), tx((a + b) / 2, 240, s.n > 1 ? `cień po ${s.n} rzutach` : "cień", "a", { b: true, size: 17 })], tx(525, 80, s.n > 1 ? "P · P = P" : s.n ? "P" : "przed rzutem", "i", { b: true, size: 24 }), s.n > 1 && tx(525, 114, "nic się nie zmieniło", "s", { b: true, size: 17 })]; },
    msg: s => s.n > 1 ? "Cień leży już na ziemi, więc kolejny rzut go nie rusza." : "Powtórz rzut. Zmień też przedmiot i kierunek światła."
  });

  add("Najbliższy punkt", {
    s: { p: [2, 3.6], t: 1.2 }, ui: { b: tog("Pokaż rzut") },
    draw: s => { const [a, b] = s.p, k = (a + 0.5 * b) / 1.25, q = [s.t, s.t / 2], d = hypot(a - q[0], b - q[1]), m = hypot(a - k, b - k / 2), an = acos(clamp(((a - q[0]) * 2 + b - q[1]) / d / sqrt(5), -1, 1)) / deg; s.ok = abs(s.t - k) < 0.03; const c = s.ok ? "s" : "a";
      return [ax([-1, 7, -0.8, 4.4], { at: [12, 6, 390, 248], eq: true, tk: 1 }, fn(x => x / 2, { col: "n" }), s.b && [ln(a, b, k, k / 2, "g", 3, true), pt(k, k / 2, "g", 7)], ln(a, b, ...q, c, 4), drag(...q, (x, y) => { s.t = clamp(rnd((x + 0.5 * y) / 1.25, 0.04), -0.8, 6.8); }, c, { step: 0.04, lab: "miejsce na prostej" }), drag(a, b, (x, y) => { s.p = [clamp(rnd(x, 0.2), 0, 5), clamp(rnd(y, 0.2), 0, 4)]; }, "g", { step: 0.2, lab: "punkt" })), tx(525, 80, `odległość ${f(d, 3)}`, c, { b: true, size: 21 }), d > 0.02 && tx(525, 114, `kąt z prostą ${f(an, 0)}°`, "i", { size: 18 }), s.b && tx(525, 156, `rzut: ${f(m, 3)}`, "g", { b: true, size: 18 })]; },
    msg: s => s.ok ? "Najkrótszy odcinek jest prostopadły do prostej: to rzut ortogonalny." : "Przesuwaj miejsce na niebieskiej prostej, aż odcinek będzie najkrótszy."
  });

  const KIND = [["diagonalna", [[1.4, 0], [0, 0.7]], "osie na miejscu"], ["symetryczna", [[1, 0.5], [0.5, 1]], "osie prostopadłe"], ["ortogonalna", [[0.8, -0.6], [0.6, 0.8]], "długości zostają"], ["rzut", [[0.5, 0.5], [0.5, 0.5]], "wszystko na prostej"]], ORD = [2, 0, 3, 1];
  add("Rodzaje macierzy", {
    s: { q: 0, m: [-1, -1, -1, -1] },
    draw: s => [KIND.map(([n, M], i) => { const x = 12 + 157 * i; return hit(n, () => { s.q = i; }, rc(x, 4, 146, 82, s.q === i ? "g" : "w", s.q === i ? "g" : "r", 0.2, 1.5, 6), tx(x + 73, 21, n, "i", { b: true }), mx(x + 28, 28, M, { cw: 42 })); }),
      ORD.map((k, i) => { const x = 12 + 157 * i, M = KIND[k][1].flat(); return hit(`obraz ${i + 1}`, () => { s.m[s.q] = i; }, rc(x, 116, 146, 140, "w", "r", 1, 1.5, 6), ax([-1.7, 1.7, -1.6, 1.6], { at: [x + 5, 121, 136, 130], eq: true, axes: false }, k === 3 ? ln(-2, -2, 2, 2, "n", 7) : grid(M, "n", 6), k < 3 && sq(M, "a"), s.m.some((v, q) => v === i && q === k) && [k === 0 && [ln(-3, 0, 3, 0, "g", 3), ln(0, -3, 0, 3, "g", 3)], (k === 1 || k === 3) && [ln(-3, -3, 3, 3, "g", 3), ln(-3, 3, 3, -3, "g", 3)]])); }),
      s.m.map((v, i) => v >= 0 && ln(85 + 157 * i, 87, 85 + 157 * v, 115, ORD[v] === i ? "s" : "a", 5, ORD[v] !== i))],
    msg: s => { const v = s.m[s.q]; return v < 0 ? "Zaznacz macierz, a potem siatkę, którą ona tworzy." : ORD[v] !== s.q ? "Jeszcze nie. Kolumny macierzy to nowe boki kratki." : `Zgadza się: ${KIND[s.q][2]}${s.q === 2 ? ", a osi własnych rzeczywistych nie ma." : ". Złote kreski to osie własne."}`; }
  });

  add("Obrócona elipsa", {
    ui: { t: sl("obróć osie, stopnie", 0, 90, 1, 0) },
    draw: s => { const best = atan2(1, 2) / deg, c = cos(s.t * deg), n = sin(s.t * deg), A = 5 * c * c - 4 * c * n + 8 * n * n, B = 5 * n * n + 4 * c * n + 8 * c * c, M = 2 * (-5 * c * n - 2 * (c * c - n * n) + 8 * c * n), ok = abs(s.t - best) < 0.8; s.ok = ok; const e = t => [(6 * cos(t) - 2 * sin(t)) / sqrt(5), (3 * cos(t) + 4 * sin(t)) / sqrt(5)];
      const mid = ok ? "" : ` ${M < 0 ? "−" : "+"} ${f(abs(M), 1)}uv`; return [ax([-4.2, 4.2, -2.8, 2.8], { at: [12, 6, 380, 248], eq: true, tk: 1 }, par(t => e(t)[0], t => e(t)[1], { fill: "a" }), ln(-6 * c, -6 * n, 6 * c, 6 * n, ok ? "g" : "n", 3), ln(6 * n, -6 * c, -6 * n, 6 * c, ok ? "g" : "n", 3), tx(3.4 * c, 3.4 * n, "u", ok ? "g" : "n", { b: true, size: 18, dy: -8, halo: true }), tx(-2.4 * n, 2.4 * c, "v", ok ? "g" : "n", { b: true, size: 18, dx: 12, halo: true })), tx(520, 40, "5x² − 4xy + 8y² = 36", "i", { size: 18 }), mx(470, 56, [[5, -2], [-2, 8]], { cw: 40 }), tx(520, 152, "w nowych osiach", "m"), tx(520, 180, `${ok ? 4 : f(A, 1)}u²${mid} + ${ok ? 9 : f(B, 1)}v² = 36`, ok ? "g" : "n", { b: true, size: 18 }), ok && tx(520, 212, "wartości własne 4 i 9", "g")]; },
    msg: s => s.ok ? "Składnik mieszany znika na osiach symetrii elipsy. To kierunki własne macierzy." : "Obracaj osie u i v, aż zniknie składnik uv."
  });

  add("Trzecia strzałka z dwóch", {
    s: { x: [0.8, -0.1] }, ui: { c: sl("ile razy Ax", 0, 6, 0.5, 2), d: sl("ile razy x", -5, 5, 0.5, 0) },
    draw: s => { const x = s.x, y = im(A0, ...x), z = im(A0, ...y), p = y.map(v => v * s.c), q = p.map((v, i) => v + s.d * x[i]), ok = s.c === 4 && s.d === -3, hitz = hypot(q[0] - z[0], q[1] - z[1]) < 0.02; s.ok = ok; s.only = hitz && !ok; return [ax([-7.5, 7.5, -4.6, 5], { at: [12, 6, 390, 248], eq: true, tk: 2 }, ln(0, 0, ...p, "s", 3, true), ar(...p, ...q, "n", 3, true), ar(0, 0, ...z, "a", 5), ar(0, 0, ...y, "s", 4), pt(...q, "g", 7), tx(...z, "A²x", "a", { b: true, size: 17, dy: -10, halo: true }), tx(...y, "Ax", "s", { b: true, size: 17, dx: 14, dy: 16, halo: true }), ln(0, 0, ...x, "n", 5), drag(...x, setv(s, "x", 0.1, 1.2), "n", { step: 0.1, lab: "wektor x" })), tx(520, 90, `${f(s.c)} · Ax ${s.d < 0 ? "−" : "+"} ${f(abs(s.d))} · x`, "i", { b: true, size: 20 }), tx(520, 126, hitz ? "= A²x" : "≠ A²x", hitz ? "s" : "a", { b: true, size: 24 }), ok && tx(520, 170, "λ² = 4λ − 3", "g", { b: true, size: 18 })]; },
    msg: s => s.ok ? "Teraz przesuwaj x: te same współczynniki 4 i −3 działają dla każdego wektora." : s.only ? "Dla tego x pasuje, ale przesuń wektor i sprawdź, czy dalej się zgadza." : "Dobierz dwa współczynniki tak, żeby złoty punkt trafił w koniec A²x."
  });

  add("Potęgi i odwrotność z jednego wzoru", {
    ui: { k: seg("Krok", ["A²", "A³", "A⁻¹"], -1), c: tog("Sprawdź mnożeniem") },
    draw: s => { const k = s.k, R = [["przenieś 4A − 3I na drugą stronę", "A² = 4A − 3I", [[5, 4], [4, 5]], "4 · 2 − 3 = 5,  4 · 1 = 4"], ["pomnóż przez A i wstaw A²", "A³ = 4A² − 3A = 13A − 12I", [[14, 13], [13, 14]], "13 · 2 − 12 = 14,  13 · 1 = 13"], ["pomnóż przez A⁻¹", "A⁻¹ = (4I − A) / 3", [["2/3", "−1/3"], ["−1/3", "2/3"]], "(4 − 2) / 3 = 2/3,  −1/3"]][k]; return [card(150, 6, 340, 44, null, "A² − 4A + 3I = 0", { size: 21 }), mx(20, 6, [[2, 1], [1, 2]], { name: "A" }), k >= 0 && [ar(320, 54, 320, 86, "a"), tx(336, 76, R[0], "m", { an: "start", size: 16 }), card(150, 90, 340, 46, null, R[1], { size: 20, on: true }), tx(240, 180, R[3], "i", { size: 17 }), mx(410, 152, R[2], { col: "a", cw: 50 }), s.c && tx(320, 236, ["A · A: 2·2 + 1·1 = 5,  2·1 + 1·2 = 4", "A² · A: 5·2 + 4·1 = 14,  5·1 + 4·2 = 13", "A · A⁻¹: 2·2/3 − 1·1/3 = 1,  −2·1/3 + 1·2/3 = 0"][k], "s", { b: true, size: 17 })]]; },
    msg: s => s.k < 0 ? "Wybierz krok: z jednego wzoru wychodzą potęgi i odwrotność." : "Każda potęga macierzy 2×2 to kombinacja A oraz I."
  });

  add("Wielomian z macierzy", {
    ui: { o: seg("Zapis", ["złożony", "rozłożony"]), l: sl("λ", -3, 3, 0.5, 2) }, s: { c: 0 },
    draw: s => { const E = [["λ² + 2λ", "3"], ["λ", "λ² − 1"]], C = [[[1, 0], [0, 1]], [[2, 0], [1, 0]], [[0, 3], [0, -1]]], i = s.c >> 1, j = s.c & 1, hl = [i + 1, j + 1, 1, 1], pick = (a, b) => { s.c = 2 * a + b; }, L = s.l, v = C.map((M, q) => M[i][j] * [L * L, L, 1][q]);
      return [s.o ? [tx(28, 73, "λ²", "a", { size: 21, b: true }), mx(46, 40, C[0], { col: "a", hl, hit: pick, cw: 46 }), tx(186, 73, "+ λ", "n", { size: 21, b: true }), mx(214, 40, C[1], { col: "n", hl, hit: pick, cw: 46 }), tx(340, 73, "+", "s", { size: 21, b: true }), mx(362, 40, C[2], { col: "s", hl, hit: pick, cw: 46 })] : mx(130, 40, E, { cw: 92, hl, hit: pick }), tx(560, 73, `λ = ${f(L)}`, "g", { b: true, size: 19 }), tx(320, 146, `wpis ${E[i][j]}`, "i", { b: true, size: 20 }), tx(320, 182, `${f(C[0][i][j])} · λ² + ${C[1][i][j]} · λ + ${C[2][i][j] < 0 ? "(−1)" : C[2][i][j]}`, "n", { size: 19 }), tx(320, 218, `= ${v.map((q, k) => k && q < 0 ? `(${f(q)})` : f(q)).join(" + ")} = ${f(sum(v))}`, "a", { b: true, size: 19 })]; },
    msg: s => s.o ? "Wielomian, którego współczynniki są macierzami. Kliknij inny wpis." : "Macierz, której wpisy są wielomianami. Kliknij wpis, a potem rozłóż macierz."
  });
})();
