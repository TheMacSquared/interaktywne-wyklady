// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, map, ln, ar, pt, tx, poly, pl, circ, rc, fn, pn, ax, im, mul, sq, mx, card,
    drag, hit, space, sl, seg, tog, btn, steps } = lcProto;
  const { sin, cos, log10, sqrt, abs, round, floor, PI, E, min, max } = Math;

  const Rot = t => [cos(t), -sin(t), sin(t), cos(t)], det2 = M => M[0] * M[3] - M[1] * M[2], quad = M => [[0, 0], [1, 0], [1, 1], [0, 1]].map(p => im(M, ...p));
  const det = m => m.length === 1 ? m[0][0] : m[0].reduce((a, v, j) => a + (j % 2 ? -1 : 1) * v * det(m.slice(1).map(q => q.filter((_, l) => l !== j))), 0);
  const setv = (s, q, st, x0, x1, y0, y1) => (x, y) => { s[q] = [clamp(rnd(x, st), x0, x1), clamp(rnd(y, st), y0, y1)]; };

  add("Skąd ad − bc", {
    ui: { t: sl("przesuń kawałki", 0, 1, 0.02, 0) }, s: { u: [4, 1], v: [1, 3] },
    draw: s => { const [a, c] = s.u, [b, d] = s.v, W = a + b, H = c + d, t = s.t, T = (P, dx, dy, col) => poly(P.map(p => [p[0] + dx * t, p[1] + dy * t]), col, { op: 0.35 });
      // Dolny trójkąt i prostokąt idą do góry, lewy i jego prostokąt w prawo: zostaje a·d bez b·c.
      return [ax([-0.4, 7, -0.4, 5.6], { at: [12, 6, 360, 248], eq: true, tk: 1 }, rc(0, 0, W, H, null, "m", 0, 1.5), poly([[0, 0], [a, c], [W, H], [b, d]], "a", { op: 0.15 }), T([[0, 0], [a, 0], [a, c]], b, d, "n"), T([[b, d], [W, H], [b, H]], 0, 0, "n"), T([[0, 0], [b, d], [0, d]], a, c, "s"), T([[a, c], [W, H], [W, c]], 0, 0, "s"), T([[a, 0], [W, 0], [W, c], [a, c]], 0, 0, "g"), T([[0, d], [b, d], [b, H], [0, H]], 0, 0, "g"),
        drag(a, c, setv(s, "u", 0.5, 2, 5, 0, 1.5), "a", { step: 0.5, lab: "pierwszy wektor" }), drag(b, d, setv(s, "v", 0.5, 0, 1.5, 2, 4), "a", { step: 0.5, lab: "drugi wektor" })),
        tx(505, 40, `prostokąt: ${f(W)} · ${f(H)} = ${f(W * H)}`, "i", { size: 16 }), tx(505, 68, `niebieskie: ${f(a)} · ${f(c)} = ${f(a * c)}`, "n", { size: 16 }), tx(505, 96, `zielone: ${f(b)} · ${f(d)} = ${f(b * d)}`, "s", { size: 16 }), tx(505, 124, `złote: 2 · ${f(b)} · ${f(c)} = ${f(2 * b * c)}`, "g", { size: 16 }), tx(505, 172, `zostaje ${f(W * H - a * c - b * d - 2 * b * c)}`, "a", { b: true, size: 22 }), tx(505, 208, `ad − bc = ${f(a)} · ${f(d)} − ${f(b)} · ${f(c)}`, "a", { size: 17 })]; },
    msg: s => s.t > 0.98 ? "Niebieskie trójkąty złożyły się w prostokąt a × c, zielone w b × d. Rachunek na polach daje ad − bc." : "Przesuń kawałki: pary trójkątów składają się w prostokąty. Wektory można przeciągać."
  });

  add("Pochylone pudełko", {
    ui: { z: sl("wysokość trzeciego wektora", -1.6, 1.6, 0.1, 1.2), x: sl("jego pochylenie", -1, 1, 0.1, 0.3) },
    draw: s => { const S = space(s, [210, 150], 62, 420), a = [1.6, 0, 0], b = [0.2, 1.5, 0], w = [s.x, 0.3, s.z], P = (i, j, k) => [0, 1, 2].map(q => i * a[q] + j * b[q] + k * w[q]), F = (p, q, r, t, col) => ({ pts: [p, q, r, t], col, op: 0.28 }), V = 2.4 * s.z;
      return [S.orbit(), S.faces([F(P(0, 0, 0), P(1, 0, 0), P(1, 1, 0), P(0, 1, 0), "n"), F(P(0, 0, 1), P(1, 0, 1), P(1, 1, 1), P(0, 1, 1), "a"), F(P(0, 0, 0), P(1, 0, 0), P(1, 0, 1), P(0, 0, 1), "g"), F(P(0, 1, 0), P(1, 1, 0), P(1, 1, 1), P(0, 1, 1), "g"), F(P(0, 0, 0), P(0, 1, 0), P(0, 1, 1), P(0, 0, 1), "g"), F(P(1, 0, 0), P(1, 1, 0), P(1, 1, 1), P(1, 0, 1), "g")]), S.ar([0, 0, 0], a, "n", 4), S.ar([0, 0, 0], b, "n", 4), S.ar([0, 0, 0], w, "a", 5), tx(525, 100, `det = ${f(V)}`, abs(V) < 0.01 ? "a" : "i", { b: true, size: 26 }), tx(525, 134, `objętość = ${f(abs(V))}`, "m", { size: 17 })]; },
    msg: s => abs(s.z) < 0.01 ? "Trzeci wektor leży w płaszczyźnie dwóch pierwszych: pudełko się spłaszczyło, a wyznacznik jest zerem." : "Opuść trzeci wektor. Pochylenie samo nie zmienia objętości. Tło można obracać."
  });

  add("Rozwinięcie wzdłuż wiersza", {
    s: { i: 1, j: 1 }, ui: { r: seg("Rozwijaj wzdłuż", ["wiersza", "kolumny"]) },
    draw: s => { const M = [[2, 1, 5, 3], [0, 3, 0, 0], [4, 2, 1, 1], [1, 0, 2, 6]], L = s.r ? M.map(r => r[s.j]) : M[s.i], nz = L.filter(Boolean).length, k = L.findIndex(Boolean), i = s.r ? k : s.i, j = s.r ? s.j : k, sub = M.filter((_, a) => a !== i).map(r => r.filter((_, b) => b !== j)), T = L.map((v, q) => { const a = s.r ? q : s.i, b = s.r ? s.j : q; return v ? ((a + b) % 2 ? "−" : "+") + ` ${v} · M${"₁₂₃₄"[a]}${"₁₂₃₄"[b]}` : null; }).filter(Boolean);
      return [mx(30, 40, M, { cw: 46, hl: s.r ? [1, s.j + 1, 4, 1] : [s.i + 1, 1, 1, 4], hit: (a, b) => { s.i = a; s.j = b; } }), tx(125, 176, `niezerowych: ${nz}`, "g", { b: true, size: 17 }), tx(440, 40, nz === 1 ? "zostaje jeden składnik" : `mniejszych wyznaczników: ${nz}`, nz === 1 ? "s" : "a", { b: true, size: 18 }), tx(440, 72, T.join("  "), "i", { size: 15 }), tx(300, 135, "np.", "m"), mx(330, 96, sub, { cw: 40, name: `M${"₁₂₃₄"[i]}${"₁₂₃₄"[j]}` }), tx(520, 142, `= ${f(det(sub))}`, "i", { size: 18, an: "start" }), tx(320, 225, `det = ${f(det(M))}`, "a", { b: true, size: 22 })]; },
    msg: () => "Kliknij wpis, żeby wybrać jego wiersz albo kolumnę. Wynik jest zawsze ten sam, różni się ilość pracy."
  });

  add("Pochylona talia", {
    s: { k: 0 },
    draw: s => { const n = 12, h = 14, B = 190, H = n * h, sh = s.k * H; return [ln(10, 216, 420, 216, "m", 3), map(n, i => rc(60 + s.k * h * i, 214 - h * (i + 1), B, h - 1.5, "a", "a", 0.25, 1.2, 2)), ln(60, 220, 60, 214 - H - 8, "r", 1, true), ln(45, 214, 45, 214 - H, "g", 3), tx(30, 214 - H / 2, "h", "g", { b: true, size: 19 }), tx(155, 240, "podstawa", "m"), drag(60 + sh + B, 214 - H, x => { s.k = clamp(rnd((x - 60 - B) / H, 0.05), 0, 1); }, "n", { step: 9, lab: "góra talii" }),
      [["podstawa", 5, "i"], ["wysokość", 3, "g"], ["bok", 3 * sqrt(1 + s.k * s.k), "n"], ["pole", 15, "a"]].map(([t, v, c], i) => tx(455, 70 + 40 * i, `${t}: ${f(v)}`, c, { an: "start", b: true, size: 19 }))]; },
    msg: () => "Przeciągnij górę talii. Bok się wydłuża, a podstawa, wysokość i pole stoją."
  });

  add("Trzy operacje na wierszach", {
    ui: { k: seg("Operacja", ["zamiana wierszy", "w₂ · c", "w₂ + c · w₁"]), c: sl("c", -2, 2, 0.25, 1.5), g: seg("Twój typ: wyznacznik", ["zmieni znak", "razy c", "bez zmian"], -1) },
    draw: s => { const A = [3, 1, 1, 2], c = s.c, B = [[1, 2, 3, 1], [3, 1, c, 2 * c], [3, 1, 1 + 3 * c, 2 + c]][s.k], show = s.g >= 0, R = M => [[0, 0], [M[0], M[1]], [M[0] + M[2], M[1] + M[3]], [M[2], M[3]]];
      return [ax([-6, 11, -5, 7], { at: [12, 6, 340, 248], eq: true, tk: 2 }, poly(R(A), "r", { op: 0.6, col: "m" }), show && [poly(R(B), "a"), ar(0, 0, B[0], B[1], "n"), ar(0, 0, B[2], B[3], "s")], !show && [ar(0, 0, 3, 1, "n"), ar(0, 0, 1, 2, "s")]), mx(380, 36, [[3, 1], [1, 2]], { cw: 44 }), tx(520, 68, "det = 5", "i", { b: true, size: 19, an: "start" }), show && [ar(424, 96, 424, 124, "m", 2), mx(380, 132, [[B[0], B[1]], [B[2], B[3]]], { cw: 50 }), tx(520, 164, `det = ${f(det2(B))}`, "a", { b: true, size: 19, an: "start" }), tx(490, 226, s.g === s.k ? "Twój typ się zgadza" : "inaczej niż w typie", s.g === s.k ? "s" : "a", { b: true, size: 17 })]]; },
    msg: s => s.g < 0 ? "Wybierz operację i wytypuj, co zrobi z wyznacznikiem." : ["Te same strzałki w odwrotnej kolejności: pole bez zmian, znak przeciwny.", "Jeden bok jest c razy dłuższy, więc pole też.", "Pole się pochyla jak talia kart, podstawa i wysokość zostają."][s.k]
  });

  add("Wyścig rachunków", {
    ui: { n: sl("rozmiar macierzy n", 2, 20, 1, 3), v: seg("Komputer", ["10⁹ działań/s", "10¹⁵ działań/s"]) },
    draw: s => { let F = 1; for (let i = 2; i <= s.n; i++) F *= i; const full = F * (s.n - 1), el = round((s.n ** 3 - s.n) / 3), sp = s.v ? 1e15 : 1e9, big = v => v < 1e6 ? f(round(v)) : f(v / 10 ** floor(log10(v)), 1) + " · 10" + String(floor(log10(v))).split("").map(d => "⁰¹²³⁴⁵⁶⁷⁸⁹"[d]).join(""), T = v => { const t = v / sp; return t < 1e-3 ? "mniej niż milisekunda" : t < 1 ? "ułamek sekundy" : t < 60 ? f(t, 0) + " s" : t < 3600 ? f(t / 60, 0) + " min" : t < 86400 ? f(t / 3600, 0) + " godz." : t < 3.15e7 ? f(t / 86400, 0) + " dni" : big(t / 3.15e7) + " lat"; }, w = v => 24 * log10(v + 1);
      return [[["pełne rozwinięcie", full, "a"], ["eliminacja", el, "n"]].map(([n, v, c], i) => { const y = 30 + 100 * i; return [tx(20, y, n, c, { an: "start", b: true, size: 17 }), rc(20, y + 12, w(v), 26, c, c, 0.4), tx(30 + w(v), y + 31, big(v), c, { an: "start", b: true, size: 17 }), tx(20, y + 60, "czas: " + T(v), "m", { an: "start" })]; }), tx(320, 246, "liczba mnożeń, długość paska w skali logarytmicznej", "m", { size: 13 })]; },
    msg: s => s.n < 5 ? "Dla małych macierzy różnica jest niewielka. Powiększaj n." : "Pełne rozwinięcie ma n! składników. Eliminacja potrzebuje mniej więcej n³/3 mnożeń."
  });

  add("Dwa kroki, dwie skale", {
    ui: { a: sl("A: rozciągnij wszerz", -2, 3, 0.5, 2), b: sl("B: rozciągnij wzwyż", -2, 3, 0.5, 1.5), h: sl("B: pochyl", -1, 1, 0.25, 0.5), o: seg("Kolejność", ["najpierw A", "najpierw B"]) },
    draw: s => { const A = [s.a, 0, 0, 1], B = [1, s.h, 0, s.b], P = s.o ? B : A, Q = s.o ? A : B, E = mul(Q, P), L = [-3.4, 4.6, -3.2, 3.6];
      return [[[1, 0, 0, 1], P, E].map((M, i) => [ax(L, { at: pn(i + 1, 3, 196), eq: true, tk: i ? 2 : 1 }, abs(det2(M)) < 1e-9 ? pl(quad(M), "mna"[i], 5) : sq(M, "mna"[i])), tx(110 + 208 * i, 214, `pole ${f(det2(M))}`, "mna"[i], { b: true, size: 19 })]), tx(214, 26, `× ${f(det2(P))}`, "g", { b: true, size: 17, halo: true }), tx(422, 26, `× ${f(det2(Q))}`, "g", { b: true, size: 17, halo: true }), tx(320, 248, `${f(det2(Q))} · ${f(det2(P))} = ${f(det2(E))}`, "i", { b: true, size: 18 })]; },
    msg: () => "Zamień kolejność. Kształt końcowy bywa inny, a pole zawsze to samo. Minus oznacza odwróconą orientację."
  });

  add("Dwa lustra", {
    ui: { a: sl("kąt pierwszego lustra", 0, 180, 5, 90), b: sl("kąt drugiego lustra", 0, 180, 5, 0), k: steps(3) },
    draw: s => { const L = d => { const t = d * PI / 90; return [cos(t), sin(t), sin(t), -cos(t)]; }, A = L(s.a), E = mul(L(s.b), A), m = (d, c) => ln(-5 * cos(d * PI / 180), -5 * sin(d * PI / 180), 5 * cos(d * PI / 180), 5 * sin(d * PI / 180), c, 4), an = ((2 * (s.b - s.a)) % 360 + 360) % 360;
      return [ax([-2.8, 2.8, -1.7, 1.7], { at: [12, 6, 400, 248], eq: true }, s.k > 0 && m(s.a, "g"), s.k > 1 && m(s.b, "v"), sq([1.3, 0, 0, 1.3], "m"), s.k > 0 && sq(A.map(v => 1.3 * v)), s.k > 1 && sq(E.map(v => 1.3 * v), "s")), tx(525, 70, "start: det = 1", "m", { size: 17, b: true }), s.k > 0 && tx(525, 110, "jedno lustro: det = −1", "a", { size: 17, b: true }), s.k > 1 && [tx(525, 150, "dwa lustra: det = +1", "s", { size: 17, b: true }), tx(525, 182, `to obrót o ${f(an)}°`, "s", { size: 17 })]]; },
    msg: () => "Po jednym odbiciu litera F jest nie do odczytania, po dwóch wraca. Kąt obrotu to podwojony kąt między lustrami."
  });

  add("Wnioski z jednego wzoru", {
    ui: { d: sl("det A", 0.5, 2.5, 0.25, 1.5), k: seg("Wyrażenie", ["det(A²)", "det(A⁻¹)", "det(2A)", "det(A + B)"]), o: tog("Pokaż wynik") },
    draw: s => { const d = s.d, V = [d * d, 1 / d, 4 * d][s.k], bx = (x, v, c, t) => { const a = 48 * sqrt(v); return [rc(x, 206 - a, a, a, c, c, 0.3), tx(x + a / 2, 232, t, c, { b: true, size: 16 })]; };
      return [bx(40, d, "m", `det A = ${f(d)}`), s.k < 3 ? (s.o ? [bx(230, V, "a", f(V)), tx(520, 90, ["(det A)²", "1 / det A", "2² · det A"][s.k], "a", { b: true, size: 26 }), tx(520, 125, ["skala dwa razy z rzędu", "skala cofnięta", "oba boki razy 2"][s.k], "m", { size: 16 })] : tx(320, 130, "?", "a", { size: 60, b: true })) : s.o ? [tx(420, 50, "obie macierze B mają det B = 1", "i", { size: 16 }), card(250, 70, 180, 90, "B = I", [`A + B: ${f((d + 1) * 2)}`], { size: 18 }), card(445, 70, 180, 90, "B = −I", [`A + B: ${f((d - 1) * 0)}`], { size: 18 }), tx(437, 196, "różne wyniki, więc wzoru nie ma", "a", { b: true, size: 17 }), tx(437, 220, `(tu A = diag(${f(d)}; 1))`, "m", { size: 14 })] : tx(320, 130, "?", "a", { size: 60, b: true })]; },
    msg: () => "Najpierw przewidź liczbę albo rozmiar pola, potem odsłoń."
  });

  add("Czego nie da się cofnąć", {
    ui: { k: seg("Przekształcenie", ["obrót", "ścinanie", "rzut na prostą"]), o: tog("Pokaż, skąd przyszedł") }, s: { t: 0.6, u: 0.5 },
    draw: s => { const M = [Rot(0.6), [1, 0.8, 0, 1], [0.8, 0.4, 0.4, 0.2]][s.k], L = [-1.5, 2.4, -0.7, 1.9], R = s.k === 2, q = im(M, s.t, s.u), wt = q[0] / 0.8;
      return [ax(L, { at: pn(1, 2, 215, 18), eq: true, ti: "przed", tk: 1 }, sq(undefined, "m"), s.o && (R ? ln(wt - 3, 6, wt + 3, -6, "g", 5) : pt(s.t, s.u, "g", 9))), ax(L, { at: pn(2, 2, 215, 18), eq: true, ti: "po (przeciągnij punkt)", tk: 1 }, R ? [ln(-3, -1.5, 5, 2.5, "r", 2), ln(0, 0, 1.2, 0.6, "a", 6)] : sq(M), drag(...q, (x, y) => { if (R) { const h = clamp(rnd((2 * x + y) / 2.5, 0.05), 0, 1.2); s.t = min(1, h / 0.8); s.u = (h / 0.8 - s.t) * 2; s.u = min(1, max(0, (h - 0.8 * s.t) / 0.4)); } else { const d = det2(M); s.t = clamp(rnd((M[3] * x - M[1] * y) / d, 0.05), 0, 1); s.u = clamp(rnd((-M[2] * x + M[0] * y) / d, 0.05), 0, 1); } }, "g", { step: 0.05 })),
        tx(320, 246, R ? "det = 0" : `det = ${f(det2(M))}`, R ? "a" : "s", { b: true, size: 18 })]; },
    msg: s => !s.o ? "Wskaż punkt po prawej i odgadnij, skąd przyszedł." : s.k === 2 ? "Każdy punkt złotej prostej trafia w to samo miejsce, więc nie wiadomo, dokąd wrócić." : "Do każdego punktu prowadzi dokładnie jedna droga."
  });

  add("Sześć zdań o jednej macierzy", {
    s: { u: [2, 0.5], v: [0.5, 1.5] }, ui: { z: btn("Zepsuj macierz", s => { s.v = s.u.map(q => q / 2); }), r: btn("Napraw", s => { s.u = [2, 0.5]; s.v = [0.5, 1.5]; }) },
    draw: s => { const M = [s.u[0], s.v[0], s.u[1], s.v[1]], d = det2(M), ok = abs(d) > 1e-9; return [ax([-2.6, 3.4, -2.2, 2.6], { at: [10, 6, 270, 248], eq: true, tk: 1 }, poly(quad(M), ok ? "n" : "a"), ar(0, 0, ...s.u, "n"), ar(0, 0, ...s.v, "s"), drag(...s.u, setv(s, "u", 0.5, -2.5, 3, -2, 2.5), "n", { step: 0.5 }), drag(...s.v, setv(s, "v", 0.5, -2.5, 3, -2, 2.5), "s", { step: 0.5 })),
      [`det A ≠ 0  (jest ${f(d)})`, "A ma odwrotność", "rząd jest pełny", "kolumny są niezależne", "zawsze dokładnie jedno rozwiązanie", "nic się nie zgniata"].map((t, i) => [rc(295, 8 + 41 * i, 335, 34, ok ? "s" : "a", ok ? "s" : "a", 0.13, 1.2, 5), circ(314, 25 + 41 * i, 7, ok ? "s" : "a", ok ? "s" : "w", 1), tx(334, 30 + 41 * i, t, "i", { an: "start" }), tx(620, 30 + 41 * i, ok ? "tak" : "nie", ok ? "s" : "a", { an: "end", b: true })])]; },
    msg: s => abs(s.u[0] * s.v[1] - s.u[1] * s.v[0]) < 1e-9 ? "Wszystkie sześć zdań zgasło naraz." : "Przeciągnij kolumny na jedną prostą. Czy da się zgasić tylko jedno zdanie?"
  });

  add("Z której strony mnożyć", {
    ui: { k: seg("Równanie", ["AX = B", "XA = B", "AXB = C"]) }, s: { g: [-1, -1, -1] },
    draw: s => { const O = [["A⁻¹ z lewej", "A⁻¹ z prawej", "A⁻¹ z obu stron"], ["A⁻¹ z lewej", "A⁻¹ z prawej", "A⁻¹ z obu stron"], ["A⁻¹ z lewej, B⁻¹ z prawej", "B⁻¹ z lewej, A⁻¹ z prawej", "oba z lewej"]][s.k], good = [0, 1, 0][s.k], g = s.g[s.k], W = [["A⁻¹AX = A⁻¹B", "AXA⁻¹ = BA⁻¹", "A⁻¹AXA⁻¹ = A⁻¹BA⁻¹"], ["A⁻¹XA = A⁻¹B", "XAA⁻¹ = BA⁻¹", "A⁻¹XAA⁻¹ = A⁻¹BA⁻¹"], ["A⁻¹AXBB⁻¹ = A⁻¹CB⁻¹", "B⁻¹AXBA⁻¹ = B⁻¹CA⁻¹", "A⁻¹B⁻¹AXB = A⁻¹B⁻¹C"]][s.k], fin = ["X = A⁻¹B", "X = BA⁻¹", "X = A⁻¹CB⁻¹"][s.k];
      return [tx(320, 34, ["AX = B", "XA = B", "AXB = C"][s.k], "i", { b: true, size: 28 }), O.map((t, i) => hit(t, () => { s.g[s.k] = i; }, card(12 + 209 * i, 54, 198, 50, null, t, { on: g === i, size: 14.5 }))), g >= 0 && [tx(320, 150, W[g], "i", { size: 22 }), tx(320, 200, g === good ? fin : "X nie zostało samo", g === good ? "s" : "a", { b: true, size: 24 })]]; },
    msg: s => s.g[s.k] < 0 ? "Wybierz, z której strony pomnożyć przez odwrotność." : "A⁻¹ znika tylko wtedy, gdy stoi tuż obok A."
  });

  add("Dwa równoległoboki", {
    s: { b: [4, 2] },
    draw: s => { const u = [3, 0.5], v = [1, 2], d = 5.5, d1 = s.b[0] * 2 - s.b[1], d2 = 3 * s.b[1] - 0.5 * s.b[0], P = (p, q) => [[0, 0], p, [p[0] + q[0], p[1] + q[1]], q], L = [-3, 6.4, -2.2, 4.8], D = drag(...s.b, setv(s, "b", 0.5, -2, 5, -2, 3), "g", { step: 0.5, lab: "b" });
      return [[["kolumny A", P(u, v), "n", d], ["x₁: b zamiast pierwszej", P(s.b, v), "a", d1], ["x₂: b zamiast drugiej", P(u, s.b), "v", d2]].map(([t, q, c, w], i) => [ax(L, { at: pn(i + 1, 3, 190, 14), eq: true, ti: t, tk: 2 }, poly(q, c), i !== 1 && ar(0, 0, ...u, "n"), i !== 2 && ar(0, 0, ...v, "s"), i > 0 && ar(0, 0, ...s.b, "g"), i > 0 && D), tx(110 + 208 * i, 208, `pole ${f(w)}`, c, { b: true, size: 18 })]), tx(190, 244, `x₁ = ${f(d1)} / 5,5 = ${f(d1 / d)}`, "a", { b: true, size: 18 }), tx(450, 244, `x₂ = ${f(d2)} / 5,5 = ${f(d2 / d)}`, "v", { b: true, size: 18 })]; },
    msg: () => "Przeciągnij b. Gdy orientacja się odwraca, pole i niewiadoma zmieniają znak."
  });

  add("Mały mianownik", {
    ui: { k: sl("nachylenie drugiej prostej", 0, 0.49, 0.01, 0.2), e: tog("Zaburz ją o 0,1 w górę") },
    draw: s => { const x = b => (b - 0.3) / (0.5 - s.k), y = x(1), y2 = x(1.1), g = v => 0.5 * v + 0.3, X = max(6, y * 1.3, s.e ? y2 * 1.15 : 0); return [ax([0, X, 0, X / 2 + 1], { at: [30, 8, 420, 235], tk: X > 60 ? 20 : X > 25 ? 10 : X > 12 ? 5 : 1 }, fn(g), fn(v => s.k * v + 1, { col: "n" }), s.e && fn(v => s.k * v + 1.1, { col: "n", dash: true }), pt(y, g(y), "g", 8), s.e && [pt(y2, g(y2), "g", 8, true), ar(y, g(y), y2, g(y2), "g")]), tx(545, 60, `det = ${f(0.5 - s.k)}`, "i", { b: true, size: 22 }), tx(545, 100, `x = ${f(y)}`, "g", { b: true, size: 19 }), s.e && [tx(545, 130, `po zmianie ${f(y2)}`, "g", { size: 17 }), tx(545, 175, `skok o ${f(y2 - y)}`, "a", { b: true, size: 20 })]]; },
    msg: () => "Włącz zaburzenie i zbliżaj nachylenie do 0,5. Skok to 0,1 podzielone przez wyznacznik."
  });

  add("Gdy wyznacznik jest zerem", {
    ui: { c: sl("prawa strona drugiego równania", 0, 8, 0.5, 6) },
    draw: s => { const D1 = 2 * 4 - 2 * s.c, same = s.c === 4; return [ax([-4, 6, -3, 4], { at: [12, 6, 330, 248], eq: true, tk: 2 }, fn(x => (2 - x) / 2, { w: same ? 9 : 3 }), fn(x => (s.c - 2 * x) / 4, { col: "n" })), tx(490, 38, "x + 2y = 2", "a", { b: true, size: 18 }), tx(490, 66, `2x + 4y = ${f(s.c)}`, "n", { b: true, size: 18 }), tx(490, 110, "W = 1 · 4 − 2 · 2 = 0", "i", { size: 18 }), tx(490, 140, `x = ${f(D1)} / 0`, "a", { b: true, size: 22 }), tx(490, 185, `rz A = 1,  rz [A | b] = ${same ? 1 : 2}`, "i", { size: 17 }), tx(490, 220, same ? "nieskończenie wiele rozwiązań" : "układ sprzeczny", same ? "g" : "a", { b: true, size: 18 })]; },
    msg: s => s.c === 4 ? "Wyszło 0/0, a rozwiązań jest cała prosta. Mówi o tym rząd, nie wzory Cramera." : "Znajdź prawą stronę, przy której proste się pokryją."
  });
})();
