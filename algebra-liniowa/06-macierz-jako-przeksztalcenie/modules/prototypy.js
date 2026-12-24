// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, seq, map, ln, ar, pt, tx, poly, circ, rc, par, pn, ax, im, mul, grid, sq, mx,
    tb, drag, hit, space, sl, seg, btn, steps } = lcProto;
  const { sin, cos, acos, atan2, sqrt, abs, floor, hypot, PI, E } = Math;

  const Rot = t => [cos(t), -sin(t), sin(t), cos(t)], mm = (x, y, M, o) => mx(x, y, [[M[0], M[1]], [M[2], M[3]]], { cw: 58, ...o }), dg = t => f(t * 180 / PI, 0) + "°";
  const near = (P, Q) => P.every((v, i) => abs(v - Q[i]) < 1e-9);

  add("Rozciągnij zdjęcie", {
    s: { a: 1.5, b: 1.3, p: [0.7, 0.8] },
    draw: s => { const M = [s.a, 0, 0, s.b], q = im(M, ...s.p); return [ax([-0.5, 3.2, -0.5, 2.4], { at: [10, 8, 290, 190], eq: true, tk: 1 }, grid(), sq(undefined, "m"), drag(...s.p, (x, y) => { s.p = [clamp(rnd(x, 0.1), 0, 1), clamp(rnd(y, 0.1), 0, 1)]; }, "g", { step: 0.1, lab: "zaznaczony punkt" })), ar(303, 100, 335, 100, "m"), ax([-0.5, 3.2, -0.5, 2.4], { at: [340, 8, 290, 190], eq: true, tk: 1 }, grid(), sq(M), pt(...q, "g", 7), drag(s.a, s.b, (x, y) => { s.a = clamp(rnd(x, 0.1), 0.2, 3); s.b = clamp(rnd(y, 0.1), 0.2, 2.3); }, "a", { step: 0.1, lab: "róg zdjęcia" })),
      tx(155, 230, `(${f(s.p[0])}; ${f(s.p[1])})`, "g", { b: true, size: 18 }), tx(485, 230, `(${f(s.a)} · ${f(s.p[0])};  ${f(s.b)} · ${f(s.p[1])}) = (${f(q[0])}; ${f(q[1])})`, "g", { b: true, size: 16 })]; },
    msg: () => "Ciągnij za bordowy róg zdjęcia i za złoty punkt. Przepis jest jeden dla wszystkich punktów."
  });

  add("Trzy wejścia, dwa wyjścia", {
    ui: { x: sl("x", 0, 1.5, 0.1, 1), y: sl("y", 0, 1.5, 0.1, 1), z: sl("z", 0, 1.5, 0.1, 1) },
    draw: s => { const T = v => [v[0] + 0.5 * v[2], v[1] + 0.4 * v[2]], S = space(s, [545, 95], 48, 190, 150), V = (a, b, c) => [a * s.x, b * s.y, c * s.z], E = []; for (const [a, b, c] of [[0, 0, 0], [1, 1, 0], [1, 0, 1], [0, 1, 1]]) E.push([[a, b, c], [1 - a, b, c]], [[a, b, c], [a, 1 - b, c]], [[a, b, c], [a, b, 1 - c]]);
      const o = T([s.x, s.y, s.z]); return [S.orbit(), S.axes(1.6), E.map(([p, q]) => S.ln(V(...p), V(...q), "n", 2)), S.pt([s.x, s.y, s.z], "g", 6), rc(100, 50, 190, 130, "g", "g", 0.2, 2, 8), mx(125, 88, [[1, 0, 0.5], [0, 1, 0.4]], { cw: 46 }), ["x", "y", "z"].map((n, i) => [tx(38, 86 + 40 * i, `${n} = ${f(s[n])}`, "n", { b: true }), ar(74, 80 + 40 * i, 98, 80 + 40 * i, "n", 2)]), ["u", "v"].map((n, i) => [ar(292, 95 + 50 * i, 318, 95 + 50 * i, "a", 2), tx(362, 101 + 50 * i, `${n} = ${f(o[i])}`, "a", { b: true })]), tx(195, 210, "2 wiersze × 3 kolumny", "m"),
        ax([-0.2, 2.5, -0.2, 2.3], { at: [450, 158, 180, 96], eq: true }, E.map(([p, q]) => ln(...T(V(...p)), ...T(V(...q)), "a", 1.5)), pt(...o, "g", 6))]; },
    msg: () => "Wchodzą trzy liczby, wychodzą dwie. Bryła u góry i jej płaski rysunek na dole to te same punkty."
  });

  add("Co zrobi ta macierz?", {
    s: { on: Array(6).fill(0) }, h: 290, ui: { z: btn("Zasłoń", s => { s.on = Array(6).fill(0); }), n: btn("Odsłoń wszystkie", s => { s.on = Array(6).fill(1); }) },
    draw: s => [[2, 0, 0, 1], [-1, 0, 0, 1], [1, 1, 0, 1], [0, -1, 1, 0], [1, 0, 0, 0], [0, 0, 0, 0]].map((M, i) => { const x = 10 + 209 * (i % 3), y = 6 + 142 * floor(i / 3), on = s.on[i]; return hit("odsłoń wynik", () => { s.on[i] = 1 - on; }, rc(x, y, 200, 134, "w", "r", 1, 1.5, 6), mx(x + 8, y + 40, [[M[0], M[1]], [M[2], M[3]]], { cw: 30 }), ax([-1.3, 2.2, -0.4, 1.7], { at: [x + 80, y + 10, 114, 92], eq: true }, sq(undefined, "r", false), on && [i < 4 ? sq(M) : i === 4 ? ln(0, 0, 1, 0, "a", 6) : pt(0, 0, "a", 7), i < 5 && ar(0, 0, M[0], M[2], "n", 2.5), i < 4 && ar(0, 0, M[1], M[3], "s", 2.5)], !on && tx(0.5, 0.5, "?", "m", { size: 26, dy: 8 })), tx(x + 100, y + 124, on ? ["rozciągnięcie", "odbicie", "ścinanie", "obrót", "rzut na prostą", "wszystko do zera"][i] : "zgadnij z kolumn", on ? "a" : "m", { b: !!on, size: 14 })); }),
    msg: () => "Pierwsza kolumna mówi, dokąd trafi strzałka e₁, druga: dokąd e₂. Zgadnij i kliknij."
  });

  const FL = [(x, y, k) => im(Rot(0.7 * k), x, y), (x, y, k) => [x + 0.7 * k * y, y], (x, y, k) => [x + 0.7 * k, y + 0.5 * k], (x, y, k) => { const r = 1 + k * (1.35 / (1 + 0.35 * (x * x + y * y)) - 1); return [x * r, y * r]; }];
  add("Cztery filtry", {
    ui: { t: sl("siła filtra", 0, 1, 0.05, 0) }, s: { g: [-1, -1, -1, -1] },
    draw: s => map(4, i => { const at = pn(i + 1, 4, 180), F = (x, y) => FL[i](x, y, s.t), u = seq(-1, 1, 0.5), good = i < 2, z = F(0, 0);
      return [ax([-1.9, 1.9, -1.9, 1.9], { at, eq: true }, u.map(k => [par(t => F(t, k)[0], t => F(t, k)[1], { a: -1, b: 1, w: 2, n: 30 }), par(t => F(k, t)[0], t => F(k, t)[1], { a: -1, b: 1, w: 2, col: "n", n: 30 })]), pt(...z, "g", 6)), tx(at[0] + 73, 192, ["obrót", "ścinanie", "przesunięcie", "rybie oko"][i], "i", { b: true }), ["macierz", "nie"].map((t, j) => hit(`${t}`, () => { s.g[i] = j; }, rc(at[0] + 2 + 74 * j, 202, 68, 28, s.g[i] === j ? ((j === 0) === good ? "s" : "a") : "w", "r", s.g[i] === j ? 0.3 : 1, 1.5, 5), tx(at[0] + 36 + 74 * j, 221, t, "i", { size: 14 })))]; }),
    msg: s => s.g.every(v => v >= 0) ? (s.g.every((v, i) => (v === 0) === (i < 2)) ? "Zgadza się. Przesunięcie rusza zero, a rybie oko wygina linie." : "Sprawdź dwie rzeczy: czy złote zero zostaje w miejscu i czy linie są proste.") : "Zwiększ siłę filtra i zdecyduj, które działania są macierzami."
  });

  add("Dwie drogi do tego samego punktu", {
    ui: { k: seg("Filtr", ["obrót", "ścinanie", "przesunięcie"]) }, s: { u: [1.5, 0.5], v: [0.5, 1.5] },
    draw: s => { const T = [p => im(Rot(0.5), ...p), p => im([1, 0.6, 0, 1], ...p), p => [p[0] + 0.8, p[1] + 0.6]][s.k], add2 = (p, q) => [p[0] + q[0], p[1] + q[1]], w = add2(s.u, s.v), A = T(w), B = add2(T(s.u), T(s.v)), same = hypot(A[0] - B[0], A[1] - B[1]) < 0.01, L = [-1.8, 5, -0.6, 4.4], set = q => (x, y) => { s[q] = [clamp(rnd(x, 0.25), 0, 2), clamp(rnd(y, 0.25), 0, 1.75)]; };
      return [ax(L, { at: pn(1, 2, 215, 18), eq: true, tk: 1, ti: "najpierw dodaj, potem filtr" }, ar(0, 0, ...w, "m"), ar(...s.u, ...w, "s", 1.5, true), ar(0, 0, ...s.u, "n", 2), ar(0, 0, ...s.v, "s", 2), ar(...w, ...A, "a", 2, true), pt(...A, "g", 9), drag(...s.u, set("u"), "n", { step: 0.25, lab: "u" }), drag(...s.v, set("v"), "s", { step: 0.25, lab: "v" })),
        ax(L, { at: pn(2, 2, 215, 18), eq: true, tk: 1, ti: "najpierw filtr, potem dodaj" }, ar(0, 0, ...T(s.u), "n"), ar(0, 0, ...T(s.v), "s", 2), ar(...T(s.u), ...B, "s", 3), !same && circ(...A, 0.25, "g", null, 0, 2, true), pt(...B, same ? "g" : "a", 9)), tx(320, 246, same ? "T(u + v) = T(u) + T(v)" : "T(u + v) ≠ T(u) + T(v)", same ? "s" : "a", { b: true, size: 19 })]; },
    msg: s => s.k === 2 ? "Przesunięcie doliczyło się dwa razy, więc drogi się rozchodzą." : "Przeciągnij u i v. Obie drogi kończą się w tym samym punkcie."
  });

  add("Sztuczka z jedynką", {
    ui: { e: seg("Dopisana liczba", ["1", "0"]) }, s: { t: [3, 2] },
    draw: s => { const w = s.e ? 0 : 1, d = s.t.map(v => v * w), F = [[0, 0], [1.2, 0], [1.2, 1.2], [0, 1.2]];
      return [mx(12, 80, [[1, 0, s.t[0]], [0, 1, s.t[1]], [0, 0, 1]], { cw: 40, hl: [1, 3, 2, 1] }), mx(152, 80, [["x"], ["y"], [w]], { cw: 34, on: i => i === 2 ? "g" : null }), tx(208, 125, "=", "i", { size: 22 }), mx(226, 80, [[w ? `x + ${f(s.t[0])}`.replace("+ −", "− ") : "x"], [w ? `y + ${f(s.t[1])}`.replace("+ −", "− ") : "y"], [w]], { cw: 74, col: "a" }), tx(155, 200, w ? "jedynka włącza przesunięcie" : "zero je wyłącza: to kierunek, nie punkt", "g", { b: true }),
        ax([-1.5, 5.5, -1.5, 4.5], { at: [325, 10, 305, 240], eq: true, tk: 1 }, poly(F, "m"), poly(F.map(p => [p[0] + d[0], p[1] + d[1]]), "a"), ar(0, 0, ...d, "g"), drag(...s.t, (x, y) => { s.t = [clamp(rnd(x, 0.5), -1, 4), clamp(rnd(y, 0.5), -1, 3)]; }, "g", { step: 0.5, lab: "przesunięcie" }))]; },
    msg: () => "Przeciągnij koniec strzałki i zobacz, które wpisy macierzy się zmieniają."
  });

  add("Kolumna po kolumnie", {
    ui: { c: seg("Śledź", ["e₁", "e₂"]), k: steps(3) },
    draw: s => { const A = [-0.5, 1, 1, 1], B = [1, 0, 1, 2], P = mul(A, B), e = s.c ? [0, 1] : [1, 0], p1 = im(B, ...e), p2 = im(A, ...p1), pts = [e, p1, p2];
      return [ax([-2.6, 3.4, -0.6, 2.6], { at: [12, 6, 400, 160], eq: true, tk: 1 }, grid(), pts.slice(0, s.k + 1).map((p, i) => [ar(0, 0, ...p, "nga"[i], i === s.k ? 5 : 2.5), i > 0 && ar(...pts[i - 1], ...p, "m", 1.3, true)])), tx(525, 50, ["strzałka na starcie", "po B: kolumna B", "po A: kolumna AB"][s.k], "nga"[s.k], { b: true, size: 18 }), tx(525, 84, `(${f(pts[s.k][0])}; ${f(pts[s.k][1])})`, "i", { size: 20 }),
        mm(60, 188, A, { name: "A", col: s.k === 2 ? "a" : "i" }), mm(240, 188, B, { name: "B", hl: s.k >= 1 ? [1, s.c + 1, 2, 1] : null }), tx(400, 220, "=", "i", { size: 20 }), mx(430, 188, [0, 1].map(i => [0, 1].map(j => j === s.c && s.k < 2 ? "?" : j > s.c ? "?" : P[2 * i + j])), { cw: 58, name: "AB", col: "a", hl: s.k === 2 ? [1, s.c + 1, 2, 1] : null })]; },
    msg: () => "Przejdź trzy kroki dla pierwszej strzałki, potem dla drugiej. Tak powstają kolejne kolumny iloczynu."
  });

  add("Kiedy kolejność nie gra roli", {
    ui: { k: seg("Para", ["dwa obroty", "dwa rozciągnięcia", "obrót i ścinanie", "dwa odbicia"]), g: seg("Twój typ", ["AB = BA", "AB ≠ BA"], -1), t: sl("siła", 0.1, 1.2, 0.1, 0.8) },
    draw: s => { const t = s.t, [A, B] = [[Rot(t), Rot(t / 2 + 0.2)], [[1 + t, 0, 0, 1], [1, 0, 0, 1 + t / 2]], [Rot(t), [1, t, 0, 1]], [[-1, 0, 0, 1], [cos(t), sin(t), sin(t), -cos(t)]]][s.k], X = mul(A, B), Y = mul(B, A), same = near(X, Y), show = s.g >= 0;
      return [ax([-2.6, 2.6, -1.4, 2.2], { at: pn(1, 2, 200, 14), eq: true, ti: "najpierw B, potem A" }, grid(), sq(undefined, "r"), show && sq(X)), ax([-2.6, 2.6, -1.4, 2.2], { at: pn(2, 2, 200, 14), eq: true, ti: "najpierw A, potem B" }, grid(), sq(undefined, "r"), show && sq(Y, "n")), show && tx(320, 236, (same ? "AB = BA" : "AB ≠ BA") + ((s.g === 0) === same ? ", zgodnie z typem" : ", inaczej niż w typie"), (s.g === 0) === same ? "s" : "a", { b: true, size: 19 })]; },
    msg: s => s.g < 0 ? "Najpierw wytypuj, potem zobaczysz oba wyniki." : ["Kąty się dodają, a dodawanie jest przemienne.", "Każde rozciągnięcie działa na inną oś.", "Ścinanie zależy od tego, jak figura już stoi.", "Dwa odbicia dają obrót, a kolejność luster ustala jego kierunek."][s.k]
  });

  add("Dwie strzałki na okręgu", {
    s: { t: 0.6 },
    draw: s => { const c = cos(s.t), d = sin(s.t); return [ax([-1.5, 1.5, -1.25, 1.25], { at: [12, 6, 340, 248], eq: true, tk: 1 }, circ(0, 0, 1, "r"), ln(c, 0, c, d, "a", 1.5, true), ln(0, 0, c, 0, "a", 5), ln(0, d, c, d, "a", 1.5, true), ln(-d, 0, -d, c, "n", 1.5, true), ar(0, 0, c, d, "a", 4), ar(0, 0, -d, c, "n", 4), par(t => 0.28 * cos(t), t => 0.28 * sin(t), { b: s.t, col: "g" }), drag(c, d, (x, y) => { s.t = rnd(atan2(y, x), 0.02); }, "a", { step: 0.06, lab: "e₁ po obrocie" })),
      mx(400, 60, [["cos θ", "−sin θ"], ["sin θ", "cos θ"]], { cw: 84 }), tx(395, 152, "=", "i", { size: 20 }), mx(412, 122, [[c, -d], [d, c]], { cw: 72, on: (i, j) => j ? "n" : "a" }), tx(450, 200, "gdzie e₁", "a", { b: true }), tx(525, 200, "gdzie e₂", "n", { b: true }), tx(486, 236, `θ = ${dg(s.t)}`, "g", { b: true, size: 19 })]; },
    msg: () => "Przeciągnij bordową strzałkę. Kolumny macierzy to współrzędne końców obu strzałek."
  });

  add("Dwa obroty", {
    ui: { a: sl("α, stopnie", -180, 180, 5, 35), b: sl("β, stopnie", -180, 180, 5, 50) },
    draw: s => { const a = s.a * PI / 180, b = s.b * PI / 180, A = (r, p, q, c) => par(t => r * cos(t), t => r * sin(t), { a: p, b: q, col: c, w: 4 }), M = mul(Rot(b), Rot(a)); return [ax([-1.4, 1.4, -1.2, 1.2], { at: [12, 6, 330, 248], eq: true }, circ(0, 0, 1, "r"), ar(0, 0, 1, 0, "m", 2), A(0.4, 0, a, "n"), A(0.52, a, a + b, "g"), ar(0, 0, cos(a), sin(a), "n"), ar(0, 0, cos(a + b), sin(a + b), "a", 4)),
      tx(495, 40, `R(${f(s.b)}°) · R(${f(s.a)}°) = R(${f(s.a + s.b)}°)`, "i", { b: true, size: 18 }), mm(430, 60, M, { cw: 68 }), tx(495, 160, "liczby zespolone", "m"), tx(495, 188, `(${f(cos(b))} ${sin(b) < 0 ? "−" : "+"} ${f(abs(sin(b)))}i)(${f(cos(a))} ${sin(a) < 0 ? "−" : "+"} ${f(abs(sin(a)))}i)`, "i", { size: 16 }), tx(495, 216, `= ${f(cos(a + b))} ${sin(a + b) < 0 ? "−" : "+"} ${f(abs(sin(a + b)))}i`, "a", { b: true, size: 18 })]; },
    msg: () => "Pierwsza kolumna iloczynu macierzy i iloczyn liczb zespolonych to ten sam punkt."
  });

  add("Mapa przekształceń", {
    ui: { k: seg("Przekształcenie", ["obrót", "odbicie", "ścinanie", "rozciąganie", "rzut"]), t: sl("siła", 0, 1, 0.05, 0.6) },
    draw: s => { const t = s.t, a = PI / 2 * t, M = [Rot(a), [cos(a), sin(a), sin(a), -cos(a)], [1, 1.2 * t, 0, 1], [1 + t, 0, 0, 1], [1, 0, 0, 1 - t]][s.k], n1 = hypot(M[0], M[2]), n2 = hypot(M[1], M[3]), det = M[0] * M[3] - M[1] * M[2], cs = n1 * n2 ? (M[0] * M[1] + M[2] * M[3]) / n1 / n2 : 0, d1 = hypot(M[0] + M[1], M[2] + M[3]);
      const R = [["bok e₁", 1, n1], ["bok e₂", 1, n2], ["przekątna", sqrt(2), d1], ["pole", 1, abs(det)]];
      return [ax([-1.8, 2.6, -1.2, 1.9], { at: [12, 6, 320, 248], eq: true, tk: 1 }, grid(), sq(undefined, "r"), n2 > 1e-9 && abs(det) > 1e-9 ? sq(M) : ln(0, 0, 1, 0, "a", 6)), tb(350, 14, [["", "było", "jest", ""], ...R.map(([n, a0, b0]) => [n, a0, b0, abs(a0 - b0) < 0.005 ? "=" : "≠"]), ["kąt e₁, e₂", "90°", n2 > 1e-9 ? dg(acos(clamp(cs, -1, 1))) : "–", abs(cs) < 0.005 && n2 > 1e-9 ? "=" : "≠"]], { cw: [100, 60, 60, 40], rh: 36, size: 16, hl: R.map((r, i) => abs(r[1] - r[2]) < 0.005 ? i + 1 : 0).filter(Boolean) })]; },
    msg: s => ["Obrót zachowuje wszystko.", "Odbicie zachowuje długości, kąty i pola, zmienia tylko orientację.", "Ścinanie zachowuje pole, ale nie kąty.", "Rozciąganie zmienia długości i pola.", "Rzut zgniata pole do zera."][s.k]
  });
})();
