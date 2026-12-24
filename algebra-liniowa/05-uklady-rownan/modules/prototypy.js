// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, map, sum, ln, ar, pt, tx, circ, rc, par, ax, grid, mx, card, who, drag, hit,
    space, sl, num, seg, tog, btn, steps } = lcProto;
  const { sin, cos, sqrt, abs, hypot, E, min } = Math;

  // Prosta a·x + b·y = c przez całe pole; punkt wspólny dwóch prostych albo null.
  const line = (a, b, c, col, w = 3, dash) => { const n = a * a + b * b, x = a * c / n, y = b * c / n; return n > 1e-12 && ln(x - b * 99, y + a * 99, x + b * 99, y - a * 99, col, w, dash); };
  const meet = (p, q) => { const d = p[0] * q[1] - p[1] * q[0]; return abs(d) < 1e-9 ? null : [(p[2] * q[1] - p[1] * q[2]) / d, (p[0] * q[2] - p[2] * q[0]) / d]; };
  const term = (v, name, first) => abs(v) < 1e-9 ? "" : (first ? (v < 0 ? "−" : "") : v < 0 ? " − " : " + ") + (abs(abs(v) - 1) < 1e-9 ? "" : f(abs(v))) + name;
  const eqn = (r, names = "xyz") => { let t = ""; r.slice(0, -1).forEach((v, i) => { t += term(v, names[i], !t); }); return (t || "0") + " = " + f(r[r.length - 1]); };

  add("Dwa rachunki", {
    ui: { k: seg("Drugi rachunek", ["1 kawa, 3 ciastka: 38 zł", "podwojony pierwszy", "4 kawy, 2 ciastka: 70 zł"]) }, s: { p: [6, 14] },
    draw: s => { const B = [[1, 3, 38], [4, 2, 62], [4, 2, 70]][s.k], v = [2 * s.p[0] + s.p[1], B[0] * s.p[0] + B[1] * s.p[1]], bill = (x, r, val, col) => { const ok = abs(val - r[2]) < 0.01; return [rc(x, 14, 142, 168, "w", ok ? "s" : "m", 1, ok ? 3 : 1.5, 3), tx(x + 71, 40, "RACHUNEK", "m", { size: 13 }), tx(x + 14, 74, `${r[0]} × kawa`, "i", { an: "start", size: 16 }), tx(x + 14, 100, `${r[1]} × ciastko`, "i", { an: "start", size: 16 }), tx(x + 128, 140, `${r[2]} zł`, col, { an: "end", size: 21, b: true }), tx(x + 128, 168, `wychodzi ${f(val)}`, ok ? "s" : "a", { an: "end", size: 14 })]; };
      return [bill(12, [2, 1, 31], v[0], "a"), bill(166, B, v[1], "n"), ax([0, 20, 0, 32], { at: [370, 14, 255, 210], tk: 5, xl: "kawa", yl: "ciastko" }, line(2, 1, 31, "a", s.k === 1 ? 8 : 3), line(...B, "n"), drag(...s.p, (x, y) => { s.p = [rnd(x, 0.5), rnd(y, 0.5)]; }, "g", { step: 0.5, lab: "ceny" })), tx(155, 222, `kawa ${f(s.p[0])} zł, ciastko ${f(s.p[1])} zł`, "g", { b: true, size: 17 })]; },
    msg: s => ["Przeciągnij ceny tak, żeby zgadzały się oba rachunki.", "Drugi rachunek nic nie wnosi: pasuje każda para cen z prostej.", "Podwojony pierwszy dałby 62 zł, a tu jest 70. Żadne ceny nie pasują do obu."][s.k]
  });

  add("Dwie proste", {
    s: { a: [1, -1, -0.5], b: [0.7, 1, 1] },
    ui: { a: num("Pierwsza: a", -4, 4, 0.5, 1), b: num("b", -4, 4, 0.5, -1), c: num("c", -4, 4, 0.5, -1), d: num("Druga: a", -4, 4, 0.5, 1), e: num("b", -4, 4, 0.5, 2), g: num("c", -4, 4, 0.5, 2) },
    draw: s => { const P = [s.a, s.b, s.c], Q = [s.d, s.e, s.g], m = meet(P, Q), zero = r => !r[0] && !r[1], same = !m && !zero(P) && !zero(Q) && abs(P[0] * Q[2] - Q[0] * P[2]) + abs(P[1] * Q[2] - Q[1] * P[2]) < 1e-9; s.r = zero(P) || zero(Q) ? 3 : m ? 0 : same ? 1 : 2;
      return [ax([-5, 5, -3.6, 3.6], { at: [12, 6, 340, 248], eq: true, tk: 1 }, line(...P, "a", same ? 8 : 3), line(...Q, "n"), m && pt(...m, "g", 8)), tx(375, 60, eqn(P), "a", { an: "start", size: 20, b: true }), tx(375, 96, eqn(Q), "n", { an: "start", size: 20, b: true }), tx(375, 150, ["jeden punkt wspólny", "ta sama prosta", "równoległe, brak punktów", "to już nie jest prosta"][s.r], "sgam"[s.r], { an: "start", size: 18, b: true }), m && s.r === 0 && tx(375, 182, `(${f(m[0])}; ${f(m[1])})`, "g", { an: "start", size: 18 })]; },
    msg: () => "Wpisz współczynniki ax + by = c tak, żeby proste były równoległe, a potem tak, żeby się pokryły."
  });

  add("Proste się obracają, punkt stoi", {
    s: { M: [[1, 1, 5], [2, -1, 4]] },
    ui: { a: btn("w₂ − 2w₁", s => { const [p, q] = s.M; s.M = [p, q.map((v, i) => v - 2 * p[i])]; }), b: btn("w₂ : (−3)", s => { s.M = [s.M[0], s.M[1].map(v => rnd(v / -3, 1e-6))]; }), c: btn("w₁ − w₂", s => { const [p, q] = s.M; s.M = [p.map((v, i) => rnd(v - q[i], 1e-6)), q]; }), d: btn("w₁ + w₂", s => { const [p, q] = s.M; s.M = [p.map((v, i) => rnd(v + q[i], 1e-6)), q]; }), r: btn("Od nowa", s => { s.M = [[1, 1, 5], [2, -1, 4]]; }) },
    draw: s => { const big = s.M.flat().some(v => abs(v) > 999); if (big) s.M = [[1, 1, 5], [2, -1, 4]]; const [p, q] = s.M, done = "" + p + q === "1,0,30,1,2"; return [ax([-2, 8, -1.5, 5], { at: [12, 6, 360, 248], eq: true, tk: 1 }, line(...p, "a"), line(...q, "n"), pt(3, 2, "g", 8)), mx(420, 40, s.M, { cw: 56 }), ln(420 + 114, 38, 420 + 114, 94, "m", 1.5), tx(505, 140, eqn(p), "a", { size: 18, b: true }), tx(505, 172, eqn(q), "n", { size: 18, b: true }), done && tx(505, 215, "gotowe: x = 3, y = 2", "s", { b: true, size: 18 })]; },
    msg: () => "Wykonuj ruchy w dowolnej kolejności, choćby bez sensu. Proste się zmieniają, złoty punkt ani drgnie. Trzy pierwsze przyciski po kolei kończą sprawę."
  });

  add("Dozwolone i zakazane ruchy", {
    ui: { k: seg("Ruch na wierszach", ["zamień wiersze", "w₂ · 3", "w₂ + 2w₁", "w₂ · 0"]), on: tog("Wykonaj") },
    draw: s => { const A = [[1, 1, 3], [1, -1, 1]], B = !s.on ? A : [[A[1], A[0]], [A[0], [3, -3, 3]], [A[0], [3, 1, 7]], [A[0], [0, 0, 0]]][s.k], bad = s.on && s.k === 3;
      return [ax([-2.5, 5, -2, 3.4], { at: [12, 6, 340, 248], eq: true, tk: 1 }, line(...B[0], "a"), line(...B[1], "n"), bad ? line(1, 1, 3, "g", 10, true) : pt(2, 1, "g", 8)), mx(420, 40, B, { cw: 52 }), tx(505, 130, eqn(B[0]), "a", { size: 18, b: true }), tx(505, 160, eqn(B[1]), "n", { size: 18, b: true }), tx(505, 210, bad ? "przybyło rozwiązań" : "te same rozwiązania", bad ? "a" : "s", { b: true, size: 18 })]; },
    msg: s => ["Cofniesz to drugą zamianą.", "Cofniesz to dzieleniem przez 3.", "Cofniesz to odjęciem 2w₁.", "Równanie zniknęło i nie da się go odzyskać: przez zero nie podzielisz."][s.k]
  });

  // Eliminacja Gaussa krok po kroku: lista stanów [macierz, opis ruchu].
  const gauss = M0 => { let M = M0.map(r => r.slice()); const out = [[M, ""]], sub = "₀₁₂₃₄"; let r = 0; for (let c = 0; c < M[0].length && r < M.length; c++) { let p = r; while (p < M.length && abs(M[p][c]) < 1e-9) p++; if (p === M.length) continue; if (p !== r) { M = M.map(q => q.slice()); [M[p], M[r]] = [M[r], M[p]]; out.push([M, `zamiana w${sub[r + 1]} i w${sub[p + 1]}`]); } for (let i = r + 1; i < M.length; i++) { const k = M[i][c] / M[r][c]; if (abs(k) < 1e-9) continue; M = M.map((q, j) => j === i ? q.map((v, l) => rnd(v - k * M[r][l], 1e-9)) : q.slice()); out.push([M, `w${sub[i + 1]} ${k > 0 ? "−" : "+"} ${abs(abs(k) - 1) < 1e-9 ? "" : f(abs(k)) + " · "}w${sub[r + 1]}`]); } r++; } return out; };
  const rank = M => gauss(M).pop()[0].filter(r => r.some(v => abs(v) > 1e-9)).length;
  const SYS = [[[1, 2, 1, 4], [2, 5, 5, 10], [1, 3, 5, 7]], [[1, 2, 1, 4], [2, 5, 5, 10], [1, 3, 4, 11]], [[1, 2, 1, 4], [2, 5, 5, 10], [1, 3, 4, 6]]];
  add("Trzy zakończenia", {
    ui: { k: seg("Układ", ["A", "B", "C"]), n: btn("Następna operacja", s => { s.n[s.k] = min(s.n[s.k] + 1, gauss(SYS[s.k]).length - 1); }), r: btn("Od nowa", s => { s.n[s.k] = 0; }) }, s: { n: [0, 0, 0] },
    draw: s => { const G = gauss(SYS[s.k]), i = s.n[s.k], M = G[i][0], end = i === G.length - 1, L = M[2], kind = !end ? -1 : L.slice(0, 3).some(v => v) ? 0 : L[3] ? 1 : 2;
      return [mx(40, 70, M, { cw: 56, hl: end ? [3, 1, 1, 4] : null }), ln(40 + 170, 68, 40 + 170, 150, "m", 1.5), map(i, j => tx(40 + 0, 185 + 22 * j, `${j + 1}.  ${G[j + 1][1]}`, "m", { an: "start" })), end && [tx(470, 70, "ostatni wiersz mówi", "m"), tx(470, 104, eqn(L, ["x", "y", "z"]), "i", { b: true, size: 22 }), tx(470, 150, ["jedno rozwiązanie", "układ sprzeczny", "nieskończenie wiele"][kind], "sag"[kind], { b: true, size: 20 })]]; },
    msg: s => s.n[s.k] === gauss(SYS[s.k]).length - 1 ? "Porównaj zakończenia trzech układów." : "Wykonuj operacje i czekaj na ostatni wiersz."
  });


  add("Trzecia mieszanka", {
    ui: { a: sl("porcje A (70% orzechów)", 0, 6, 1, 0), b: sl("porcje B (30% orzechów)", 0, 6, 1, 0), z: seg("Zamówienie", ["4 porcje, 50%", "6 porcji, 40%", "5 porcji, 80%"]) },
    draw: s => { const [N, q] = [[4, 0.5], [6, 0.4], [5, 0.8]][s.z], n = s.a + s.b, o = 0.7 * s.a + 0.3 * s.b, jar = (x, m, p, t) => { const h = 25 * m; return [rc(x - 48, 40, 96, 160, "w", "i", 1, 2, 8), m > 0 && [rc(x - 46, 198 - h * p, 92, h * p, "a", null, 0.5), rc(x - 46, 198 - h, 92, h * (1 - p), "n", null, 0.35)], tx(x, 26, t, "i", { b: true })]; }, ok = n === N && abs(o / n - q) < 1e-9;
      return [jar(90, s.a, 0.7, "mieszanka A"), jar(215, s.b, 0.3, "mieszanka B"), tx(152, 128, "+", "i", { size: 28 }), ar(275, 120, 325, 120, "m"), jar(390, n > 6 ? 6 : n, n ? o / n : 0, "w worku"), jar(555, N, q, "zamówienie"), tx(390, 222, n ? `${n} porcji, ${f(100 * o / n, 0)}% orzechów` : "pusto", ok ? "s" : "i", { b: true, size: 13 }), tx(555, 222, `${N} porcji, ${100 * q}% orzechów`, "i", { b: true, size: 13 }), rc(20, 240, 12, 12, "a", null, 0.5), tx(38, 251, "orzechy", "m", { an: "start", size: 13 }), rc(110, 240, 12, 12, "n", null, 0.35), tx(128, 251, "rodzynki", "m", { an: "start", size: 13 }), n > 6 && tx(390, 251, "worek ma 6 porcji", "a", { size: 13 })]; },
    msg: s => { const [N, q] = [[4, 0.5], [6, 0.4], [5, 0.8]][s.z], n = s.a + s.b; if (n === N && abs((0.7 * s.a + 0.3 * s.b) / n - q) < 1e-9) return "Zamówienie gotowe. Waga i skład to dwa równania na dwie liczby porcji."; return s.z === 2 ? "Najbogatsza mieszanka ma 70% orzechów, więc 80% nie da się złożyć." : "Dosyp porcje tak, żeby zgadzały się i waga, i skład."; }
  });

  const V2 = (s, q, m = 4) => (x, y) => { const v = [clamp(rnd(x, 0.5), -m, m), clamp(rnd(y, 0.5), -3, 3)]; if (v[0] || v[1]) s[q] = v; };
  add("Złóż wektor z dwóch innych", {
    ui: { a: sl("ile u", -4, 4, 0.5, 1), b: sl("ile v", -4, 4, 0.5, 1), p: btn("Ustaw równolegle", s => { s.v = s.u.map(q => q * -0.5); }), r: btn("Od nowa", s => { s.u = [2, 0.5]; s.v = [0.5, 1.5]; }) }, s: { u: [2, 0.5], v: [0.5, 1.5], c: [5, 3.5] },
    draw: s => { const p = s.u.map(q => q * s.a), e = [p[0] + s.b * s.v[0], p[1] + s.b * s.v[1]], ok = hypot(e[0] - s.c[0], e[1] - s.c[1]) < 0.01, d = s.u[0] * s.v[1] - s.u[1] * s.v[0]; s.ok = ok; s.d = d;
      return [ax([-6.5, 8, -4, 5], { at: [12, 6, 400, 248], eq: true, tk: 2 }, grid(undefined, "r", 12, 0.7), abs(d) < 1e-9 && line(s.u[1], -s.u[0], 0, "g", 8), ar(0, 0, ...p, "n", 2, true), ar(...p, ...e, "s", 2, true), circ(...s.c, 0.35, ok ? "s" : "a", null, 0, 3), drag(...s.c, (x, y) => { s.c = [rnd(x, 0.5), rnd(y, 0.5)]; }, "a", { step: 0.5, lab: "cel" }), pt(...e, "i", 6), ar(0, 0, ...s.u, "n", 4), ar(0, 0, ...s.v, "s", 4), drag(...s.u, V2(s, "u"), "n", { step: 0.5, lab: "u" }), drag(...s.v, V2(s, "v"), "s", { step: 0.5, lab: "v" })),
        tx(525, 80, `${f(s.a)} · u ${s.b < 0 ? "−" : "+"} ${f(abs(s.b))} · v`, "i", { b: true, size: 22 }), tx(525, 120, `= (${f(e[0])}; ${f(e[1])})`, "i", { size: 18 }), tx(525, 156, `cel: (${f(s.c[0])}; ${f(s.c[1])})`, ok ? "s" : "a", { b: true, size: 18 })]; },
    msg: s => abs(s.d) < 1e-9 ? "Strzałki są równoległe i sięgają tylko złotej prostej. Cel poza nią jest nieosiągalny." : s.ok ? "Trafione. Przesuń cel: przy różnych kierunkach zawsze da się do niego dojść." : "Dobierz, ile razy wziąć u i v, żeby trafić w cel."
  });

  add("Trzecia strzałka", {
    s: { u: [3, 1], v: [1, 2], w: [-2, 1.5] },
    draw: s => { const d = s.u[0] * s.v[1] - s.u[1] * s.v[0], a = (s.w[0] * s.v[1] - s.w[1] * s.v[0]) / d, b = (s.u[0] * s.w[1] - s.u[1] * s.w[0]) / d, ok = abs(d) > 1e-9, p = s.u.map(q => q * a); s.dep = !ok;
      return [ax([-5, 5, -3.2, 3.2], { at: [12, 6, 400, 248], eq: true, tk: 1 }, ok && [ln(0, 0, ...p, "n", 6, true), ln(...p, ...s.w, "s", 6, true)], ar(0, 0, ...s.u, "n"), ar(0, 0, ...s.v, "s"), ar(0, 0, ...s.w, "a", 4), drag(...s.u, V2(s, "u"), "n", { step: 0.5, lab: "u" }), drag(...s.v, V2(s, "v"), "s", { step: 0.5, lab: "v" }), drag(...s.w, V2(s, "w"), "a", { step: 0.5, lab: "w" })),
        tx(525, 90, "w =", "a", { b: true, size: 20 }), tx(525, 124, ok ? `${f(a)} · u ${b < 0 ? "−" : "+"} ${f(abs(b))} · v` : "u i v są równoległe", ok ? "i" : "g", { b: true, size: 18 }), tx(525, 170, ok ? "trzecia jest zbędna" : "już druga jest zbędna", "m", { size: 16 })]; },
    msg: () => "Spróbuj ustawić trzy strzałki tak, żeby w nie dało się złożyć z u i v."
  });

  add("Trzech świadków", {
    ui: { n: seg("Zeznań wysłuchano", ["1", "2", "3"], 0), k: seg("Trzecie zeznanie", ["2x + 2y = 8", "x + 2y = 6", "x + 2y = 9"]) },
    draw: s => { const E = [[1, 1, 4], [1, -1, 0], [[2, 2, 8], [1, 2, 6], [1, 2, 9]][s.k]], on = E.slice(0, s.n + 1), rA = rank(on.map(r => r.slice(0, 2))), rB = rank(on);
      return [E.map((e, i) => { const said = i <= s.n, note = i === 0 ? "pierwsza wiadomość" : i === 1 ? "nowa wiadomość" : ["powtarza pierwszego", "wynika z dwóch poprzednich", "zaprzecza poprzednim"][s.k]; return [who(50, 66 + 82 * i, said ? "ans"[i] : "r"), said && [card(90, 20 + 82 * i, 180, 42, null, eqn(e), { size: 18 }), tx(180, 80 + 82 * i, note, i === 2 && s.k === 2 ? "a" : "m", { size: 13 })]]; }),
        ax([-1.5, 5.5, -1.5, 5.5], { at: [300, 8, 330, 215], tk: 1 }, on.map((e, i) => line(...e, "ans"[i], i === 0 && s.n === 2 && s.k === 0 ? 8 : 3)), rA === 2 && rA === rB && pt(2, 2, "g", 9)), tx(465, 248, rA < rB ? "zostaje: nic" : rA === 2 ? "zostaje: jeden punkt (2; 2)" : "zostaje: cała prosta", rA < rB ? "a" : "i", { b: true, size: 16 })]; },
    msg: s => s.n < 2 ? "Każde zeznanie zawęża możliwości. Wysłuchaj następnego." : ["Trzy równania, ale tylko dwie niezależne informacje.", "Trzecia prosta przechodzi przez ten sam punkt: x + 2y to suma tego, co już wiemy.", "Trzecie zeznanie kłóci się z poprzednimi."][s.k]
  });

  const RM = [[[1, 2, 0, 3], [2, 5, 4, 7], [1, 3, 6, 9]], [[1, 2, 0, 3], [2, 4, 1, 10], [1, 2, 1, 7]], [[1, 2, 3, 1], [2, 4, 6, 2], [-1, -2, -3, -1]]];
  add("Schodki", {
    ui: { k: seg("Macierz", ["A", "B", "C"]), g: seg("Twój typ rzędu", ["1", "2", "3"], -1), n: btn("Następny krok", s => { s.n[s.k] = min(s.n[s.k] + 1, gauss(RM[s.k]).length - 1); }) }, s: { n: [0, 0, 0] },
    draw: s => { const G = gauss(RM[s.k]), i = s.n[s.k], M = G[i][0], end = i === G.length - 1, piv = M.map(r => r.findIndex(v => abs(v) > 1e-9)), r = piv.filter(p => p >= 0).length, w = 60;
      return [mx(50, 66, M, { cw: w }), end && map(r, k => { const y = 66 + 26 * (k + 1), x = 52 + piv[k] * w, x2 = 52 + (k + 1 < r ? piv[k + 1] : 4) * w; return [ln(x, y - 26, x, y, "a", 3), ln(x, y, x2, y, "a", 3)]; }), i > 0 && tx(170, 180, G[i][1], "m", { size: 17 }), end ? [tx(470, 100, `rząd = ${r}`, "a", { b: true, size: 28 }), tx(470, 140, `niezerowe wiersze: ${r}`, "m", { size: 16 }), s.g >= 0 && tx(470, 180, s.g + 1 === r ? "Twój typ się zgadza" : `Twój typ: ${s.g + 1}`, s.g + 1 === r ? "s" : "a", { b: true })] : tx(470, 110, "ile wierszy zostanie?", "m", { size: 18 })]; }
  });

  add("Okno na minor", {
    ui: { n: seg("Rozmiar okna", ["1 × 1", "2 × 2", "3 × 3"], 1), k: seg("Macierz", ["A", "B"]) }, s: { r: 0, c: 0 },
    draw: s => { const M = [[[1, 2, 0, 3], [2, 4, 1, 1], [3, 6, 1, 4]], [[1, 2, 0, 3], [0, 1, 4, 1], [2, 4, 1, 7]]][s.k], n = s.n + 1; s.r = min(s.r, 3 - n); s.c = min(s.c, 4 - n); const W = M.slice(s.r, s.r + n).map(q => q.slice(s.c, s.c + n)), det = m => m.length === 1 ? m[0][0] : m[0].reduce((a, v, j) => a + (j % 2 ? -1 : 1) * v * det(m.slice(1).map(q => q.filter((_, l) => l !== j))), 0), d = det(W); s.d = d; s.nz = map(4 - n, i => map(5 - n, j => det(M.slice(i, i + n).map(q => q.slice(j, j + n))))).flat().filter(Boolean).length;
      return [mx(50, 70, M, { cw: 60, hl: [s.r + 1, s.c + 1, n, n], hit: (i, j) => { s.r = min(i, 3 - n); s.c = min(j, 4 - n); } }), ar(310, 110, 360, 110, "m"), mx(380, 110 - 13 * n, W, { cw: 40, name: "det" }), tx(560, 116, `= ${f(d)}`, d ? "s" : "a", { b: true, size: 22, an: "start", dx: n === 3 ? 0 : -20 }), tx(170, 180, "kliknij, gdzie ma stać lewy górny róg okna", "m", { size: 14 })]; },
    msg: s => (s.d ? `Znaleziony niezerowy minor rozmiaru ${s.n + 1}, więc rząd wynosi co najmniej ${s.n + 1}.` : "Ten minor jest zerem. Przesuń okno.") + (s.n === 2 && !s.nz ? " Wszystkie okna 3 × 3 dają zero, więc rząd to najwyżej 2." : "")
  });

  add("Czy cel jest w zasięgu?", {
    ui: { z: sl("wysokość b nad płaszczyzną", -1.6, 1.6, 0.1, 1), dep: tog("Kolumny równoległe"), t: sl("obróć b", 0, 6.2, 0.1, 0.6) },
    draw: s => { const S = space(s, [215, 135], 64, 430), u = [1.2, 0.2, 0], v = s.dep ? [-0.9, -0.15, 0] : [-0.2, 1.1, 0], b = [1.1 * cos(s.t), 1.1 * sin(s.t), s.z], q = 1.5, off = s.dep ? abs(b[0] * 0.2 - b[1] * 1.2) / hypot(1.2, 0.2) : 0; s.ok = abs(s.z) < 0.01 && off < 0.08;
      const k = s.dep ? (b[0] * 1.2 + b[1] * 0.2) / 1.48 : 0, foot = s.dep ? [1.2 * k, 0.2 * k, 0] : [b[0], b[1], 0];
      return [S.orbit(), s.dep ? S.ln([-1.8, -0.3, 0], [1.8, 0.3, 0], "g", 7) : S.poly([[-q, -q, 0], [q, -q, 0], [q, q, 0], [-q, q, 0]], "n", { op: 0.15 }), S.ln(b, foot, "m", 2, true), S.pt(foot, "m", 4), S.ar([0, 0, 0], u, "n", 4), S.ar([0, 0, 0], v, "s", 4), S.ar([0, 0, 0], b, s.ok ? "s" : "a", 4), S.tx(b, "b", "a", { size: 18 }), S.tx(u, "k₁", "n"), S.tx(v, "k₂", "s"),
        card(440, 60, 190, 110, s.ok ? "jest rozwiązanie" : "brak rozwiązań", [`rz A = ${s.dep ? 1 : 2}`, `rz [A | b] = ${(s.dep ? 1 : 2) + (s.ok ? 0 : 1)}`], { on: s.ok, size: 17 })]; },
    msg: () => "Opuść b na płaszczyznę kolumn. Potem ustaw kolumny równolegle: cel musi trafić w prostą. Tło można obracać."
  });

  add("Trzy przypadki w języku rzędu", {
    s: { q: 0, g: [-1, -1, -1] }, ui: { q: seg("Rysunek", ["1", "2", "3"]) },
    draw: s => { const Q = [[-1, 1, 0.5], [-0.8, 1, -1.5], [-0.8, 1, 0]], T = [[2, 2], [1, 2], [1, 1]], O = [[1, 1], [1, 2], [2, 2]], g = s.g[s.q], ok = g >= 0 && "" + O[g] === "" + (s.q === 0 ? T[0] : T[s.q]);
      return [ax([-4, 4, -3, 3], { at: [12, 6, 330, 248], eq: true, tk: 1 }, line(-0.8, 1, 0, "a", s.q === 2 ? 8 : 3), line(...(s.q === 0 ? [1, 1, 1] : Q[s.q]), "n"), s.q === 0 && pt(0.556, 0.444, "g", 8)), O.map((o, i) => hit(`rząd A ${o[0]}, rząd rozszerzonej ${o[1]}`, () => { s.g[s.q] = i; }, card(370, 14 + 62 * i, 258, 52, null, `rz A = ${o[0]},  rz [A | b] = ${o[1]}`, { size: 17, on: g === i }))),
        g >= 0 && tx(500, 226, ok ? ["zgadza się: jedno rozwiązanie", "zgadza się: brak rozwiązań", "zgadza się: jeden parametr"][s.q] : "nie ten", ok ? "s" : "a", { b: true, size: 17 })]; },
    msg: () => "Dopasuj parę rzędów do rysunku. A to współczynniki, [A | b] to macierz razem z prawą stroną."
  });

  add("Trzy pomiary", {
    ui: { e: sl("błąd pomiaru", 0, 1, 0.05, 0.5), o: tog("Pokaż najlepsze przybliżenie") }, s: { p: [1.5, 1] },
    draw: s => { const c = [0.5, 0.2], N = [[0.45, -0.89], [0.67, 0.74], [0.95, -0.32]].map(([a, b], i) => { const h = hypot(a, b); return [a / h, b / h, (a * c[0] + b * c[1]) / h + s.e * [0.6, -0.5, 0.7][i]]; }), err = p => sqrt(sum(N.map(r => (r[0] * p[0] + r[1] * p[1] - r[2]) ** 2)));
      const A = N.reduce((a, r) => [a[0] + r[0] * r[0], a[1] + r[0] * r[1], a[2] + r[1] * r[1], a[3] + r[0] * r[2], a[4] + r[1] * r[2]], [0, 0, 0, 0, 0]), best = meet([A[0], A[1], A[3]], [A[1], A[2], A[4]]);
      return [ax([-3, 4, -2.2, 2.4], { at: [12, 6, 400, 248], eq: true }, N.map((r, i) => [line(...r, "ans"[i]), ln(...s.p, s.p[0] - r[0] * (r[0] * s.p[0] + r[1] * s.p[1] - r[2]), s.p[1] - r[1] * (r[0] * s.p[0] + r[1] * s.p[1] - r[2]), "ans"[i], 2, true)]), s.o && [circ(...best, 0.18, "g", null, 0, 4), pt(...best, "g", 3)], drag(...s.p, (x, y) => { s.p = [rnd(x, 0.05), rnd(y, 0.05)]; }, "i", { step: 0.05 })),
        tx(525, 80, "błąd Twojego punktu", "m"), tx(525, 112, f(err(s.p), 3), "i", { b: true, size: 24 }), s.o && [tx(525, 160, "najmniejszy możliwy", "g"), tx(525, 192, f(err(best), 3), "g", { b: true, size: 24 })]]; },
    msg: s => s.e === 0 ? "Bez błędów trzy proste spotykają się w jednym punkcie." : "Wspólnego punktu nie ma. Ustaw punkt tak, żeby łączny błąd (pierwiastek z sumy kwadratów odległości) był najmniejszy."
  });

  add("Auta w kółko", {
    ui: { t: sl("auta krążące t", 0, 80, 10, 0) }, s: { sel: 0 },
    draw: s => { const P = [[200, 60], [440, 60], [440, 200], [200, 200]], x = [60, 60, 0, 0].map(v => v + s.t), io = [[100, 0], [0, 0], [0, 60], [0, 40]], X = [x[0], x[1], x[2], x[3]]; const inn = [100 + X[3], X[0], X[1], X[2]], out = [X[0] + 40, X[1], X[2] + 60, X[3]];
      return [map(4, i => { const [a, b] = [P[i], P[(i + 1) % 4]], L = hypot(b[0] - a[0], b[1] - a[1]), u = [(b[0] - a[0]) / L, (b[1] - a[1]) / L], mx0 = (a[0] + b[0]) / 2, my = (a[1] + b[1]) / 2; return [ar(a[0] + u[0] * 22, a[1] + u[1] * 22, b[0] - u[0] * 22, b[1] - u[1] * 22, "n", 2 + X[i] / 18), tx(mx0 + (i === 1 ? 14 : i === 3 ? -14 : 0), my + (i === 0 ? -16 : i === 2 ? 26 : 5), `x${"₁₂₃₄"[i]} = ${X[i]}`, "n", { b: true, size: 17, an: i === 1 ? "start" : i === 3 ? "end" : "middle" })]; }),
        ar(60, 60, 178, 60, "s", 7), tx(100, 46, "wjeżdża 100", "s", { b: true }), ar(200, 38, 200, 8, "s", 4), tx(212, 20, "40", "s", { b: true, an: "start" }), ar(462, 200, 580, 200, "s", 5), tx(530, 186, "wyjeżdża 60", "s", { b: true }),
        P.map((p, i) => hit(`skrzyżowanie ${i + 1}`, () => { s.sel = i; }, circ(...p, 18, "i", s.sel === i ? "g" : "w", 1), tx(p[0], p[1] + 5, "ABCD"[i], "i", { b: true }))), par(t => 320 + 50 * cos(t), t => 130 + 34 * sin(t), { a: 0.3, b: 6, col: "a", w: 1 + s.t / 12 }), tx(320, 136, "+ t", "a", { b: true, size: 18 }),
        tx(320, 252, `skrzyżowanie ${"ABCD"[s.sel]}: wjeżdża ${inn[s.sel]}, wyjeżdża ${out[s.sel]}`, inn[s.sel] === out[s.sel] ? "s" : "a", { b: true, size: 16 })]; },
    msg: () => "Dodaj auta krążące wokół kwartału i sprawdź bilans na każdym skrzyżowaniu. Liczniki na wjazdach i wyjazdach nic nie zauważą."
  });

  add("Prosta rozwiązań i jej przesunięcie", {
    ui: { b: sl("prawa strona b", -4, 4, 0.5, 2), t: sl("parametr t", -3, 3, 0.25, 1) }, s: { p: 0 },
    draw: s => { const v = [2, 1], x0 = [s.p, s.p / 2 + s.b / 2], h = v.map(q => q * s.t), x = [x0[0] + h[0], x0[1] + h[1]];
      return [ax([-7, 7, -4, 4], { at: [12, 6, 420, 248], eq: true, tk: 2 }, line(-1, 2, 0, "n"), line(-1, 2, s.b, "a"), ar(0, 0, ...x0, "g", 4), ar(0, 0, ...h, "n", 4), ar(...x0, ...x, "n", 2, true), pt(...x, "a", 7), drag(...x0, q => { s.p = clamp(rnd(q, 0.25), -4, 4); }, "g", { step: 0.25, lab: "x₀" }), tx(...x0, "x₀", "g", { b: true, dy: -14, size: 17, halo: true }), tx(...h, "t·v", "n", { b: true, dy: 22, size: 16, halo: true })),
        tx(445, 60, `−x + 2y = ${f(s.b)}`, "a", { an: "start", b: true, size: 18 }), tx(445, 96, `x₀ = (${f(x0[0])}; ${f(x0[1])})`, "g", { an: "start", size: 16 }), tx(445, 126, `t·v = (${f(h[0])}; ${f(h[1])})`, "n", { an: "start", size: 16 }), tx(445, 156, `x = (${f(x[0])}; ${f(x[1])})`, "a", { an: "start", size: 16, b: true }), tx(445, 192, `spr. ${f(-x[0] + 2 * x[1])}`, "s", { an: "start", size: 16 })]; },
    msg: s => s.b === 0 ? "Prawa strona zero: obie proste się pokrywają." : "Weź inne rozwiązanie x₀ i zmieniaj t. Całą bordową prostą dostajesz z niebieskiej jednym przesunięciem."
  });

  add("Od schodków do bazy", {
    ui: { a: seg("x₂", ["0", "1"], 0), b: seg("x₄", ["0", "1"], 0) }, s: { got: [0, 0] },
    draw: s => { const x4 = s.b, x2 = s.a, x3 = -4 * x4, x1 = -2 * x2 - 3 * x4, only = s.a + s.b === 1; if (only) s.got[s.a ? 0 : 1] = 1;
      return [mx(30, 46, [[1, 2, 0, 3], [0, 0, 1, 4], [0, 0, 0, 0]], { cw: 48, on: (i, j) => j === 1 || j === 3 ? "g" : null }), map(4, j => tx(56 + 48 * j, 34, "x" + "₁₂₃₄"[j], j % 2 ? "g" : "m", { b: true, size: 17 })), tx(130, 156, "swobodne: x₂ i x₄", "g", { b: true }),
        tx(30, 190, `x₃ = −4x₄ = ${f(x3)}`, "i", { an: "start", size: 16 }), tx(30, 218, `x₁ = −2x₂ − 3x₄ = ${f(x1)}`, "i", { an: "start", size: 16 }), ar(250, 90, 290, 90, "m"), mx(305, 40, [[x1], [x2], [x3], [x4]], { cw: 50 }),
        tx(500, 30, "baza", "m"), s.got[0] && mx(430, 40, [[-2], [1], [0], [0]], { cw: 50, col: "a" }), s.got[1] && mx(520, 40, [[-3], [0], [-4], [1]], { cw: 50, col: "n" }), s.got[0] && s.got[1] && tx(500, 176, "dwie zmienne swobodne, dwa wektory", "s", { b: true, size: 14 })]; },
    msg: s => s.a && s.b ? "To też rozwiązanie, ale jest sumą dwóch wektorów bazy." : s.a + s.b === 0 ? "Same zera dają tylko rozwiązanie zerowe. Podstaw jedynkę za jedną zmienną swobodną." : "Mamy wektor bazy. Teraz jedynka za drugą zmienną, a zero za tę."
  });

  add("Od układu do odpowiedzi", {
    ui: { u: seg("Układ", ["A", "B", "C"]), k: steps(5) },
    draw: s => { const M = [[[1, 1, 1, 6], [1, 2, 3, 14], [1, 1, 2, 9]], [[1, 1, 1, 6], [1, 2, 3, 14], [2, 3, 4, 25]], [[1, 1, 1, 6], [1, 2, 3, 14], [2, 3, 4, 20]]][s.u], E = gauss(M).pop()[0], rA = rank(M.map(r => r.slice(0, 3))), rB = rank(M), bad = rA < rB, on = min(s.k, bad ? 3 : 4);
      return [["macierz", "schodki", "dwa rzędy", bad ? "różne" : "parametry", bad ? "–" : "rozwiązanie"].map((t, i) => [card(12 + 126 * i, 14, 100, 46, null, i <= s.k ? t : "?", { on: i === on, col: i === 3 && bad ? "a" : "i" }), i < 4 && ar(114 + 126 * i, 37, 136 + 126 * i, 37, "m", 2)]),
        s.k === 0 ? mx(230, 100, M, { cw: 48 }) : mx(60, 100, E, { cw: 48 }), s.k >= 2 && [tx(330, 120, `rz A = ${rA}`, "i", { an: "start", size: 19, b: true }), tx(330, 152, `rz [A | b] = ${rB}`, bad ? "a" : "i", { an: "start", size: 19, b: true })], s.k >= 3 && tx(330, 188, bad ? "różne rzędy: brak rozwiązań" : `parametrów: 3 − ${rA} = ${3 - rA}`, bad ? "a" : "g", { an: "start", size: 18, b: true }), s.k >= 4 && !bad && tx(330, 222, s.u === 0 ? "x = (1; 2; 3)" : "x = (−2; 8; 0) + t·(1; −2; 1)", "s", { an: "start", size: 18, b: true })]; },
    msg: () => "Ta sama droga dla trzech układów. Przejdź ją dla każdego."
  });
})();
