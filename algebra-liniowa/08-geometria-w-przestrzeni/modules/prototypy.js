// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, map, sum, ln, ar, tx, poly, circ, rc, par, ax, tb, card, who, drag, hit,
    space, sl, seg, tog, btn, steps } = lcProto;
  const { sin, cos, acos, sqrt, abs, floor, PI, min, max } = Math;

  const dot = (a, b) => sum(a.map((v, i) => v * b[i])), sub = (a, b) => a.map((v, i) => v - b[i]), plus = (a, b, k = 1) => a.map((v, i) => v + k * b[i]), len = a => sqrt(dot(a, a)), unit = a => a.map(v => v / len(a));
  const cross = (a, b) => [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]], O = [0, 0, 0], deg = PI / 180;
  // Kwadratowy kawałek płaszczyzny o środku c i wektorze normalnym n; ściana pudełka na trzech wektorach.
  const sheet = (c, n, r = 1.5) => { const u = unit(cross(n, abs(unit(n)[2]) > 0.9 ? [1, 0, 0] : [0, 0, 1])), v = unit(cross(n, u)); return [[-1, -1], [1, -1], [1, 1], [-1, 1]].map(([i, j]) => plus(plus(c, u, i * r), v, j * r)); };
  const box = (a, b, c) => { const p = (i, j, k) => [0, 1, 2].map(q => i * a[q] + j * b[q] + k * c[q]); return [["g", [0, 0, 0], [1, 0, 0], [1, 1, 0], [0, 1, 0]], ["n", [0, 0, 1], [1, 0, 1], [1, 1, 1], [0, 1, 1]], ["n", [0, 0, 0], [1, 0, 0], [1, 0, 1], [0, 0, 1]], ["n", [0, 1, 0], [1, 1, 0], [1, 1, 1], [0, 1, 1]], ["n", [0, 0, 0], [0, 1, 0], [0, 1, 1], [0, 0, 1]], ["n", [1, 0, 0], [1, 1, 0], [1, 1, 1], [1, 0, 1]]].map(([col, ...v]) => ({ col, op: col === "g" ? 0.45 : 0.14, pts: v.map(q => p(...q)) })); };
  const rk = M => { M = M.map(r => r.slice()); let r = 0; for (let c = 0; c < M[0].length && r < M.length; c++) { let p = r; for (let i = r; i < M.length; i++) if (abs(M[i][c]) > abs(M[p][c])) p = i; if (abs(M[p][c]) < 1e-6) continue; [M[p], M[r]] = [M[r], M[p]]; for (let i = r + 1; i < M.length; i++) { const k = M[i][c] / M[r][c]; M[i] = M[i].map((v, j) => v - k * M[r][j]); } r++; } return r; };

  add("Walizka", {
    ui: { a: sl("kąt rączki, stopnie", 0, 90, 1, 40), F: sl("siła, N", 10, 100, 5, 60), x: sl("droga, m", 0, 5, 0.1, 0) },
    draw: s => { const a = s.a * deg, L = 1.2 * s.F, X = 60 + 40 * s.x, hx = X + 118; return [ln(12, 214, 628, 214, "m", 3), who(hx + 66 + 26 * cos(a), 198, "i", 2.1), rc(X, 134, 110, 68, "a", "a", 0.3, 2, 8), circ(X + 20, 208, 6, "i", "i", 1), circ(X + 90, 208, 6, "i", "i", 1), ar(X + 110, 138, X + 110 + L * cos(a), 138 - L * sin(a), "a", 5), ln(X + 110 + L * cos(a), 138 - L * sin(a), X + 110 + L * cos(a), 214, "m", 1.5, true), L * cos(a) > 1 && ar(X + 110, 214, X + 110 + L * cos(a), 214, "g", 7),
      tx(12, 26, `F = ${s.F} N`, "a", { an: "start", b: true, size: 17 }), tx(12, 50, `wzdłuż ruchu: ${f(s.F * cos(a), 1)} N`, "g", { an: "start", b: true, size: 17 }), tx(12, 74, `praca na ${f(s.x)} m: ${f(s.F * cos(a) * s.x, 0)} J`, "i", { an: "start", size: 17 })]; },
    msg: s => s.a === 90 ? "Siła prosto w górę nie wykonuje pracy, choć ręka się męczy." : "Pracuje tylko cień siły na podłodze: |F| · cos α."
  });

  add("Zgodne, prostopadłe, przeciwne", {
    s: { a: [3, 0.5], b: [1, 2] },
    draw: s => { const d = dot(s.a, s.b), n = len(s.a), k = d / n / n, p = s.a.map(v => v * k), t = acos(clamp(d / n / len(s.b), -1, 1)) / deg, c = abs(d) < 0.01 ? "g" : d > 0 ? "s" : "a", set = q => (x, y) => { const v = [rnd(x, 0.25), rnd(y, 0.25)]; if (len(v) > 0.4) s[q] = v; };
      return [ax([-4.4, 4.4, -2.7, 2.7], { at: [12, 6, 400, 248], eq: true, tk: 1 }, ln(0, 0, ...p, c, 8), ln(...s.b, ...p, "m", 1.5, true), ar(0, 0, ...s.a, "n", 4), ar(0, 0, ...s.b, "a", 4), drag(...s.a, set("a"), "n", { step: 0.25, lab: "a" }), drag(...s.b, set("b"), "a", { step: 0.25, lab: "b" })), tx(525, 70, `a · b = ${f(d)}`, c, { b: true, size: 26 }), tx(525, 108, `${f(s.a[0])}·${f(s.b[0])} + ${f(s.a[1])}·${f(s.b[1])}`.replace(/·−(\S+)/g, "·(−$1)"), "m", { size: 16 }), tx(525, 156, `kąt ${f(t, 0)}°`, "i", { size: 20 }), tx(525, 186, abs(d) < 0.01 ? "prosty" : d > 0 ? "ostry" : "rozwarty", c, { b: true, size: 20 })]; },
    msg: () => "Obracaj b dookoła. Gruba kreska to cień b na prostej wzdłuż a: jego kierunek ustala znak."
  });

  add("Podobny gust", {
    s: { o: [5, 1, 2], k: [4, 2, 1] },
    draw: s => { const c = dot(s.o, s.k) / len(s.o) / len(s.k), S = space(s, [500, 160], 24, 260), T = ["komedia", "dramat", "horror"];
      return [S.orbit(), tb(10, 14, [["film", "Ola", "Kuba"], ...T.map((t, i) => [t, s.o[i], s.k[i]])], { cw: [100, 80, 80], rh: 38, size: 17, hit: (i, j) => { const v = [null, s.o, s.k][j]; if (v) v[i - 1] = v[i - 1] % 5 + 1; } }),
        [[5, 0, 0], [0, 5, 0], [0, 0, 5]].map((e, i) => [S.ln(O, e, "m", 1.2), S.tx(e, T[i], "m", { size: 12, b: false })]), S.ar(O, s.o, "a", 4), S.ar(O, s.k, "n", 4), S.tx(s.o, "Ola", "a"), S.tx(s.k, "Kuba", "n"), tx(140, 204, `cos θ = ${f(c, 3)}`, "g", { b: true, size: 24 }), tx(140, 234, `kąt ${f(acos(min(1, c)) / deg, 0)}°`, "i", { size: 17 })]; },
    msg: () => "Klikaj oceny (od 1 do 5). Mały kąt oznacza podobny gust, nawet gdy jedna osoba ocenia ostrzej."
  });

  add("Klucz i śruba", {
    ui: { r: sl("długość klucza, cm", 10, 40, 5, 30), F: sl("siła, N", 10, 100, 10, 60), t: sl("kąt siły, stopnie", -180, 180, 5, 90) },
    draw: s => { const S = space(s, [250, 170], 52, 470), r = [s.r / 14, 0, 0], a = s.t * deg, F = [s.F / 40 * cos(a), s.F / 40 * sin(a), 0], M = s.r / 100 * s.F * sin(a), hex = map(6, i => [0.35 * cos(i * PI / 3), 0.35 * sin(i * PI / 3), 0]); s.M = M;
      return [S.orbit(), S.poly(map(24, i => [len(r) * cos(i * PI / 12), len(r) * sin(i * PI / 12), 0]), "r", { op: 0.15, w: 1 }), S.ln([0.3, 0, 0], r, "m", 13), S.poly(hex, "i", { op: 0.6 }), S.ar(r, plus(r, F), "a", 5), S.tx(plus(r, F), "F", "a", { size: 19 }), abs(M) > 0.01 && [S.ar(O, [0, 0, M / 16], "g", 6), S.tx([0, 0, M / 16], "M", "g", { size: 19 })], tx(550, 80, "|M| = r · F · sin θ", "m", { size: 16 }), tx(550, 115, `${f(abs(M), 1)} N·m`, "g", { b: true, size: 24 }), tx(550, 150, abs(M) < 0.01 ? "nic się nie kręci" : M > 0 ? "śruba w górę" : "śruba w dół", "i", { size: 16 })]; },
    msg: () => "Zmień kąt siły na ujemny: strzałka M odwraca się wzdłuż osi śruby. Tło można obracać."
  });

  add("Pchanie wzdłuż klucza", {
    s: { e: [430, 60] }, ui: { b: btn("Pchnij wzdłuż klucza", s => { s.e = [430, 150]; }), c: btn("Pchnij w poprzek", s => { s.e = [330, 50]; }) },
    draw: s => { const H = [330, 150], v = [s.e[0] - 330, 150 - s.e[1]], M = 2.3 * v[1], ang = clamp(M / 4, -70, 70) * deg; return [poly(map(6, i => [100 + 34 * cos(i * PI / 3 - ang), 150 + 34 * sin(i * PI / 3 - ang)]), "m", { col: "i", op: 0.5 }), ln(130, 150, 330, 150, "m", 14), ln(330, 150, s.e[0], 150, "r", 3, true), v[0] !== 0 && ln(330, 150, s.e[0], 150, "n", 4), ln(s.e[0], 150, s.e[0], s.e[1], "a", 4, true), len(v) > 5 && ar(...H, ...s.e, "a", 5), abs(M) > 1 && par(t => 100 + 62 * cos(t), t => 150 - 62 * sin(t), M > 0 ? { a: 0.4, b: 0.4 + min(2.4, abs(M) / 90), col: "g", w: 5 } : { a: -0.4 - min(2.4, abs(M) / 90), b: -0.4, col: "g", w: 5 }), drag(...s.e, (x, y) => { s.e = [clamp(rnd(x, 5), 220, 620), clamp(rnd(y, 5), 30, 250)]; }, "a", { step: 5, lab: "koniec siły" }),
      tx(20, 28, `r × F = ${f(M, 0)}`, abs(M) < 1 ? "a" : "g", { an: "start", b: true, size: 22 }), tx(500, 28, `wzdłuż klucza ${f(v[0])}`, "n"), tx(500, 50, `w poprzek ${f(v[1])}`, "a")]; },
    msg: s => s.e[1] === 150 ? "Siła równoległa do klucza: iloczyn wektorowy jest zerem, śruba ani drgnie." : "Przeciągnij koniec siły. Kręci tylko składowa w poprzek."
  });

  add("Pole i strzałka", {
    ui: { t: sl("kąt między wektorami, stopnie", -170, 170, 5, 70), b: sl("długość b", 0.5, 2.2, 0.1, 1.7), o: seg("Kolejność", ["a × b", "b × a"]) },
    draw: s => { const S = space(s, [210, 135], 48, 420), a = [1.7, 0, 0], b = [s.b * cos(s.t * deg), s.b * sin(s.t * deg), 0], c = s.o ? cross(b, a) : cross(a, b), A = len(c), q = c.map(v => v * 0.8); return [S.orbit(), S.poly(sheet(O, [0, 0, 1], 2.2), "r", { op: 0.12, w: 1 }), S.poly([O, a, plus(a, b), b], "g", { op: 0.4 }), S.ar(O, a, "n", 4), S.ar(O, b, "s", 4), S.ar(O, q, "a", 5), S.tx(a, "a", "n", { size: 18 }), S.tx(b, "b", "s", { size: 18 }), A > 0.05 && S.tx(q, s.o ? "b × a" : "a × b", "a", { size: 17 }), tx(525, 90, `pole = ${f(A)}`, "g", { b: true, size: 22 }), tx(525, 124, "|a| · |b| · |sin θ|", "m", { size: 16 }), tx(525, 170, c[2] > 0 ? "strzałka w górę" : c[2] < 0 ? "strzałka w dół" : "brak strzałki", "a", { b: true, size: 18 })]; },
    msg: () => "Obejrzyj strzałkę z każdej strony, przeciągając tło. Zamień kolejność albo przejdź kątem przez zero."
  });

  add("Podstawa razy wysokość", {
    ui: { x: sl("c: w bok", -1.5, 1.5, 0.1, 0.5), z: sl("c: w górę", -1.6, 1.6, 0.1, 1.3), n: tog("Pokaż a × b") },
    draw: s => { const S = space(s, [210, 145], 62, 420), a = [1.6, 0, 0], b = [0.3, 1.4, 0], c = [s.x, 0.3, s.z], V = dot(cross(a, b), c); return [S.orbit(), S.faces(box(a, b, c)), S.ar(O, c, "a", 4), S.ln(O, [0, 0, s.z], "s", 6), S.ln(c, [0, 0, s.z], "m", 1.5, true), S.tx([0, 0, s.z / 2], "h", "s", { size: 19, dx: -16 }), S.tx(c, "c", "a", { size: 18 }), s.n && [S.ar(O, [0, 0, 2.24 * 0.8], "g", 3), S.tx([0, 0, 1.8], "a × b", "g")], tx(525, 70, "pole podstawy: 2,24", "g", { b: true, size: 17 }), tx(525, 104, `wysokość ze znakiem: ${f(s.z)}`, "s", { b: true, size: 17 }), tx(525, 150, `(a × b) · c = ${f(V)}`, "a", { b: true, size: 20 }), tx(525, 182, `objętość ${f(abs(V))}`, "m", { size: 17 })]; },
    msg: () => "Przesuwaj c w bok: bryła się pochyla, a objętość stoi. Liczy się tylko wysokość."
  });

  add("Płaszczyzna i jej strzałka", {
    ui: { A: sl("A", -2, 2, 0.5, 0.5), B: sl("B", -2, 2, 0.5, 0.5), C: sl("C", -2, 2, 0.5, 2), p: sl("przesuń punkt P₀ w górę", -1, 1, 0.25, 0) },
    draw: s => { const S = space(s, [205, 145], 52, 410), n = [s.A, s.B, s.C], P = [0, 0, s.p], z = len(n) < 1e-9, D = -dot(n, P), t = [["x", s.A], ["y", s.B], ["z", s.C], ["", D]].reduce((q, [v, k]) => k === 0 ? q : q + (q ? (k < 0 ? " − " : " + ") : k < 0 ? "−" : "") + (v && abs(k) === 1 ? "" : f(abs(k))) + v, "") || "0";
      return [S.orbit(), S.axes(2), !z && [S.poly(sheet(P, n, 1.5), "n", { op: 0.3 }), S.ar(P, plus(P, n.map(v => v * 0.8)), "a", 5), S.tx(plus(P, n.map(v => v * 0.8)), "n", "a", { size: 18 })], S.pt(P, "g", 7), S.tx(P, "P₀", "g", { dx: -30 }), tx(520, 90, z ? "wektor zerowy" : t + " = 0", "i", { b: true, size: 18 }), tx(520, 130, `n = (${n.map(v => f(v)).join("; ")})`, "a", { b: true, size: 17 }), tx(520, 164, `D = ${f(D)}`, "g", { size: 17 })]; },
    msg: s => s.A || s.B || s.C ? "A, B, C to współrzędne strzałki. Punkt ustala tylko D." : "Bez strzałki nie ma płaszczyzny: równanie D = 0 nie wskazuje kierunku."
  });

  add("Trzy przepisy na płaszczyznę", {
    ui: { k: seg("Przepis", ["punkt i normalna", "trzy punkty", "punkt i dwa kierunki"]), st: steps(3) },
    draw: s => { const S = space(s, [210, 145], 62, 420), n = [0.3, 0.2, 1], z = (x, y) => [x, y, -0.3 * x - 0.2 * y], A = z(-0.9, -0.7), B = z(1.1, -0.4), C = z(-0.1, 1.1), u = sub(B, A), v = sub(C, A); return [S.orbit(), s.st > 1 && S.poly(sheet(O, n, 1.6), "n", { op: 0.25 }), S.pt(A, "g", 7), s.k === 0 && S.ar(A, plus(A, n, 1.3), "a", 5), s.k === 1 && [S.pt(B, "g", 7), S.pt(C, "g", 7), S.tx(A, "A", "g"), S.tx(B, "B", "g"), S.tx(C, "C", "g")], s.k > 0 && (s.k === 2 || s.st > 0) && [S.ar(A, B, "n", 4), S.ar(A, C, "s", 4)], s.k > 0 && s.st > 0 && S.ar(A, plus(A, n, 1.3), "a", 5),
      [["dane: P₀ i n", "dane: A, B, C", "dane: P₀, u, v"][s.k], ["n już jest", "u = AB, v = AC, n = u × v", "n = u × v"][s.k], "n · (P − P₀) = 0"].map((t, i) => i <= s.st && tx(525, 80 + 46 * i, t, ["g", "a", "n"][i], { b: true, size: 17 }))]; },
    msg: () => "Każdy przepis przechodzi przez wektor normalny i kończy się tą samą płaszczyzną."
  });

  add("Dwa drony", {
    ui: { t: sl("czas, s", 0, 10, 0.1, 0), v: sl("opóźnienie drugiego, s", 0, 4, 0.5, 2) },
    draw: s => { const S = space(s, [250, 160], 30, 500), P = t => [-4 + 0.8 * t, -2 + 0.4 * t, 1.5], Q = t => { const u = max(0, t - s.v); return [-4 + 0.8 * u, 2 - 0.4 * u, 1.5]; }, X = P(5), d = len(sub(P(s.t), Q(s.t))), dr = (p, c) => [S.ln([p[0], p[1], 0], p, "r", 1.5, true), S.ln(plus(p, [-0.5, 0, 0]), plus(p, [0.5, 0, 0]), c, 5), S.ln(plus(p, [0, -0.5, 0]), plus(p, [0, 0.5, 0]), c, 5), S.pt(p, c, 6)];
      return [S.orbit(), S.poly([[-5, -3.5, 0], [5, -3.5, 0], [5, 3.5, 0], [-5, 3.5, 0]], "r", { op: 0.12, w: 1 }), S.ln(P(0), P(10), "a", 1.5, true), S.ln([-4, 2, 1.5], [4, -2, 1.5], "n", 1.5, true), S.ln(P(0), P(s.t), "a", 4), S.ln([-4, 2, 1.5], Q(s.t), "n", 4), dr(P(s.t), "a"), dr(Q(s.t), "n"), S.pt(X, "g", 5, true), tx(565, 60, "odległość", "m"), tx(565, 92, `${f(d)} m`, d < 0.3 ? "a" : "i", { b: true, size: 24 }), tx(565, 130, d < 0.3 ? "zderzenie" : "mijają się", d < 0.3 ? "a" : "s", { b: true, size: 17 })]; },
    msg: s => s.v === 0 ? "Bez opóźnienia oba są w punkcie przecięcia w tej samej chwili t = 5 s." : "Tory się przecinają, ale każdy dron ma własny czas. Ustaw opóźnienie na zero."
  });

  const HOUSE = [["podłoga", "p", [0, 0, 1]], ["ściana", "p", [0, 1, 0]], ["szczyt", "p", [1, 0, 0]], ["połać", "p", [0, 1.1, 1]], ["kalenica", "l", [1, 0, 0]], ["krokiew", "l", [0, 1, -1.1]]];
  add("Szkielet domu", {
    s: { a: 4, b: 1 },
    draw: s => { const S = space(s, [190, 170], 62, 380), h = 1, r = 1.88, v = (x, y, z) => [x - 1, y - 0.8, z], F = [["podłoga", [v(0, 0, 0), v(2, 0, 0), v(2, 1.6, 0), v(0, 1.6, 0)]], ["ściana", [v(0, 1.6, 0), v(2, 1.6, 0), v(2, 1.6, h), v(0, 1.6, h)]], ["szczyt", [v(2, 0, 0), v(2, 1.6, 0), v(2, 1.6, h), v(2, 0.8, r), v(2, 0, h)]], ["połać", [v(0, 1.6, h), v(2, 1.6, h), v(2, 0.8, r), v(0, 0.8, r)]]];
      const on = n => HOUSE[s.a][0] === n || HOUSE[s.b][0] === n, [A, B] = [HOUSE[s.a], HOUSE[s.b]], par0 = len(cross(A[2], B[2])) < 1e-6, d = abs(dot(A[2], B[2])) < 1e-6, mixed = A[1] !== B[1]; const res = s.a === s.b ? "wybierz dwa różne" : mixed ? (d ? "równoległe" : par0 ? "prostopadłe" : "przecinają się") : par0 ? "równoległe" : d ? "prostopadłe" : "pod kątem";
      return [S.orbit(), S.faces(F.map(([n, pts]) => ({ pts, col: on(n) ? "a" : "n", op: on(n) ? 0.45 : 0.12 }))), S.ln(v(0, 0.8, r), v(2, 0.8, r), on("kalenica") ? "a" : "g", 6), S.ln(v(1, 1.6, h), v(1, 0.8, r), on("krokiew") ? "a" : "s", 6), HOUSE.map(([n], i) => hit(n, () => { if (i !== s.b) { s.a = s.b; s.b = i; } }, card(392 + 82 * (i % 3), 10 + 44 * floor(i / 3), 76, 36, null, n, { on: i === s.a || i === s.b, size: 13 }))),
        [A, B].map((q, i) => tx(512, 126 + 26 * i, `${q[0]}: ${q[1] === "p" ? "n" : "v"} = (${q[2].map(x => f(x)).join("; ")})`, "i", { size: 16 })), tx(512, 184, `iloczyn skalarny ${f(dot(A[2], B[2]))}`, "m"), tx(512, 224, res, "a", { b: true, size: 22 })]; },
    msg: () => "Wybierz dwa elementy, wytypuj położenie i sprawdź je na wektorach. Dla płaszczyzny jest to n, dla prostej v."
  });

  add("Dwie proste w przestrzeni", {
    ui: { k: seg("Układ", ["1", "2", "3", "4"]), g: seg("Twój typ", ["równoległe", "pokrywają się", "przecinają się", "skośne"], -1) },
    draw: s => { const S = space(s, [200, 135], 62, 400), a = [[-1.6, 0, 0], [1.6, 0, 0]], b = [[[0.2, -1.4, 0.9], [0.2, 1.4, 0.9]], [[-1.6, 0.7, 0.4], [1.6, 0.7, 0.4]], [[-0.9, -1.4, 0], [0.9, 1.4, 0]], [[-1.6, 0, 0], [1.6, 0, 0]]][s.k], kind = [3, 0, 2, 1][s.k], show = s.g >= 0;
      return [S.orbit(), S.poly(sheet(O, [0, 0, 1], 1.6), "r", { op: 0.12, w: 1 }), S.ln(...a, "a", s.k === 3 ? 9 : 5), S.ln(...b, "n", 5), show && s.k === 0 && S.ln([0.2, 0, 0], [0.2, 0, 0.9], "g", 3, true), show && s.k === 2 && S.pt(O, "g", 7), show && [tx(520, 70, ["równoległe", "pokrywają się", "przecinają się", "skośne"][kind], kind === s.g ? "s" : "a", { b: true, size: 22 }), tx(520, 104, kind === s.g ? "zgadza się" : "inaczej niż w typie", "m"), tx(520, 150, `kierunki ${kind < 2 ? "równoległe" : "różne"}`, "i", { size: 16 }), tx(520, 178, `punkt wspólny: ${["nie", "wszystkie", "jeden", "nie"][kind]}`, "i", { size: 16 })]]; },
    msg: s => s.k === 0 ? "Z jednego miejsca wygląda to na przecięcie. Obróć widok, przeciągając tło." : "Obróć widok, zanim wytypujesz."
  });

  add("Najkrótsza droga", {
    ui: { x: sl("miejsce: w przód", -1.5, 1.5, 0.1, 1), y: sl("miejsce: w bok", -1.5, 1.5, 0.1, -0.8), n: tog("Pokaż normalną") },
    draw: s => { const S = space(s, [205, 185], 62, 410), P = [0.3, 0.2, 1.8], Q = [s.x, s.y, 0], d = len(sub(P, Q)), ok = d < 1.805; return [S.orbit(), S.poly(sheet(O, [0, 0, 1], 1.7), "n", { op: 0.2 }), s.n && [S.ln(P, [0.3, 0.2, 0], "g", 3, true), S.ln([0.3, 0.2, 0], Q, "m", 1.5, true)], S.ln(P, Q, ok ? "s" : "a", 5), S.pt(P, "g", 8), S.pt(Q, "a", 7), S.tx(P, "P", "g", { size: 19 }), tx(525, 90, `droga ${f(d, 3)}`, ok ? "s" : "a", { b: true, size: 24 }), s.n && tx(525, 128, "najkrótsza 1,8", "g", { b: true, size: 18 })]; },
    msg: s => s.x === 0.3 && s.y === 0.2 ? "Najkrótsza droga biegnie prosto wzdłuż wektora normalnego." : "Szukaj najkrótszej drogi, przesuwając miejsce na płaszczyźnie."
  });

  add("Mostek między prostymi", {
    ui: { a: sl("koniec na pierwszej", -1.7, 1.7, 0.1, 1.2), b: sl("koniec na drugiej", -1.7, 1.7, 0.1, -1) },
    draw: s => { const S = space(s, [205, 140], 62, 410), u = [1, 0.2, 0], v = [-0.2, 1, 0.3], A0 = [0, 0, -0.7], B0 = [0.1, 0, 0.7], A = plus(A0, u, s.a), B = plus(B0, v, s.b), w = sub(B, A), d = len(w), n = cross(u, v), best = abs(dot(sub(B0, A0), n)) / len(n), an = q => acos(clamp(dot(w, q) / d / len(q), -1, 1)) / deg, ok = d < best + 0.012; s.ok = ok;
      return [S.orbit(), S.ln(plus(A0, u, -1.8), plus(A0, u, 1.8), "a", 4), S.ln(plus(B0, v, -1.8), plus(B0, v, 1.8), "n", 4), S.ln(A, B, ok ? "s" : "g", 6), S.pt(A, "a", 7), S.pt(B, "n", 7), tx(525, 70, `długość ${f(d, 3)}`, ok ? "s" : "g", { b: true, size: 23 }), tx(525, 116, `kąt z pierwszą ${f(an(u), 0)}°`, "a", { size: 17 }), tx(525, 144, `kąt z drugą ${f(an(v), 0)}°`, "n", { size: 17 })]; },
    msg: s => s.ok ? "Najkrótszy łącznik: oba kąty są proste." : "Skracaj mostek, przesuwając oba końce, i patrz na kąty."
  });

  const PL = [[[0, 0, 1, 0], [1, 0, 0, 0], [0, 1, 0, 0]], [[0, 0, 1, 0], [1, 0, 0, 0], [1, 0, -1, 0]], [[0, 0, 1, -0.7], [1.6, 0, 1, 0.8], [-1.6, 0, 1, 0.8]], [[0, 0, 1, -0.9], [0, 0, 1, 0], [0, 0, 1, 0.9]]];
  const showPl = (S, L, r = 1.3) => S.faces(L.map((p, i) => { const n = p.slice(0, 3), c = n.map(v => v * p[3] / dot(n, n)); return { pts: sheet(c, n, r), col: "nas"[i], op: 0.28 }; }));
  add("Położenia trzech płaszczyzn", {
    ui: { k: seg("Układ", ["1", "2", "3", "4"]), g: seg("Rozwiązań jest", ["jedno", "cała prosta", "żadnego"], -1) },
    draw: s => { const S = space(s, [205, 135], 60, 410), kind = [0, 1, 2, 2][s.k], show = s.g >= 0, L = PL[s.k], A = L.map(r => r.slice(0, 3)); return [S.orbit(), showPl(S, L), show && s.k === 0 && S.pt(O, "g", 9), show && s.k === 1 && S.ln([0, -1.6, 0], [0, 1.6, 0], "g", 6), show && [tx(525, 80, ["jeden punkt", "wspólna prosta", "„namiot”, brak punktu", "równoległe, brak punktu"][s.k], kind === s.g ? "s" : "a", { b: true, size: 19 }), tx(525, 120, `rz A = ${rk(A)}`, "i", { size: 18 }), tx(525, 150, `rz [A | b] = ${rk(L)}`, "i", { size: 18 })]]; },
    msg: s => s.k === 2 ? "Każde dwie się przecinają. Czy jest miejsce wspólne dla wszystkich trzech? Obróć układ." : "Obróć układ, przeciągając tło, i wskaż zbiór rozwiązań."
  });

  add("Ostatnia płaszczyzna", {
    ui: { t: sl("obrót, stopnie", 0, 90, 5, 40), u: sl("pochylenie na bok, stopnie", 0, 45, 5, 20), d: sl("przesunięcie", -1, 1, 0.1, 0.4) },
    draw: s => { const S = space(s, [205, 135], 60, 410), a = s.t * deg, b = s.u * deg, n = [sin(a) * cos(b), sin(b), cos(a) * cos(b)], L = [[0, 0, 1, 0], [1, 0, 0, 0], [...n, s.d]], rA = rk(L.map(r => r.slice(0, 3))), rB = rk(L); s.r = rA === 3 ? 0 : rA === rB ? 1 : 2; return [S.orbit(), showPl(S, L), S.ln([0, -1.5, 0], [0, 1.5, 0], "g", 4), s.r === 0 && abs(s.d / n[1]) < 1.5 && S.pt([0, s.d / n[1], 0], "g", 9), tx(525, 80, `rz A = ${rA}`, "i", { b: true, size: 20 }), tx(525, 112, `rz [A | b] = ${rB}`, "i", { b: true, size: 20 }), tx(525, 164, ["jedno rozwiązanie", "nieskończenie wiele", "brak rozwiązań"][s.r], "sga"[s.r], { b: true, size: 20 })]; },
    msg: s => s.u ? "Dopóki trzecia płaszczyzna przecina złotą prostą, rozwiązanie jest jedno. Wyprostuj ją na bok." : s.d ? "Płaszczyzna jest równoległa do złotej prostej i jej nie dotyka. Zdejmij przesunięcie." : "Zawiera całą złotą prostą, więc rozwiązań jest nieskończenie wiele."
  });

  add("Który iloczyn?", {
    s: { q: 0, m: [-1, -1, -1, -1, -1] },
    draw: s => { const Q = ["Jaki jest kąt?", "Jakie pole ma trójkąt?", "Jaką objętość ma bryła?", "Jak daleko do płaszczyzny?", "Czy trzy wektory leżą w jednej płaszczyźnie?"], G = [0, 1, 2, 0, 2]; return [Q.map((t, i) => hit(t, () => { s.q = i; }, card(12, 6 + 50 * i, 330, 43, null, t, { size: 15, on: s.q === i }))), ["skalarny  a · b", "wektorowy  a × b", "mieszany  (a × b) · c"].map((t, j) => hit(t, () => { s.m[s.q] = j; }, card(430, 16 + 82 * j, 200, 62, null, t, { size: 16 }))), s.m.map((v, i) => v >= 0 && [ln(344, 28 + 50 * i, 428, 47 + 82 * v, v === G[i] ? "s" : "a", 3), tx(386, (28 + 50 * i + 47 + 82 * v) / 2 - 6, v === G[i] ? "✓" : "✗", v === G[i] ? "s" : "a", { b: true, size: 18, halo: true })])]; },
    msg: s => { const v = s.m[s.q], G = [0, 1, 2, 0, 2]; return v < 0 ? "Zaznacz pytanie, a potem iloczyn." : v !== G[s.q] ? "Pomyśl, co ma wyjść: liczba zależna od kąta, wektor o długości równej polu czy objętość?" : ["cos θ = a · b / (|a| |b|)", "Pole trójkąta to ½ |a × b|.", "V = |(a × b) · c|", "d = |n · (P − P₀)| / |n|, czyli cień na normalnej.", "Leżą, gdy (a × b) · c = 0."][s.q]; }
  });
})();
