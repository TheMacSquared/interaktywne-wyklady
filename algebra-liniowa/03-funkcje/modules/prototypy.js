// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, seq, map, ln, ar, pt, tx, poly, circ, rc, fn, par, pn, ax, card, drag, hit,
    sl, num, seg, tog, btn } = lcProto;
  const { sin, cos, tan, atan2, log, log2, log10, sqrt, cbrt, abs, round, floor, ceil, PI, min, max, pow } = Math;

  add("Powiększ zbiornik", {
    ui: { a: sl("bok", 1, 3, 0.1, 1) },
    draw: s => { const u = 48, a = s.a * u, k = s.a, cube = (w, col, op) => [rc(40, 236 - w, w, w, col, col, op), poly([[40, 236 - w], [40 + w * 0.35, 236 - w * 1.35], [40 + w * 1.35, 236 - w * 1.35], [40 + w, 236 - w]], col, { op: op / 2 }), poly([[40 + w, 236], [40 + w * 1.35, 236 - w * 0.35], [40 + w * 1.35, 236 - w * 1.35], [40 + w, 236 - w]], col, { op: op * 1.3 })];
      const bar = (y, v, col, name) => [tx(290, y, name, col, { an: "start", b: true, size: 17 }), rc(290, y + 10, 12 * v, 26, col, col, 0.4), rc(290, y + 10, 12, 26, col, col, 0.6), tx(290, y + 56, `${f(v)} razy tyle, co przy boku 1`, col, { an: "start" })];
      return [cube(a, "n", 0.35), a > u && cube(u, "i", 0.12), bar(40, k * k, "a", "farba na ściany"), bar(130, k ** 3, "n", "woda w środku"), tx(290, 236, `bok ${f(k)} razy dłuższy`, "i", { an: "start", size: 16 })]; },
    msg: s => s.a < 2 ? "Podwój bok. Ile razy więcej farby i wody?" : s.a === 2 ? "Bok 2 razy dłuższy: farby 4 razy więcej, wody 8 razy więcej." : "Woda ucieka farbie coraz szybciej."
  });

  add("Rodzina potęg", {
    s: { on: [0, 0, 0, 0, 0, 0] }, ui: { a: btn("Odsłoń wszystkie", s => { s.on = s.on.map(() => 1); }), z: btn("Zasłoń", s => { s.on = s.on.map(() => 0); }) }, h: 300,
    draw: s => map(6, i => { const p = [3, 2, 1 / 2, 1 / 3, -1, -2][i], g = i === 3 ? cbrt : x => pow(x, p), at = pn(i % 3 + 1, 3, 150, 20); at[1] += i > 2 ? 150 : 0;
      return hit("odsłoń wykres", () => { s.on[i] = 1 - s.on[i]; }, rc(at[0] - 6, at[1] - 28, at[2] + 12, 144, "w", "r", 1, 1.5, 6), ax([-2.2, 2.2, -2.2, 2.2], { at, tk: s.on[i] ? 1 : null }, s.on[i] && fn(x => x === 0 && p < 0 ? NaN : g(x)), !s.on[i] && tx(0, 0, "?", "m", { size: 34, dy: 12 })),
        tx(at[0] + at[2] / 2, at[1] - 8, "x" + ["³", "²", "^(1/2) = √x", "^(1/3) = ∛x", "⁻¹ = 1/x", "⁻² = 1/x²"][i], "a", { b: true })); }),
    msg: () => "Najpierw narysuj w głowie: gdzie wykres istnieje, czy jest symetryczny, dokąd ucieka? Potem kliknij."
  });

  add("Kiedy da się wrócić", {
    ui: { k: tog("Zostaw tylko x ≥ 0") }, s: { y: 2.5 },
    draw: s => { const r = sqrt(s.y); return [ax([-2.6, 2.6, -0.4, 5.2], { at: [30, 10, 390, 240], tk: [1, 1], yl: "y = x²" }, fn(x => x * x, { a: s.k ? 0 : null }), s.k && fn(x => x * x, { b: 0, col: "r", dash: true }), ln(-2.6, s.y, 2.6, s.y, "n", 2, true), ar(r, s.y, r, 0, "s", 2.5), !s.k && s.y > 0 && ar(-r, s.y, -r, 0, "s", 2.5), drag(0, s.y, (x, y) => { s.y = clamp(rnd(y, 0.1), 0.1, 5); }, "n")),
      card(440, 60, 188, 130, `y = ${f(s.y)}`, s.k ? ["wraca do", `x = ${f(r)}`, "jeden powrót"] : ["wraca do", `x = ${f(-r)} i x = ${f(r)}`, "dwa powroty"], { on: s.k })]; },
    msg: s => s.k ? "Każda wartość ma jeden powrót, więc funkcję można odwrócić: x = √y." : "Przeciągnij wartość y. Skoro prowadzą do niej dwa x, nie wiadomo, do którego wrócić."
  });

  add("Dwie oferty", {
    ui: { d: num("Podwyżka roczna, zł", 0, 1000, 50, 300), p: num("Podwyżka roczna, %", 0, 15, 0.5, 5) }, s: { t: 5 },
    draw: s => { const A = map(31, t => 4000 + s.d * t), B = map(31, t => 4000 * (1 + s.p / 100) ** t), top = max(A[s.t], B[s.t], 6000) * 1.15; let c = B.findIndex((b, t) => t > 0 && b > A[t]); if (c === 1) c = 1;
      return [ax([0, 31, 0, top / 1000], { at: [40, 30, 580, 205], tk: [5, top > 20000 ? 5 : 2], xl: "lata", yl: "tys. zł" }, map(s.t + 1, t => t > 0 && [rc(t - 0.42, 0, 0.4, A[t] / 1000, "n", "n", 0.4, 1), rc(t, 0, 0.4, B[t] / 1000, "a", "a", 0.4, 1)]), c > 0 && c <= s.t && ln(c, 0, c, top / 1000, "g", 2.5, true), drag(s.t, 0, x => { s.t = clamp(round(x), 1, 30); }, "i", { step: 1, lab: "rok" })),
        tx(60, 20, `kwota: ${f(round(A[s.t]))} zł`, "n", { an: "start", b: true }), tx(230, 20, `procent: ${f(round(B[s.t]))} zł`, "a", { an: "start", b: true }), tx(620, 20, `rok ${s.t}`, "i", { an: "end", b: true })]; },
    msg: s => { const c = map(200, t => t).find(t => t > 0 && 4000 * (1 + s.p / 100) ** t > 4000 + s.d * t); return s.p === 0 ? "Bez procentu kwota zawsze wygrywa." : c === 1 ? "Przy tych liczbach procent wygrywa od pierwszego roku." : c && c <= s.t ? `Procent wyprzedza w roku ${c}.` : "Przeciągnij punkt na osi lat. Czy procent kiedyś wyprzedzi?"; }
  });

  add("Stygnąca herbata", {
    ui: { p: sl("ile znika co minutę, %", 5, 60, 5, 30), t: sl("minuta", 0, 20, 1, 0) },
    draw: s => { const T = t => 20 + 70 * (1 - s.p / 100) ** t, v = T(s.t);
      return [poly([[40, 110], [150, 110], [138, 200], [52, 200]], "g", { col: "i", op: 0.5 }), par(t => 152 + 20 * cos(t), t => 145 + 20 * sin(t), { a: -PI / 2, b: PI / 2, col: "i" }), [75, 110].map(x => par(t => x + 6 * sin(t * 3), t => 98 - 25 * (v - 20) / 70 * t, { b: 2.5, col: "m", w: 2 })), tx(95, 236, `${f(v, 1)} °C`, "a", { size: 20, b: true }),
        ax([0, 20.5, 0, 100], { at: [240, 14, 385, 222], tk: [5, 20], xl: "minuty", yl: "°C" }, fn(T, { col: "r", w: 2 }), ln(0, 20, 21, 20, "n", 2, true), tx(20, 9, "temperatura pokoju", "n", { an: "end", size: 14 }), map(s.t + 1, t => pt(t, T(t), "a", 4)), ln(s.t, 20, s.t, v, "a", 2))]; },
    msg: s => `Do temperatury pokoju brakuje ${f(70 * (1 - s.p / 100) ** s.t, 3)} °C. Co minutę znika ta sama część tej różnicy, więc coś zawsze zostaje.`
  });

  add("Wyścig z potęgą", {
    ui: { n: seg("Potęga", ["x²", "x³", "x⁵"], 1), a: seg("Wykładnicza", ["1.5ˣ", "2ˣ", "3ˣ"].map(t => t.replace(".", ",")), 1), X: sl("prawy koniec okna", 2, 60, 1, 4) },
    draw: s => { const n = [2, 3, 5][s.n], a = [1.5, 2, 3][s.a], g = x => a ** x, p = x => x ** n; let c = 0; for (let x = 60; x > 0.5; x -= 0.01) if (g(x) < p(x)) { c = x; break; }
      const top = max(g(s.X), p(s.X)) * 1.05, big = top > 1e6 ? top.toExponential(0).replace(/e\+?(\d+)/, " · 10^$1") : f(round(top));
      return [ax([0, s.X, 0, top], { at: [30, 26, 580, 205], tk: [s.X > 30 ? 10 : s.X > 12 ? 5 : 1, null] }, fn(p, { col: "n" }), fn(g), c > 0 && c < s.X && [ln(c, 0, c, top, "g", 2, true), pt(c, p(c), "g", 7)]), tx(40, 18, `okno sięga do ${big}`, "m", { an: "start" }), tx(470, 18, "x" + "²³⁵"[s.n], "n", { b: true, size: 18 }), tx(540, 18, ["1,5ˣ", "2ˣ", "3ˣ"][s.a], "a", { b: true, size: 18 })]; },
    msg: s => { const n = [2, 3, 5][s.n], a = [1.5, 2, 3][s.a]; let c = 0; for (let x = 60; x > 0.5; x -= 0.01) if (a ** x < x ** n) { c = x; break; } return c === 0 ? "Tu wykładnicza prowadzi już od x = 1. Weź wyższą potęgę." : s.X > c ? `Ostatnie wyprzedzenie: x ≈ ${f(c, 1)}. Dalej wykładnicza już nie odda prowadzenia.` : "Wygląda na to, że wygrywa potęga. Oddal okno."; }
  });

  add("Lata do podwojenia", {
    ui: { p: sl("oprocentowanie, %", 1, 15, 0.5, 6), m: seg("Cel", ["2 razy", "3 razy", "4 razy"]) },
    draw: s => { const m = s.m + 2, g = 1 + s.p / 100, t = log(m) / log(g), T = max(24, ceil(t) + 3), c = ceil(t - 1e-9);
      return [ax([0, T, 0, m + 1], { at: [40, 12, 580, 215], tk: [T > 80 ? 20 : T > 40 ? 10 : 5, 1], xl: "lata" }, map(floor(T), k => rc(k - 0.4, 0, 0.8, min(g ** k, m + 2), k >= c ? "s" : "n", k >= c ? "s" : "n", 0.4, 1)), ln(0, m, T, m, "a", 2.5, true), ar(c, m + 0.55, c, m + 0.06, "a")), tx(60, 34, `po ${c} latach kapitał jest co najmniej ${m} razy większy`, "a", { an: "start", b: true, size: 16, halo: true })]; },
    msg: s => `Pytanie „po ilu latach” to pytanie o wykładnik: ${f(1 + s.p / 100, 3)}^t = ${s.m + 2}, więc t ≈ ${f(log(s.m + 2) / log(1 + s.p / 100))}.`
  });

  add("Trzy pytania o 2³ = 8", {
    ui: { k: seg("Zasłoń", ["wynik", "podstawę", "wykładnik"]), n: seg("Równość", ["2³ = 8", "3² = 9", "10⁴ = 10000"]), o: tog("Odsłoń") },
    draw: s => { const [a, b, c] = [[2, 3, 8], [3, 2, 9], [10, 4, 10000]][s.n], Q = (k, v) => s.k === k && !s.o ? "?" : v, col = "nsa"[s.k];
      return [tx(230, 130, Q(1, a), s.k === 1 ? "s" : "i", { size: 70, b: true }), tx(290, 90, Q(2, b), s.k === 2 ? "a" : "i", { size: 38, b: true }), tx(340, 130, "=", "m", { size: 54 }), tx(375, 130, Q(0, c), s.k === 0 ? "n" : "i", { size: s.n === 2 && (s.k || s.o) ? 54 : 70, b: true, an: "start" }),
        tx(320, 190, ["potęga", "pierwiastek", "logarytm"][s.k], col, { size: 22, b: true }), tx(320, 224, [`${Array(b).fill(a).join(" · ")} = ?`, `jaka liczba do potęgi ${b} daje ${c}?   ${["", "", "√", "∛", "⁴√"][b]}${c}`, `do jakiej potęgi podnieść ${a}, żeby dostać ${c}?   log${{ 2: "₂", 3: "₃", 10: "₁₀" }[a]} ${c}`][s.k], "m", { size: 17 })]; }
  });

  add("Ten sam wykres, zamienione osie", {
    ui: { a: seg("Podstawa", ["2", "3", "1/2"]) }, s: { x: 1.5 },
    draw: s => { const a = [2, 3, 0.5][s.a], y = a ** s.x, F = x => a ** x, G = x => x > 0 ? log(x) / log(a) : NaN;
      return [ax([-3, 5, -3, 5], { at: [20, 6, 380, 248], eq: true, tk: 1 }, fn(F), fn(G, { col: "n", n: 1200 }), fn(x => x, { col: "m", w: 1.5, dash: true }), ln(s.x, y, y, s.x, "g", 2, true), pt(y, s.x, "n", 7), drag(s.x, y, x => { s.x = clamp(rnd(x, 0.1), s.a === 2 ? -2.3 : -3, s.a === 1 ? 1.4 : s.a === 2 ? 3 : 2.3); }, "a")),
        card(420, 40, 208, 76, `(${f(s.x)}; ${f(y)})`, `${["2", "3", "(1/2)"][s.a]} do potęgi ${f(s.x)} to ${f(y)}`, { col: "a" }), card(420, 140, 208, 76, `(${f(y)}; ${f(s.x)})`, `logarytm z ${f(y)} to ${f(s.x)}`, { col: "n" })]; },
    msg: () => "Przeciągnij bordowy punkt. Jego odbicie w prostej y = x idzie po wykresie logarytmu."
  });

  add("Od mrówki do góry", {
    ui: { k: seg("Skala", ["zwykła", "logarytmiczna"]) }, s: { a: 0, b: 1 },
    draw: s => { const O = [["mrówka", 0.003], ["mysz", 0.08], ["człowiek", 1.7], ["dom", 10], ["wieża", 100], ["ośmiotysięcznik", 8000]], X = v => s.k ? 40 + (log10(v) + 3) * 80 : 40 + v / 8000 * 560, un = v => v < 0.01 ? f(v * 1000) + " mm" : v < 1 ? f(v * 100) + " cm" : v < 1000 ? f(v) + " m" : f(v / 1000) + " km", [p, q] = [O[s.a], O[s.b]];
      return [ln(30, 130, 610, 130, "m", 2), s.k ? map(8, i => { const v = 10 ** (i - 3); return [ln(X(v), 124, X(v), 136, "m", 1.5), tx(X(v), 156, un(v), "m", { size: 13 })]; }) : seq(0, 8000, 2000).map(v => [ln(X(v), 124, X(v), 136, "m", 1.5), tx(X(v), 156, f(v / 1000) + " km", "m", { size: 13 })]),
        O.map(([n, v], i) => { const on = i === s.a || i === s.b, bx = 60 + 104 * i; return [ln(bx, 44, X(v), 124, on ? "a" : "r", on ? 2 : 1), pt(X(v), 130, on ? "a" : "n", 6), hit(n, () => { if (i !== s.b) { s.a = s.b; s.b = i; } }, card(bx - 48, 12, 98, 34, null, n, { on, size: n.length > 9 ? 12 : 14 }))]; }),
        ln(X(p[1]), 182, X(q[1]), 182, "g", 5), tx(320, 220, `${un(max(p[1], q[1]))} to ${f(max(p[1], q[1]) / min(p[1], q[1]), 0)} razy więcej niż ${un(min(p[1], q[1]))}`, "i", { size: 17, b: true }), tx(320, 246, s.k ? `odległość na osi: ${f(abs(log10(q[1] / p[1])))} kroku po 10 razy` : `odległość na osi: ${f(abs(q[1] - p[1]), 3)} m`, "m")]; },
    msg: s => s.k ? "Zaznacz dwie pary o podobnym ilorazie, na przykład dom i wieżę. Odcinek ma tę samą długość na całej osi." : "Prawie wszystko zlewa się w jeden punkt. Przełącz skalę."
  });

  add("Nawiń promień na okrąg", {
    ui: { t: sl("nawinięto promieni", 0, 6.28, 0.01, 0) },
    draw: s => { const C = "ansgvim", cx = 190, cy = 132, r = 98, A = (a, b, c, w) => par(t => cx + r * cos(t), t => cy - r * sin(t), { a, b, col: c, w });
      return [circ(cx, cy, r, "r", null, 0, 3), map(7, k => s.t > k && A(k, min(s.t, k + 1, 2 * PI), C[k], 8)), map(7, k => k <= s.t && ln(cx, cy, cx + r * cos(k), cy - r * sin(k), C[max(0, k - 1)], 1.5)), ln(cx, cy, cx + r, cy, "i", 3), tx(cx + 50, cy + 18, "r", "i", { size: 17, b: true }),
        map(7, k => { const l = k < 6 ? 1 : 0.283, u = clamp(s.t - k, 0, l); return u < l && ln(360 + 90 * u, 70 + 20 * k, 360 + 90 * l, 70 + 20 * k, C[k], 7); }), tx(360, 40, "odcinki o długości r do nawinięcia", "m", { an: "start" }), tx(360, 226, `kąt: ${f(s.t)} rad = ${f(s.t * 180 / PI, 0)}°`, "a", { an: "start", size: 20, b: true }), drag(cx + r * cos(s.t), cy - r * sin(s.t), (x, y) => { let a = atan2(cy - y, x - cx); if (a < 0) a += 2 * PI; if (abs(a - s.t) < 3) s.t = min(6.28, rnd(a, 0.01)); }, "i", { step: 8 })]; },
    msg: s => s.t >= 6.27 ? "Pełny obrót: sześć promieni i kawałek, czyli 2π ≈ 6,28." : s.t >= 1 ? `Łuk ma ${f(s.t)} promienia, więc kąt ma ${f(s.t)} radiana.` : "Przeciągnij punkt po okręgu albo użyj suwaka."
  });

  add("Punkt na kole", {
    ui: { t: sl("kąt θ", -6.3, 12.6, 0.05, 0.8), c: tog("Pokaż też cosinus") },
    draw: s => { const r = 82, cx = 105, cy = 130, k = 19, X = v => 330 + k * v, y = sin(s.t), x = cos(s.t);
      return [circ(cx, cy, r, "i"), ln(cx - r - 8, cy, 625, cy, "m", 1.2), ln(330, 30, 330, 230, "m", 1.2), par(X, t => cy - r * sin(t), { a: -6.3, b: 12.6, col: "r", w: 2 }), par(X, t => cy - r * sin(t), { a: 0, b: s.t || 0.001 }), s.c && par(X, t => cy - r * cos(t), { a: 0, b: s.t || 0.001, col: "n" }),
        ln(cx, cy, cx + r * x, cy - r * y, "i", 3), ln(cx + r * x, cy, cx + r * x, cy - r * y, "a", 4), s.c && ln(cx, cy, cx + r * x, cy, "n", 4), ln(cx + r * x, cy - r * y, X(s.t), cy - r * y, "a", 1.2, true), pt(X(s.t), cy - r * y, "a", 6), s.c && pt(X(s.t), cy - r * x, "n", 6), [-2, -1, 1, 2, 3, 4].map(m => tx(X(m * PI), cy + 18, (m < 0 ? "−" : "") + (abs(m) === 1 ? "" : abs(m)) + "π", "m", { size: 13 })),
        drag(cx + r * x, cy - r * y, (u, v) => { const a = atan2(cy - v, u - cx); let d = a - (s.t % (2 * PI)); while (d > PI) d -= 2 * PI; while (d < -PI) d += 2 * PI; s.t = clamp(rnd(s.t + d, 0.05), -6.3, 12.6); }, "a", { step: 8 }), tx(cx, 246, `sin θ = ${f(y)}${s.c ? `, cos θ = ${f(x)}` : ""}`, "a", { b: true })]; },
    msg: () => "Kręć punktem w obie strony, także kilka razy dookoła. Wykres zapisuje jego wysokość."
  });

  add("Latarka i ściana", {
    ui: { d: sl("kąt, stopnie", -89, 89, 1, 30) },
    draw: s => { const a = s.d * PI / 180, h = tan(a), y = 130 - 62 * h, out = abs(h) > 2;
      return [circ(110, 130, 62, "i"), ln(172, 6, 172, 254, "i", 5), out ? ln(110, 130, 110 + 124 / abs(h), h > 0 ? 6 : 254, "g", 3) : [ln(110, 130, 172, y, "g", 3), ln(172, 130, 172, y, "a", 7), pt(172, y, "g", 9)], pt(110, 130, "g", 9), out && [ar(200, h > 0 ? 50 : 210, 200, h > 0 ? 10 : 250, "a"), tx(214, h > 0 ? 36 : 236, "poza ścianą", "a", { an: "start" })],
        ax([-90, 90, -6, 6], { at: [330, 10, 295, 240], tk: [30, 2], fx: v => f(v) + "°" }, fn(x => abs(x) > 89.5 ? NaN : tan(x * PI / 180), { col: "r", w: 2, n: 700 }), pt(s.d, h, "a", 7), ln(s.d, 0, s.d, h, "a", 3)), tx(182, 128, "", "i"), tx(215, 150, `tg = ${f(h)}`, "a", { an: "start", b: true, size: 17 })]; },
    msg: s => abs(s.d) >= 85 ? "Ostatnie stopnie kosztują najwięcej: plama ucieka coraz szybciej, a przy 90° promień jest równoległy do ściany." : "Podnoś latarkę. Wysokość plamy to tangens kąta."
  });

  add("Trzy pokrętła fali", {
    ui: { A: sl("amplituda A", 0, 2, 0.1, 1), w: sl("częstość ω", 0.5, 3, 0.1, 1), p: sl("faza φ", -3.1, 3.1, 0.1, 0) },
    draw: s => ax([0, 13, -2.3, 2.3], { at: [20, 8, 600, 235], tk: [PI, 1], fx: v => { const k = round(v / PI); return (k === 1 ? "" : k) + "π"; } }, fn(sin, { col: "r" }), fn(x => s.A * sin(s.w * x + s.p)), drag((PI / 2 - s.p + 2 * PI * (s.p > PI / 2)) / s.w, s.A, (x, y) => { s.A = clamp(rnd(y, 0.1), 0, 2); }, "a")),
    msg: s => `Od jednego szczytu do następnego: ${f(2 * PI / s.w)}. Wysokość szczytu: ${f(s.A)}. Przesunięcie w lewo: ${f(s.p / s.w)}.`
  });

  add("Symetrie okręgu", {
    ui: { k: seg("Porównaj θ z", ["−θ", "π − θ", "π + θ", "θ + 2π"]) }, s: { t: 0.6 },
    draw: s => { const t = s.t, u = [-t, PI - t, PI + t, t + 2 * PI][s.k], P = a => [cos(a), sin(a)], [x, y] = P(t), [p, q] = P(u);
      return [ax([-1.35, 1.35, -1.2, 1.2], { at: [10, 6, 330, 248], eq: true }, circ(0, 0, 1, "i"), s.k === 0 && ln(-1.3, 0, 1.3, 0, "g", 3, true), s.k === 1 && ln(0, -1.2, 0, 1.2, "g", 3, true), s.k === 2 && ln(-x * 1.1, -y * 1.1, x * 1.1, y * 1.1, "g", 2, true), ln(0, 0, p, q, "n", 2), ln(0, 0, x, y, "a", 2.5), ln(x, 0, x, y, "a", 2, true), ln(p, 0, p, q, "n", 2, true), pt(p, q, "n", 7), drag(x, y, (a, b) => { s.t = rnd(atan2(b, a), 0.02); }, "a", { step: 0.06 }), tx(x * 1.2, y * 1.2, "θ", "a", { b: true, size: 17, dy: 5 })),
        card(365, 24, 265, 92, "θ", [`cos: ${f(x)}`, `sin: ${f(y)}`], { col: "a", size: 16 }), card(365, 132, 265, 92, ["−θ", "π − θ", "π + θ", "θ + 2π"][s.k], [`cos: ${f(p)}`, `sin: ${f(q)}`], { col: "n", size: 16 })]; },
    msg: s => ["Odbicie w osi poziomej: cosinus bez zmian, sinus zmienia znak.", "Odbicie w osi pionowej: sinus bez zmian, cosinus zmienia znak.", "Obrót o pół okręgu: oba znaki się zmieniają.", "Pełny obrót: ten sam punkt, więc te same wartości."][s.k]
  });

  add("Mapa funkcji", {
    ui: { q: btn("Inna sytuacja", s => { s.i = (s.i + 1) % 8; s.g = -1; }) }, s: { i: 0, g: -1 },
    draw: s => { const Q = [["Bakterie podwajają się co godzinę", 1], ["Ile wody zmieści dwa razy większa butelka", 0], ["Wysokość krzesełka na diabelskim młynie", 3], ["Po ilu latach lokata się potroi", 2], ["Pole powierzchni balonu o promieniu r", 0], ["Długość dnia w kolejnych miesiącach", 3], ["Ile dni rozpadu zostało do 1% próbki", 2], ["Lek znika z krwi o 20% na godzinę", 1]][s.i];
      return [tx(320, 28, Q[0], "i", { size: 19, b: true }), map(4, i => { const at = pn(i + 1, 4); return hit(["potęga", "wykładnicza", "logarytm", "sinus"][i], () => { s.g = i; }, rc(at[0] - 4, 48, at[2] + 8, 196, s.g === i ? (i === Q[1] ? "s" : "a") : "w", s.g === i ? (i === Q[1] ? "s" : "a") : "r", s.g === i ? 0.14 : 1, 1.5, 8), ax([[0, 2, 0, 4], [0, 4, 0, 16], [0, 8, -1, 3], [0, 13, -1.4, 1.4]][i], { at: [at[0] + 8, 62, at[2] - 16, 110] }, fn([x => x * x, x => 2 ** x, x => x > 0.2 ? log2(x) : NaN, sin][i], { col: "nasv"[i] })),
        tx(at[0] + at[2] / 2, 200, ["potęga", "wykładnicza", "logarytm", "sinus"][i], "i", { b: true, size: 16 }), tx(at[0] + at[2] / 2, 224, ["skala", "stały procent", "po jakim czasie?", "drganie"][i], "m")); })]; },
    msg: s => { const a = [1, 0, 3, 2, 0, 3, 2, 1][s.i]; return s.g < 0 ? "Która rodzina pasuje?" : s.g === a ? "Pasuje. Rodzaj zmiany podpowiedział rodzaj funkcji." : "Zastanów się, co tu jest stałe: iloraz, wykładnik czy okres."; }
  });
})();
