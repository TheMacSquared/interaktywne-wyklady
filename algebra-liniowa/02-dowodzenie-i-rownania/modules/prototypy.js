// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, seq, map, ln, ar, pt, tx, poly, circ, rc, fn, par, ax, card, cards, drag,
    hit, sl, num, seg, tog, btn, steps } = lcProto;
  const { sin, cos, sqrt, abs, floor, PI, min, max } = Math;

  const prime = n => { for (let d = 2; d * d <= n; d++) if (n % d === 0) return d; return 0; };   // najmniejszy dzielnik albo 0
  const go41 = (s, k) => { s.n = min(44, s.n + k); };
  add("Czterdzieści trafień z rzędu", {
    ui: { a: btn("+1", s => go41(s, 1)), b: btn("+10", s => go41(s, 10)), r: btn("Od nowa", s => { s.n = -1; }) },
    s: { n: -1 },
    draw: s => {
      const v = s.n * s.n + s.n + 41, d = s.n >= 0 && prime(v), all = map(s.n + 1, k => prime(k * k + k + 41));
      return [tx(320, 24, "n² + n + 41", "i", { size: 20, b: true }), map(45, k => { const x = 24 + 40 * (k % 15), y = 40 + 40 * floor(k / 15), on = k <= s.n, c = on ? (all[k] ? "a" : "s") : "r";
        return [rc(x, y, 34, 34, on ? c : "w", c, 0.4, 1.5, 4), tx(x + 17, y + 22, k, on ? "i" : "m", { size: 13 })]; }),
        s.n >= 0 && tx(320, 200, `n = ${s.n}:  ${v} ` + (d ? `= ${d} · ${v / d}, liczba złożona` : "to liczba pierwsza"), d ? "a" : "s", { size: 19, b: true }),
        tx(320, 236, `trafień: ${all.filter(q => !q).length},  porażek: ${all.filter(q => q).length}`, "i", { size: 16 })];
    },
    msg: s => s.n < 0 ? "Sprawdź kolejne n. Po ilu trafieniach uwierzysz, że wzór daje zawsze liczbę pierwszą?" : s.n < 40 ? "Na razie same trafienia." : "Dla n = 40 mamy 40² + 40 + 41 = 41². Jedna porażka obala tezę o wszystkich n."
  });

  add("Anatomia twierdzenia", {
    s: { i: 0 }, ui: { n: num("Sprawdź n", 0, 200, 1, 3) },
    draw: s => {
      const v = s.n * s.n + s.n + 41, int = Number.isInteger(s.n), d = int ? prime(v) : 1;
      return [cards([["Założenie", "n to liczba", "naturalna"], ["Teza", "n² + n + 41", "jest pierwsza"], ["Dowód", "powód dla", "każdego n"], ["Kontrprzykład", "jedno n, które", "łamie tezę"]], { y: 14, h: 96, size: 15, on: s.i, pick: i => { s.i = i; } }),
        tx(320, 150, ["Warunek, który musi być spełniony, zanim cokolwiek obiecamy.", "To, co obiecujemy, gdy założenie jest spełnione.", "Tu go nie ma: czterdzieści trafień to nie powód.", "Spełnia założenie, a teza dla niego nie zachodzi."][s.i], "i", { size: 16 }),
        card(120, 174, 400, 72, int ? `n = ${s.n}:  ${f(v)}${d ? ` = ${d} · ${v / d}` : ""}` : `n = ${f(s.n)}`, int ? (d ? "założenie spełnione, teza nie: kontrprzykład" : "założenie spełnione, teza też") : "założenie niespełnione, więc nic nie obiecano", { on: int && !!d })];
    }, msg: () => "Klikaj karty i wpisz własne n, na przykład 40, 41 albo 2,5."
  });

  add("Suma liczb nieparzystych", {
    ui: { n: steps(7, 1) },
    draw: s => { const n = s.n + 1, C = "agsnvim";
      return [map(n, i => map(n, j => { const k = max(i, j), c = C[k]; return rc(50 + 30 * i, 226 - 30 * (j + 1), 27, 27, c, c, k === n - 1 ? 0.65 : 0.3, 1.5, 3); })),
        map(n, k => tx(330 + 38 * k, 70, (k ? "+ " : "") + (2 * k + 1), C[k], { size: 18, b: k === n - 1 })),
        tx(330, 130, `= ${n * n} = ${n}²`, "i", { size: 26, b: true, an: "start", dx: -8 }), n < 7 && tx(322, 180, `następny narożnik: ${n} + ${n} + 1 = ${2 * n + 1}`, "m", { an: "start" })]; },
    msg: () => "Każdy narożnik ma o dwa klocki więcej od poprzedniego i powiększa kwadrat o jeden rząd z każdej strony."
  });

  const chain = (root, s) => {
    const two = root === 2, T = two ? [["√2 = p/q", "nieskracalny"], ["p² = 2q²", "p parzyste"], ["p = 2k", "q² = 2k²"], ["q² parzyste", "q parzyste"]] : [["√4 = p/q", "nieskracalny"], ["p² = 4q²", "p parzyste"], ["p = 2k", "q² = k²"], ["q parzyste?", "nie wynika"]];
    return T.map((c, i) => i <= s.k && [i > 0 && ar(12 + 161 * i - 28, 85, 12 + 161 * i - 4, 85, "m", 2), hit(c.join(", "), () => { s.pick = i; }, card(12 + 161 * i, 48, 131, 74, null, c, { size: 16, on: s.pick === i || i === s.k }))]);
  };
  add("Łańcuch do sprzeczności", {
    ui: { k: steps(4) }, s: { pick: -1 },
    draw: s => [tx(20, 28, "Załóżmy, że √2 jest ułamkiem.", "i", { an: "start", size: 16 }), chain(2, s),
      s.k === 3 && s.pick === 0 && [par(t => 320 + 245 * cos(t), t => 128 + 70 * sin(t), { a: 0.05, b: PI - 0.12 }), ar(78, 146, 75, 126), tx(320, 236, "p i q parzyste: ułamek dałoby się skrócić przez 2", "a", { b: true, size: 17 })]],
    msg: s => s.k < 3 ? "Odsłaniaj kolejne wnioski." : s.pick === 0 ? "Sprzeczność z początkiem, więc √2 nie jest ułamkiem." : "Z którym ogniwem kłóci się ostatnie? Kliknij je."
  });

  add("Ten sam dowód dla √4", {
    ui: { r: seg("Uruchom dowód dla", ["√2", "√4"]), k: steps(4) }, s: { pick: -1 },
    draw: s => [chain(s.r ? 4 : 2, s), s.k === 3 && (s.r ? [ln(535, 60, 590, 112, "a", 5), ln(590, 60, 535, 112, "a", 5), tx(320, 180, "z q² = k² nie wynika, że q jest parzyste", "a", { b: true, size: 17 }), tx(320, 212, "i dobrze: √4 = 2/1", "i", { size: 17 })] : tx(320, 180, "p i q parzyste: sprzeczność z nieskracalnością", "s", { b: true, size: 17 }))],
    msg: () => "Przejdź cały łańcuch dla √2, a potem dla √4. W którym miejscu pęka?"
  });

  add("Trzy drogi do tezy", {
    ui: { t: seg("Twierdzenie", ["n parzyste, więc n² parzyste", "n² parzyste, więc n parzyste", "√2 nie jest ułamkiem"]) }, s: { d: [-1, -1, -1] },
    draw: s => map(3, i => { const x = 110 + 210 * i, best = s.t === i, on = s.d[s.t] === i, c = "sna"[i];
      return hit(["wprost", "kontrapozycja", "sprzeczność"][i], () => { s.d[s.t] = i; }, rc(x - 98, 6, 196, 248, on ? (best ? "s" : "g") : "w", on ? (best ? "s" : "g") : "r", on ? 0.13 : 1, 1.5, 8), tx(x, 30, ["wprost", "kontrapozycja", "sprzeczność"][i], "i", { b: true, size: 17 }),
        card(x - 55, 44, 110, 38, null, ["p", "nie q", "p i nie q"][i], { size: 16 }), ar(x, 86, x, 160, c, 4), card(x - 55, 164, 110, 38, null, ["q", "nie p", "fałsz"][i], { size: 16 }),
        on && tx(x, 236, best ? "najkrótsza" : "da się, ale dłużej", best ? "s" : "g", { b: true })); }),
    msg: s => { const d = s.d[s.t]; if (d < 0) return "Kliknij drogę, która wydaje się najkrótsza dla wybranego twierdzenia."; return ["n = 2k daje n² = 4k² = 2 · 2k². Od założenia prosto do tezy.", "Zamiast tego: n nieparzyste, n = 2k + 1, więc n² = 2(2k² + 2k) + 1 jest nieparzyste.", "Zakładamy p/q nieskracalne i dochodzimy do tego, że da się je skrócić."][s.t]; }
  });

  add("Domino", {
    s: { off: [], push: true, t: 0 },
    ui: { p: tog("Popchnij pierwszy", true), t: sl("czas", 0, 13, 0.1, 0), r: btn("Wstaw wszystkie", s => { s.off = []; s.t = 0; }) },
    draw: s => { const N = 13, gone = i => s.off.includes(i), first = min(N, ...s.off), stop = s.p ? first : 0;
      return [ln(12, 200, 628, 200, "m", 3), s.p && s.t < 1 && ar(6, 130, 28, 130, "i"), map(N, i => { const x = 34 + 46 * i, full = i + 1 >= stop ? 1.35 : 0.98, a = i < stop ? clamp(s.t - i, 0, 1) * full : 0, up = [[0, 0], [11, 0], [11, -84], [0, -84]];
        const P = up.map(([u, v]) => [x + 11 + (u - 11) * cos(a) - v * sin(a), 200 + (u - 11) * sin(a) + v * cos(a)]);
        return hit(gone(i) ? `wstaw klocek ${i + 1}` : `wyjmij klocek ${i + 1}`, () => { s.off = gone(i) ? s.off.filter(j => j !== i) : [...s.off, i]; s.t = 0; },
          rc(x - 6, 112, 30, 92, "w", null, 0.01, 0), gone(i) ? rc(x, 116, 11, 84, null, "a", 0, 1.5) : poly(P, a > 0 ? "a" : "n", { op: 0.55 })); }),
        tx(320, 40, `przewrócone: ${map(N, i => i < stop && s.t > i + 0.5).filter(Boolean).length} z ${N - s.off.length}`, "i", { size: 18, b: true })]; },
    msg: s => !s.p ? "Nikt nie popchnął pierwszego klocka, więc nic się nie dzieje, choć rząd jest cały." : s.off.length ? "Rząd przerwany: klocki za luką stoją." : "Przesuń czas. Potem kliknij klocek, żeby go wyjąć, albo nie popychaj pierwszego."
  });

  add("Od n do n + 1", {
    ui: { n: steps(7, 3), h: tog("Dołóż kopię schodków") },
    draw: s => { const n = s.n + 1, u = min(34, 226 / (n + 1)), S = n * (n + 1) / 2;
      return [map(n, i => map(i + 1, j => rc(30 + u * i, 236 - u * (j + 1), u - 3, u - 3, i === n - 1 ? "a" : "n", i === n - 1 ? "a" : "n", 0.45, 1.5, 2))), s.h && map(n, i => map(n - i, j => rc(30 + u * i, 236 - u * (i + j + 2), u - 3, u - 3, "g", "g", 0.2, 1.5, 2))),
        s.h ? [tx(480, 90, `prostokąt ${n} × ${n + 1}`, "i", { size: 18 }), tx(480, 130, `połowa: ${n} · ${n + 1} / 2 = ${S}`, "a", { size: 20, b: true })] : [tx(480, 70, n > 1 ? `było ${n - 1} · ${n} / 2 = ${S - n}` : "zaczynamy od zera", "n", { size: 18 }), tx(480, 110, `+ ${n}`, "a", { size: 20, b: true }), tx(480, 150, `jest ${n} · ${n + 1} / 2 = ${S}`, "a", { size: 18, b: true })],
        tx(480, 215, "n(n + 1)/2", "i", { size: 20 })]; },
    msg: () => "Każde „Dalej” dokłada kolumnę. Nowa suma znów pasuje do wzoru, bo n(n + 1)/2 + (n + 1) = (n + 1)(n + 2)/2."
  });

  add("Domino co drugi klocek", {
    ui: { k: seg("Klocek przewraca", ["następny", "co drugi", "co trzeci"], 1), r: btn("Podnieś wszystkie", s => { s.p = []; }) }, s: { p: [0] },
    draw: s => { const st = s.k + 1, down = i => s.p.some(q => i >= q && (i - q) % st === 0);
      return [ln(12, 180, 628, 180, "m", 3), map(12, i => { const x = 28 + 50 * i, d = down(i); return [hit(`popchnij klocek ${i + 1}`, () => { s.p = s.p.includes(i) ? s.p.filter(q => q !== i) : [...s.p, i]; }, rc(x - 12, 60, 40, 146, "w", null, 0.01, 0), d ? poly([[x + 12, 180], [x + 2, 175], [x + 34, 100], [x + 44, 105]], "a", { op: 0.5 }) : rc(x, 96, 12, 84, "n", "n", 0.5), tx(x + 6, 202, i + 1, "m")),
        s.p.includes(i) && ar(x - 12, 78, x + 10, 92, "i"), d && i + st < 12 && par(t => x + 26 + 25 * st + 25 * st * cos(t), t => 88 - 14 * st * sin(t), { a: 0.1, b: PI, w: 2 })]; }),
        tx(320, 242, `popchnięte: ${s.p.length}, przewrócone: ${map(12, down).filter(Boolean).length} z 12`, "i", { b: true, size: 17 })]; },
    msg: s => { const st = s.k + 1, ok = map(12, i => s.p.some(q => i >= q && (i - q) % st === 0)).every(Boolean); return ok ? `Leżą wszystkie. Przy tym kroku trzeba popchnąć ${["pierwszy klocek", "dwa pierwsze klocki", "trzy pierwsze klocki"][s.k]}.` : "Klikaj klocki, które popychasz, aż przewrócą się wszystkie."; }
  });

  add("Gdzie pęka dowód", {
    ui: { k: seg("Dowód", ["n = n + 1", "wszystkie konie są jednej maści"]) }, s: { g: [-1, -1] },
    draw: s => { const g = s.g[s.k], bad = s.k ? 1 : 0, txt = s.k ? ["n = 1: jeden koń, jedna maść", "krok od 1 do 2", "krok od 2 do 3", "krok od 3 do 4"] : ["n = 1: czy 1 = 2?", "krok od 1 do 2", "krok od 2 do 3", "krok od 3 do 4"];
      return [ln(20, 128, 620, 128, "m", 3), map(8, i => { const x = 60 + 70 * i, down = g === bad && s.k && i === 0; return down ? poly([[x + 11, 128], [x + 2, 124], [x + 28, 62], [x + 37, 66]], "a", { op: 0.5 }) : rc(x, 52, 11, 76, "n", "n", 0.5); }), g === bad && (s.k ? circ(112, 90, 30, "a", null, 0, 3, true) : circ(66, 90, 46, "a", null, 0, 3, true)),
        txt.map((t, i) => hit(t, () => { s.g[s.k] = i; }, card(12 + 156 * i, 160, 148, 54, null, t.split(": "), { on: g === i, size: 13 })))]; },
    msg: s => { const g = s.g[s.k]; if (g < 0) return (s.k ? "„Z grupy n + 1 koni wyjmij jednego: reszta ma jedną maść. Wyjmij innego: też. Więc wszystkie mają tę samą.”" : "„Jeśli n = n + 1, to po dodaniu 1 także n + 1 = n + 2.”") + " Wskaż miejsce, w którym rząd ma przerwę."; if (s.k ? g === 1 : g === 0) return s.k ? "Przy dwóch koniach obie grupy nie mają wspólnego konia, więc nic ich nie łączy." : "Krok jest poprawny, ale nikt nie popchnął pierwszego klocka: 1 = 2 to fałsz."; return "To miejsce akurat działa. Szukaj dalej."; }
  });

  add("Zgubione rozwiązania", {
    ui: { m: seg("Przekształcenie", ["przed", "razy x", "razy x²"]), c: sl("prawa strona c", 0.25, 2.5, 0.25, 1) },
    draw: s => { const c = s.c, z = 1 / c, X = v => 505 + v * 27, bar = (y, a, b, col, w = 9, d) => ln(X(a), y, X(b), y, col, w, d);
      return [ax([-4, 4, -3, 3.5], { at: [20, 10, 330, 235], tk: [1, 1] }, s.m === 1 ? [fn(x => c * x, { col: "n" }), ln(-4, 1, 4, 1, "a", 3)] : s.m === 2 ? [fn(x => c * x * x, { col: "n" }), fn(x => x)] : [fn(x => abs(x) < 0.05 ? NaN : 1 / x), ln(-4, c, 4, c, "n", 3)]),
        tx(505, 34, ["1/x < c", "1 < c·x", "x < c·x²"][s.m].replace("c", c === 1 && s.m === 0 ? "1" : f(c)), "i", { size: 19, b: true }), tx(505, 78, "rozwiązania na początku", "m"), bar(98, -4, 4, "m", 2), bar(98, -4, 0, "s"), bar(98, z, 4, "s"),
        tx(505, 148, "po przekształceniu", "m"), bar(168, -4, 4, "m", 2), s.m !== 1 && bar(168, -4, 0, "s"), bar(168, z, 4, "s"), s.m === 1 && bar(168, -4, 0, "a", 4, true), [0, z].map(v => [tx(X(v), 122, f(v), "m", { size: 13 }), tx(X(v), 192, f(v), "m", { size: 13 })]),
        tx(505, 232, ["", "ujemne x zgubione", "nic nie zginęło"][s.m] || " ", s.m === 1 ? "a" : "s", { b: true, size: 17 })]; },
    msg: s => ["Rozwiązania leżą tam, gdzie bordowa krzywa jest pod niebieską.", "Dla ujemnych x mnożenie odwraca nierówność, a tutaj nikt jej nie odwrócił.", "x² jest dodatnie dla każdego x ≠ 0, więc mnożenie niczego nie psuje."][s.m]
  });

  add("Fałszywe rozwiązanie", {
    ui: { k: seg("Równanie", ["√x = x − 2", "x = (x − 2)²"]), x: sl("x", 0, 6, 0.5, 2) },
    draw: s => { const L = s.k ? s.x : sqrt(s.x), P = s.k ? (s.x - 2) ** 2 : s.x - 2, eq = abs(L - P) < 1e-9, r = s.k ? [1, 4] : [4];
      return [ax([-0.5, 6.2, -2.5, 6], { at: [30, 10, 360, 240], tk: [1, 2] }, fn(x => s.k ? x : sqrt(x), { a: 0 }), fn(x => s.k ? (x - 2) ** 2 : x - 2, { col: "n" }), r.map(v => pt(v, s.k ? v : sqrt(v), v === 4 ? "s" : "a", 7, v === 1)), ln(s.x, L, s.x, P, "g", 3), drag(s.x, L, x => { s.x = clamp(rnd(x, 0.5), 0, 6); }, "a", { step: 0.5 }), pt(s.x, P, "n", 5)),
        card(415, 20, 213, 110, `x = ${f(s.x)}`, [`lewa strona: ${f(L)}`, `prawa strona: ${f(P)}`, eq ? "równe" : "różne"], { on: eq }), eq && s.k === 1 && card(415, 145, 213, 90, s.x === 4 ? "prawdziwe" : "fałszywe", s.x === 4 ? "√4 = 4 − 2" : ["√1 = 1, a 1 − 2 = −1", "kwadrat ukrył znak"], { col: s.x === 4 ? "s" : "a" })]; },
    msg: () => "Znajdź wszystkie przecięcia w obu równaniach. Które przybyło po podniesieniu do kwadratu?"
  });

  add("Moduł to odległość", {
    s: { a: 1, r: 2 }, ui: { k: seg("Nierówność", ["|x − a| < r", "|x − a| > r"]) },
    draw: s => { const X = v => 320 + 46 * v, l = s.a - s.r, u = s.a + s.r, V = x => (x - 320) / 46, m = s.a < 0 ? "|x + " + f(-s.a) : "|x − " + f(s.a);
      return [tx(320, 40, `${s.a === 0 ? "|x" : m}| ${s.k ? ">" : "<"} ${f(s.r)}`, "a", { size: 24, b: true }), ln(20, 130, 620, 130, "m", 2), seq(-6, 6).map(v => [ln(X(v), 125, X(v), 135, "m", 1), tx(X(v), 158, f(v), "m", { size: 13 })]),
        s.k ? [ln(20, 130, X(l), 130, "a", 9), ln(X(u), 130, 620, 130, "a", 9)] : ln(X(l), 130, X(u), 130, "a", 9), pt(X(l), 130, "a", 7, true), ar(X(s.a), 95, X(u), 95, "n", 2), ar(X(s.a), 95, X(l), 95, "n", 2), tx(X(s.a + s.r / 2), 86, "r", "n", { size: 17 }), tx(X(s.a - s.r / 2), 86, "r", "n", { size: 17 }),
        drag(X(s.a), 130, x => { s.a = clamp(rnd(V(x), 0.5), -4, 4); s.r = min(s.r, 6 - abs(s.a)); }, "i", { step: 23, lab: "środek a" }), drag(X(u), 130, x => { s.r = clamp(rnd(V(x) - s.a, 0.5), 0.5, 6 - abs(s.a)); }, "n", { step: 23, lab: "koniec przedziału" }),
        tx(320, 215, s.k ? `x < ${f(l)} albo x > ${f(u)}` : `${f(l)} < x < ${f(u)}`, "i", { size: 20, b: true })]; },
    msg: () => "Przeciągnij środek a i prawy koniec. Warunek pyta tylko o to, jak daleko jest od a."
  });

  add("Która metoda do której tezy?", {
    s: { t: 0, m: [-1, -1, -1, -1] },
    draw: s => { const T = ["dla każdego n: 1 + 2 + … + n = n(n + 1)/2", "nie istnieje ułamek równy √2", "jeśli n² parzyste, to n parzyste", "każda liczba n² + n + 41 jest pierwsza"], M = ["indukcja", "sprzeczność", "kontrapozycja", "kontrprzykład", "wprost"];
      return [T.map((t, i) => hit(t, () => { s.t = i; }, card(12, 8 + 62 * i, 370, 52, null, t, { size: 15, on: s.t === i }), s.m[i] >= 0 && tx(396, 40 + 62 * i, s.m[i] === i ? "✓" : "✗", s.m[i] === i ? "s" : "a", { size: 22, b: true }))),
        M.map((m, j) => hit(m, () => { s.m[s.t] = j; if (j === s.t && s.t < 3) s.t++; }, card(430, 8 + 49 * j, 198, 42, null, m, { size: 15, on: s.m.includes(j) && s.m[j] === j })))]; },
    msg: s => { const ok = s.m.filter((v, i) => v === i).length; return ok === 4 ? "Kształt tezy podpowiedział metodę: „dla każdego n”, „nie istnieje”, „jeśli… to” z łatwiejszym zaprzeczeniem, podejrzane „każda”." : `Zaznacz tezę i wybierz metodę. Trafione: ${ok} z 4.`; }
  });
})();
