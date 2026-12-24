// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, seq, map, sum, ln, ar, pt, tx, pl, rc, fn, area, bars, pn, ax, tb, card, who, hit, sl,
    num, seg, tog, btn } = lcProto;
  const { sin, cos, exp, log, log10, sqrt, abs, floor, min, max, random, pow } = Math;

  const pts = (n, g, col, r = 5) => map(n, i => pt(i + 1, g(i + 1), typeof col === "function" ? col(i + 1) : col, r));
  const gm = x => { let p = 1; for (let i = 2; i <= x; i++) p *= i; return p; };

  add("Dawka po dawce", {
    ui: { n: num("dawek", 1, 14, 1, 3), D: sl("dawka, mg", 50, 200, 10, 100), q: sl("ile zostaje do jutra, %", 10, 80, 5, 50) },
    draw: s => { const q = s.q / 100, A = []; for (let i = 0; i < s.n; i++) A.push((i ? A[i - 1] * q : 0) + s.D); const L = s.D / (1 - q), top = max(L * 1.18, 230), a = A[s.n - 1]; return [ax([0.3, 15, 0, top], { at: [46, 10, 440, 226], tk: [1, top > 500 ? 200 : 50], xl: "dawka", yl: "mg" }, A.map((v, i) => [rc(i + 0.65, 0, 0.7, v - s.D, "n", "n", 0.5, 1), rc(i + 0.65, v - s.D, 0.7, s.D, "a", "a", 0.4, 1)]), ln(0, L, 15, L, "g", 2, true)), tx(565, 70, `${f(a, 1)} mg`, "i", { b: true, size: 24 }), tx(565, 96, "po ostatniej dawce", "m"), tx(565, 144, `poziom ${f(L, 0)} mg`, "g", { b: true, size: 18 }), tx(565, 184, `brakuje ${f(L - a, 1)} mg`, "m", { size: 16 })]; },
    msg: () => "Niebieskie to resztka po wczoraj, bordowe nowa dawka. Dodawaj dawki i patrz, jak maleje przyrost."
  });

  add("Krok po kroku albo od razu", {
    s: { k: 1 }, ui: { b: btn("Następny dzień", s => { s.k = min(s.k + 1, 40); }), n: num("skocz do dnia", 1, 100, 1, 10) },
    draw: s => { const a = n => 200 * (1 - pow(0.5, n)), k0 = max(1, s.k - 4); return [card(12, 8, 616, 112, null, "", { on: false }), tx(320, 32, "Krok po kroku: aₙ₊₁ = aₙ / 2 + 100", "i", { b: true, size: 17 }), map(min(5, s.k), i => { const x = 80 + 120 * i, n = k0 + i; return [tx(x, 76, f(a(n), 3), n === s.k ? "a" : "n", { b: true, size: 19 }), tx(x, 102, `dzień ${n}`, "m"), i > 0 && ar(x - 78, 70, x - 46, 70, "m", 2)]; }), card(12, 136, 616, 112, null, "", { on: true }), tx(320, 160, "Od razu: aₙ = 200 · (1 − 0,5ⁿ)", "i", { b: true, size: 17 }), tx(320, 204, `a w dniu ${s.n} = ${f(a(s.n), 6)}`, "a", { b: true, size: 24 }), tx(320, 234, s.n <= s.k ? "ten dzień jest już policzony także krokami" : `krokami brakuje jeszcze: ${s.n - s.k}`, "m")]; },
    msg: () => "Dojdź do wybranego dnia krokami i porównaj z jednym podstawieniem do wzoru."
  });

  const CI = [["5 − 4/n", n => 5 - 4 / n, "rosnący, ograniczony"], ["1 + 4/n", n => 1 + 4 / n, "malejący, ograniczony"], ["3 + 1,5 · (−1)ⁿ", n => 3 + 1.5 * (n % 2 ? -1 : 1), "niemonotoniczny, ograniczony"], ["0,06 · n²", n => 0.06 * n * n, "rosnący, nieograniczony"]], CO = [2, 0, 3, 1];
  add("Charaktery ciągów", {
    s: { q: 0, m: [-1, -1, -1, -1] }, ui: { b: tog("Pas ograniczający"), n: sl("wyrazów", 5, 40, 1, 10) },
    draw: s => [CI.map(([t], i) => hit(t, () => { s.q = i; }, card(12 + 157 * i, 4, 146, 36, null, t, { on: s.q === i, size: 16 }))),
      CO.map((k, i) => { const x = 12 + 157 * i, r = s.m.some((v, q) => v === i && q === k); return [hit(`wykres ${i + 1}`, () => { s.m[s.q] = i; }, rc(x, 74, 146, 158, "w", "r", 1, 1.5, 6), ax([0, s.n + 1, 0, max(6, k === 3 ? min(12, 0.06 * s.n * s.n) : 6)], { at: [x + 8, 82, 130, 142] }, s.b && rc(0, 0.5, s.n + 1, 5, "g", "g", 0.2, 1), pts(s.n, CI[k][1], n => s.b && CI[k][1](n) > 5.5 ? "a" : "n", 4))), r && tx(x + 73, 250, CI[k][2].split(", ")[0], "s", { b: true })]; }),
      s.m.map((v, i) => v >= 0 && ln(85 + 157 * i, 41, 85 + 157 * v, 73, CO[v] === i ? "s" : "a", 4, CO[v] !== i))],
    msg: s => { const v = s.m[s.q]; return v < 0 ? "Zaznacz wzór, a potem jego wykres. Potem włącz pas i dodaj wyrazów." : CO[v] === s.q ? `Zgadza się: ${CI[s.q][2]}.` : "Jeszcze nie. Policz pierwszy i drugi wyraz."; }
  });

  const osc = n => 2 + 1.8 * cos(1.9 * n) / pow(n, 0.75);
  add("Pas wokół granicy", {
    ui: { e: sl("ε", 0.05, 1.5, 0.05, 0.35), N: num("N", 0, 60, 1, 3), g: tog("Pokaż najmniejsze N") },
    draw: s => { let best = 0; for (let n = 1; n < 400; n++) if (abs(osc(n) - 2) >= s.e) best = n; const W = 60, out = map(W, i => i + 1).filter(n => n > s.N && abs(osc(n) - 2) >= s.e).length; s.out = out; s.best = best; return [ax([0, W + 1, 0, 4], { at: [34, 6, 596, 208], tk: [10, 1], xl: "n" }, rc(0, 2 - s.e, W + 1, 2 * s.e, "g", "g", 0.2, 1.5), ln(0, 2, W + 1, 2, "g", 1.5, true), pts(W, osc, n => n <= s.N ? "m" : abs(osc(n) - 2) < s.e ? "s" : "a", 4), ln(s.N + 0.5, 0, s.N + 0.5, 4, "i", 2, true), s.g && best <= W && ln(best + 0.5, 0, best + 0.5, 4, "n", 2)), tx(330, 254, out ? `za N wychodzi z pasa: ${out}` : "za N wszystkie wyrazy są w pasie", out ? "a" : "s", { b: true, size: 18 })]; },
    msg: s => s.g ? `Najmniejsze dobre N to ${s.best}. Zwęź pas: numer rośnie, ale zawsze się znajdzie.` : "Dobierz N do pasa, potem zwęź pas i szukaj od nowa."
  });

  add("Gra w ε i N", {
    s: { e: 0.1, h: [], r: null }, ui: { N: num("Twoje N", 0, 20000, 1, 5), b: btn("Odpowiadam", s => { const ok = 1 / (s.N + 1) < s.e; s.r = ok; s.h = [...s.h, [s.e, s.N, ok]].slice(-4); if (ok) s.e = Number((s.e / [2, 5, 10][floor(3 * random())]).toFixed(7)); if (s.e < 0.0001) s.e = 0.5; }) },
    draw: s => [who(70, 110, "a", 1.8), tx(70, 156, "podaje pas", "a"), who(570, 110, "n", 1.8), tx(570, 156, "podajesz numer", "n"), card(130, 12, 180, 52, null, `ε = ${f(s.e, 6)}`, { size: 20, on: true }), card(330, 12, 180, 52, null, `N = ${s.N}`, { size: 20 }), tx(320, 88, "ciąg: aₙ = 1/n, granica 0", "m"), s.h.map(([e, N, ok], i) => [tx(140, 122 + 34 * i, `ε = ${f(e, 6)}`, "i", { an: "start", size: 17 }), tx(290, 122 + 34 * i, `N = ${N}`, "i", { an: "start", size: 17 }), tx(490, 122 + 34 * i, ok ? "✓" : "✗", ok ? "s" : "a", { b: true, size: 22 })])],
    msg: s => s.r === null ? "Najpierw ε, potem N: wpisz numer, od którego wszystkie wyrazy 1/n są mniejsze od ε." : s.r ? "Dobra odpowiedź. Przeciwnik zwęża pas. Czy umiesz podać N od razu dla każdego ε?" : `Wyraz o numerze N + 1 to około ${f(1 / (s.N + 1), 5)}, a to nie mieści się w pasie.`
  });

  add("Prawie, ale nie", {
    ui: { k: seg("Ciąg", ["skacze", "ucieka", "co dziesiąty wyskakuje"]), g: sl("środek pasa", -1.5, 1.5, 0.1, 0), e: sl("ε", 0.1, 2.5, 0.1, 1.6) },
    draw: s => { const G = [n => n % 2 ? -1 : 1, n => 0.08 * n - 0.8, n => n % 10 ? 0.15 * cos(n) : 1.2][s.k], bad = n => abs(G(n) - s.g) >= s.e, W = 60, c = map(W, i => i + 1).filter(bad).length, inf = s.k === 1 || map(100, i => i + 201).some(bad); s.inf = inf; return [ax([0, W + 1, -2.7, 2.7], { at: [34, 6, 596, 218], tk: [10, 1], xl: "n" }, rc(0, s.g - s.e, W + 1, 2 * s.e, "g", "g", 0.2, 1.5), pts(W, G, n => bad(n) ? "a" : "s", 4)), tx(330, 252, `poza pasem w pierwszych 60: ${c}, dalej: ${inf ? "bez końca" : "już nic"}`, inf ? "a" : "s", { b: true, size: 17 })]; },
    msg: s => s.inf ? "Ten pas obala granicę: poza nim jest nieskończenie wiele wyrazów, nawet jeśli w środku też." : "Szeroki pas niczego nie wykrywa. Zwężaj go i przesuwaj środek."
  });

  add("Ten sam symbol, różne wyniki", {
    s: { g: [-1, -1, -1] }, ui: { n: sl("n", 1, 200, 1, 5) },
    draw: s => { const T = [["n / n²", n => 1 / n, "0", 1.1], ["(2n + 1) / n", n => 2 + 1 / n, "2", 3.3], ["n² / n", n => n, "∞", 1.1 * s.n + 1]]; return T.map(([t, g, r, H], i) => { const [x, , w] = pn(i + 1, 3), all = ["0", "2", "∞"], c = s.g[i]; return [tx(x + w / 2, 22, t, "i", { b: true, size: 19 }), ax([0, s.n + 1, 0, H], { at: [x, 34, w, 122] }, map(min(s.n, 60), k => { const n = 1 + k * max(1, (s.n - 1) / 59); return pt(n, g(n), "n", 3); }), pt(s.n, g(s.n), "a", 6)), tx(x + w / 2, 184, `n = ${s.n}: ${f(g(s.n), 3)}`, "a", { size: 17 }), all.map((a, j) => hit(`do ${a}`, () => { s.g[i] = j; }, card(x + 4 + (w - 4) / 3 * j, 202, (w - 20) / 3, 40, null, a, { on: c === j, size: 18, col: c === j ? a === r ? "s" : "a" : "i" })))]; }); },
    msg: s => s.g.includes(-1) ? "W każdym ilorazie licznik i mianownik rosną bez końca. Wytypuj granicę, potem przesuwaj n." : s.g.every((v, i) => v === i) ? "Trzy razy ∞/∞ i trzy różne wyniki." : "Przesuń n dalej i sprawdź swoje typy."
  });

  add("Jeden do nieskończoności", {
    ui: { p: sl("p w (1 + 1/nᵖ)ⁿ", 0.4, 2, 0.1, 1), n: sl("wyrazów", 10, 200, 10, 30) },
    draw: s => { const G = p => n => pow(1 + 1 / pow(n, p), n), v = pow(1 + 1 / pow(1e6, s.p), 1e6), w = s.p === 1 ? "e ≈ 2,718" : s.p > 1 ? "1" : "∞"; return [ax([0, s.n + 1, 0, 7], { at: [34, 8, 400, 228], tk: [s.n > 60 ? 50 : 10, 1], xl: "n" }, ln(0, 1, 999, 1, "n", 1.5, true), ln(0, exp(1), 999, exp(1), "g", 1.5, true), fn(G(2), { a: 1, col: "r", w: 1.5 }), fn(G(0.5), { a: 1, col: "r", w: 1.5 }), pts(s.n, G(s.p), "a", 3.5)), tx(540, 70, "podstawa dąży do 1", "m"), tx(540, 94, "wykładnik do ∞", "m"), tx(540, 150, `granica: ${w}`, s.p === 1 ? "g" : s.p > 1 ? "n" : "a", { b: true, size: 23 }), tx(540, 184, v > 1e6 ? "dla n = 10⁶: ogromna" : `dla n = 10⁶: ${f(v, 4)}`, "i")]; },
    msg: s => s.p === 1 ? "Podstawa zbliża się do 1 dokładnie w takim tempie, że wychodzi e." : s.p > 1 ? "Podstawa zbliża się do 1 za szybko, potęga nie zdąży urosnąć." : "Podstawa zbliża się do 1 za wolno i potęga wygrywa."
  });

  const RACE = [["ln n", n => log(n) / log(10), "n", n => log(n)], ["n", n => log10(n), "s", n => n], ["n²", n => 2 * log10(n), "g", n => n * n], ["2ⁿ", n => n * log10(2), "v", n => pow(2, n)], ["n!", n => sum(map(n, i => log10(i + 1))), "a", gm]];
  add("Wyścig ciągów", {
    ui: { n: sl("n", 1, 30, 1, 5), k: seg("Skala", ["zwykła", "logarytmiczna"]) },
    draw: s => { const L = r => r === RACE[0] ? n => log10(max(log(n), 0.01)) : r[1], val = RACE.map(r => [r[0], r[3](s.n), r[2]]), ord = val.slice().sort((a, b) => b[1] - a[1]), H = s.k ? max(1, 1.08 * L(RACE[4])(s.n), 1.08 * L(RACE[2])(s.n)) : max(4, min(100, 1.08 * ord[0][1])); return [ax([1, max(4, s.n), 0, H], { at: [50, 10, 350, 226], tk: [s.n > 12 ? 5 : 1, s.k ? (H > 12 ? 5 : H > 4 ? 2 : 0.5) : (H > 40 ? 20 : 4)], xl: "n", yl: s.k ? "liczba cyfr, mniej więcej" : "" }, RACE.map(r => [pl(map(s.n, i => [i + 1, min(9e3, s.k ? L(r)(i + 1) : r[3](i + 1))]), r[2], 3), pt(s.n, s.k ? L(r)(s.n) : r[3](s.n), r[2], 5)])), ord.map(([t, v, c], i) => [rc(425, 24 + 44 * i, 205, 36, c, c, 0.15, 1.5, 6), tx(438, 48 + 44 * i, `${i + 1}. ${t}`, c, { an: "start", b: true, size: 18 }), tx(620, 48 + 44 * i, v > 1e6 ? `ok. 10 do ${f(log10(v), 0)}` : f(v, 1), "i", { an: "end", size: 15 })])]; },
    msg: s => s.n < 4 ? "Na starcie kolejność bywa inna." : s.n > 4 ? "Od n = 5 kolejność już się nie zmienia: n!, 2ⁿ, n², n, ln n." : "Tu jeszcze jest remis: 2⁴ = 4²."
  });

  const LIM = [["(3n² + 5n) / (n² − 7)", ["n", "n²", "5n"], 1, ["n²(3 + 5/n) / (n²(1 − 7/n²))", "(3 + 5/n) / (1 − 7/n²)", "5/n i 7/n² dążą do 0", "granica 3"]], ["(2ⁿ + n³) / (3 · 2ⁿ − 1)", ["n³", "1", "2ⁿ"], 2, ["2ⁿ(1 + n³/2ⁿ) / (2ⁿ(3 − 1/2ⁿ))", "(1 + n³/2ⁿ) / (3 − 1/2ⁿ)", "n³/2ⁿ i 1/2ⁿ dążą do 0", "granica 1/3"]], ["(4n + 1) / (n² + n)", ["n²", "4n", "n"], 0, ["n²(4/n + 1/n²) / (n²(1 + 1/n))", "(4/n + 1/n²) / (1 + 1/n)", "licznik dąży do 0, mianownik do 1", "granica 0"]]];
  add("Wyłącz najsilniejszy wyraz", {
    s: { p: -1, c: 0 }, ui: { k: seg("Przykład", ["1", "2", "3"]), b: btn("Następny krok", s => { if (s.p === LIM[s.k][2]) s.c = min(3, s.c + 1); }) },
    draw: s => { if (s.old !== s.k) { s.old = s.k; s.p = -1; s.c = 0; } const [t, o, r, st] = LIM[s.k], ok = s.p === r; return [tx(320, 32, t, "i", { b: true, size: 23 }), tx(20, 75, "najszybciej rośnie:", "m", { an: "start", size: 16 }), o.map((v, i) => hit(v, () => { s.p = i; s.c = 0; }, card(190 + 140 * i, 52, 126, 38, null, v, { on: s.p === i, col: s.p === i ? ok ? "s" : "a" : "i", size: 18 }))), ok && st.slice(0, s.c + 1).map((v, i) => tx(320, 126 + 34 * i, i < 3 ? "= " + v : v, ["n", "i", "m", "g"][i], { b: i === 3, size: i === 3 ? 23 : 19 }))]; },
    msg: s => s.p < 0 ? "Wskaż wyraz, który dla dużych n rośnie najszybciej." : s.p !== LIM[s.k][2] ? "Ten wyraz zostaje w tyle. Porównaj wartości dla n = 100." : "Odsłaniaj kolejne kroki: po podzieleniu reszta gaśnie."
  });

  add("Ciąg w kleszczach", {
    ui: { k: seg("Ciąg", ["sin n / n", "(−1)ⁿ / n²", "2 + cos n / √n"]), g: sl("góra: granica", -1, 3, 0.25, 1), d: sl("dół: granica", -1, 3, 0.25, -1), n: sl("wyrazów", 10, 100, 5, 30) },
    draw: s => { const [G, p, L] = [[n => sin(n) / n, 1, 0], [n => (n % 2 ? -1 : 1) / n / n, 1, 0], [n => 2 + cos(n) / sqrt(n), 0.5, 2]][s.k], U = n => s.g + 1 / pow(n, p), D = n => s.d - 1 / pow(n, p), bad = map(400, i => i + 1).some(n => G(n) > U(n) + 1e-9 || G(n) < D(n) - 1e-9), ok = !bad && s.g === s.d; s.st = bad ? 0 : ok ? 2 : 1; return [ax([0, s.n + 1, -2, 4], { at: [34, 8, 430, 238], tk: [s.n > 40 ? 20 : 5, 1], xl: "n" }, area(U, 1, s.n + 1, "g", D, 0.15), fn(U, { a: 1, col: "g" }), fn(D, { a: 1, col: "g" }), pts(s.n, G, n => G(n) > U(n) + 1e-9 || G(n) < D(n) - 1e-9 ? "a" : "n", 4)), tx(552, 70, `góra: ${f(s.g)} + 1/${p === 1 ? "n" : "√n"}`, "g", { size: 16 }), tx(552, 96, `dół: ${f(s.d)} − 1/${p === 1 ? "n" : "√n"}`, "g", { size: 16 }), tx(552, 150, bad ? "to nie kleszcze" : ok ? `granica ${f(L)}` : "zostaje luz", bad ? "a" : ok ? "s" : "i", { b: true, size: 20 })]; },
    msg: s => ["Część wyrazów wychodzi poza ograniczenia, więc nic z nich nie wynika.", "Ciąg mieści się w środku, ale ograniczenia dążą do różnych liczb.", "Oba ograniczenia dążą do tej samej liczby i ciąg nie ma wyboru."][s.st]
  });

  add("Ładowanie telefonu", {
    ui: { t: sl("minuta", 0, 60, 1, 10), r: sl("szybkość ładowania", 0.02, 0.25, 0.01, 0.08), m: seg("Bateria", ["nowa", "zużyta"]) },
    draw: s => { const M = s.m ? 80 : 100, G = t => M * (1 - pow(1 - s.r, t)), v = G(s.t), c = v > 60 ? "s" : v > 25 ? "g" : "a"; return [rc(46, 34, 108, 196, null, "i", 0, 4, 14), rc(80, 22, 40, 12, "i", "i", 1), rc(54, 222 - 1.8 * v, 92, 1.8 * v, c, c, 0.5, 0, 6), tx(100, 138, `${f(v, 1)}%`, "i", { b: true, size: 23 }), ax([0, 61, 0, 112], { at: [235, 8, 385, 232], tk: [10, 20], xl: "minuta", yl: "%" }, ln(0, 100, 61, 100, "a", 2, true), s.m && ln(0, 80, 61, 80, "g", 2, true), map(s.t + 1, i => pt(i, G(i), "s", 3.5)))]; },
    msg: s => s.m ? "Poziom stale rośnie i nigdy nie przekracza 100%, a mimo to zbliża się tylko do 80%." : "Poziom stale rośnie i nie może przekroczyć 100%, więc musi się do czegoś zbliżać."
  });

  add("Przepis na √2", {
    s: { h: null }, ui: { k: seg("Przepis", ["x → (x + 2/x) / 2", "x → 2x"]), x: num("start", 0.5, 10, 0.5, 2), b: btn("Powtórz przepis", s => { s.n = min(7, s.n + 1); }), r: btn("Od nowa", s => { s.n = 1; }) }, init: s => { s.n = 1; },
    draw: s => { const X = [s.x]; for (let i = 0; i < s.n; i++) X.push(s.k ? 2 * X[i] : (X[i] + 2 / X[i]) / 2); const H = s.k ? max(...X) * 1.1 : max(2.4, ...X) * 1.1; return [tb(10, 4, [["krok", "wynik"], ...X.map((v, i) => [i, f(v, s.k ? 1 : 8)])], { cw: [60, 160], rh: 27, size: 16, hl: [X.length] }), ax([-0.6, 7.6, 0, H], { at: [285, 12, 340, 160], tk: [1, 0], xl: "krok" }, bars(seq(0, s.n), X, 0.7, s.k ? "a" : "s"), !s.k && ln(-0.6, sqrt(2), 7.6, sqrt(2), "g", 2, true)), s.k ? tx(455, 212, "gdyby granica istniała: g = 2g, czyli g = 0", "i", { size: 16 }) : tx(455, 212, "g = (g + 2/g) / 2, czyli g² = 2", "i", { size: 17 }), tx(455, 242, s.k ? "a ciąg ucieka do ∞" : "g = √2 = 1,41421356…", s.k ? "a" : "g", { b: true, size: 18 })]; },
    msg: s => s.k ? "Równanie g = 2g daje odpowiedź 0, ale granicy nie ma. Najpierw trzeba wiedzieć, że istnieje." : "Kilka powtórzeń daje osiem cyfr. Zmień start i sprawdź, czy wynik jest ten sam."
  });

  add("Coraz częstsze odsetki", {
    ui: { k: seg("Odsetki dopisywane", ["co rok", "co pół roku", "co miesiąc", "co dzień", "co godzinę", "co sekundę"]) },
    draw: s => { const N = [1, 2, 12, 365, 8760, 31536000], V = N.map(n => exp(n * Math.log1p(1 / n))), t = ["rok", "pół roku", "miesiąc", "dzień", "godzina", "sekunda"]; return [ax([0.4, 6.6, 0, 3], { at: [30, 6, 400, 208], tk: [0, 1], yl: "zł" }, bars(seq(1, s.k + 1), V.slice(0, s.k + 1), 0.6, (v, i) => i === s.k ? "a" : "n"), ln(0, exp(1), 7, exp(1), "g", 2, true)), map(s.k + 1, i => tx(30 + 400 * (i + 0.6) / 6.2, 234, t[i], i === s.k ? "a" : "m", { size: 13 })), tx(535, 50, "1 zł, 100% rocznie", "m", { size: 16 }), tx(535, 88, `dopisań: ${N[s.k].toLocaleString("pl-PL")}`, "i", { size: 17 }), tx(535, 130, `${f(V[s.k], 7)} zł`, "a", { b: true, size: 24 }), tx(535, 172, "e = 2,7182818…", "g", { b: true, size: 18 }), s.k > 0 && tx(535, 206, `zysk z częstszych: ${f(V[s.k] - V[s.k - 1], 6)}`, "m")]; },
    msg: () => "Dopisuj odsetki coraz częściej: każdy krok daje coraz mniej."
  });

  add("Ten sam przepis, inna stopa", {
    ui: { x: sl("stopa x", -3, 2.2, 0.1, 1), n: sl("n", 1, 100, 1, 10) },
    draw: s => { const G = n => pow(1 + s.x / n, n), L = exp(s.x), P = map(100, i => i + 1), lo = s.x < -1 ? -2.2 : 0; return [ax([0, 101, lo, max(3, L * 1.15)], { at: [34, 8, 390, 228], tk: [20, L > 5 ? 2 : 1], xl: "n" }, P.map(n => pt(n, G(n), "r", 2.5)), P.slice(0, s.n).map(n => pt(n, G(n), "a", 3)), pt(s.n, G(s.n), "a", 7), ln(0, L, 101, L, "g", 2, true)), tx(532, 66, `(1 ${s.x < 0 ? "−" : "+"} ${f(abs(s.x))}/${s.n})${String(s.n).replace(/\d/g, d => "⁰¹²³⁴⁵⁶⁷⁸⁹"[d])}`, "i", { size: 22 }), tx(532, 104, `= ${f(G(s.n), 5)}`, "a", { b: true, size: 22 }), tx(532, 160, `e do ${f(s.x)} = ${f(L, 5)}`, "g", { b: true, size: 19 }), tx(532, 194, `różnica ${f(abs(L - G(s.n)), 5)}`, "m")]; },
    msg: s => s.x < 0 ? "Ujemna stopa to stałe ubywanie, a granica nadal ma postać eˣ." : s.x === 0 ? "Bez odsetek zostaje 1, czyli e⁰." : "Zwiększaj n i zmieniaj stopę: granicą jest zawsze eˣ."
  });

  const SG = [["(n² + 1) / (2n² − n)", 0, "½"], ["cos n / n²", 1, "0"], ["a₁ = 1, aₙ₊₁ = √(2 + aₙ)", 2, "2"], ["(1 + 3/n)ⁿ", 3, "e³"], ["(3ⁿ + 2ⁿ) / 3ⁿ", 0, "1"], ["(−1)ⁿ / √n", 1, "0"]];
  add("Jak szukać granicy", {
    s: { k: 0, p: -1 }, ui: { b: btn("Następny ciąg", s => { s.k = (s.k + 1) % SG.length; s.p = -1; }) },
    draw: s => { const [t, r, w] = SG[s.k]; return [tx(320, 40, t, "i", { b: true, size: 26 }), [["najsilniejszy", "wyraz", "skróć"], ["kleszcze", "sin n, (−1)ⁿ", "porównaj"], ["monotoniczny", "i ograniczony", "granica istnieje"], ["wzorzec e", "(1 + x/n)ⁿ", "podstaw"]].map(([a, b, c], i) => hit(a, () => { s.p = i; }, card(12 + 157 * i, 76, 146, 104, a, [b, c], { on: s.p === i, col: s.p === i ? r === i ? "s" : "a" : "i" }))), s.p === r && tx(320, 224, `granica: ${w}`, "g", { b: true, size: 24 })]; },
    msg: s => s.p < 0 ? "Obejrzyj budowę ciągu i wybierz metodę." : s.p === SG[s.k][1] ? "Dobra metoda. Przejdź do następnego ciągu." : "Ta metoda tu nie pasuje. Co w tym wzorze rzuca się w oczy?"
  });
})();
