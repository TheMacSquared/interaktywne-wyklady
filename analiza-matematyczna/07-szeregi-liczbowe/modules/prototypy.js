// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, seq, map, sum, ln, ar, pt, tx, pl, circ, rc, par, bars, ax, card, hit, sl, num, seg, btn,
    steps } = lcProto;
  const { sin, log, log2, sqrt, floor, ceil, PI, min, max, pow } = Math;

  const cum = xs => { let t = 0; return xs.map(x => t += x); };

  add("Odbicia piłki", {
    ui: { n: num("odbić", 0, 30, 1, 3), q: sl("część wysokości po odbiciu", 0.2, 0.9, 0.05, 0.65) },
    draw: s => { const q = s.q, L = 2 + 4 * q / (1 - q), d = k => k ? 4 * pow(q, k) : 2, D = sum(map(s.n + 1, d)); let X = 34; const w0 = 560 * (1 - sqrt(q)) / sqrt(q); return [ln(20, 160, 620, 160, "m", 3), ln(34, 14, 34, 158, "a", 2.5), circ(34, 14, 9, "a", "a", 0.7), map(s.n, i => { const h = 144 * pow(q, i + 1), w = w0 * pow(sqrt(q), i + 1), x0 = X; X += w; return par(t => x0 + w * t, t => 158 - 4 * h * t * (1 - t), { b: 1, n: 40, w: 2.5 }); }), rc(34, 184, 560, 24, null, "g", 0, 2), (() => { let x = 34; return map(s.n + 1, k => { const w = 560 * d(k) / L, r = rc(x, 184, w, 24, "ans"[k % 3], "w", 0.6, 0.8); x += w; return r; }); })(), tx(34, 240, `droga ${f(D, 3)} m`, "a", { an: "start", b: true, size: 20 }), tx(594, 240, `całość ${f(L, 3)} m`, "g", { an: "end", b: true, size: 20 })]; },
    msg: s => s.n > 12 ? "Zostało miejsce na nieskończenie wiele odbić, a pasek i tak nie wyjdzie poza ramkę." : "Dodawaj odbicia: każde zajmuje na pasku kawałek reszty, która została."
  });

  add("Kwadrat dzielony na połowy", {
    ui: { n: steps(12), k: seg("Zamaluj za każdym razem", ["połowę reszty", "1/3 reszty"]) },
    draw: s => { const p = s.k ? 1 / 3 : 1 / 2; let x = 30, y = 10, w = 238, h = 238; const T = [], n = s.n + 1; for (let k = 0; k < n; k++) { const c = "ansgv"[k % 5], vert = w >= h; T.push(vert ? rc(x, y, w * p, h, c, "w", 0.55, 1.5) : rc(x, y, w, h * p, c, "w", 0.55, 1.5)); if (h > 30 && w > 30) T.push(tx(x + (vert ? w * p : w) / 2, y + (vert ? h : h * p) / 2 + 6, s.k ? k ? k === 1 ? "2/9" : `4/27`.slice(0, k === 2 ? 9 : 0) : "1/3" : `1/${pow(2, k + 1)}`, "i", { b: true, size: max(12, 22 - 3 * k) })); if (vert) { x += w * p; w -= w * p; } else { y += h * p; h -= h * p; } } const R = pow(1 - p, n); return [T, rc(30, 10, 238, 238, null, "i", 0, 2.5), tx(460, 60, `składników: ${n}`, "i", { size: 18 }), tx(460, 110, `suma ${f(1 - R, 6)}`, "a", { b: true, size: 25 }), tx(460, 150, `reszta ${f(R, 6)}`, "g", { b: true, size: 20 }), rc(320, 184, 280, 22, null, "i", 0, 1.5), rc(320, 184, 280 * (1 - R), 22, "a", null, 0.5, 0)]; },
    msg: s => "Zamalowujesz zawsze część reszty, więc nigdy nie wyjdziesz poza kwadrat, a reszta maleje do zera."
  });

  add("Dziewiątki bez końca", {
    s: { p: "" }, ui: { n: num("ile dziewiątek", 1, 12, 1, 2), z: sl("lupa: ile razy 10", 0, 11, 1, 0) },
    draw: s => { const w = pow(10, -s.z), v = 1 - pow(10, -s.n), X = x => 600 - 560 * (1 - x) / w, at = X(v); return [tx(320, 34, "0," + "9".repeat(s.n), "a", { b: true, size: 30 }), ln(24, 110, 616, 110, "m", 2), map(11, i => ln(40 + 56 * i, 102, 40 + 56 * i, 118, "m", 1.3)), tx(40, 144, s.z ? "0," + "9".repeat(s.z) : "0", "i", { an: s.z > 4 ? "start" : "middle", dx: s.z > 4 ? -16 : 0 }), tx(600, 144, "1", "i", { b: true, size: 18 }), at >= 24 ? ln(24, 110, at, 110, "a", 9) : null, at >= 24 ? pt(at, 110, "a", 8) : ar(80, 80, 30, 80, "a"), pt(600, 110, "g", 7), tx(320, 192, `do jedynki brakuje 1/${"1" + "0".repeat(s.n)}`, "g", { b: true, size: 18 }), tx(320, 234, "0,9 / (1 − 0,1) = 1", "i", { size: 19 })]; },
    msg: s => s.z > s.n ? "Przy tej skończonej liczbie dziewiątek lupa pokazuje odstęp. Dopisz ich więcej." : "Dla każdego powiększenia wystarczy dopisać dziewiątek. Nieskończenie wiele nie zostawia żadnego odstępu: to jest 1."
  });

  add("Plus jeden, minus jeden", {
    ui: { k: seg("Nawiasy", ["bez nawiasów", "(1 − 1) + …", "1 + (−1 + 1) + …", "S = 1 − S"]), n: sl("wyrazów", 1, 20, 1, 8) },
    draw: s => { const S = map(s.n, i => (i + 1) % 2), P = i => s.k === 1 ? i % 2 === 1 : s.k === 2 ? i % 2 === 0 : true; return [tx(320, 30, ["1 − 1 + 1 − 1 + 1 − 1 + …", "(1 − 1) + (1 − 1) + (1 − 1) + …", "1 + (−1 + 1) + (−1 + 1) + …", "S = 1 − (1 − 1 + 1 − …) = 1 − S"][s.k], "i", { b: true, size: 22 }), ax([0, 21, -0.4, 1.4], { at: [40, 50, 400, 180], tk: [5, 1], xl: "wyrazów", ti: "sumy częściowe" }, pl(S.map((v, i) => [i + 1, v]), "r", 1.5), s.k === 3 && ln(0, 0.5, 21, 0.5, "g", 2, true), S.map((v, i) => P(i) && s.k < 3 ? pt(i + 1, v, s.k ? "g" : "a", 6) : pt(i + 1, v, "r", 4))), tx(540, 110, ["skacze", "wychodzi 0", "wychodzi 1", "wychodzi 1/2"][s.k], s.k ? "g" : "a", { b: true, size: 21 }), tx(540, 146, s.k === 0 ? "granicy nie ma" : s.k < 3 ? "co druga suma" : "zakłada, że S istnieje", "m")]; },
    msg: s => ["Suma szeregu to granica sum częściowych, a tu jej nie ma.", "Nawiasy wybierają tylko parzyste sumy częściowe.", "Te nawiasy wybierają tylko nieparzyste sumy częściowe.", "Rachunek jest poprawny tylko wtedy, gdy S istnieje. Żadna suma częściowa nawet nie zbliża się do 1/2."][s.k]
  });

  add("Wychylony stos", {
    s: { n: 3 }, ui: { p: btn("Dołóż klocek", s => { s.n = min(60, s.n + 1); }), d: btn("Dziesięć klocków", s => { s.n = min(60, s.n + 10); }), r: btn("Od nowa", s => { s.n = 1; }) },
    draw: s => { const n = s.n, H = sum(map(n, i => 1 / (i + 1))) / 2, L = 118, h = min(20, 176 / n), nx = H; let need = 0, t = 0; while (t < ceil(2 * H + 1e-9) / 2) t += 1 / (2 * ++need); let o = 0; const B = []; for (let k = n; k >= 1; k--) { o += 1 / (2 * k); B.push(o); } return [rc(20, 200, 250, 12, "g", "i", 0.6), rc(40, 212, 12, 42, "g", "i", 0.6), rc(236, 212, 12, 42, "g", "i", 0.6), B.map((q, i) => rc(270 - L + L * q, 200 - h * (i + 1), L, h * 0.93, "a", "a", 0.35, n > 25 ? 0.7 : 1.4, 1)), ln(270, 14, 270, 250, "g", 1.8, true), ar(270, 232, 270 + L * H, 232, "g"), tx(270 + L * H / 2, 252, `${f(H, 3)} klocka`, "g", { b: true }), tx(20, 34, `klocków: ${n}`, "i", { an: "start", b: true, size: 18 }), tx(20, 62, `następny doda ${f(1 / (2 * (n + 1)), 4)}`, "m", { an: "start" }), tx(630, 34, `do ${f(ceil(2 * H + 1e-9) / 2, 1)} potrzeba klocków: ${need}`, "s", { an: "end", b: true })]; },
    msg: () => "Każdy klocek leży dokładnie na granicy równowagi. Dokładaj: przyrosty maleją, ale nie ma poziomu, którego stos nie przekroczy."
  });

  add("Paczki po co najmniej połowie", {
    ui: { n: steps(5) },
    draw: s => { const N = 32, g = i => i === 1 ? 0 : ceil(log2(i)), cl = "mnsgav", H = [1, 1.5, 1.8333, 0, 0]; const X = v => 20 + 600 / 33.6 * v, m = s.n; return [ax([0, 33.6, 0, 1.1], { at: [20, 6, 600, 150] }, bars(seq(1, N), map(N, i => 1 / (i + 1)), 0.8, (v, i) => g(i + 1) <= m + 1 ? cl[g(i + 1)] : "r"), map(m + 1, k => { const a = pow(2, k) + 1, b = pow(2, k + 1), c = 1 / b; return ln(a, c, b + 0.8, c, "i", 2, true); })), map(m + 1, k => { const a = pow(2, k) + 1, b = pow(2, k + 1), S = sum(map(b - a + 1, i => 1 / (a + i))), c = cl[k + 1]; return [ln(X(a), 172, X(b + 0.8), 172, c, 4), k > 0 && tx((X(a) + X(b + 0.8)) / 2, 194, f(S, 3), c, { b: true, size: k === 1 ? 13 : 16 })]; }), tx(320, 226, `paczek: ${m + 1}, suma co najmniej 1 + ${m + 1} · 1/2 = ${f(1 + (m + 1) / 2)}`, "i", { b: true, size: 18 }), tx(320, 250, `naprawdę ${f(sum(map(pow(2, m + 1), i => 1 / (i + 1))), 4)}`, "m")]; },
    msg: () => "Łącz wyrazy w coraz dłuższe paczki. W każdej wszystkie słupki sięgają co najmniej do przerywanej linii, a to razem daje 1/2."
  });

  add("Suwak wykładnika", {
    ui: { p: sl("p", 0.5, 2, 0.05, 1), n: seg("Wyrazów", ["200", "2 000", "200 000"]) },
    draw: s => { const N = [200, 2000, 200000][s.n], p = s.p, P = [], Q = []; let t = 0, u = 0, c = N / 100; for (let i = 1; i <= N; i++) { t += pow(i, -p); u += 1 / i; if (i % c === 0 || i < 4) { P.push([i, t]); Q.push([i, u]); } } let z = Infinity; if (p > 1) z = t + pow(N + 0.5, 1 - p) / (p - 1); s.d = p <= 1; const H = max(3, min(t * 1.15, 40)); return [ax([0, N, 0, H], { at: [40, 8, 390, 226], xl: "wyrazów", tk: [0, H > 20 ? 10 : H > 8 ? 4 : 1] }, pl(Q, "g", 1.5, true), pl(P, "a", 3.5), p > 1 && z < H && ln(0, z, N, z, "s", 2, true)), tx(535, 60, `p = ${f(p)}`, "i", { b: true, size: 23 }), tx(535, 100, `suma ${f(t, 3)}`, "a", { b: true, size: 20 }), tx(535, 150, p > 1 ? "zbieżny" : "rozbieżny", p > 1 ? "s" : "a", { b: true, size: 22 }), p > 1 && tx(535, 182, `granica ok. ${f(z, 2)}`, "s", { size: 17 })]; },
    msg: s => "Ustaw p tuż obok 1 z obu stron i spróbuj odgadnąć wynik z samego wykresu. Przerywana złota linia to p = 1."
  });

  const CMP = [["1/(n² + 1)", n => 1 / (n * n + 1), true], ["1/√n", n => 1 / sqrt(n), false], ["1/2ⁿ", n => pow(2, -n), true], ["(1 + sin n)/n²", n => (1 + sin(n)) / n / n, true]];
  add("Większy i mniejszy", {
    ui: { k: seg("Badany szereg", CMP.map(c => c[0])), j: seg("Porównaj z", ["1/n²", "1/n", "2/n²"]) },
    draw: s => { const N = 12, a = CMP[s.k][1], b = [n => 1 / n / n, n => 1 / n, n => 2 / n / n][s.j], n = map(N, i => i + 1), under = map(400, i => i + 1).every(i => a(i) <= b(i) + 1e-12), over = map(400, i => i + 1).every(i => a(i) >= b(i) - 1e-12), conv = s.j !== 1, w = under && conv ? 0 : over && !conv ? 1 : 2; s.w = w; const A = cum(n.map(a)), B = cum(n.map(b)), H = max(A[N - 1], B[N - 1]) * 1.12; return [ax([0.4, N + 1, 0, max(1.1, b(1), a(1)) * 1.05], { at: [20, 24, 290, 180], ti: "wyrazy" }, bars(n, n.map(b), 0.8, "n"), bars(n.map(i => i + 0.15), n.map(a), 0.5, (v, i) => v > b(i + 1) + 1e-12 ? "g" : "a", 0.7)), ax([0, N + 1, 0, H], { at: [345, 24, 280, 180], ti: "sumy częściowe" }, conv && ln(0, [1.645, 0, 3.29][s.j], N + 1, [1.645, 0, 3.29][s.j], "n", 2, true), n.map(i => [pt(i, B[i - 1], "n", 5), pt(i, A[i - 1], "a", 5)])), tx(320, 240, ["mniejszy od zbieżnego, więc zbieżny", "większy od rozbieżnego, więc rozbieżny", "z tego porównania nic nie wynika"][w], ["s", "a", "m"][w], { b: true, size: 19 })]; },
    msg: s => s.w < 2 ? "Porównanie rozstrzyga. Wybierz inny szereg." : "Bordowe słupki powinny mieścić się pod zbieżnym albo wystawać nad rozbieżny. Zmień szereg do porównania."
  });

  const RAT = [["n/2ⁿ", n => (n + 1) / n / 2, "1/2"], ["2ⁿ/n!", n => 2 / (n + 1), "0"], ["n!/3ⁿ", n => (n + 1) / 3, "∞"], ["1/n²", n => (n / (n + 1)) ** 2, "1"], ["1/n", n => n / (n + 1), "1"]];
  add("Prawie geometryczny", {
    ui: { k: seg("Szereg", RAT.map(r => r[0])), n: sl("n", 2, 40, 1, 10) },
    draw: s => { const [t, g, L] = RAT[s.k], w = L === "1" ? 1 : L === "∞" ? 2 : 0, c = "sga"[w], v = { "1/2": 0.5, "0": 0, "1": 1 }[L]; s.w = w; return [ax([0, s.n + 1, 0, 2.2], { at: [34, 8, 390, 228], tk: [s.n > 15 ? 10 : 2, 0.5], xl: "n", yl: "iloraz" }, ln(0, 1, 99, 1, "i", 3, true), v !== undefined && ln(0, v, 99, v, c, 1.5, true), map(s.n, i => pt(i + 1, g(i + 1), g(i + 1) > 1 ? "a" : "s", 5))), tx(535, 66, t, "i", { b: true, size: 23 }), tx(535, 104, `iloraz dla n = ${s.n}: ${f(g(s.n), 3)}`, "m"), tx(535, 146, `granica ${L}`, c, { b: true, size: 22 }), tx(535, 182, ["zbieżny", "nie wiadomo", "rozbieżny"][w], c, { b: true, size: 20 })]; },
    msg: s => ["Od pewnego miejsca wyrazy maleją szybciej niż w szeregu geometrycznym o ilorazie mniejszym od 1.", "Σ 1/n² jest zbieżny, a Σ 1/n nie. Kryterium ilorazowe ich nie odróżnia.", "Wyrazy w końcu rosną, więc nie mogą dążyć do zera."][s.w]
  });

  const KR = [["n!/nⁿ", 0, "iloraz dąży do 1/e: zbieżny"], ["(n/(2n + 1))ⁿ", 1, "pierwiastek dąży do 1/2: zbieżny"], ["1/(n² + 3)", 2, "mniejszy od 1/n²: zbieżny"], ["2ⁿ/n!", 0, "iloraz 2/(n + 1) dąży do 0: zbieżny"], ["1/(1 + 1/n)^(n²)", 1, "pierwiastek dąży do 1/e: zbieżny"], ["n/(n² + 1)", 2, "co najmniej 1/(2n): rozbieżny"]];
  add("Które kryterium?", {
    s: { q: 0, m: [-1, -1, -1, -1, -1, -1] },
    draw: s => [KR.map(([t, r], i) => hit(t, () => { s.q = i; }, card(12 + 132 * (i % 3), 14 + 82 * floor(i / 3), 122, 70, null, t, { on: s.q === i, size: 15, col: s.m[i] < 0 ? "i" : s.m[i] === r ? "s" : "a" }))), ["iloraz", "pierwiastek", "porównanie"].map((t, i) => hit(t, () => { s.m[s.q] = i; }, card(450, 14 + 54 * i, 178, 44, null, t, { size: 18, on: s.m[s.q] === i }))), s.m[s.q] >= 0 && tx(320, 214, s.m[s.q] === KR[s.q][1] ? KR[s.q][2] : ["iloraz jest niewygodny albo dąży do 1", "tu nie ma n-tej potęgi całego wyrazu", "trudno wskazać prosty szereg do porównania"][s.m[s.q]], s.m[s.q] === KR[s.q][1] ? "s" : "a", { b: true, size: 18 }), tx(320, 246, `rozstrzygnięte: ${s.m.filter((v, i) => v === KR[i][1]).length} z 6`, "m")],
    msg: () => "Zaznacz szereg i dobierz kryterium. Silnia, n-ta potęga albo ułamek podpowiadają, od czego zacząć."
  });

  add("Krok w przód, krok w tył", {
    ui: { n: num("kroków", 1, 100, 1, 4), k: seg("Wielkość kroku", ["1/n", "1/n²", "1/√n"]) },
    draw: s => { const p = [1, 2, 0.5][s.k], L = [log(2), PI * PI / 12, 0.6048986][s.k], S = [0, ...cum(map(s.n, i => (i % 2 ? -1 : 1) * pow(i + 1, -p)))], X = v => 40 + 540 * v, a = max(0, s.n - 9), V = S.slice(a), u = S[s.n - 1], v = S[s.n]; return [V.slice(1).map((q, i) => [ar(X(V[i]), 16 + 18 * i, X(q), 16 + 18 * i, q > V[i] ? "s" : "a", 3.5), ln(X(q), 16 + 18 * i, X(q), 34 + 18 * i, "r", 1.3)]), ln(30, 194, 610, 194, "m", 2), ln(X(min(u, v)), 194, X(max(u, v)), 194, "g", 9), ln(X(L), 8, X(L), 204, "g", 1.6, true), [0, 0.5, 1].map(q => tx(X(q), 216, f(q), "m")), tx(320, 246, `cel między ${f(min(u, v), 4)} a ${f(max(u, v), 4)}`, "g", { b: true, size: 19 })]; },
    msg: () => "Kolejne sumy leżą na przemian po obu stronach celu. Długość złotego odcinka to wielkość ostatniego kroku."
  });

  const pick = (s, up) => { s.S.push(s.S[s.S.length - 1] + (up ? 1 / s.p : -1 / s.q)); s.U.push(up); if (up) s.p += 2; else s.q += 2; }, rest = s => { s.p = 1; s.q = 2; s.S = [0]; s.U = []; };
  add("Ustaw sumę, jaką chcesz", {
    init: rest, ui: { t: sl("cel", -1, 2, 0.1, 1.5), a: btn("Dokładaj sam, 20 kroków", s => { map(20, () => pick(s, s.S[s.S.length - 1] <= s.t)); }), r: btn("Od nowa", rest) },
    draw: s => { const n = s.S.length - 1, v = s.S[n], W = max(20, n); return [hit("dołóż wyraz dodatni", () => pick(s, true), card(12, 20, 150, 62, "dodatnie", [`następny: +1/${s.p}`], { col: "s" })), hit("dołóż wyraz ujemny", () => pick(s, false), card(12, 96, 150, 62, "ujemne", [`następny: −1/${s.q}`], { col: "a" })), tx(87, 194, `suma ${f(v, 4)}`, "i", { b: true, size: 19 }), tx(87, 222, `do celu ${f(s.t - v, 4)}`, "g", { size: 16 }), ax([0, W + 0.5, -1.3, 2.4], { at: [215, 8, 410, 240], tk: [W > 60 ? 20 : 5, 1], xl: "krok" }, ln(0, s.t, W + 1, s.t, "g", 2.5, true), pl(s.S.map((q, i) => [i, q]), "m", 1.2), s.U.map((u, i) => pt(i + 1, s.S[i + 1], u ? "s" : "a", n > 60 ? 2.5 : 4.5)))]; },
    msg: s => s.S.length > 40 ? "Te same liczby w innej kolejności dają wybraną sumę. Zmień cel i dokładaj dalej." : "Klikaj stosy: poniżej celu dokładaj dodatnie, powyżej ujemne. To wyrazy szeregu 1 − 1/2 + 1/3 − 1/4 + …"
  });

  const MZ = [["Σ 1/n", 2, "harmoniczny"], ["Σ (−1)ⁿ/n", 1, "naprzemienny, a Σ 1/n rozbieżny"], ["Σ (−1)ⁿ/n²", 0, "Σ 1/n² jest zbieżny"], ["Σ (−1)ⁿ", 2, "wyrazy nie dążą do zera"], ["Σ (−1)ⁿ/√n", 1, "naprzemienny, a Σ 1/√n rozbieżny"], ["Σ sin n / 2ⁿ", 0, "|sin n|/2ⁿ ≤ 1/2ⁿ"]];
  add("Mapa zbieżności", {
    s: { q: 0, m: [-1, -1, -1, -1, -1, -1] },
    draw: s => { const P = [[30, 84, 170, 126], [216, 84, 170, 126], [418, 46, 200, 164]], cnt = [0, 0, 0], T = ["bezwzględnie", "warunkowo", "rozbieżne"]; return [rc(12, 46, 392, 178, "g", "g", 0.12, 2, 8), tx(208, 72, "zbieżne", "g", { b: true, size: 17 }), P.map(([x, y, w, h], i) => hit(T[i], () => { s.m[s.q] = i; }, rc(x, y, w, h, "sga"[i], "sga"[i], 0.18, 2, 8), tx(x + w / 2, y + 22, T[i], "sga"[i], { b: true, size: 16 }))), MZ.map(([t, r], i) => { const v = s.m[i], [x, y, w] = v < 0 ? [] : P[v], X = v < 0 ? 12 + 104 * i : x + w / 2 - 48, Y = v < 0 ? 6 : y + 32 + 31 * cnt[v]++; return hit(t, () => { s.q = i; }, card(X, Y, 96, 28, null, t, { on: s.q === i, size: 13.5, col: v < 0 ? "i" : v === r ? "s" : "a" })); }), s.m[s.q] >= 0 && tx(320, 248, s.m[s.q] === MZ[s.q][1] ? MZ[s.q][2] : "jeszcze nie tutaj", s.m[s.q] === MZ[s.q][1] ? "s" : "a", { b: true, size: 16 })]; },
    msg: () => "Zaznacz szereg, a potem pole na mapie. Zbadaj najpierw szereg wartości bezwzględnych."
  });
})();
