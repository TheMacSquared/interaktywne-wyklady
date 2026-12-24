// Prototypy widgetów wykładu, po tytule z szkic.R (opis zapisu: shared/lc_proto.js).
(function () {
  "use strict";
  const { add, f, rnd, clamp, seq, map, sum, ln, ar, pt, tx, poly, circ, rc, par, tb, card, who, drag, hit,
    seg, tog, btn } = lcProto;
  const { sin, cos, hypot, PI } = Math;

  add("Kto zaliczył?", {
    ui: { k: seg("Nawias w regulaminie", ["(projekt i kolokwium) lub egzamin", "projekt i (kolokwium lub egzamin)"]) },
    s: { w: [[1, 1, 0], [1, 0, 0], [0, 0, 1], [0, 1, 0]] },
    draw: s => ["Ola", "Kuba", "Ewa", "Jan"].map((name, i) => {
      const [p, k, e] = s.w[i], ok = s.k ? p && (k || e) : (p && k) || e, x = 80 + 160 * i;
      return [who(x, 74, ok ? "s" : "a", 1.2, name),
        ["projekt", "kolokwium", "egzamin"].map((t, j) => hit(`${name}: ${t}`, () => { s.w[i][j] = 1 - s.w[i][j]; },
          rc(x - 62, 112 + 34 * j, 124, 28, s.w[i][j] ? "s" : "w", s.w[i][j] ? "s" : "r", s.w[i][j] ? 0.25 : 1, 1.5, 5),
          tx(x, 131 + 34 * j, (s.w[i][j] ? "✓ " : "– ") + t, s.w[i][j] ? "i" : "m", { size: 14 }))),
        tx(x, 244, ok ? "zalicza" : "nie zalicza", ok ? "s" : "a", { size: 16, b: true })];
    }),
    msg: () => "Przestaw nawias albo kliknij wynik osoby. Komu zmienia się zaliczenie?"
  });

  add("Cztery dni i jedna obietnica", {
    s: { p: [0, 0, 0, 0] },
    ui: { r: btn("Od nowa", s => { s.p = [0, 0, 0, 0]; }) },
    draw: s => map(4, i => {
      const x = 14 + 156 * i, rain = i < 2, umb = i % 2 === 0, broken = i === 1, on = s.p[i];
      return hit(`dzień ${i + 1}: ${rain ? "pada" : "nie pada"}, ${umb ? "z parasolem" : "bez parasola"}`, () => { s.p[i] = 1; },
        rc(x, 20, 144, 175, on ? (broken ? "a" : "s") : "w", on ? (broken ? "a" : "s") : "r", on ? 0.13 : 1, 2, 6),
        rain ? map(8, j => ln(x + 20 + 15 * j, 40, x + 14 + 15 * j, 58, "n", 2)) : circ(x + 110, 48, 14, "g", "g", 0.5),
        who(x + 72, 165, "i"),
        umb && [par(t => x + 72 + 34 * cos(t), t => 116 - 28 * sin(t), { b: PI, col: "v", fill: "v" }), ln(x + 38, 116, x + 106, 116, "v", 3)],
        tx(x + 72, 222, on ? (broken ? "obietnica złamana" : "w porządku") : "?", on ? (broken ? "a" : "s") : "m", { b: true }));
    }),
    msg: s => s.p[1] ? "Pada, a parasola nie ma. Tylko ten dzień łamie obietnicę." : s.p.some(v => v) ? "Ten dzień jest w porządku. Szukaj dalej." : "„Jeśli będzie padać, wezmę parasol”. Kliknij dzień, w którym obietnica została złamana."
  });

  add("Cztery zdania z jednej obietnicy", {
    ui: { rain: seg("Pogoda", ["nie pada", "pada"], 1), umb: seg("Parasol", ["nie ma", "jest"], 1) },
    draw: s => {
      const p = !!s.rain, q = !!s.umb, imp = (a, b) => !a || b;
      const c = [["Pada, więc parasol", "obietnica", imp(p, q)], ["Parasol, więc pada", "odwrócona", imp(q, p)],
        ["Nie pada, więc bez parasola", "z zaprzeczeniami", imp(!p, !q)], ["Bez parasola, więc nie pada", "odwrócona i zaprzeczona", imp(!q, !p)]];
      return [c.map(([t, l, v], i) => {
        const x = i % 2 ? 350 : 20, y = i < 2 ? 14 : 154;
        return [rc(x, y, 270, 92, v ? "s" : "a", v ? "s" : "a", 0.14, 1.5, 6), tx(x + 135, y + 28, t, "i", { b: true, size: 16 }), tx(x + 135, y + 50, l, "m", { size: 14 }), tx(x + 135, y + 78, v ? "prawda" : "fałsz", v ? "s" : "a", { b: true, size: 17 })];
      }), ln(292, 108, 348, 152, "g", 4), ln(348, 108, 292, 152, "v", 4)];
    },
    msg: s => s.rain === s.umb ? "Teraz wszystkie cztery są prawdziwe. Zmień pogodę albo parasol i zobacz, które zdania trzymają się razem." : "Zdania połączone kreską zawsze mają tę samą wartość. Obietnica zgadza się tylko ze zdaniem odwróconym i zaprzeczonym."
  });

  add("Co wynika z zaprzeczenia", {
    ui: { k: seg("Nieprawda, że…", ["projekt i test", "projekt lub test", "jeśli test, to nagroda"]) },
    s: { o: [-1, -1, -1] },
    draw: s => {
      const F = [(a, b) => a && b, (a, b) => a || b, (a, b) => !a || b][s.k], N = [["projekt", "test"], ["projekt", "test"], ["test", "nagroda"]][s.k];
      const O = [[["brak projektu i brak testu", (a, b) => !a && !b], ["brak projektu lub brak testu", (a, b) => !a || !b], ["jest projekt, brak testu", (a, b) => a && !b]],
        [["ani projektu, ani testu", (a, b) => !a && !b], ["brak projektu lub brak testu", (a, b) => !a || !b], ["jest tylko jedno z dwóch", (a, b) => a !== b]],
        [["jeśli brak testu, to brak nagrody", (a, b) => a || !b], ["test jest, a nagrody nie ma", (a, b) => a && !b], ["jeśli test, to brak nagrody", (a, b) => !a || !b]]][s.k];
      const o = s.o[s.k];
      return [O.map(([t], i) => hit(t, () => { s.o[s.k] = i; }, card(12 + 209 * i, 8, 198, 50, null, t, { on: o === i, size: i === 0 && s.k === 2 ? 12.5 : 13.5 }))),
        tx(150, 92, "osoba", "m"), tx(330, 92, "zaprzeczenie", "m"), o >= 0 && tx(490, 92, "Twoje odczytanie", "m"),
        [[true, true], [true, false], [false, true], [false, false]].map(([a, b], i) => {
          const y = 118 + 34 * i, neg = !F(a, b), mine = o >= 0 && O[o][1](a, b);
          return [ln(20, y + 12, 620, y + 12, "r", 1), tx(150, y, `${a ? "jest" : "brak"} ${N[0]}, ${b ? "jest" : "brak"} ${N[1]}`, "i", { size: 14 }), tx(330, y, neg ? "prawda" : "fałsz", neg ? "s" : "a", { b: true }),
            o >= 0 && [rc(440, y - 18, 100, 26, neg === mine ? "s" : "a", null, 0.2, 0, 4), tx(490, y, mine ? "prawda" : "fałsz", mine ? "s" : "a", { b: true }), tx(575, y, neg === mine ? "zgadza się" : "różnica", neg === mine ? "s" : "a", { size: 13 })]];
        })];
    },
    msg: s => s.o[s.k] < 0 ? "Wybierz odczytanie i sprawdź je na czterech osobach." : (s.k === 0 ? s.o[0] === 1 : s.k === 1 ? s.o[1] === 0 : s.o[2] === 1) ? "Zgadza się dla każdej osoby, więc to właściwe odczytanie." : "Jest osoba, dla której to odczytanie mówi coś innego."
  });

  add("Dwa zdania, wspólna tabela", {
    ui: { a: seg("Pierwsze zdanie", ["p i q", "p lub q", "nie (p i q)", "nie (p lub q)", "jeśli p, to q"], 2),
      b: seg("Drugie zdanie", ["(nie p) i (nie q)", "(nie p) lub (nie q)", "(nie p) lub q", "nie (nie p lub nie q)", "nie (nie p i nie q)"], 0) },
    draw: s => {
      const A = [(p, q) => p && q, (p, q) => p || q, (p, q) => !(p && q), (p, q) => !(p || q), (p, q) => !p || q][s.a], B = [(p, q) => !p && !q, (p, q) => !p || !q, (p, q) => !p || q, (p, q) => p && q, (p, q) => p || q][s.b];
      const V = [[1, 1], [1, 0], [0, 1], [0, 0]].map(([p, q]) => [p, q, Number(A(p, q)), Number(B(p, q))]), same = V.every(r => r[2] === r[3]);
      return [V.map((r, i) => rc(180, 58 + 40 * i, 400, 40, r[2] === r[3] ? "s" : "a", null, 0.18, 0)),
        tb(60, 18, [["p", "q", "pierwsze", "drugie"], ...V], { cw: [60, 60, 200, 200], rh: 40, size: 18 }),
        tx(320, 246, same ? "kolumny identyczne: zdania znaczą to samo" : `różnią się w ${V.filter(r => r[2] !== r[3]).length} wierszach z 4`, same ? "s" : "a", { b: true, size: 16 })];
    }
  });

  add("Filtry w sklepie", {
    ui: { a: seg("Pierwszy filtr", ["czarne", "buty za kostkę"]), k: seg("Słowo", ["i", "lub", "bez"]), b: seg("Drugi filtr", ["przecenione", "czarne"]) },
    draw: s => {
      const black = i => [0, 2, 3, 6].includes(i), sale = i => [1, 2, 6, 7].includes(i), high = i => [0, 1, 3, 7].includes(i);
      const on = i => { const p = s.a ? high(i) : black(i), q = s.b ? black(i) : sale(i); return s.k === 0 ? p && q : s.k === 1 ? p || q : p && !q; };
      const n = map(8, on).filter(Boolean).length;
      return [map(8, i => {
        const x = 45 + 72 * i, v = on(i), top = high(i) ? 64 : 108;
        return [v && rc(x - 10, 50, 64, 128, "g", "g", 0.3, 2, 6),
          poly([[x, top], [x + 18, top], [x + 20, 126], [x + 44, 138], [x + 44, 152], [x, 152]], black(i) ? "i" : "r", { col: "i", op: v ? 0.9 : 0.25 }), sale(i) && tx(x + 22, 172, "−30%", "a", { size: 14, b: true })];
      }), ln(20, 182, 620, 182, "m", 3), tx(320, 222, `zostaje par: ${n} z 8`, "i", { size: 18, b: true }), tx(320, 246, ["przecięcie zbiorów", "suma zbiorów", "różnica zbiorów"][s.k], "m")];
    }
  });

  const inC = [(x, y) => hypot(x - 170, y - 100) < 72, (x, y) => hypot(x - 260, y - 100) < 72, (x, y) => hypot(x - 215, y - 172) < 72];
  add("Obszary na diagramie", {
    ui: { k: seg("Porównaj z działaniem", ["A ∩ (B ∪ C)", "(A ∩ B) ∪ (A ∩ C)", "(A ∪ B)′", "A \\ (B ∪ C)", "(A ∩ B) \\ C"]), show: tog("Pokaż działanie na diagramie"), c: btn("Wyczyść", s => { s.on = Array(8).fill(0); }) },
    s: { on: Array(8).fill(0) },
    draw: s => {
      const F = [(a, b, c) => a && (b || c), (a, b, c) => (a && b) || (a && c), (a, b) => !(a || b), (a, b, c) => a && !(b || c), (a, b, c) => a && b && !c][s.k];
      const bit = i => [i & 1, i & 2, i & 4].map(Boolean), want = map(8, i => F(...bit(i)));
      const dots = { 0: [], 1: [], 2: [], 3: [], 4: [], 5: [], 6: [], 7: [] };
      for (let x = 70; x <= 360; x += 9) for (let y = 14; y <= 250; y += 9) dots[inC.reduce((v, g, j) => v + (g(x, y) ? 1 << j : 0), 0)].push([x, y]);
      const same = want.every((v, i) => v === !!s.on[i]);
      return [map(8, i => hit("obszar " + (bit(i).map((v, j) => v ? "ABC"[j] : "").join("") || "poza kołami"), () => { s.on[i] = 1 - s.on[i]; },
        dots[i].map(([x, y]) => rc(x - 4.5, y - 4.5, 9, 9, s.on[i] ? "g" : "w", null, s.on[i] ? 0.75 : 0.01, 0)), s.show && want[i] && dots[i].map(([x, y]) => pt(x, y, "a", 0.8)))),
        rc(66, 10, 298, 244, null, "m", 1, 1.5), circ(170, 100, 72, "a"), circ(260, 100, 72, "n"), circ(215, 172, 72, "s"), tx(100, 50, "A", "a", { size: 20, b: true }), tx(332, 50, "B", "n", { size: 20, b: true }), tx(292, 222, "C", "s", { size: 20, b: true }),
        card(400, 70, 225, 104, ["A ∩ (B ∪ C)", "(A ∩ B) ∪ (A ∩ C)", "(A ∪ B)′", "A \\ (B ∪ C)", "(A ∩ B) \\ C"][s.k], same ? ["to dokładnie", "zaznaczony obszar"] : [`zaznaczone pola: ${sum(s.on)}`, `do poprawy: ${want.filter((v, i) => v !== !!s.on[i]).length}`], { on: same })];
    },
    msg: () => "Klikaj pola diagramu, aż powstanie obszar wybranego działania. Pierwsze dwa działania dają ten sam obszar."
  });

  add("Pusta półka", {
    ui: { k: seg("Filtr", ["czarne i nieczarne", "czarne", "czarne i przecenione"], 1) },
    draw: s => {
      const shoes = [[], [1, 0, 0], [1, 1]][s.k], bad = shoes.indexOf(0);   // 1 = za darmo
      return [ln(120, 130, 520, 130, "m", 4), ln(120, 50, 120, 140, "m", 3), ln(520, 50, 520, 140, "m", 3),
        shoes.map((v, i) => { const x = 180 + 110 * i; return [poly([[x, 88], [x + 18, 88], [x + 20, 104], [x + 48, 116], [x + 48, 128], [x, 128]], "i", { op: 0.8 }), tx(x + 24, 74, v ? "0 zł" : "199 zł", v ? "s" : "a", { b: true }), i === bad && circ(x + 24, 108, 31, "a", null, 0, 3, true)]; }),
        !shoes.length && tx(320, 104, "0 par", "m", { size: 20 }),
        card(90, 160, 460, 84, "„Każdy but na tej półce jest za darmo”", bad >= 0 ? "fałsz: wskazany but to kontrprzykład" : shoes.length ? "prawda: sprawdzone na każdym bucie" : "prawda: nikt nie wskaże kontrprzykładu", { on: bad < 0, size: 15 })];
    }
  });

  add("Warunek i jego zbiór", {
    ui: { p: seg("Pierwszy", ["x > a", "x ≤ a"]), q: seg("Drugi", ["x ≤ b", "x > b"]), k: seg("Połącz", ["i", "lub"]) },
    s: { a: -1, b: 2 },
    draw: s => {
      const L = -3.5, U = 3.5, P = x => s.p ? x <= s.a : x > s.a, Q = x => s.q ? x > s.b : x <= s.b, W = x => s.k ? P(x) || Q(x) : P(x) && Q(x);
      const X = v => 30 + (v - L) * 580 / 7, ends = [L, ...[s.a, s.b].sort((x, y) => x - y), U];
      const band = (F, y, col, w) => map(3, i => ends[i + 1] > ends[i] && F((ends[i] + ends[i + 1]) / 2) && ln(X(ends[i]), y, X(ends[i + 1]), y, col, w));
      const cap = (F, G, v, y, col) => (F(v) !== G(v)) || pt(X(v), y, col, 7, !F(v));
      const edge = v => W(v - 1e-6) !== W(v + 1e-6) && pt(X(v), 200, "g", 7, !W(v));
      return [ln(30, 62, 610, 62, "m", 1.5), ln(30, 128, 610, 128, "m", 1.5), ln(30, 200, 610, 200, "i", 2), seq(-3, 3).map(v => tx(X(v), 226, f(v), "m", { size: 14 })),
        band(P, 62, "a", 8), pt(X(s.a), 62, "a", 7, !P(s.a)), tx(X(s.a), 38, `x ${s.p ? "≤" : ">"} ${f(s.a)}`, "a", { b: true, size: 17 }), band(Q, 128, "n", 8), tx(X(s.b), 104, `x ${s.q ? ">" : "≤"} ${f(s.b)}`, "n", { b: true, size: 17 }),
        band(W, 200, "g", 11), edge(s.a), s.b !== s.a && edge(s.b), ln(X(s.a), 62, X(s.a), 200, "m", 1, true), ln(X(s.b), 128, X(s.b), 200, "m", 1, true),
        drag(X(s.a), 62, x => { s.a = rnd(clamp((x - 30) * 7 / 580 + L, -3, 3), 0.5); }, "a", { step: 42 }), drag(X(s.b), 128, x => { s.b = rnd(clamp((x - 30) * 7 / 580 + L, -3, 3), 0.5); }, "n", { step: 42 }),
        tx(320, 252, s.k ? "„lub” daje sumę zbiorów" : "„i” zostawia część wspólną", "i", { size: 16 })];
    },
    msg: () => "Przeciągnij końce i zmień słowo między warunkami."
  });

  add("Każdy i istnieje", {
    s: { t: [1, 0, 2] },
    ui: { a: btn("Każdy ma innego", s => { s.t = [1, 0, 2]; }), b: btn("Wszyscy u jednego", s => { s.t = [1, 1, 1]; }), c: btn("Ktoś bez promotora", s => { s.t = [0, -1, 0]; }) },
    draw: s => {
      const all = s.t.every(v => v >= 0), one = map(3, j => s.t.every(v => v === j)).some(Boolean), X = i => 80 + 110 * i;
      return [map(3, i => who(X(i), 70, "a", 1.1, "")), tx(190, 16, "promotorzy", "m", { size: 13 }), tx(190, 254, "studenci (kliknij, żeby przestawić strzałkę)", "m", { size: 13 }),
        map(3, i => hit(`student ${i + 1}: zmień promotora`, () => { s.t[i] = s.t[i] >= 2 ? -1 : s.t[i] + 1; }, rc(X(i) - 30, 175, 60, 64, "w", null, 0.01, 0), who(X(i), 225, "n", 1.1))),
        s.t.map((v, i) => v >= 0 && ar(X(i), 172, X(v) + (i - v) * 6, 88, "i", 2.5)),
        card(400, 30, 226, 84, "każdy ma promotora", all ? "prawda" : "fałsz", { on: all }), card(400, 136, 226, 84, "jest promotor wszystkich", one ? "prawda" : "fałsz", { on: one })];
    }
  });

  add("Jak obalić „każdy”", {
    s: { v: Array(10).fill(1) },
    ui: { r: btn("Od nowa", s => { s.v = Array(10).fill(1); }), none: btn("Wszyscy oblewają", s => { s.v = Array(10).fill(0); }) },
    draw: s => {
      const bad = 10 - sum(s.v);
      return [s.v.map((v, i) => hit(`osoba ${i + 1}`, () => { s.v[i] = 1 - v; }, rc(18 + 61 * i, 22, 56, 118, "w", null, 0.01, 0), who(46 + 61 * i, 92, v ? "s" : "a", 1.1), tx(46 + 61 * i, 130, v ? "zdał" : "2.0", v ? "s" : "a", { b: !v }))),
        ["każdy zdał", "istnieje taki, który nie zdał", "żaden nie zdał"].map((t, i) => { const ok = [bad === 0, bad > 0, bad === 10][i]; return card(12 + 209 * i, 160, 198, 84, t, ok ? "prawda" : "fałsz", { on: ok, col: ok ? "i" : "m" }); })];
    },
    msg: s => { const b = 10 - sum(s.v); return b === 0 ? "Kliknij jak najmniej osób, żeby zdanie „każdy zdał” przestało być prawdziwe." : b === 1 ? "Wystarczyła jedna osoba. Zdanie „żaden nie zdał” nadal jest fałszywe." : `Niezaliczonych: ${b}. Zaprzeczeniem „każdy” jest zdanie środkowe, a nie ostatnie.`; }
  });

  add("Słownik: zdanie i zbiór", {
    ui: { k: seg("Zdanie", ["p i q", "p lub q", "nie p", "jeśli p, to q"]) },
    s: { x: 330, y: 120 },
    draw: s => {
      const A = s.k === 3 ? [230, 135, 42] : [200, 125, 75], B = s.k === 3 ? [250, 125, 88] : [300, 125, 75], inside = c => hypot(s.x - c[0], s.y - c[1]) < c[2];
      const p = inside(A), q = inside(B), v = [p && q, p || q, !p, !p || q][s.k];
      const cells = []; for (let x = 66; x < 434; x += 8) for (let y = 22; y < 232; y += 8) { const a = hypot(x - A[0], y - A[1]) < A[2], b = hypot(x - B[0], y - B[1]) < B[2]; if ([a && b, a || b, !a, !a || b][s.k]) cells.push(rc(x - 4, y - 4, 8, 8, "g", null, 0.4, 0)); }
      return [cells, rc(62, 18, 372, 214, null, "m", 1, 1.5), circ(...A, "a", null, 0, 3), s.k !== 2 && circ(...B, "n", null, 0, 3), tx(A[0] - A[2] * 0.6, A[1] - A[2] - 4, "A: p", "a", { b: true }), s.k !== 2 && tx(B[0] + B[2] * 0.75, B[1] - B[2] - 4, "B: q", "n", { b: true }),
        drag(s.x, s.y, (x, y) => { s.x = clamp(x, 70, 426); s.y = clamp(y, 26, 224); }, "i"),
        card(455, 40, 175, 170, ["A ∩ B", "A ∪ B", "A′", "A ⊂ B"][s.k], [["przecięcie", "suma", "dopełnienie", "zawieranie"][s.k], `p: ${p ? "prawda" : "fałsz"}`, s.k === 2 ? "" : `q: ${q ? "prawda" : "fałsz"}`, `całe zdanie: ${v ? "prawda" : "fałsz"}`], { on: v })];
    },
    msg: s => s.k === 3 ? "A leży w B, więc obietnica „jeśli p, to q” jest prawdziwa w każdym miejscu." : "Przeciągnij punkt. Zdanie jest prawdziwe dokładnie na zaznaczonym polu."
  });
})();
