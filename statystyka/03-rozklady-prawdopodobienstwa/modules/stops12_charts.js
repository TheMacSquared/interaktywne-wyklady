// Punkty stop rozdziałów 1–2 (stops_ch1.R, stops_ch2.R, stops_ch2_var.R): Ryc. 1.1, 2.2, 2.3, 2.4, 2.5.
// Silnik: window.lcSF, rozkłady i losowanie: window.lcDist, pomocniki: window.lc03Sim (sim_charts.js).
//
//   d03-dice   — Ryc. 1.1 „Stos kostek”: kafelki rzutów, potem słupki częstości
//   d03-back   — Ryc. 2.2 „Ile wraca z 1 zł”: średnia wygrana z gier na skali log.
//   d03-phone  — Ryc. 2.3 „Ubezpieczenie telefonu”: dwa rozkłady bilansu roku
//   d03-routes — Ryc. 2.4 „Dwie trasy na egzamin”: gęstości gamma i pola spóźnienia
//   d03-pays   — Ryc. 2.5 „Pasy wypłat”: chmury wypłat trzech loterii i klamry ±SD
//
// Dane i stałe teksty przychodzą z R w data-config; losowanie i stan są w przeglądarce.
(function () {
  "use strict";
  var C = window.lcCharts, S = window.lcSF, D = window.lcDist, H = window.lc03Sim;
  if (!C || !S || !D || !H) return;
  var fmt = S.fmt, R = D.r;

  function sum(a) { var s = 0; for (var i = 0; i < a.length; i++) s += a[i]; return s; }
  function pct(x, d) { return fmt(100 * x, d == null ? 1 : d) + "%"; }
  // Pokazuje lub ukrywa element także wtedy, gdy klasa nadaje mu display (np. .lc-reads).
  function show(el, on) { if (!el) return; el.hidden = !on; el.style.display = on ? "" : "none"; }
  function typeset(el) {
    var MJ = window.MathJax;
    if (MJ && MJ.Hub && MJ.Hub.Queue) MJ.Hub.Queue(["Typeset", MJ.Hub, el]);
    else if (MJ && MJ.typesetPromise) MJ.typesetPromise([el]);
  }
  function hline(y, x0, x1, color, width, dash) {
    return { type: "line", data: [[x0, y], [x1, y]], color: color, width: width, dash: dash };
  }
  // Pionowe linie siatki (gdy podziałki xTicks wyłączają siatkę silnika).
  function vgrid(xs, y0, y1, color) {
    return { type: "segs", z: 1, width: 1, items: xs.map(function (x) { return { from: [x, y0], to: [x, y1], color: color }; }) };
  }

  // Etykiety rzędów 1..k (yLabels).
  function yLabels(names) {
    var out = {};
    names.forEach(function (t, i) { out[i + 1] = t; });
    return out;
  }

  var FIGS = {};

  // ---- Ryc. 1.1: stos kostek ----------------------------------------------------
  FIGS.dice = {
    init: function (state) { state.rolls = []; },
    act: function (state, name) {
      if (name === "reset") { state.rolls = []; return; }
      var k = Number(name.slice(1));
      for (var i = 0; i < k; i++) state.rolls.push(R.int(6));
    },
    draw: function (v, P, k, state) {
      var r = state.rolls, n = r.length, max = (state.config && state.config.tiles_max) || 60;
      if (!n) return H.empty("Rzuć kostką: każdy rzut położy kafelek nad swoją ścianką");
      if (n <= max) {
        var height = [0, 0, 0, 0, 0, 0, 0], old = [], last = [], text = [];
        r.forEach(function (f, i) {
          var h = ++height[f], tile = [f - 0.4, f + 0.4, h - 0.43, h + 0.43];
          (i === n - 1 ? last : old).push(tile);
          text.push({ type: "text", x: f, y: h, text: String(f), color: P.surface, bold: true, valign: "middle", size: 0.9 });
        });
        var top = Math.max(10, H.max(height) + 1), line = n / 6 + 0.5;
        return { x: [0.5, 7], y: [0.5, top], xTicks: H.range(1, 6), noXGrid: true,
                 xName: "Liczba oczek", yName: "Liczba rzutów",
                 layers: [{ type: "rects", items: old, fill: P.secondary, stroke: P.surface, lineWidth: 1.5 },
                          { type: "rects", items: last, fill: P.accent, stroke: P.surface, lineWidth: 1.5 },
                          hline(line, 0.5, 7, P.accent, 1.5, [4, 4]),
                          { type: "text", x: 6.55, y: line, text: "n/6", color: P.accent, align: "left", bold: true }]
                          .concat(text),
                 legend: [{ text: "Kafelek: jeden rzut", color: P.secondary, box: true },
                          { text: "Ostatni rzut", color: P.accent, box: true },
                          { text: "Linia n/6: tyle, ile każdej ścianki „należałoby się”", color: P.accent, dash: true }],
                 aria: n + " rzutów kostką jako kafelki nad ściankami; liczebności " + height.slice(1).join(", ") +
                       " na tle linii n/6 = " + fmt(n / 6, 1) };
      }
      var f = H.tab(r, 6).map(function (c) { return c / n; });
      return { x: [0.5, 7], y: [0, 0.3], xTicks: H.range(1, 6), noXGrid: true,
               xName: "Liczba oczek", yName: "Częstość względna",
               layers: [{ type: "bins", data: H.bars(f, 0.8), color: P.secondary, alpha: 0.85 },
                        hline(1 / 6, 0.5, 7, P.accent, 1.5, [4, 4]),
                        { type: "text", x: 6.55, y: 1 / 6, text: "1/6", color: P.accent, align: "left", bold: true }]
                 .concat(f.map(function (t, i) { return { type: "text", x: i + 1, y: t, text: fmt(t, 3), color: P.ink }; })),
               legend: [{ text: n + " rzutów: kafelków za dużo, słupki pokazują odsetki", color: P.secondary, box: true },
                        { text: "1/6", color: P.accent, dash: true }],
               aria: "Częstości ścianek w " + n + " rzutach: " + f.map(function (t) { return fmt(t, 3); }).join(", ") + " na tle 1/6" };
    },
    update: function (root, state) {
      var r = state.rolls, n = r.length, cap = state.config && state.config.captions, max = (state.config && state.config.tiles_max) || 60;
      S.setValue(root, "n", String(n));
      S.setValue(root, "last", n ? String(r[n - 1]) : "–");
      var box = root.querySelector('[data-role="caption"]');
      if (box) box.hidden = !n;
      if (n && cap) S.setValue(root, "cap", n <= 12 ? cap.few : n <= max ? cap.tiles : cap.bars);
    }
  };

  // ---- Ryc. 2.2: ile wraca z 1 zł ------------------------------------------------
  // Oś liczby gier logarytmiczna: rysujemy log10(n) i podpisujemy potęgi dziesięciu.
  function logLabels(top) {
    var out = {};
    for (var e = 0; e <= Math.floor(top + 1e-9); e++) out[e] = C.fmt(Math.pow(10, e), 0, true);
    return out;
  }
  FIGS.back = {
    init: function (state) { state.wins = []; state.cum = []; },
    prepare: function (state, v, vals) {
      var game = v || "roulette", ev = vals && vals.s3p_2a_ev;
      // Zmiana gry czyści wyniki (jak observeEvent na wyborze gry w R).
      if (state.game !== game) { state.game = game; state.wins = []; state.cum = []; }
      state.showEv = ev === "on" || game === "all";
    },
    act: function (state, name) {
      if (name === "reset") { state.wins = []; state.cum = []; return; }
      var gm = state.config.games[state.game];
      if (!gm) return;
      var k = Number(name.slice(1)), s = state.cum.length ? state.cum[state.cum.length - 1] : 0;
      for (var i = 0; i < k; i++) {
        var w = gm.x[R.choose(gm.p) - 1];
        state.wins.push(w); s += w; state.cum.push(s);
      }
    },
    draw: function (v, P, k, state) {
      var cfg = state.config, game = state.game;
      if (game === "all") {
        var rows = cfg.order.map(function (key, i) { var g = cfg.games[key]; return { name: g.name, back: g.back, y: i + 1 }; });
        var yl = yLabels(rows.map(function (r) { return r.name; }));
        var layers = [vgrid([0, 0.25, 0.5, 0.75, 1, 1.25], 0.5, rows.length + 0.5, P.ruleSoft),
          { type: "rects", items: rows.map(function (r) { return [0, r.back, r.y - 0.32, r.y + 0.32]; }), fill: P.secondary },
          { type: "rects", items: rows.map(function (r) { return [r.back, 1, r.y - 0.32, r.y + 0.32]; }), fill: P.rule }];
        rows.forEach(function (r) {
          layers.push({ type: "text", x: r.back / 2, y: r.y, text: "wraca " + fmt(r.back, 2), color: P.surface, bold: true, valign: "middle", size: 1.05 },
                      { type: "text", x: 1.012, y: r.y, text: "zostaje " + fmt(1 - r.back, 2), color: P.ink, align: "left", valign: "middle" });
        });
        return { x: [0, 1.25], y: [0.5, rows.length + 0.5], xTicks: [0, 0.25, 0.5, 0.75, 1], yLabels: yl, noYGrid: true,
                 xName: "Z 1 zł stawki", layers: layers,
                 legend: [{ text: "Ciemne: średnio wraca do gracza", color: P.secondary, box: true },
                          { text: "Jasne: zostaje u organizatora", color: P.rule, box: true }],
                 aria: "Z 1 zł stawki średnio wraca: " + rows.map(function (r) { return r.name + " " + fmt(r.back, 2); }).join(", ") };
      }
      var gm = cfg.games[game], n = state.wins.length, ev = gm.back;
      var top = Math.log10(Math.max(10, n));
      var L = [hline(1, 0, top, P.ref, 1.5, [4, 4]),
               { type: "text", x: 0, y: 1, text: "gra „na zero”", color: P.ref, align: "left" }];
      if (state.showEv) {
        L.push(hline(ev, 0, top, P.accent, 2.5, [4, 4]),
               { type: "text", x: 0, y: ev - 0.1, text: "E = " + fmt(ev, 2) + " z 1 zł", color: P.accent, align: "left", valign: "middle", bold: true });
      }
      var aria = gm.name + ": " + n + " gier";
      if (n > 0) {
        var m = Math.min(n, 400), seen = {}, pts = [];
        for (var i = 0; i < m; i++) {
          var j = Math.round(Math.exp(m === 1 ? 0 : i * Math.log(n) / (m - 1)));
          if (seen[j]) continue;
          seen[j] = true;
          pts.push([Math.log10(j), state.cum[j - 1] / (j * gm.price)]);
        }
        L.push({ type: "line", data: pts, color: P.secondary, width: 2 },
               { type: "point", x: pts[pts.length - 1][0], y: pts[pts.length - 1][1], color: P.secondary, size: 10 });
        aria += ", średnio wraca " + fmt(pts[pts.length - 1][1], 2) + " z 1 zł";
      }
      return { x: [0, top], y: [0, 2], xLabels: logLabels(top), xName: "Liczba gier (skala log.)", layers: L,
               aria: aria + (state.showEv ? "; wartość oczekiwana " + fmt(ev, 2) + " z 1 zł" : "") };
    },
    update: function (root, state) {
      var cfg = state.config, game = state.game, all = game === "all", cap = cfg.captions;
      ["play", "reset", "reads"].forEach(function (r) { show(root.querySelector('[data-role="' + r + '"]'), !all); });
      var n = state.wins.length;
      if (!all) {
        var gm = cfg.games[game], won = n ? state.cum[n - 1] : 0;
        S.setValue(root, "n", C.fmt(n, 0, true));
        S.setValue(root, "spent", C.fmt(n * gm.price, 0, true) + " zł");
        S.setValue(root, "won", C.fmt(won, 0, true) + " zł");
        S.setValue(root, "back", n ? fmt(won / (n * gm.price), 2) : "–");
      }
      var calc = root.querySelector('[data-role="calc"]');
      if (calc) {
        if (state.showEv) {
          var tex = cfg.tex[game];
          if (calc.getAttribute("data-tex") !== game) {
            calc.setAttribute("data-tex", game);
            calc.innerHTML = "$$" + tex + "$$";
            typeset(calc);
          }
        }
        show(calc, state.showEv);
      }
      var text = !state.showEv ? (n === 0 ? cap.start : cap.hint)
        : game === "lotto" ? (n < 1000 ? cap.lotto_few : cap.lotto) : cap[game];
      S.setValue(root, "cap", text);
    }
  };

  // ---- Ryc. 2.3: ubezpieczenie telefonu -----------------------------------------
  function phoneScene(insured) {
    var phone = '<g transform="'+(insured?'translate(51 79) rotate(-13)':'translate(44 111) rotate(-31)')+'">'+
      '<rect x="-13" y="-23" width="26" height="46" rx="4" fill="#263e50"/><rect x="-10" y="-19" width="20" height="36" rx="2" fill="#c6edf5" stroke="none"/>'+
      '<path stroke-width="1.3" fill="none" d="M-10 -15L1 -3L-6 4L-4 17M10 -9L1 -3L10 6M-6 4L-10 5M1 -3L0 -10"/><path stroke="white" d="M-2 20H2"/></g>';
    return '<svg viewBox="0 0 320 152" aria-hidden="true" style="display:block;width:100%;margin:0 0 10px" fill="#213b4d" stroke="#213b4d" stroke-width="2" stroke-linejoin="round" stroke-linecap="round">'+
      '<g stroke="none"><path fill="#b9dfeb" d="M0 0H320V152H0Z"/><circle cx="249" cy="31" r="22" fill="#ffda87"/>'+
      '<path fill="#fff8e6" d="M8 22Q18 13 29 16Q44 -1 58 16Q76 13 85 22Z"/><path fill="#84a7af" d="M0 40L93 59L165 28L218 61L320 31V120H0Z"/>'+
      [0,64,128,192,256].map(function(x,i){return '<g transform="translate('+x+' '+[47,34,52,68,49][i]+')"><path fill="'+['#f5d6a5','#c48565','#ffe5bb'][i%3]+'" d="M0 0H64V75H0Z"/><path fill="#95533e" d="M0 0L10 -12H54L64 0Z"/><path stroke="#52758b" stroke-width="13" stroke-linecap="butt" stroke-dasharray="10 9" d="M8 16H57M8 39H57"/></g>';}).join('')+
      '<path fill="#537d76" d="M0 70Q20 57 33 87Q68 77 79 105H253Q254 73 282 80Q294 43 320 61V120H0Z"/><path fill="#71828a" d="M0 110H320V152H0Z"/><path fill="#dfceae" d="M0 126H320V152H0Z"/><path stroke="#b09b82" d="M0 132H320M69 132L55 152M245 132L268 152"/></g>'+
      '<path fill="#a24d3c" d="M104 84Q76 79 74 105V152H106Z"/>'+
      '<path fill="#e2a04b" d="M88 152L92 100Q94 84 120 79H159Q184 83 189 106L202 152Z"/>'+
      '<path fill="#f3b77f" d="M123 79L121 57Q108 12 158 24L168 47L174 54L168 56Q170 76 149 73V84L135 96Z"/>'+
      '<path fill="#423332" d="M120 68Q97 55 107 34Q98 18 118 16Q123 3 142 12Q161 4 168 17Q187 23 168 37L139 32L129 50Q113 37 120 56Z"/>'+
      '<path fill="#fff3dc" d="M117 77L135 95L126 104L108 83ZM135 95L152 78L164 82L146 104Z"/>'+
      '<path fill="none" stroke="#693e32" d="'+(insured?'M138 40L148 39M157 39L163 40':'M136 39L147 34M158 34L165 39')+'"/>'+
      '<circle cx="142" cy="46" r="2"/><circle cx="161" cy="46" r="2"/>'+
      (insured?'<path fill="none" d="M145 60Q154 69 162 60"/>':'<ellipse cx="153" cy="63" rx="5" ry="6"/><path stroke="#fff9e6" stroke-width="4" d="M92 29L84 21M90 41L76 40M186 31L193 23"/>')+
      '<path fill="none" stroke="#733f33" stroke-width="8" d="M103 89Q93 100 102 152"/>'+
      (insured?
        '<path fill="#f3b77f" d="M56 104Q40 96 39 85L42 76L66 82L67 99Z"/>'+phone+
        '<path fill="#f3b77f" d="M55 103Q53 96 58 89L59 82Q60 78 64 81Q69 86 67 99M40 77Q35 76 36 81L39 91Q40 95 45 93L48 91Q50 88 47 86Q49 83 46 81Q47 77 43 77Z"/>'+
        '<path fill="none" stroke-width="1.4" d="M38 83L46 81M39 88L47 86"/>'+
        '<path fill="#e2a04b" d="M103 91Q93 94 87 118L69 96L51 105L77 144Q86 155 98 144L113 117"/><path fill="#c68132" d="M51 105L69 96L73 102L55 111Z"/>':
        '<path fill="#f3b77f" d="M74 103L64 96Q57 96 50 91L37 80Q34 75 40 76L54 84L42 73Q40 69 45 70L59 80L51 71Q50 67 55 69L69 81L66 73Q66 69 70 71Q76 76 78 86L84 93Z"/>'+
        '<path fill="#e2a04b" d="M104 91Q96 92 90 112L83 89L66 102L81 138Q90 153 103 138L116 114"/><path fill="#c68132" d="M66 102L83 89L86 96L69 109Z"/>'+
        '<path fill="none" stroke="#fff8e6" stroke-width="3" d="M14 62L22 80M25 61L32 75M22 133L12 138M33 140L30 146M57 137L67 143"/>'+phone)+
      (insured?'<path fill="#e2a04b" d="M173 87Q184 89 190 118L199 106L217 120L202 143Q193 155 180 144L163 117"/><path fill="#c68132" d="M195 111L201 104L218 118L213 125Z"/>'+
      '<path fill="#f3b77f" d="M199 104Q197 94 207 90L219 88L223 103L214 116Z"/>'+
      '<rect x="205" y="38" width="95" height="85" rx="4" fill="#fff9e7"/><path stroke="#b79059" d="M216 66H289M222 98H282M222 105H264"/>'+
      '<g stroke="none" text-anchor="middle" font-weight="700"><text x="252" y="58" font-size="13" letter-spacing="2">POLISA</text><text x="252" y="88" data-v="policy-price" fill="#771c34" font-size="19"></text></g>'+
      '<path fill="#f3b77f" d="M200 105Q198 99 203 96L215 91Q220 91 218 96L210 103Q213 109 211 114"/>':
      '<path fill="#f3b77f" d="M190 81L182 70Q174 65 172 55L169 40Q170 36 173 39L178 50L176 32Q177 28 180 31L185 47L184 33Q186 29 189 34L194 54Q196 61 194 66L200 76Z"/>'+
      '<path fill="#e2a04b" d="M171 86Q181 89 186 112L183 79L202 71L213 126Q216 143 201 147Q189 151 180 138L162 113"/><path fill="#c68132" d="M183 79L202 71L204 79L184 87Z"/>')+
      '</svg>';
  }

  FIGS.phone = {
    prepare: function (state, v) { state.prem = Number(v) || 250; },
    draw: function (v, P, k, state) {
      var cfg = state.config, prem = state.prem, risk = cfg.risk;
      var p = k === 0 ? [1 - risk, risk] : [1];
      var labels = k === 0 ? { 1: "0 zł\n(nic się nie stało)", 2: "−" + cfg.phone + " zł\n(nowy telefon)" }
                           : { 1: "−" + prem + " zł\n(składka)" };
      return { x: [0.4, p.length + 0.6], y: [0, 1.12], xLabels: labels, noXGrid: true, alignLeft: true,
               xName: "Bilans roku", yName: "Prawdopodobieństwo",
               layers: [{ type: "bins", data: H.bars(p, 0.5), color: P.secondary, alpha: 0.85 }]
                 .concat(p.map(function (t, i) { return { type: "text", x: i + 1, y: t, text: fmt(t, 2), color: P.ink }; })),
               aria: k === 0 ? "Bez ubezpieczenia: 0 zł z prawdopodobieństwem " + fmt(1 - risk, 2) +
                               ", strata " + cfg.phone + " zł z prawdopodobieństwem " + fmt(risk, 2)
                             : "Z ubezpieczeniem: pewna składka " + prem + " zł" };
    },
    update: function (root, state) {
      var prem = state.prem, cfg = state.config;
      if (!root.querySelector('[data-v="policy-price"]')) {
        root.querySelectorAll("h4").forEach(function (heading, i) {
          heading.insertAdjacentHTML("afterend", phoneScene(i === 1));
        });
      }
      S.setValue(root, "policy-price", fmt(prem) + " zł");
      S.setValue(root, "e2", fmt(-prem));
      S.setValue(root, "withp", fmt(-prem));
      S.setValue(root, "cap", prem > cfg.phone * cfg.risk
        ? "Telefon za 3000 zł psuje się albo ginie w ciągu roku z szansą 5%. Bez polisy tracisz średnio 150 zł, z polisą pewne " + prem +
          " zł. Rachunek E(X) mówi „nie ubezpieczaj”, a jednak wiele osób kupuje polisę: płaci za to, żeby nie trafić na stratę 3000 zł."
        : "Przy składce do 150 zł polisa wygrywa nawet w rachunku E(X). Ubezpieczyciel nie mógłby takiej sprzedawać: na każdej polisie średnio by tracił.");
    }
  };

  // ---- Ryc. 2.4: dwie trasy na egzamin ------------------------------------------
  function routeColors() { return { A: H.cat("indygo", "#3a5a8a"), B: H.cat("terakota", "#b25838") }; }
  function roadScene(key) {
    var city = key === "B", color = routeColors()[key];
    function car(x, y, scale, body, driver) {
      return '<g transform="translate('+x+' '+y+') scale('+scale+')">'+
        '<ellipse cy="-2" rx="53" ry="4" fill="#435563" stroke="none"/>'+
        '<path fill="'+body+'" d="M-50 -11V-26L-38 -29L-27 -45H12L30 -28L48 -23L52 -10H-50Z"/>'+
        '<path fill="#d2e8ec" d="M-32 -28L-24 -41H-9V-28ZM-4 -41H10L24 -28H-4Z"/>'+
        (driver?'<path fill="#edb581" d="M1 -28V-35Q4 -42 10 -36L12 -32L9 -31V-28Z"/><path fill="#453130" d="M1 -32Q-4 -40 6 -40L10 -37L4 -36Z"/>':'')+
        '<path stroke="#fff7cf" stroke-width="4" d="M43 -20H48"/><path stroke="#a13234" stroke-width="4" d="M-48 -22H-44"/>'+
        '<path d="M-7 -26V-13M-2 -23H3"/>'+[-31,31].map(function(a){return '<circle cx="'+a+'" cy="-10" r="10" fill="#25394b"/><circle cx="'+a+'" cy="-10" r="5" fill="#dce4e1"/>';}).join('')+'</g>';
    }
    var landscape = '<g stroke="none"><path fill="#8eb1b6" d="M0 74Q76 30 157 61T320 44V101H0Z"/>'+
      '<path fill="#92aa79" d="M0 78Q100 43 203 71T320 59V104H0Z"/><path fill="#e1b661" d="M0 91L320 68V105H0Z"/></g>'+
      '<path fill="#a5a9a0" d="M156 61H168V94H156ZM274 61H286V94H274Z"/><path fill="#f3e7d2" d="M114 51H320V61H114Z"/>'+
      '<path fill="none" d="M123 45H320M150 45V51M180 45V51M210 45V51M240 45V51M270 45V51M300 45V51"/>'+
      car(246,50,.39,'#b85439',false)+'<path stroke="#f8efd9" stroke-width="4" d="M0 90H320"/>';
    var buildings = [0,64,128,192,256].map(function(x,i){
      return '<g transform="translate('+x+' '+[29,16,32,20,13][i]+')"><path fill="'+['#e1ab79','#d1d6c6','#c88062'][i%3]+'" d="M0 0H64V90H0Z"/>'+
       '<path fill="#844c41" d="M0 0L12 -12H52L64 0Z"/><path stroke="#fff2d6" stroke-width="4" d="M1 4H63M1 34H63"/><path stroke="#4e6574" stroke-linecap="butt" stroke-width="15" stroke-dasharray="10 9" d="M8 19H57M8 49H57"/></g>';
    }).join('');
    var centre = buildings+'<path fill="none" d="M0 5L320 40M177 52L193 26L220 52"/>'+
      '<rect x="76" y="51" width="172" height="46" rx="6" fill="#b8563b"/><path stroke="#fff0ca" stroke-width="5" d="M78 83H247"/>'+
      '<path stroke="#bce0ed" stroke-width="19" stroke-linecap="butt" stroke-dasharray="17 5" d="M91 67H221"/><path fill="#3c5967" d="M223 57H243V76H223Z"/>'+
      '<path stroke-width="5" d="M276 91V45"/><rect x="265" y="8" width="22" height="53" rx="6" fill="#253a49"/>'+
      '<circle cx="276" cy="19" r="7" stroke="#ffd6aa" fill="#f34330"/><circle cx="276" cy="35" r="6" fill="#706554"/><circle cx="276" cy="50" r="6" fill="#496460"/>';
    return '<svg viewBox="0 0 320 146" aria-hidden="true" style="width:100%;display:block" stroke="#233d4d" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">'+
      '<path fill="#b8dfea" stroke="none" d="M0 0H320V146H0Z"/><circle fill="#ffdc8c" stroke="none" cx="279" cy="27" r="19"/>'+
      (city?centre:landscape)+'<path stroke="none" fill="#768797" d="M0 94H320V146H0Z"/><path stroke="#fff5da" stroke-dasharray="30 20" stroke-width="3" d="M0 136H320"/>'+
      (city?car(64,112,.77,'#ede3ce',false)+car(288,112,.78,'#6f979e',false)+car(17,130,1,'#a24e3d',false)+car(255,130,1,'#577eac',false):'')+
      '<path stroke-width="5" d="M26 50V94"/><path fill="'+color+'" d="M5 8H132L149 33L132 58H5Z"/>'+
      '<path fill="#fff9e9" stroke="none" d="M9 34H135L123 54H9Z"/><g stroke="none" font-weight="700" font-size="15" text-anchor="middle">'+
      '<text x="69" y="27" fill="white">'+(city?'B · Centrum':'A · Obwodnica')+'</text><text x="67" y="49" fill="#213b4d" font-size="12">Spóźnienie <tspan data-v="late'+key+'"></tspan></text></g>'+
      car(141,130,1.08,'#f3b84d',true)+'</svg>';
  }
  function latePct(p) { return p < 0.001 ? "< 0.1%" : pct(p); }
  function late(state) {
    var out = {}, rt = state.config.routes;
    Object.keys(rt).forEach(function (key) { out[key] = D.pgamma(state.t, rt[key].shape, rt[key].scale, false); });
    return out;
  }
  FIGS.routes = {
    prepare: function (state, v) { state.t = Number(v) || 35; },
    draw: function (v, P, k, state) {
      var rt = state.config.routes, t = state.t, col = routeColors(), xs = D.seq(0, 80, 600), fills = [], lines = [];
      ["A", "B"].forEach(function (key) {
        var r = rt[key], f = function (x) { return D.dgamma(x, r.shape, r.scale); };
        var tail = [[t, f(t)]].concat(xs.filter(function (x) { return x > t; }).map(function (x) { return [x, f(x)]; }));
        fills.push({ type: "line", data: tail, color: col[key], width: 0, fill: col[key], fillAlpha: 0.3 });
        lines.push({ type: "line", data: xs.map(function (x) { return [x, f(x)]; }), color: col[key], width: 2.5 });
      });
      var l = late(state);
      return { x: [0, 80], y: [0, 0.21], xTicks: [0, 20, 40, 60, 80], xName: "Czas przejazdu (min)", yName: "Gęstość",
               layers: fills.concat(lines, [{ type: "vline", x: t, color: P.ink, width: 2 },
                                            { type: "text", x: t, y: "top", text: "egzamin", color: P.ink, align: "left", bold: true, halo: true }]),
               legend: ["A", "B"].map(function (key) {
                 var r = rt[key];
                 return { text: r.name + " (średnio " + r.mean + " min, SD " + r.sd + " min)", color: col[key] };
               }),
               aria: "Gęstości czasu przejazdu dwiema trasami; egzamin za " + t + " min; szansa spóźnienia: A " +
                     latePct(l.A) + ", B " + latePct(l.B) };
    },
    update: function (root, state) {
      var l = late(state);
      if (!root.querySelector(".lc-road-scenes")) {
        root.querySelector(".lc-sf-legend").insertAdjacentHTML("beforebegin",
          '<div class="lc-road-scenes" style="display:grid;grid-template-columns:repeat(auto-fit,minmax(min(100%,260px),1fr));gap:8px;margin:10px 0">'+
          roadScene("A")+roadScene("B")+'</div>');
      }
      S.setValue(root, "lateA", latePct(l.A));
      S.setValue(root, "lateB", latePct(l.B));
      S.setValue(root, "cap", "Obie trasy mają tę samą średnią, ale różny rozrzut czasów przejazdu. Gdy do egzaminu zostaje " +
        state.t + " min, mniejsze ryzyko spóźnienia daje " +
        (l.A < l.B ? "obwodnica (A)." : "trasa przez centrum (B)."));
    }
  };

  // ---- Ryc. 2.5: pasy wypłat -----------------------------------------------------
  var KEYS = ["A", "B", "C"], ROWS = { A: 3, B: 2, C: 1 };
  function payColors() { return { A: H.cat("grafit", "#2d3b3d"), B: H.cat("terakota", "#b25838"), C: H.cat("indygo", "#3a5a8a") }; }
  function popSd(a) { var m = H.mean(a), s = 0; for (var i = 0; i < a.length; i++) s += (a[i] - m) * (a[i] - m); return Math.sqrt(s / a.length); }
  FIGS.pays = {
    init: function (state) { state.pays = { A: [], B: [], C: [] }; },
    prepare: function (state, v) { state.sd = v === "on"; },
    act: function (state, name) {
      if (name === "reset") { state.pays = { A: [], B: [], C: [] }; return; }
      var k = Number(name.slice(1)), lots = state.config.lots;
      KEYS.forEach(function (key) {
        var l = lots[key];
        for (var i = 0; i < k; i++) state.pays[key].push(l.x.length === 1 ? l.x[0] : l.x[R.choose(l.p) - 1]);
      });
    },
    draw: function (v, P, k, state) {
      var lots = state.config.lots, p = state.pays, n = p.A.length, col = payColors();
      var yl = yLabels(["C", "B", "A"].map(function (key) { return lots[key].name; }));
      var L = [vgrid([0, 20, 40, 60, 80, 100], 0.5, 3.85, P.ruleSoft),
               { type: "vline", x: 50, color: P.accent, width: 2, dash: [4, 4] },
               { type: "text", x: 50, y: 3.75, text: "E = 50 zł", color: P.accent, bold: true, halo: true }];
      if (n > 0) {
        // Rozrzut punktów stały między przerysowaniami: ziarno = liczba gier (set.seed(n) w R).
        var g = D.rng(n), alpha = n > 50 ? 0.35 : 0.8;
        KEYS.forEach(function (key) {
          var jx = g.many(n, function () { return g.unif(-2.5, 2.5); }), jy = g.many(n, function () { return g.unif(-0.22, 0.22); });
          L.push({ type: "points", data: p[key].map(function (x, i) { return [x + jx[i], ROWS[key] + jy[i]]; }),
                   color: col[key], alpha: alpha, size: 8 });
        });
      }
      if (state.sd) {
        KEYS.forEach(function (key) {
          var s = n > 1 ? popSd(p[key]) : state.config.sd[key], y = ROWS[key] - 0.33, lo = 50 - s, hi = 50 + s;
          L.push({ type: "segs", width: 2, z: 6, color: P.ink, items: [
                     { from: [lo, y], to: [hi, y] }, { from: [lo, y - 0.04], to: [lo, y + 0.04] }, { from: [hi, y - 0.04], to: [hi, y + 0.04] }] },
                 { type: "text", x: 50, y: y, text: "SD ≈ " + fmt(s, 0) + " zł", color: P.ink, bold: true, halo: true, size: 0.9 });
        });
      }
      return { x: [-5, 105], y: [0.5, 3.85], xTicks: [0, 20, 40, 60, 80, 100], yLabels: yl, noYGrid: true,
               xName: "Wypłata w jednej grze (zł)", layers: L,
               aria: n ? n + " gier w każdą loterię; średnie wypłaty A / B / C: " +
                         KEYS.map(function (key) { return fmt(H.mean(p[key]), 0); }).join(" / ") + " zł; E = 50 zł"
                       : "Trzy loterie o tej samej wartości oczekiwanej 50 zł; jeszcze bez gier" };
    },
    update: function (root, state) {
      var p = state.pays, n = p.A.length, cap = state.config.captions;
      S.setValue(root, "n", String(n));
      S.setValue(root, "means", n ? KEYS.map(function (key) { return fmt(H.mean(p[key]), 0); }).join(" / ") : "–");
      S.setValue(root, "cap", n ? cap.played : cap.start);
    }
  };

  S.register({ "d03-dice": FIGS.dice, "d03-back": FIGS.back, "d03-phone": FIGS.phone,
               "d03-routes": FIGS.routes, "d03-pays": FIGS.pays });
})();
