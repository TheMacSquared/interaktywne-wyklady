// Sceny wykładu 02: kadry historii, które budują obraz związku dwóch zmiennych.
// Kontener: .lc-sc[data-config] wewnątrz widgetu krokowego (.lc-stepper).
// config.kind:
//   "stop"    kontrola drogowa: płeć × mandat, od kolejki do tabeli i procentów
//   "branze"  pensje absolwentów: jedna oś, trzy branże, mediany, pudełka
//   "staz"    staż a pensja: osoba → punkt → chmura → krzyż średnich
// Kadr wybiera pasek kroków widgetu (data-lc-step); przy zmianie kroku scena
// przesuwa obiekty z poprzedniego kadru do nowego. Każdy kind zwraca:
//   tokens(step) → tablica obiektów {x, y, s, o, ...} (te same indeksy w każdym kadrze)
//   back(step, g), front(step, g) → elementy stałe kadru (rysowane po animacji)
//   draw(g, t) → jeden obiekt
// Rysuje SVG; serwer R nie bierze udziału (tekst kroków renderuje R).
(function () {
  var NS = "http://www.w3.org/2000/svg";
  var W = 640;
  var REDUCE = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  function svg(name, attrs, parent, text) {
    var e = document.createElementNS(NS, name);
    Object.keys(attrs || {}).forEach(function (k) { e.setAttribute(k, attrs[k]); });
    if (text !== undefined) e.textContent = text;
    if (parent) parent.appendChild(e);
    return e;
  }
  function fmt(x, d) { return Number(x).toFixed(d); }
  function ease(u) { return u * u * (3 - 2 * u); }
  function lerp(a, b, u) { return a + (b - a) * u; }

  // Animacja klatkowa z możliwością przerwania (nowy kadr przerywa stary).
  function tween(ms, step, done) {
    var stop = false;
    if (REDUCE || ms <= 0) { step(1); done(); return function () {}; }
    var t0 = null;
    function frame(t) {
      if (stop) return;
      if (t0 === null) t0 = t;
      var u = Math.min(1, (t - t0) / ms);
      step(u);
      if (u < 1) requestAnimationFrame(frame); else done();
    }
    requestAnimationFrame(frame);
    return function () { stop = true; };
  }

  // Odczyt pod sceną: fragmenty [{t: "tekst", c: "klasa"}], opcjonalnie kropka koloru.
  function readout(g, x, y, parts, anchor) {
    var t = svg("text", { x: x, y: y, "text-anchor": anchor || "start", class: "lc-sc-n" }, g);
    parts.forEach(function (p) { svg("tspan", p.c ? { class: p.c } : {}, t, p.t); });
    return t;
  }

  function person(g, x, y, s, cls, o) {
    var q = svg("g", { class: "lc-sc-person " + cls, opacity: o }, g);
    lcStory.bust(q, x, y - s / 2, s / 23, "inherit", null, 1);
    return q;
  }

  var KINDS = {};

  // =========================================================================
  // STOP: kontrola drogowa. cfg.sex[i] ("K"/"M"), cfg.fine[i] (1 = mandat).
  // Kadry: 1 kolejka zatrzymanych, 2 mandat albo pouczenie, 3 tabela 2×2,
  // 4 każdy wiersz jako 100%.
  // =========================================================================
  KINDS.stop = function (cfg) {
    var N = cfg.sex.length, H = 360;
    var ROWS = ["K", "M"], ROWNAME = { K: "kobiety", M: "mężczyźni" };
    // tabela (kadr 3) i paski (kadr 4)
    var COLX = { 1: [170, 320], 0: [340, 620] };          // mandat | pouczenie
    var ROWY = { K: [62, 138], M: [158, 262] };
    var GX = 20, GY = 28, NUMW = 34;                       // siatka ludzików, miejsce na liczbę
    var BAR = { x0: 170, x1: 610, h: 30 };
    var cnt = { K: { 0: 0, 1: 0 }, M: { 0: 0, 1: 0 } };
    var rank = new Array(N);                               // pozycja w komórce
    var rowRank = new Array(N);                            // pozycja w wierszu (mandaty najpierw)
    var nRow = { K: 0, M: 0 };
    for (var i = 0; i < N; i++) { rank[i] = cnt[cfg.sex[i]][cfg.fine[i]]++; nRow[cfg.sex[i]]++; }
    var seen = { K: 0, M: 0 };
    for (var f = 1; f >= 0; f--) {
      for (var j = 0; j < N; j++) if (cfg.fine[j] === f) rowRank[j] = seen[cfg.sex[j]]++;
    }
    function pct(r) { return 100 * cnt[r][1] / nRow[r]; }
    function barY(r) { return (ROWY[r][0] + ROWY[r][1]) / 2; }

    function tokens(step) {
      var out = [];
      for (var i = 0; i < N; i++) {
        var sx = cfg.sex[i], fi = cfg.fine[i], t = { sex: sx, fine: fi, badge: step >= 2 };
        if (step <= 2) {
          t.x = 62 + (i % 14) * 40; t.y = step === 1 ? 170 + Math.floor(i / 14) * 38 : 72 + Math.floor(i / 14) * 58; t.s = step === 1 ? 30 : 34; t.o = 1;
        } else if (step === 3) {
          var cx = COLX[fi], cy = ROWY[sx], per = Math.floor((cx[1] - cx[0] - 12 - NUMW) / GX);
          t.x = cx[0] + 16 + (rank[i] % per) * GX; t.y = cy[0] + 32 + Math.floor(rank[i] / per) * GY;
          t.s = 20; t.o = 1;
        } else {
          var w = (BAR.x1 - BAR.x0) / nRow[sx];
          t.x = BAR.x0 + (rowRank[i] + 0.5) * w; t.y = barY(sx) + 8; t.s = 12; t.o = 0;
        }
        out.push(t);
      }
      return out;
    }

    function draw(g, t) {
      var q = person(g, t.x, t.y, t.s, t.sex === "K" ? "is-k" : "is-m", t.o);
      if (t.badge && t.o > 0) {
        svg("rect", { x: t.x + t.s * 0.12, y: t.y - t.s * 0.52, width: t.s * 0.26, height: t.s * 0.34,
          rx: t.s * 0.04, class: "lc-sc-ticket " + (t.fine ? "is-fine" : "is-warn") }, q);
      }
    }

    function legend(g, y) {
      var t = readout(g, 62, y, []);
      svg("tspan", { class: "lc-sc-sw is-k" }, t, "● ");
      svg("tspan", {}, t, "kobiety " + nRow.K + "   ");
      svg("tspan", { class: "lc-sc-sw is-m" }, t, "● ");
      svg("tspan", {}, t, "mężczyźni " + nRow.M);
    }

    function back(step, g) {
      if (step === 1) lcStory.patrol(g);
      if (step === 3) {
        ROWS.forEach(function (r) {
          [1, 0].forEach(function (f) {
            svg("rect", { x: COLX[f][0], y: ROWY[r][0], width: COLX[f][1] - COLX[f][0],
              height: ROWY[r][1] - ROWY[r][0], rx: 6, class: "lc-sc-cell" }, g);
          });
        });
      }
      if (step === 4) {
        ROWS.forEach(function (r) {
          var y = barY(r) - BAR.h / 2, xm = BAR.x0 + (BAR.x1 - BAR.x0) * pct(r) / 100;
          svg("rect", { x: BAR.x0, y: y, width: xm - BAR.x0, height: BAR.h, class: "lc-sc-bar is-fine" }, g);
          svg("rect", { x: xm, y: y, width: BAR.x1 - xm, height: BAR.h, class: "lc-sc-bar is-warn" }, g);
        });
      }
    }

    function front(step, g) {
      if (step <= 2) {
        legend(g, 350);
        if (step === 2) {
          var t = readout(g, 610, 350, [], "end");
          svg("tspan", { class: "lc-sc-sw is-fine" }, t, "■ ");
          svg("tspan", {}, t, "mandat " + (cnt.K[1] + cnt.M[1]) + "   ");
          svg("tspan", { class: "lc-sc-sw is-warn" }, t, "□ ");
          svg("tspan", {}, t, "pouczenie " + (cnt.K[0] + cnt.M[0]));
        }
        return;
      }
      ROWS.forEach(function (r) {
        svg("text", { x: 156, y: barY(r) + 5, "text-anchor": "end", class: "lc-sc-row " + (r === "K" ? "is-k" : "is-m") }, g, ROWNAME[r]);
      });
      if (step === 3) {
        svg("text", { x: (COLX[1][0] + COLX[1][1]) / 2, y: 52, "text-anchor": "middle", class: "lc-sc-head" }, g, "mandat");
        svg("text", { x: (COLX[0][0] + COLX[0][1]) / 2, y: 52, "text-anchor": "middle", class: "lc-sc-head" }, g, "pouczenie");
        ROWS.forEach(function (r) {
          [1, 0].forEach(function (f) {
            svg("text", { x: COLX[f][1] - 10, y: (ROWY[r][0] + ROWY[r][1]) / 2 + 6, "text-anchor": "end",
              class: "lc-sc-count" + (f ? " is-hit" : "") }, g, String(cnt[r][f]));
          });
        });
        readout(g, 170, 300, [{ t: "mandaty: " }, { t: "kobiety " + cnt.K[1], c: "is-hit" },
          { t: " · " }, { t: "mężczyźni " + cnt.M[1], c: "is-hit" }]);
      }
      if (step === 4) {
        ROWS.forEach(function (r) {
          var xm = BAR.x0 + (BAR.x1 - BAR.x0) * pct(r) / 100;
          svg("text", { x: xm + 6, y: barY(r) - BAR.h / 2 - 8, class: "lc-sc-count is-hit" }, g, fmt(pct(r), 0) + "%");
        });
        [0, 50, 100].forEach(function (v) {
          var x = BAR.x0 + (BAR.x1 - BAR.x0) * v / 100, y = barY("M") + BAR.h / 2;
          svg("line", { x1: x, x2: x, y1: y, y2: y + 5, class: "lc-sc-axis" }, g);
          svg("text", { x: x, y: y + 19, "text-anchor": "middle", class: "lc-sc-tick" }, g, v + "%");
        });
        readout(g, 170, 300, [{ t: "mandat: " }, { t: "kobiety " + fmt(pct("K"), 0) + "%", c: "is-hit" },
          { t: " · " }, { t: "mężczyźni " + fmt(pct("M"), 0) + "%", c: "is-hit" }]);
      }
    }

    return { height: H, tokens: tokens, draw: draw, back: back, front: front };
  };

  // =========================================================================
  // BRANZE: pensje absolwentów. cfg.names[3], cfg.b[i] (indeks branży),
  // cfg.x[i] (tys. zł), cfg.stats[k] = {q1, med, q3, lo, hi} z R.
  // Kadry: 1 wszyscy na jednej osi, 2 trzy rzędy, 3 mediany, 4 pudełka.
  // =========================================================================
  KINDS.branze = function (cfg) {
    var H = 460, N = cfg.x.length, X0 = 100, X1 = 610, VMIN = cfg.xmin, VMAX = cfg.xmax;
    var BIN = 0.4, DY = 9.5, R = 4.4;
    var BASE = [115, 230, 345], AXIS = 387, BOX = [8, 30];   // pas pudełka pod rzędem
    function xOf(v) { return X0 + (X1 - X0) * (v - VMIN) / (VMAX - VMIN); }
    function stackY(groupOf) {
      var h = {}, y = new Array(N);
      var order = cfg.x.map(function (v, i) { return i; }).sort(function (a, b) { return cfg.x[a] - cfg.x[b]; });
      order.forEach(function (i) {
        var key = groupOf(i) + ":" + Math.floor(cfg.x[i] / BIN);
        h[key] = (h[key] || 0) + 1;
        y[i] = h[key];
      });
      return y;
    }
    var yAll = stackY(function () { return 0; });
    var yRow = stackY(function (i) { return cfg.b[i]; });
    function binX(v) { return xOf((Math.floor(v / BIN) + 0.5) * BIN); }
    var sorted = cfg.x.slice().sort(function (a, b) { return a - b; });
    var medAll = N % 2 ? sorted[(N - 1) / 2] : (sorted[N / 2 - 1] + sorted[N / 2]) / 2;

    function tokens(step) {
      return cfg.x.map(function (v, i) {
        if (step === 1) return { x: binX(v), y: BASE[2] - R - (yAll[i] - 1) * DY, s: R, o: 1, cls: "is-all" };
        return { x: binX(v), y: BASE[cfg.b[i]] - R - (yRow[i] - 1) * DY, s: R, o: 1, cls: "is-b" + cfg.b[i] };
      });
    }
    function draw(g, t) {
      svg("circle", { cx: t.x, cy: t.y, r: t.s, class: "lc-sc-dot " + t.cls, opacity: t.o }, g);
    }
    function back(step, g) {
      var rows = step === 1 ? [2] : [0, 1, 2];
      rows.forEach(function (k) {
        svg("line", { x1: X0, x2: X1, y1: BASE[k], y2: BASE[k], class: "lc-sc-base" }, g);
      });
      svg("line", { x1: X0, x2: X1, y1: AXIS, y2: AXIS, class: "lc-sc-axis" }, g);
      for (var v = Math.ceil(VMIN); v <= VMAX; v += 2) {
        svg("line", { x1: xOf(v), x2: xOf(v), y1: AXIS, y2: AXIS + 5, class: "lc-sc-axis" }, g);
        svg("text", { x: xOf(v), y: AXIS + 19, "text-anchor": "middle", class: "lc-sc-tick" }, g, String(v));
      }
      svg("text", { x: (X0 + X1) / 2, y: AXIS + 40, "text-anchor": "middle", class: "lc-sc-axtitle" }, g,
        "pensja brutto rok po studiach (tys. zł)");
      if (step >= 4) {
        cfg.stats.forEach(function (s, k) {
          var y0 = BASE[k] + BOX[0], y1 = BASE[k] + BOX[1], ym = (y0 + y1) / 2;
          svg("line", { x1: xOf(s.lo), x2: xOf(s.q1), y1: ym, y2: ym, class: "lc-sc-whisk" }, g);
          svg("line", { x1: xOf(s.q3), x2: xOf(s.hi), y1: ym, y2: ym, class: "lc-sc-whisk" }, g);
          svg("rect", { x: xOf(s.q1), y: y0, width: xOf(s.q3) - xOf(s.q1), height: y1 - y0, class: "lc-sc-box" }, g);
        });
      }
    }
    function campus(g) {
      function wing(x) {
        return '<g transform="translate('+x+' 0)"><path fill="#cb8861" d="M0 74H201V174H0Z"/><path fill="#784637" d="M-5 75L10 53H191L206 75Z"/>'+
          [15,53,91,129,167].map(function (a) {
            return '<path stroke="#ffedc8" stroke-width="4" fill="#466479" d="M'+a+' 115v-23a9 9 0 0 1 18 0v23ZM'+a+' 160v-25h18v25Z"/>';
          }).join('')+'<path stroke="#ffe7bc" stroke-width="5" d="M0 124H201"/></g>';
      }
      function graduate(x, size, flip, skin, hair, stole, longHair) {
        return '<g transform="translate('+x+' 225) scale('+(flip?-size:size)+' '+size+')" stroke-width="2.1">'+
          (longHair?'<path fill="'+hair+'" d="M-17 -111Q-30 -66 -19 -55H10L1 -107Z"/>':'')+
          '<path fill="'+skin+'" d="M-9 -72V-92Q-21 -114 0 -116Q16 -117 15 -100L20 -94L15 -93Q16 -81 5 -83V-72Z"/>'+
          '<path fill="'+hair+'" d="M-10 -86Q-30 -119 -5 -121L14 -114L14 -107L-1 -109L-4 -97L-10 -100Z"/>'+
          '<circle cx="9" cy="-99" r="1.7" fill="#223b4c" stroke="none"/><path fill="none" d="M7 -90Q10 -87 14 -89"/>'+
          '<path fill="#30495c" d="M-19 -111V-124H15V-111Q-2 -118 -19 -111Z"/><path fill="#25394e" d="M-35 -124L-3 -136L30 -125L-2 -116Z"/>'+
          '<path stroke="#efae46" stroke-width="2.6" fill="none" d="M-2 -126L-26 -124V-100M-28 -99L-29 -92H-24L-25 -99Z"/>'+
          '<path fill="#344e63" d="M-29 0L-25 -61Q-25 -72 -10 -78L2 -67L7 -77Q19 -74 21 -57L28 0Z"/>'+
          '<path fill="'+stole+'" d="M-17 -76L-9 -80L2 -67L7 -79L13 -74L8 -52L16 0H7L1 -39L-3 0H-13L-6 -53Z"/>'+
          '<g transform="translate(16 -33) rotate(26)"><rect x="-6" y="-31" width="12" height="59" rx="3" fill="#fff1d2"/><ellipse cy="-30" rx="6" ry="3" fill="#e1c498"/><path fill="#a83c47" d="M-6 -11H6V-5H-6Z"/></g>'+
          '<path fill="'+skin+'" d="M2 -34L13 -39Q23 -41 22 -32L17 -26L6 -23Z"/><path fill="#405e75" d="M-26 -63Q-37 -14 -22 -13L9 -21L4 -37L-14 -34L-13 -50"/></g>';
      }
      lcStory.paint(g,'<g stroke="none"><path fill="#b9dfeb" d="M0 0H640V225H0Z"/><circle fill="#ffdb8d" cx="523" cy="41" r="30"/>'+
        '<path fill="#fff6e3" d="M28 37Q37 22 57 27Q72 3 98 25Q123 23 132 37ZM371 47Q392 27 409 35Q432 14 457 39L478 47Z"/>'+
        '<path fill="#749b9d" d="M0 97Q119 22 213 99T410 93T640 77V184H0Z"/><path fill="#a4b38a" d="M0 166H640V225H0Z"/><path fill="#ebd5af" d="M281 170H359L445 225H195Z"/></g>'+
        wing(52)+wing(387)+
        '<path fill="#f2d5a5" d="M247 75H393V171H247Z"/><path fill="#436077" d="M296 169V129A24 24 0 0 1 344 129V169Z"/><path stroke="#f1ca94" d="M320 110V168M297 133H343"/>'+
        [258,280,360,382].map(function(x){return '<path fill="#fff0d0" d="M'+x+' 85h-7v8h2v68h-3v8h16v-8h-3v-68h2v-8Z"/>';}).join('')+
        '<path fill="#f9e6bf" d="M232 75L320 24L408 75V86H232Z"/><path fill="#ce815c" d="M253 72L320 34L387 72Z"/>'+
        '<circle cx="320" cy="59" r="14" fill="#fff5da"/><path fill="none" stroke-width="2.6" d="M320 49V59L327 63"/>'+
        '<path fill="#d8c6aa" d="M241 169H399V176H407V183H415V190H225V183H233V176H241Z"/><path d="M233 183H407M241 176H399"/>'+
        [30,610].map(function(x){return '<g transform="translate('+x+' 0)"><path stroke="#6b4d40" stroke-width="9" d="M0 183V99"/><path stroke="none" fill="#537d76" d="M-30 135V81Q-14 40 14 67Q32 86 30 134Q0 161 -30 135Z"/></g>';}).join('')+
        graduate(146,1.1,false,'#ad6847','#382b31','#ebb458',false)+graduate(493,1.06,true,'#edb282','#86472d','#ebb458',true)+
        graduate(69,.95,false,'#efb784','#513338','#ad4654',true)+graduate(215,.91,true,'#e3a06b','#333641','#ad4654',false)+graduate(570,.98,true,'#bd784c','#382b31','#ad4654',false));
    }

    function workplace(g,k) {
      var scenes = [
        '<path fill="#c6e4ec" stroke="none" d="M0 0H88V60H0Z"/><circle fill="#ffd374" stroke="none" cx="70" cy="12" r="9"/><path fill="#a3af74" stroke="none" d="M0 29Q20 18 46 30T88 24V60H0Z"/><path fill="#ebbc67" d="M0 42H88V60H0Z"/><path stroke="#ab7340" d="M30 43L3 59M46 43L41 59M61 43L80 59"/><path fill="#a7d7e5" d="M22 33V14H43L48 33Z"/><path fill="#c45536" d="M15 31H68V44H15ZM18 11H46V15H18Z"/><path stroke-width="3" d="M58 31V21"/><circle fill="#304854" cx="26" cy="42" r="13"/><circle fill="#ffde92" cx="26" cy="42" r="6"/><circle fill="#304854" cx="63" cy="46" r="9"/><circle fill="#ffde92" cx="63" cy="46" r="4"/>',
        '<path fill="#d8e9e9" stroke="none" d="M0 0H88V60H0Z"/><path stroke="white" stroke-width="3" d="M0 20H88M61 0V46"/><path fill="#c5b7a4" d="M0 46H88V60H0Z"/><path fill="none" stroke="#48748c" stroke-width="7" d="M24 17Q48 38 25 48"/><path fill="#fffdf3" d="M18 5L29 11L17 31L7 25ZM7 49H41V54H7Z"/><path stroke-width="4" d="M8 36H28M21 5L23 2"/><path fill="#fffdf4" d="M57 14H69V29L81 49Q82 54 77 54H49Q44 54 45 49L57 29Z"/><path fill="#a06c96" stroke="none" d="M55 37H71L79 51H47Z"/><path d="M54 14H72"/>',
        '<path fill="#28445e" stroke="none" d="M0 0H88V60H0Z"/><path stroke="#ffdf91" d="M11 12H17M14 9V15M67 20H73M70 17V23M31 7h1M79 9h1M6 33h1"/><path stroke="#e0a271" fill="none" d="M18 54V19H29V54M18 19L29 30L18 41L29 53M18 26H43"/><path fill="#c35335" d="M41 33L33 48V54L48 48L63 54V48L55 33Z"/><path fill="#fff5de" d="M41 48V23Q41 13 48 5Q55 13 55 23V48Z"/><circle fill="#71adcb" cx="48" cy="24" r="4"/><path fill="#d7dcd9" d="M7 56H81V60H7Z"/><path fill="#f8b956" d="M44 49H52L48 58Z"/>'
      ];
      lcStory.paint(g,scenes[k],'translate(6 '+(BASE[k]-93)+')');
    }

    function front(step, g) {
      if (step === 1) {
        campus(g);
        readout(g, X0, 451, [{ t: N + " absolwentów · mediana " + fmt(medAll, 1) + " tys. zł" }]);
        return;
      }
      cfg.names.forEach(function (nm, k) {
        workplace(g, k);
        svg("text", { x: 50, "text-anchor": "middle", y: BASE[k] - 12, class: "lc-sc-row is-b" + k }, g, nm);
      });
      if (step >= 3) {
        cfg.stats.forEach(function (s, k) {
          var x = xOf(s.med);
          svg("line", { x1: x, x2: x, y1: BASE[k] - 64, y2: BASE[k] + (step >= 4 ? BOX[1] : 3), class: "lc-sc-med" }, g);
          svg("text", { x: x, y: BASE[k] - 69, "text-anchor": "middle", class: "lc-sc-count is-hit" }, g, fmt(s.med, 1));
        });
      }
      if (step === 2) readout(g, X0, 451, [{ t: "po " + (N / 3) + " osób w każdej branży" }]);
      if (step === 4) {
        var d = cfg.stats[2].med - cfg.stats[0].med;
        readout(g, X0, 451, [{ t: "różnica median, " + cfg.names[2] + " − " + cfg.names[0] + ": " },
          { t: fmt(d, 1) + " tys. zł", c: "is-hit" }]);
      }
    }
    return { height: H, tokens: tokens, draw: draw, back: back, front: front };
  };

  // =========================================================================
  // STAZ: staż (lata) a pensja (tys. zł) w jednej firmie. cfg.x, cfg.y,
  // cfg.focus (indeks osoby z kadru 1), cfg.mx, cfg.my, cfg.r z R.
  // Kadry: 1 jedna osoba (karta), 2 punkt, 3 cała firma, 4 krzyż średnich.
  // =========================================================================
  KINDS.staz = function (cfg) {
    var H = 400, N = cfg.x.length, F = cfg.focus;
    var PX0 = 92, PX1 = 610, PY0 = 30, PY1 = 330;
    function xOf(v) { return PX0 + (PX1 - PX0) * (v - cfg.xlim[0]) / (cfg.xlim[1] - cfg.xlim[0]); }
    function yOf(v) { return PY1 - (PY1 - PY0) * (v - cfg.ylim[0]) / (cfg.ylim[1] - cfg.ylim[0]); }
    var CARD = { x: 275, y: 59, w: 304, h: 94 };
    function quad(i) { return (cfg.x[i] > cfg.mx) === (cfg.y[i] > cfg.my) ? "is-con" : "is-dis"; }

    function tokens(step) {
      var out = [];
      for (var i = 0; i < N; i++) {
        var t = { x: xOf(cfg.x[i]), y: yOf(cfg.y[i]), s: 5, o: 1, cls: "is-pt" };
        if (i === F) {
          if (step === 1) { t.x = 202; t.y = 104; t.s = 14; t.o = 0; }
          if (step === 2) { t.s = 7; t.cls = "is-focus"; }
        } else if (step <= 2) { t.s = 0; t.o = 0; }
        if (step === 4) t.cls = quad(i);
        out.push(t);
      }
      return out;
    }
    function draw(g, t) {
      if (t.o <= 0 || t.s <= 0) return;
      svg("circle", { cx: t.x, cy: t.y, r: t.s, class: "lc-sc-dot " + t.cls, opacity: t.o }, g);
    }
    function back(step, g) {
      if (step === 4) {
        var xm = xOf(cfg.mx), ym = yOf(cfg.my);
        svg("rect", { x: xm, y: PY0, width: PX1 - xm, height: ym - PY0, class: "lc-sc-quad is-con" }, g);
        svg("rect", { x: PX0, y: ym, width: xm - PX0, height: PY1 - ym, class: "lc-sc-quad is-con" }, g);
        svg("rect", { x: PX0, y: PY0, width: xm - PX0, height: ym - PY0, class: "lc-sc-quad is-dis" }, g);
        svg("rect", { x: xm, y: ym, width: PX1 - xm, height: PY1 - ym, class: "lc-sc-quad is-dis" }, g);
      }
      svg("line", { x1: PX0, x2: PX1, y1: PY1, y2: PY1, class: "lc-sc-axis" }, g);
      svg("line", { x1: PX0, x2: PX0, y1: PY0, y2: PY1, class: "lc-sc-axis" }, g);
      for (var v = cfg.xlim[0]; v <= cfg.xlim[1]; v += 4) {
        svg("line", { x1: xOf(v), x2: xOf(v), y1: PY1, y2: PY1 + 5, class: "lc-sc-axis" }, g);
        svg("text", { x: xOf(v), y: PY1 + 19, "text-anchor": "middle", class: "lc-sc-tick" }, g, String(v));
      }
      for (var w = cfg.ylim[0]; w <= cfg.ylim[1]; w += 2) {
        svg("line", { x1: PX0 - 5, x2: PX0, y1: yOf(w), y2: yOf(w), class: "lc-sc-axis" }, g);
        svg("text", { x: PX0 - 9, y: yOf(w) + 4, "text-anchor": "end", class: "lc-sc-tick" }, g, String(w));
      }
      svg("text", { x: (PX0 + PX1) / 2, y: PY1 + 40, "text-anchor": "middle", class: "lc-sc-axtitle" }, g, "staż (lata)");
      svg("text", { x: 22, y: (PY0 + PY1) / 2, "text-anchor": "middle", class: "lc-sc-axtitle",
        transform: "rotate(-90 22 " + (PY0 + PY1) / 2 + ")" }, g, "pensja (tys. zł)");
    }
    function front(step, g) {
      if (step === 1) {
        lcStory.lab(g);
        svg("rect", { x: CARD.x, y: CARD.y, width: CARD.w, height: CARD.h, rx: 10, class: "lc-sc-card" }, g);

        svg("text", { x: CARD.x + 18, y: CARD.y + 38, class: "lc-sc-card-t" }, g, "staż " + fmt(cfg.x[F], 1) + " roku");
        svg("text", { x: CARD.x + 18, y: CARD.y + 68, class: "lc-sc-card-t" }, g, "pensja " + fmt(cfg.y[F], 1) + " tys. zł");
      }
      if (step === 2) {
        var x = xOf(cfg.x[F]), y = yOf(cfg.y[F]);
        svg("line", { x1: x, x2: x, y1: y, y2: PY1, class: "lc-sc-guide" }, g);
        svg("line", { x1: PX0, x2: x, y1: y, y2: y, class: "lc-sc-guide" }, g);
        svg("text", { x: x + 6, y: PY1 - 8, class: "lc-sc-count is-hit" }, g, fmt(cfg.x[F], 1));
        svg("text", { x: PX0 + 6, y: y - 6, class: "lc-sc-count is-hit" }, g, fmt(cfg.y[F], 1));
      }
      if (step === 3) readout(g, PX0, 392, [{ t: "n = " + N + " osób z jednej firmy biotech" }]);
      if (step === 4) {
        var xm = xOf(cfg.mx), ym = yOf(cfg.my), c = { a: 0, b: 0, c: 0, d: 0 };
        for (var i = 0; i < N; i++) {
          var r = cfg.x[i] > cfg.mx, u = cfg.y[i] > cfg.my;
          c[r ? (u ? "a" : "d") : (u ? "b" : "c")]++;
        }
        svg("line", { x1: xm, x2: xm, y1: PY0, y2: PY1, class: "lc-sc-mean" }, g);
        svg("line", { x1: PX0, x2: PX1, y1: ym, y2: ym, class: "lc-sc-mean" }, g);
        svg("text", { x: PX1 - 8, y: PY0 + 20, "text-anchor": "end", class: "lc-sc-count is-hit" }, g, String(c.a));
        svg("text", { x: PX0 + 8, y: PY1 - 10, class: "lc-sc-count is-hit" }, g, String(c.c));
        svg("text", { x: PX0 + 8, y: PY0 + 20, class: "lc-sc-count is-ok" }, g, String(c.b));
        svg("text", { x: PX1 - 8, y: PY1 - 10, "text-anchor": "end", class: "lc-sc-count is-ok" }, g, String(c.d));
        readout(g, PX0, 392, [{ t: "x̄ = " + fmt(cfg.mx, 1) + " roku · ȳ = " + fmt(cfg.my, 1) + " tys. zł · " },
          { t: "r = " + fmt(cfg.r, 2), c: "is-hit" }]);
      }
    }
    return { height: H, tokens: tokens, draw: draw, back: back, front: front };
  };

  // =========================================================================
  // widget
  // =========================================================================
  function init(root) {
    if (root.dataset.ready) return;
    var stepper = root.closest(".lc-stepper");
    if (!stepper) return;
    root.dataset.ready = "1";
    var cfg = JSON.parse(root.dataset.config || "{}");
    var scene = KINDS[cfg.kind](cfg);
    var s = svg("svg", { class: "lc-sc-svg", role: "img", viewBox: "0 0 " + W + " " + scene.height,
      "aria-label": cfg.aria || "Scena" }, root);
    var gBack = svg("g", {}, s), gTok = svg("g", {}, s), gFront = svg("g", {}, s);
    var cur = null, shown = 0, cancel = null;

    function stepNow() { return Number(stepper.getAttribute("data-lc-step")) || 1; }
    function paint(step, toks) {
      gTok.textContent = "";
      toks.forEach(function (t) { scene.draw(gTok, t); });
      gBack.textContent = ""; gFront.textContent = "";
      if (step !== null) { scene.back(step, gBack); scene.front(step, gFront); }
    }
    function go(step) {
      if (step === shown) return;
      var next = scene.tokens(step);
      if (cancel) cancel();
      if (!cur) { cur = next; shown = step; paint(step, next); return; }
      var from = cur;
      gBack.textContent = ""; gFront.textContent = "";
      shown = step;
      cancel = tween(900, function (u) {
        var e = ease(u);
        var mid = next.map(function (b, i) {
          var a = from[i], t = {};
          Object.keys(b).forEach(function (k) { t[k] = typeof b[k] === "number" ? lerp(a[k], b[k], e) : (u < 0.5 ? a[k] : b[k]); });
          return t;
        });
        paint(null, mid);
        cur = mid;
      }, function () { cancel = null; cur = next; paint(step, next); });
    }
    go(stepNow());
    new MutationObserver(function () { go(stepNow()); })
      .observe(stepper, { attributes: true, attributeFilter: ["data-lc-step"] });
  }

  function scan() { document.querySelectorAll(".lc-sc:not([data-ready])").forEach(init); }
  document.addEventListener("DOMContentLoaded", scan);
  new MutationObserver(scan).observe(document.documentElement, { childList: true, subtree: true });
  scan();
})();
