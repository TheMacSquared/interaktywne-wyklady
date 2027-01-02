// Sceny wykładu 03: doświadczenie z życia → zmienna → rozkład / model.
// Kontener: .lc-sc[data-config] wewnątrz widgetu krokowego (.lc-stepper). Wzorzec init/KINDS
// jak w statystyce 00 (scenes.js), obok istniejącego experiment.js (.lc-exp), z którym nie koliduje.
// config.kind:
//   "group"   ocena prowadzącego (1–10) od 5 losowych osób, X̄ grupki (rozkład średniej, CTG)
//   "scratch" zdrapka z kiosku, X = wygrana (E(X) jako średnia na dłuższą metę, SD jako rozrzut)
//   "trail"   spotkanie na szlaku: pary na 5 szlakach, X = liczba spotkanych par ~ B(6, 0.2)
//   "lift"    winda „1000 kg lub 13 osób”: S = suma wag 13 osób N(80, 12) (suma normalnych)
// Sterowanie:
//   [data-sc-act]  go | m10 | m100 | m1000 (przycisk go zmienia podpis wg kroku: data-labels)
//   [data-sc-opt]  "nazwa:wartość" (przełączniki opcji)
// Rysuje SVG; serwer R podaje tylko konfigurację i teksty kroków.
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
  function niceAxis(max, target) {
    var raw = Math.max(max, 1e-9) / target;
    var mag = Math.pow(10, Math.floor(Math.log10(raw)));
    var step = [1, 2, 2.5, 5, 10].map(function (m) { return m * mag; })
      .filter(function (s) { return s >= raw; })[0];
    return { step: step, max: step * Math.ceil(max / step - 1e-9) };
  }
  function decs(step) { return step >= 1 ? 0 : step >= 0.1 ? 1 : step >= 0.01 ? 2 : 3; }

  // Animacja klatkowa: step(u) dla u z 0..1, potem done().
  function tween(ms, step, done) {
    if (REDUCE || ms <= 0) { step(1); done(); return; }
    var t0 = null;
    function frame(t) {
      if (t0 === null) t0 = t;
      var u = Math.min(1, (t - t0) / ms);
      step(u);
      if (u < 1) requestAnimationFrame(frame); else done();
    }
    requestAnimationFrame(frame);
  }

  // Żeton lecący ze sceny do histogramu.
  function fly(api, x0, y0, x1, y1, ms, done) {
    if (REDUCE) { done(); return; }
    var c = svg("circle", { r: 8, cx: x0, cy: y0, class: "lc-sc-token" }, api.fly);
    tween(ms, function (u) {
      var e = ease(u);
      c.setAttribute("cx", x0 + (x1 - x0) * e);
      c.setAttribute("cy", y0 + (y1 - y0) * e);
    }, function () { api.fly.removeChild(c); done(); });
  }

  function normPdf(x, m, s) { var z = (x - m) / s; return Math.exp(-z * z / 2) / (s * Math.sqrt(2 * Math.PI)); }

  // Postać: głowa w (cx, cy), skala s.
  function bubble(g, x, y, w, text) {
    svg("rect", { x: x, y: y, width: w, height: 24, rx: 10, class: "lc-sc-bubble" }, g);
    svg("text", { x: x + w / 2, y: y + 16, "text-anchor": "middle", class: "lc-sc-bubble-t" }, g, text);
  }
  // Siatka i podziałka osi y; zwraca funkcję y(v).
  function yGrid(g, PL, PR, PT, PB, ax) {
    var y = function (v) { return PB - (PB - PT) * Math.min(v, ax.max * 1.04) / ax.max; };
    var d = decs(ax.step);
    for (var t = 0; t <= ax.max + ax.step * 1e-6; t += ax.step) {
      svg("line", { x1: PL, x2: PR, y1: y(t), y2: y(t), class: "lc-sc-grid" }, g);
      svg("text", { x: PL - 8, y: y(t) + 4, "text-anchor": "end", class: "lc-sc-tick" }, g, fmt(t, d));
    }
    svg("line", { x1: PL, x2: PR, y1: PB, y2: PB, class: "lc-sc-axis" }, g);
    return y;
  }
  function yTitle(g, x, PT, PB, text) {
    var cy = (PT + PB) / 2;
    svg("text", { x: x, y: cy, "text-anchor": "middle", class: "lc-sc-axtitle",
      transform: "rotate(-90 " + x + " " + cy + ")" }, g, text);
  }
  // Jeden wiersz odczytu pod wykresem, wyśrodkowany; items: [{mark: f(x, y) rysująca wzorzec 22 px, text}].
  // Szerokość tekstu z czcionki mono 13 px (≈ 7.8 px na znak), bez pomiaru DOM.
  function readout(g, y, items) {
    var CH = 7.8, MW = 22, GAP = 8, SEP = 26, tot = 0;
    items.forEach(function (it, i) { tot += (it.mark ? MW + GAP : 0) + it.text.length * CH + (i ? SEP : 0); });
    var x = W / 2 - tot / 2;
    items.forEach(function (it, i) {
      if (i) x += SEP;
      if (it.mark) { it.mark(x, y); x += MW + GAP; }
      svg("text", { x: x, y: y + 4.5, class: "lc-sc-n" }, g, it.text);
      x += it.text.length * CH;
    });
  }
  function markDash(g) {
    return function (x, y) { svg("line", { x1: x, x2: x + 22, y1: y, y2: y, class: "lc-sc-param" }, g); };
  }
  function emptyNote(g, y, text) {
    svg("text", { x: W / 2, y: y, "text-anchor": "middle", class: "lc-sc-sub" }, g, text);
  }

  var KINDS = {};

  // =========================================================================
  // GROUP: pytamy 5 losowych osób o ocenę prowadzącego (1–10), X̄ = średnia ocena grupki
  // =========================================================================
  KINDS.group = function (cfg, api) {
    var VALS = cfg.vals, PROBS = cfg.probs, MU = cfg.mu, SIG = cfg.sigma, N = cfg.n || 5;
    var BW = 1 / N, LO = 0.5, HI = 10.5, X0 = VALS[0], NB = Math.round((VALS[VALS.length - 1] - X0) / BW) + 1;
    var PL = 74, PR = 616, PT = 214, PB = 350, RX = 375, RY = 146;
    var CUM = [], acc = 0;
    PROBS.forEach(function (p) { acc += p; CUM.push(acc); });
    var st, yfun = null;

    function fresh() { st = { counts: new Array(NB).fill(0), k: 0, s1: 0, s2: 0, last: null, log: [] }; }
    fresh();

    function rate() {
      var u = Math.random() * acc;
      for (var i = 0; i < CUM.length; i++) if (u < CUM[i]) return VALS[i];
      return VALS[VALS.length - 1];
    }
    function one() {
      var v = [], s = 0;
      for (var i = 0; i < N; i++) { var x = rate(); v.push(x); s += x; }
      return { vals: v, mean: s / N };
    }
    function binOf(x) { return Math.max(0, Math.min(NB - 1, Math.round((x - X0) / BW))); }
    function binX(j) { return X0 + j * BW; }
    function px(x) { return PL + (PR - PL) * (x - LO) / (HI - LO); }
    function sd() {
      if (st.k < 2) return null;
      var m = st.s1 / st.k;
      return Math.sqrt(Math.max(0, (st.s2 - st.k * m * m) / (st.k - 1)));
    }
    function add(o) {
      st.k += 1; st.s1 += o.mean; st.s2 += o.mean * o.mean; st.counts[binOf(o.mean)] += 1;
    }
    function commit(o) {
      o.no = st.k; st.last = o;
      st.log.unshift(o); if (st.log.length > 6) st.log.pop();
    }

    function drawStage(o, shown) {
      var g = api.stage;
      g.textContent = "";
      lcStory.room(g, 0, 115);
      svg("rect", { x: 233, y: 9, width: 395, height: 94, rx: 6, fill: "#fffcf4", opacity: .95 }, g);
      bubble(g, 6, 2, 206, "Jak oceniasz prowadzącego?");
      lcStory.actor(g, 131, 113, .83, "phone");
      var x0 = 240, x1 = 624, dx = (x1 - x0) / N;
      for (var i = 0; i < N; i++) {
        var cx = x0 + dx * (i + 0.5), known = o && i < shown;
        lcStory.bust(svg("g", {opacity: known ? 1 : .45}, g), cx, 69, Math.min(2, dx / 24), "#50748a", null, i);
        if (known) svg("text", { x: cx, y: 36, "text-anchor": "middle", class: "lc-sc-ans" }, g, String(o.vals[i]));
      }
      if (o && shown >= N) {
        svg("text", { x: RX, y: RY, "text-anchor": "middle", class: "lc-sc-read" }, g, "X̄ = " + fmt(o.mean, 1));
      }
    }

    function drawLog() {
      var g = api.low, y0 = 206;
      st.log.forEach(function (o, ri) {
        var q = svg("g", { opacity: 1 - ri * 0.13 }, g), y = y0 + ri * 28, x = 220;
        svg("text", { x: 110, y: y, class: "lc-sc-log" }, q, "grupka " + o.no);
        o.vals.forEach(function (v) { svg("text", { x: x, y: y, "text-anchor": "end", class: "lc-sc-log" }, q, String(v)); x += 30; });
        svg("text", { x: x - 6, y: y, class: "lc-sc-log" }, q, "→");
        svg("text", { x: x + 18, y: y, class: "lc-sc-log is-x" }, q, "X̄ = " + fmt(o.mean, 1));
      });
    }

    function drawHist() {
      var g = api.low, rel = api.step() >= 3, tot = st.k, sdN = SIG / Math.sqrt(N);
      var vals = st.counts.map(function (c) { return rel ? (tot ? c / (tot * BW) : 0) : c; });
      var top = Math.max.apply(null, vals);
      if (rel) top = Math.max(top, normPdf(MU, MU, sdN), Math.max.apply(null, PROBS));
      var ax = rel ? niceAxis(top * 1.08, 4) : niceAxis(Math.max(top * 1.12, 5), 4);
      var y = yfun = yGrid(g, PL, PR, PT, PB, ax), i, x;
      var u = (PR - PL) / (HI - LO);
      if (rel) {
        // tło: rozkład pojedynczych ocen (słupki szerokości 1, wysokość = P)
        VALS.forEach(function (v, j) {
          svg("rect", { x: px(v - 0.5) + 1, y: y(PROBS[j]), width: u - 2, height: PB - y(PROBS[j]), class: "lc-sc-popfill" }, g);
        });
      }
      var bw = u * BW;
      vals.forEach(function (v, j) {
        if (v > 0) svg("rect", { x: px(binX(j)) - bw / 2 + 0.5, y: y(v), width: bw - 1, height: PB - y(v), class: "lc-sc-bar is-hit" }, g);
      });
      if (rel) {
        var pts = [];
        for (i = 0; i <= 300; i++) { x = LO + (HI - LO) * i / 300; pts.push(px(x) + "," + y(normPdf(x, MU, sdN))); }
        svg("polyline", { points: pts.join(" "), class: "lc-sc-curve", fill: "none" }, g);
        svg("line", { x1: px(MU), x2: px(MU), y1: PT, y2: PB, class: "lc-sc-param" }, g);
      }
      VALS.forEach(function (v) {
        svg("line", { x1: px(v), x2: px(v), y1: PB, y2: PB + 5, class: "lc-sc-axis" }, g);
        svg("text", { x: px(v), y: PB + 19, "text-anchor": "middle", class: "lc-sc-tick" }, g, String(v));
      });
      svg("text", { x: (PL + PR) / 2, y: PB + 38, "text-anchor": "middle", class: "lc-sc-axtitle" }, g,
        "X̄, średnia ocena w grupce");
      yTitle(g, 16, PT, PB, rel ? "skala gęstości" : "liczba grupek");
      var s = sd(), items = [];
      if (rel) items.push({ mark: markDash(g), text: "μ = " + fmt(MU, 1) });
      items.push({ text: "SD(X̄) = " + (s === null ? "—" : fmt(s, 2)) });
      items.push({ text: "grupek: " + tot });
      readout(g, PB + 62, items);
    }

    function render() {
      api.low.textContent = "";
      drawStage(st.last, st.last ? N : 0);
      if (api.step() >= 2) drawHist(); else drawLog();
    }

    return {
      render: render,
      reset: function () { fresh(); render(); },
      opt: function () {},
      go: function (done) {
        var o = one();
        tween(900, function (uu) { drawStage(o, Math.floor(N * uu)); }, function () {
          var j = binOf(o.mean);
          var land = function () { add(o); commit(o); render(); done(); };
          if (api.step() >= 2 && yfun) {
            o.no = st.k + 1; drawStage(o, N);
            var h = api.step() >= 3 ? (st.counts[j] + 1) / ((st.k + 1) * BW) : st.counts[j] + 1;
            fly(api, RX, RY + 6, px(binX(j)), Math.max(PT, yfun(h)) - 8, 420, land);
          } else land();
        });
      },
      many: function (m, done) {
        var o;
        for (var i = 0; i < m; i++) { o = one(); add(o); }
        commit(o); render(); done();
      }
    };
  };

  // =========================================================================
  // SCRATCH: zdrapka z kiosku, X = bilans losu (wygrana minus cena)
  // =========================================================================
  KINDS.scratch = function (cfg, api) {
    var TK = cfg.tickets, K0 = cfg.ticket || "main", PRICE = cfg.price;
    var BL = 74, BR = 296, RL = 372, RR = 612, PT = 214, PB = 336, RX = 375, RY = 146;
    var st;
    function moments(t) {
      var e = 0, e2 = 0;
      t.prizes.forEach(function (p, i) { var x = p - PRICE; e += x * t.probs[i]; e2 += x * x * t.probs[i]; });
      return { e: e, sd: Math.sqrt(Math.max(0, e2 - e * e)) };
    }
    function fresh(key) {
      var t = TK[key];
      st = { key: key, t: t, m: moments(t), counts: new Array(t.prizes.length).fill(0), n: 0, sum: 0, means: [], last: null, log: [] };
    }
    fresh(K0);

    function one() {
      var u = Math.random(), acc = 0, t = st.t;
      var pick = function (i) { return { i: i, prize: t.prizes[i], x: t.prizes[i] - PRICE }; };
      for (var i = 0; i < t.prizes.length; i++) { acc += t.probs[i]; if (u < acc) return pick(i); }
      return pick(t.prizes.length - 1);
    }
    function add(o) { st.counts[o.i] += 1; st.n += 1; st.sum += o.x; st.means.push(st.sum / st.n); }
    function commit(o) { o.no = st.n; st.last = o; st.log.unshift(o); if (st.log.length > 6) st.log.pop(); }
    function zl(x) { return (Math.round(x) === x ? String(x) : fmt(x, 2)) + " zł"; }

    function drawStage(o, u) {
      var g = api.stage, t = st.t;
      g.textContent = "";
      lcStory.town(svg("g", {transform: "scale(.38 .68)"}, g));
      lcStory.paint(g, `<path fill="#205161" d="M14 24H143V120H14Z"/>
        <path fill="#fff5d5" d="M6 35L19 10H136L150 35Z"/>
        <path fill="#ba4831" d="M6 35L19 10H36L28 35ZM52 35L57 10H77V35ZM102 35L99 10H117L126 35Z"/>
        <text x="78" y="52" text-anchor="middle" fill="#ffda91" font-size="13" font-weight="700">KIOSK</text>
        <path fill="#132f40" d="M25 57H132V99H25Z"/>
        ${[0,1,2,3].map(i=>'<g transform="translate('+(31+24*i)+' 69)"><path fill="#fff3cd" d="M0 0H20V30H0Z"/><path fill="'+(i%2?'#de7545':'#598da7')+'" d="M2 3H18V9H2ZM2 12H12V25H2Z"/></g>').join('')}
        <path fill="#dc995f" d="M9 99H147V106H9Z"/>`);
      lcStory.actor(g, 190, 121, 1.06, "student", true, 0, o && u === undefined ? (o.prize > PRICE ? "smile" : "reading") : "listening");
      // los
      var x0 = 252, y0 = 14;
      svg("rect", { x: x0, y: y0, width: 246, height: 104, rx: 8, class: "lc-sc-ticket" }, g);
      svg("text", { x: x0 + 14, y: y0 + 21, class: "lc-sc-ticket-h" }, g, t.name);
      svg("text", { x: x0 + 232, y: y0 + 21, "text-anchor": "end", class: "lc-sc-ticket-h" }, g, "cena " + zl(PRICE));
      var fx = x0 + 18, fy = y0 + 30, fw = 210, fh = 48;
      svg("rect", { x: fx, y: fy, width: fw, height: fh, rx: 4, class: "lc-sc-field" }, g);
      if (o) {
        svg("text", { x: fx + fw / 2, y: fy + 33, "text-anchor": "middle", class: "lc-sc-prize" + (o.prize > 0 ? " is-hit" : "") }, g,
          zl(o.prize));
      }
      var sc = o ? (u === undefined ? 1 : u) : 0;
      if (sc < 1) svg("rect", { x: fx + fw * sc, y: fy, width: fw * (1 - sc), height: fh, rx: 4, class: "lc-sc-silver" }, g);
      if (sc < 1 && !o) svg("text", { x: fx + fw / 2, y: fy + 30, "text-anchor": "middle", class: "lc-sc-silver-t" }, g, "zdrap tutaj");
      svg("text", { x: x0 + 123, y: y0 + 96, "text-anchor": "middle", class: "lc-sc-sub" }, g, t.foot);
      if (!o) {
        svg("text", { x: RX, y: RY, "text-anchor": "middle", class: "lc-sc-read is-plain" }, g, "Los czeka na zdrapanie");
      } else if (u !== undefined && u < 1) {
        svg("text", { x: RX, y: RY, "text-anchor": "middle", class: "lc-sc-read is-plain" }, g, "los nr " + (st.n + 1) + "…");
      } else {
        svg("text", { x: RX, y: RY, "text-anchor": "middle", class: "lc-sc-read" }, g, "X = " + zl(o.x));
      }
    }

    function drawLog() {
      var g = api.low, y0 = 206;
      if (!st.log.length) { emptyNote(g, y0 + 60, "Kup los i zdrap go."); return; }
      st.log.forEach(function (o, ri) {
        var q = svg("g", { opacity: 1 - ri * 0.13 }, g), y = y0 + ri * 28;
        svg("text", { x: 180, y: y, class: "lc-sc-log" }, q, "los " + o.no);
        svg("text", { x: 300, y: y, class: "lc-sc-log" }, q, "→");
        svg("text", { x: 330, y: y, class: "lc-sc-log is-x" + (o.x > 0 ? " is-hit" : "") }, q,
          "X = " + zl(o.prize) + " - " + zl(PRICE) + " = " + zl(o.x));
      });
    }

    function drawLow() {
      var g = api.low, rel = api.step() >= 3, t = st.t, nb = t.prizes.length, n = st.n, m = st.m;
      // lewy: wygrane
      var vals = st.counts.map(function (c) { return rel ? (n ? c / n : 0) : c; });
      var top = Math.max.apply(null, vals);
      if (rel) top = Math.max(top, Math.max.apply(null, t.probs));
      var ax = rel ? niceAxis(Math.max(top * 1.08, 0.1), 4) : niceAxis(Math.max(top * 1.12, 5), 4);
      var y = yGrid(g, BL, BR, PT, PB, ax), slot = (BR - BL) / nb, bw = Math.min(46, slot * 0.6);
      vals.forEach(function (v, i) {
        var cx = BL + slot * (i + 0.5);
        if (v > 0) svg("rect", { x: cx - bw / 2, y: y(v), width: bw, height: PB - y(v), class: "lc-sc-bar" + (t.prizes[i] > PRICE ? " is-hit" : "") }, g);
        if (!rel && v > 0) svg("text", { x: cx, y: y(v) - 5, "text-anchor": "middle", class: "lc-sc-val" }, g, String(v));
        if (rel) svg("circle", { cx: cx, cy: y(t.probs[i]), r: 5.5, class: "lc-sc-theory" }, g);
        svg("text", { x: cx, y: PB + 18, "text-anchor": "middle", class: "lc-sc-tick is-x" }, g, zl(t.prizes[i] - PRICE));
      });
      svg("text", { x: (BL + BR) / 2, y: PB + 40, "text-anchor": "middle", class: "lc-sc-axtitle" }, g, "X, bilans losu (wygrana - cena)");
      yTitle(g, 16, PT, PB, rel ? "częstość względna" : "liczba losów");

      // prawy: bieżąca średnia bilansu; oś obejmuje wartości ujemne
      var means = st.means, k0 = Math.min(10, Math.max(0, n - 1));
      var lo = Math.min(-PRICE - 1, m.e * 1.5), hi = Math.max(PRICE, m.e + 1);
      for (var j = k0; j < n; j++) { if (means[j] > hi) hi = means[j]; if (means[j] < lo) lo = means[j]; }
      var ax2 = niceAxis((hi - lo) * 1.05, 4);
      lo = ax2.step * Math.floor(lo / ax2.step - 1e-9); hi = ax2.step * Math.ceil(hi / ax2.step + 1e-9);
      var y2 = function (v) { return PB - (PB - PT) * (Math.max(lo, Math.min(hi, v)) - lo) / (hi - lo); };
      for (var tk = lo; tk <= hi + ax2.step * 1e-6; tk += ax2.step) {
        svg("line", { x1: RL, x2: RR, y1: y2(tk), y2: y2(tk), class: "lc-sc-grid" }, g);
        svg("text", { x: RL - 8, y: y2(tk) + 4, "text-anchor": "end", class: "lc-sc-tick" }, g, fmt(tk, decs(ax2.step)));
      }
      svg("line", { x1: RL, x2: RR, y1: PB, y2: PB, class: "lc-sc-axis" }, g);
      svg("line", { x1: RL, x2: RR, y1: y2(0), y2: y2(0), class: "lc-sc-price" }, g);
      var xr = function (i) { return RL + (RR - RL) * (n > 1 ? i / (n - 1) : 0); };
      if (n > 0) {
        var stepN = Math.max(1, Math.floor(n / 400)), pts = [];
        for (j = 0; j < n; j += stepN) pts.push(xr(j) + "," + Math.max(PT - 4, y2(means[j])));
        pts.push(xr(n - 1) + "," + Math.max(PT - 4, y2(means[n - 1])));
        svg("polyline", { points: pts.join(" "), class: "lc-sc-run", fill: "none" }, g);
        svg("circle", { cx: xr(n - 1), cy: Math.max(PT - 4, y2(means[n - 1])), r: 4, class: "lc-sc-run-dot" }, g);
      }
      if (rel) {
        svg("line", { x1: RL, x2: RR, y1: y2(m.e), y2: y2(m.e), class: "lc-sc-param" }, g);
      }
      svg("text", { x: RL, y: PB + 18, "text-anchor": "middle", class: "lc-sc-tick" }, g, "1");
      svg("text", { x: RR, y: PB + 18, "text-anchor": "middle", class: "lc-sc-tick" }, g, String(Math.max(1, n)));
      svg("text", { x: (RL + RR) / 2, y: PB + 40, "text-anchor": "middle", class: "lc-sc-axtitle" }, g, "liczba kupionych losów");
      svg("text", { x: RR, y: PT - 12, "text-anchor": "end", class: "lc-sc-n" }, g,
        "średni bilans: " + (n ? fmt(st.sum / n, 2) + " zł" : "—") + " · losów: " + n);
      if (rel) {
        // kółka na lewym wykresie to P(X = x), linia przerywana na prawym to E(X):
        // małe wzorce przy odczycie zamiast podpisów na wykresach
        readout(g, PB + 72, [
          { mark: function (x, yy) { svg("circle", { cx: x + 11, cy: yy, r: 5.5, class: "lc-sc-theory" }, g); }, text: "P(X = x)" },
          { mark: markDash(g), text: "E(X) = " + fmt(m.e, 2) + " zł" },
          { text: "Var(X) = " + fmt(m.sd * m.sd, 2) + " zł²" }
        ]);
      }
    }

    function render() {
      api.low.textContent = "";
      drawStage(st.last);
      if (api.step() >= 2) drawLow(); else drawLog();
    }

    return {
      render: render,
      reset: function () { fresh(K0); render(); },
      opt: function (name, v) { if (name === "ticket" && TK[v]) { fresh(v); render(); } },
      go: function (done) {
        var o = one();
        tween(900, function (u) { drawStage(o, u); }, function () {
          var land = function () { add(o); commit(o); render(); done(); };
          if (api.step() >= 2) {
            o.no = st.n + 1; drawStage(o);
            var slot = (BR - BL) / st.t.prizes.length;
            fly(api, RX, RY + 6, BL + slot * (o.i + 0.5), PB - 10, 380, land);
          } else land();
        });
      },
      many: function (m, done) {
        var o;
        for (var i = 0; i < m; i++) { o = one(); add(o); }
        commit(o); render(); done();
      }
    };
  };

  // =========================================================================
  // TRAIL: góra z 5 szlakami; para (jeden na szczycie, drugi na dole) wybiera
  // szlaki losowo i spotyka się, gdy wybierze ten sam. Krok 1: dwóch kolegów,
  // od kroku 2: zawody par, X = liczba par, które się spotkały („Spotkanie na szlaku”, zaakceptowana 2026-10-29)
  // =========================================================================
  KINDS.trail = function (cfg, api) {
    var NT = cfg.trails || 5, NP = cfg.pairs || 6, MOUNT = cfg.mountain || "Ślęża";
    var MARK = cfg.marks || ["czerwony", "niebieski", "zielony", "żółty", "czarny"];
    var MARKC = { "czerwony": "#c8312b", "niebieski": "#2e6fb7", "zielony": "#2f8f4e", "żółty": "#e3b505", "czarny": "#222" };
    var SHIRT = ["var(--upwr-cat-niebo)", "var(--upwr-cat-terakota)", "var(--upwr-cat-szalwia)",
                 "var(--upwr-cat-wrzos)", "var(--upwr-cat-bursztyn)", "var(--upwr-cat-indygo)"];
    // Wszystkie szlaki zaczynają się na parkingu (PX, BY) i kończą na szczycie (PX, PY).
    var PX = 320, PY = 44, BY = 186, SPREAD = 140;
    var BL = 120, BR = 520, PT = 236, PB = 372;
    var MEDAL = cfg.medal || 3, P = 1 / NT;
    var st;
    var showP = false;
    function fresh() { st = { log: [], clog: [], trip: null, comp: null, counts: new Array(NP + 1).fill(0), n: 0, medals: 0 }; }
    fresh();

    function rnd() { return Math.floor(Math.random() * NT); }
    function compete() {
      var c = [];
      for (var k = 0; k < NP; k++) { var a = rnd(), b = rnd(); c.push({ a: a, b: b, meet: a === b }); }
      c.x = c.filter(function (q) { return q.meet; }).length;
      return c;
    }
    function add(c) { st.counts[c.x] += 1; st.n += 1; if (c.x >= MEDAL) st.medals += 1; }
    // Log ostatnich zawodów (krok 2), najnowsze na górze.
    function commit(c) { c.no = st.n; st.clog.unshift(c); if (st.clog.length > 6) st.clog.pop(); }
    function binom(k) {
      var c = 1;
      for (var j = 0; j < k; j++) c = c * (NP - j) / (j + 1);
      return c * Math.pow(P, k) * Math.pow(1 - P, NP - k);
    }

    // Punkt na szlaku: s = 0 u podnóża, s = 1 na szczycie.
    function pt(t, s, off) {
      var cx = PX + (t - (NT - 1) / 2) * SPREAD, cy = 115;
      var u = s;
      var x = u * u * PX + 2 * u * (1 - u) * cx + (1 - u) * (1 - u) * PX;
      var y = u * u * PY + 2 * u * (1 - u) * cy + (1 - u) * (1 - u) * BY;
      return [x + (off || 0), y];
    }
    function walker(g, x, y, color, size, dir, phase) {
      var h = svg("g", { transform: "translate(" + x + " " + y + ") scale(" + dir * size + " " + size + ")",
        stroke: "#203749", "stroke-width": 1.6, "stroke-linecap": "round", "stroke-linejoin": "round" }, g);
      function shape(d, fill, width) {
        svg("path", { d: d, fill: fill || "none", "stroke-width": width || 1.6 }, h);
      }
      var stride = 4 + 3 * Math.cos(phase * 12 * Math.PI);
      shape("M-2 -15L-3 -8L-" + stride + " -2h3M1 -15L6 -10L" + stride + " -2h3", null, 4);
      shape("M-6 -29Q-14 -33 -14 -26L-15 -17Q-14 -14 -7 -16Z", "#d49042");
      shape("M-6 -13L-5 -27Q0 -32 6 -26L5 -13Z", color);
      shape("M-5 -27L0 -16M11 -23L14 0");
      shape("M2 -25L5 -19L11 -22", null, 5);
      svg("path", { d: "M2 -25L5 -19L11 -22", stroke: color, "stroke-width": 2.5 }, h);
      svg("circle", { cx: 11, cy: -22, r: 2, fill: "#ffd1a0" }, h);
      shape("M-4 -37H8L9 -31L6 -28H0L-4 -32Z", "#ffd1a0");
      shape("M-4 -32Q-9 -42 1 -42Q7 -42 8 -37H12L10 -36H0L-1 -32Z", color);
      shape("M5 -34v.4", null, 2);
    }

    function drawMountain(g, used) {
      function land(d, fill) { svg("path", { d: d, fill: fill }, g); }
      land("M0 0H640V196H0Z", "#c5e1e4");
      svg("circle", { cx: 534, cy: 42, r: 25, fill: "#ffda8b" }, g);
      land("M17 37Q28 24 48 27Q68 3 91 28Q110 23 125 37ZM421 50Q437 34 449 39Q464 18 485 41Q503 37 516 50Z", "#fff9e6");
      land("M0 82Q51 46 122 82L206 63L340 110L466 71Q511 55 547 78Q600 46 640 71V201H0Z", "#86adb2");
      land("M0 110L58 87L112 100L150 83L293 119L491 92L574 108L640 73V201H0Z", "#558688");
      // Wieża i kościół na zalesionym grzbiecie Ślęży.
      land("M248 65V38H270V24L277 12L284 24V55Z", "#fff0cd");
      land("M242 41L251 32H269L277 9L287 27H268V41ZM274 31H279V39H274Z", "#914937");
      svg("path", { d: "M292 50L297 4L302 50M293 37L300 28L295 21L299 14M291 18H303M290 26H304", fill: "none", stroke: "#385567", "stroke-width": 1.6 }, g);
      land("M0 176Q75 150 130 102Q194 54 255 47Q320 30 380 48Q455 61 512 113Q569 155 640 166V207H0Z", "#608e71");
      land("M39 184Q140 147 185 103Q254 39 320 44Q438 59 474 110Q525 155 613 194V208H39Z", "#a3b984");
      land("M90 186Q189 153 212 115Q256 55 320 44Q287 74 300 110Q303 149 240 193Z", "#bed096");
      land("M320 44Q394 70 398 110Q410 161 548 190L320 195Q374 157 355 122Z", "#8cad7e");
      land("M0 172Q111 194 210 180T427 180T640 164V211H0Z", "#86a873");
      [0,1].forEach(function (side) {
        var forest = svg("g", { transform: side ? "translate(640 0) scale(-1 1)" : "translate(0 0)" }, g);
        for (var i = 0; i < 21; i++) {
          var x = 8 + i * 8, y = 201 - (i * 13 % 34), size = (1.3 - i / 24) * (1 + (i % 3) * .24);
          svg("path", { transform: "translate(" + x + " " + y + ") scale(" + size + ")",
            d: "M-2 0V-6H-12L-6 -16H-10L-5 -25H-8L0 -42L8 -25H5L10 -16H6L12 -6H2V0Z",
            fill: ["#234f50","#386b60","#457b68"][i % 3] }, forest);
        }
      });
      land("M232 208L283 182H357L408 208Z", "#c4b598");
      svg("text", { x: PX + 22, y: PY - 14, style: "fill:#203749", class: "lc-sc-trail-peak" }, g, MOUNT);
      for (var t = 0; t < NT; t++) {
        var d = [];
        for (var s = 0; s <= 1.0001; s += 0.05) d.push(pt(t, s).join(","));
        svg("polyline", { points: d.join(" "), fill: "none", stroke: "#fff2cc", "stroke-width": 6 }, g);
        svg("polyline", { style: "stroke:" + (used && used[t] ? MARKC[MARK[t]] : "#4b5148") + ";opacity:1;stroke-width:" + (used && used[t] ? 3.5 : 1.6), points: d.join(" "), fill: "none", class: "lc-sc-trail" + (used && used[t] ? " is-used" : "") }, g);
      }
      for (var t = 0; t < NT; t++) {
        sign(g, pt(t, 0.34)[0], pt(t, 0.34)[1], t);
      }
      // parking: znak „P” pod punktem startu
      svg("rect", { x: PX - 9, y: BY + 6, width: 18, height: 18, rx: 3, class: "lc-sc-trail-park" }, g);
      svg("text", { x: PX, y: BY + 20, "text-anchor": "middle", class: "lc-sc-trail-park-t" }, g, "P");
    }
    // znak szlaku PTTK: biały–kolor–biały
    function sign(g, x, y, t) {
      svg("rect", { x: x - 9, y: y - 6, width: 18, height: 12, class: "lc-sc-trail-sign" }, g);
      svg("rect", { x: x - 9, y: y - 2, width: 18, height: 4, fill: MARKC[MARK[t]] || "#555" }, g);
    }

    // walkers: [{t, down, color, off}]; u = postęp marszu 0..1; para spotyka się w połowie drogi.
    var backdrop, actors, lastRoutes;
    function drawStage(pairs, u) {
      var g = svg("g", {}, api.stage);
      var used = {};
      if (pairs) pairs.forEach(function (q) { used[q.a] = true; used[q.b] = true; });
      var routes = Object.keys(used).join(",");
      if (!backdrop || backdrop.parentNode !== api.stage || routes !== lastRoutes) {
        if (backdrop) backdrop.remove();
        backdrop = svg("g", {}, api.stage);
        drawMountain(backdrop, used);
        lastRoutes = routes;
      }
      if (actors) actors.remove();
      actors = api.stage.appendChild(g);
      if (!pairs) {
        if (api.step() === 1) { walker(g, PX, PY, "#c94d32", 1, 1, 0); walker(g, PX, BY, "#2378aa", 1, -1, 0); }
        return;
      }
      var one = pairs.length === 1;
      pairs.forEach(function (q, k) {
        var col = one ? "var(--upwr-ink-soft)" : SHIRT[k % SHIRT.length];
        var off = one ? 0 : (k - (pairs.length - 1) / 2) * (7 + 10 * Math.pow(2 * (q.meet ? Math.min(u, 0.5) : u) - 1, 4));
        var v = q.meet ? Math.min(u, 0.5) : u;
        var A = pt(q.a, 1 - v, off), B = pt(q.b, v, off);
        var separation = q.meet ? Math.max(0, (v - .38) / .12) * (one ? 12 : 6) : 0;
        walker(g, A[0] - separation, A[1], one ? "#c94d32" : col, one ? 1 : .53, 1, v);
        walker(g, B[0] + separation, B[1], one ? "#2378aa" : col, one ? 1 : .53, -1, v);
        if (q.meet && u >= 0.5) svg("circle", { cx: A[0], cy: A[1] - (one ? 20 : 10), r: one ? 33 : 18, class: "lc-sc-trail-meet" }, g);
      });
    }

    function drawLog() {
      var g = api.low, y0 = 240;
      if (!st.log.length) { emptyNote(g, y0 + 50, "Koledzy czekają: jeden na szczycie, drugi na dole."); return; }
      st.log.forEach(function (o, ri) {
        var q = svg("g", { opacity: 1 - ri * 0.15 }, g), y = y0 + ri * 28;
        svg("text", { x: 110, y: y, class: "lc-sc-log" }, q, "wycieczka " + o.no);
        svg("text", { x: 250, y: y, class: "lc-sc-log" }, q, "↓ " + MARK[o.a] + "   ↑ " + MARK[o.b]);
        svg("text", { x: 470, y: y, class: "lc-sc-log is-x" + (o.meet ? " is-hit" : "") }, q, o.meet ? "spotkali się" : "minęli się");
      });
    }

    // Wszystkie pary szlaków: wiersz = szlak kolegi ze szczytu, kolumna = szlak kolegi z dołu.
    function drawGrid() {
      var g = api.low, C = 26, x0 = 170, y0 = 252;
      svg("text", { x: x0 + NT * C / 2, y: y0 - 26, "text-anchor": "middle", class: "lc-sc-axtitle" }, g, "↑ kolega z dołu");
      yTitle(g, x0 - 40, y0, y0 + NT * C, "↓ kolega ze szczytu");
      for (var r = 0; r < NT; r++) {
        sign(g, x0 - 16, y0 + r * C + C / 2, r);
        sign(g, x0 + r * C + C / 2, y0 - 12, r);
        for (var c = 0; c < NT; c++) {
          svg("rect", { x: x0 + c * C + 1, y: y0 + r * C + 1, width: C - 2, height: C - 2,
            class: "lc-sc-trail-cell" + (r === c ? " is-hit" : "") }, g);
        }
      }
      var o = st.trip;
      if (o) svg("rect", { x: x0 + o.b * C - 1, y: y0 + o.a * C - 1, width: C + 2, height: C + 2, class: "lc-sc-trail-cellnow" }, g);
      svg("text", { x: 470, y: y0 + 54, "text-anchor": "middle", class: "lc-sc-read" }, g, "p = 5/25 = 1/5 = 0.2");
      svg("text", { x: 470, y: y0 + 82, "text-anchor": "middle", class: "lc-sc-sub" }, g, "25 równie możliwych par szlaków, 5 spotkań");
    }

    // Rząd koszulek z wynikiem ostatnich zawodów, duże X i obok X z poprzednich zawodów (zanikające).
    function drawPairs() {
      var g = api.low, y = 262, c = st.clog[0];
      if (!c) { emptyNote(g, y + 30, "Sześć par w koszulkach czeka na start."); return; }
      c.forEach(function (q, k) {
        var x = 130 + k * 76;
        svg("circle", { cx: x, cy: y, r: 16, fill: SHIRT[k % SHIRT.length], class: "lc-sc-trail-shirt" }, g);
        svg("text", { x: x, y: y + 42, "text-anchor": "middle", class: "lc-sc-trail-res" + (q.meet ? " is-hit" : "") }, g,
          q.meet ? "✓" : "–");
      });
      svg("text", { x: W / 2, y: y + 92, "text-anchor": "end", class: "lc-sc-read" }, g, "X = " + c.x);
      st.clog.slice(1).forEach(function (o, i) {
        svg("text", { x: W / 2 + 34 + i * 34, y: y + 92, "text-anchor": "middle", opacity: 0.7 - i * 0.12,
          class: "lc-sc-read is-plain" }, g, String(o.x));
      });
    }

    function drawHist() {
      var g = api.low, rel = api.step() >= 4, n = st.n;
      var vals = st.counts.map(function (c) { return rel ? (n ? c / n : 0) : c; });
      var top = Math.max.apply(null, vals);
      if (rel) for (var k = 0; k <= NP; k++) top = Math.max(top, binom(k));
      var ax = rel ? niceAxis(Math.max(top * 1.08, 0.1), 4) : niceAxis(Math.max(top * 1.12, 5), 4);
      var y = yGrid(g, BL, BR, PT, PB, ax), slot = (BR - BL) / (NP + 1), bw = Math.min(40, slot * 0.6);
      vals.forEach(function (v, k) {
        var cx = BL + slot * (k + 0.5);
        if (v > 0) svg("rect", { x: cx - bw / 2, y: y(v), width: bw, height: PB - y(v), class: "lc-sc-bar" + (k >= MEDAL ? " is-hit" : "") }, g);
        if (!rel && v > 0) svg("text", { x: cx, y: y(v) - 5, "text-anchor": "middle", class: "lc-sc-val" }, g, String(v));
        if (rel) svg("circle", { cx: cx, cy: y(binom(k)), r: 5.5, class: "lc-sc-theory" }, g);
        svg("text", { x: cx, y: PB + 18, "text-anchor": "middle", class: "lc-sc-tick is-x" }, g, String(k));
      });
      svg("text", { x: (BL + BR) / 2, y: PB + 38, "text-anchor": "middle", class: "lc-sc-axtitle" }, g, "X, liczba par, które się spotkały");
      yTitle(g, BL - 46, PT, PB, rel ? "częstość względna" : "liczba zawodów");
      svg("text", { x: BR, y: PT - 10, "text-anchor": "end", class: "lc-sc-n" }, g,
        "zawodów: " + n + " · z medalami: " + (n ? fmt(100 * st.medals / n, 1) + "%" : "—"));
      if (rel) {
        var pm = 0;
        for (k = MEDAL; k <= NP; k++) pm += binom(k);
        readout(g, PB + 64, [
          { mark: function (x, yy) { svg("circle", { cx: x + 11, cy: yy, r: 5.5, class: "lc-sc-theory" }, g); }, text: "P(X = k)" },
          { text: "P(X ≥ " + MEDAL + ") = " + fmt(pm, 3) }
        ]);
      }
    }

    function render(u) {
      api.low.textContent = "";
      var s = api.step();
      // przełącznik „Szansa spotkania” dotyczy tylko dwóch kolegów (krok 1)
      api.stepper.querySelectorAll("[data-sc-opt^='p:']").forEach(function (bt) {
        var grp = bt.closest(".lc-step-ctl"); if (grp) grp.hidden = s !== 1;
      });
      if (s === 1) { drawStage(st.trip ? [st.trip] : null, u === undefined ? 1 : u); if (showP) drawGrid(); else drawLog(); }
      else { drawStage(st.comp, u === undefined ? 1 : u); if (s === 2) drawPairs(); else drawHist(); }
    }

    return {
      render: function () { render(); },
      reset: function () { fresh(); showP = false; render(); },
      opt: function (name, v) { if (name === "p") { showP = v === "on"; render(); } },
      label: function () { return api.step() === 1 ? "Ruszają" : "Rozegraj zawody"; },
      go: function (done) {
        if (api.step() === 1) {
          var a = rnd(), b = rnd();
          st.trip = { a: a, b: b, meet: a === b };
          tween(1600, function (u) { drawStage([st.trip], u); }, function () {
            st.trip.no = st.log.length ? st.log[0].no + 1 : 1;
            st.log.unshift(st.trip); if (st.log.length > 6) st.log.pop();
            render(); done();
          });
          return;
        }
        st.comp = compete();
        var c = st.comp;
        tween(1800, function (u) { drawStage(c, u); }, function () {
          var land = function () { add(c); commit(c); render(); done(); };
          if (api.step() >= 3) {
            var slot = (BR - BL) / (NP + 1);
            fly(api, W / 2, BY - 40, BL + slot * (c.x + 0.5), PB - 10, 380, land);
          } else land();
        });
      },
      many: function (m, done) {
        var c;
        for (var i = 0; i < m; i++) { c = compete(); add(c); }
        commit(c); st.comp = c; render(); done();
      }
    };
  };

  // =========================================================================
  // LIFT: winda „1000 kg lub 13 osób”, 13 losowych osób o wadze N(80, 12), S = łączna waga
  // (suma rozkładów normalnych; wstęp do CTG).
  // =========================================================================
  KINDS.lift = function (cfg, api) {
    var N = cfg.n, MU = cfg.mu, SIG = cfg.sigma, LIM = cfg.limit;
    var MS = N * MU, SD = SIG * Math.sqrt(N);
    var LO = cfg.lo, HI = cfg.hi, BW = cfg.bin, NB = Math.round((HI - LO) / BW), TICK = cfg.tick;
    var PL = 74, PR = 616, PT = 214, PB = 350, RX = W / 2, RY = 152;
    var CL = 24, CR = W - 24, CT = 40, CB = 124;
    var st, yfun = null;

    function fresh() { st = { counts: new Array(NB).fill(0), k: 0, over: 0, last: null, log: [] }; }
    fresh();

    function rnorm() {
      var u = 1 - Math.random(), v = Math.random();
      return Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * v);
    }
    function one() {
      var w = [], s = 0;
      for (var i = 0; i < N; i++) { var x = Math.round(MU + SIG * rnorm()); w.push(x); s += x; }
      return { w: w, sum: s };
    }
    // przedziały (a, a + BW]: słupek od 1000 kg zawiera tylko S > 1000, jak licznik przeciążeń
    function binOf(s) { return Math.max(0, Math.min(NB - 1, Math.ceil((s - LO) / BW) - 1)); }
    function px(x) { return PL + (PR - PL) * (x - LO) / (HI - LO); }
    function pOver() {
      // P(S > LIM) z rozkładu normalnego (przybliżenie erf, błąd < 1.5e-7)
      var z = (LIM - MS) / (SD * Math.SQRT2), t = 1 / (1 + 0.3275911 * Math.abs(z));
      var e = 1 - (((((1.061405429 * t - 1.453152027) * t) + 1.421413741) * t - 0.284496736) * t + 0.254829592) * t * Math.exp(-z * z);
      var erf = z >= 0 ? e : -e;
      return 0.5 * (1 - erf);
    }
    function add(o) {
      st.k += 1; st.counts[binOf(o.sum)] += 1;
      if (o.sum > LIM) st.over += 1;
    }
    function commit(o) {
      o.no = st.k; st.last = o;
      st.log.unshift(o); if (st.log.length > 5) st.log.pop();
    }

    function drawStage(o, shown) {
      var g = api.stage;
      g.textContent = "";
      svg("rect", { x: W / 2 - 112, y: 4, width: 224, height: 26, rx: 4, class: "lc-sc-plate" }, g);
      svg("text", { x: W / 2, y: 22, "text-anchor": "middle", class: "lc-sc-plate-t" }, g,
        "UDŹWIG " + LIM + " kg · " + N + " OSÓB");
      lcStory.paint(g, '<path fill="#83a9b5" d="M5 0H195V33H445V0H635V126H5Z"/><path fill="#27475a" d="M21 36H619V123H21Z"/><path fill="#fff6d8" d="M39 14H172V22H39ZM466 14H599V22H466Z"/>');
      svg("rect", { x: CL, y: CT, width: CR - CL, height: CB - CT, rx: 3, class: "lc-sc-cabin" }, g);
      svg("line", { x1: CL, x2: CR, y1: CB, y2: CB, class: "lc-sc-cabin-floor" }, g);
      var dx = (CR - CL - 20) / N, s = 0;
      for (var i = 0; i < N; i++) {
        var cx = CL + 10 + dx * (i + 0.5), known = o && i < shown;
        if (known) {
          var f = Math.max(0.7, Math.min(1.35, o.w[i] / MU));
          var q = svg("g", { transform: "translate(" + cx + " 0) scale(" + f + " 1)" }, g);
          lcStory.actor(q, 0, 122, .55, ["friend", "student", "phone"][i % 3], i > N / 2);
          svg("text", { x: cx, y: 60, "text-anchor": "middle", class: "lc-sc-ans is-small" }, g, String(o.w[i]));
          s += o.w[i];
        }
      }
      if (o && shown > 0) {
        svg("text", { x: RX, y: RY, "text-anchor": "middle", class: "lc-sc-read" + (s > LIM ? "" : " is-plain") }, g,
          "S = " + s + " kg" + (s > LIM ? " > " + LIM : ""));
      }
    }

    function drawLog() {
      var g = api.low, y0 = 206;
      st.log.forEach(function (o, ri) {
        var q = svg("g", { opacity: 1 - ri * 0.15 }, g), y = y0 + ri * 28, hit = o.sum > LIM;
        svg("text", { x: 190, y: y, class: "lc-sc-log" }, q, "kurs " + o.no);
        svg("text", { x: 400, y: y, "text-anchor": "end", class: "lc-sc-log" + (hit ? " is-hit" : " is-x") }, q, "S = " + o.sum + " kg");
      });
      if (st.k) readout(g, y0 + 5 * 28 + 8, [{ text: "przeciążonych: " + st.over + " z " + st.k }]);
    }

    function drawHist() {
      var g = api.low, rel = api.step() >= 3, tot = st.k;
      var vals = st.counts.map(function (c) { return rel ? (tot ? c / (tot * BW) : 0) : c; });
      var top = Math.max.apply(null, vals);
      if (rel) top = Math.max(top, normPdf(MS, MS, SD));
      var ax = rel ? niceAxis(top * 1.08, 4) : niceAxis(Math.max(top * 1.12, 5), 4);
      var y = yfun = yGrid(g, PL, PR, PT, PB, ax), i, x;
      var bw = (PR - PL) * BW / (HI - LO);
      vals.forEach(function (v, j) {
        var x0 = LO + j * BW;
        if (v > 0) svg("rect", { x: px(x0) + 0.5, y: y(v), width: bw - 1, height: PB - y(v),
          class: "lc-sc-bar" + (x0 >= LIM ? " is-hit" : "") }, g);
      });
      svg("line", { x1: px(LIM), x2: px(LIM), y1: PT - 4, y2: PB, class: "lc-sc-limit" }, g);
      if (rel) {
        var pts = [];
        for (i = 0; i <= 300; i++) { x = LO + (HI - LO) * i / 300; pts.push(px(x) + "," + y(normPdf(x, MS, SD))); }
        svg("polyline", { points: pts.join(" "), class: "lc-sc-curve", fill: "none" }, g);
        svg("line", { x1: px(MS), x2: px(MS), y1: PT, y2: PB, class: "lc-sc-param" }, g);
      }
      for (x = Math.ceil(LO / TICK) * TICK; x <= HI; x += TICK) {
        svg("line", { x1: px(x), x2: px(x), y1: PB, y2: PB + 5, class: "lc-sc-axis" }, g);
        svg("text", { x: px(x), y: PB + 19, "text-anchor": "middle", class: "lc-sc-tick" }, g, String(x));
      }
      svg("text", { x: (PL + PR) / 2, y: PB + 38, "text-anchor": "middle", class: "lc-sc-axtitle" }, g,
        "S, łączna waga " + N + " osób (kg)");
      yTitle(g, 16, PT, PB, rel ? "skala gęstości" : "liczba kursów");
      var share = tot ? fmt(st.over / tot, 3) : "—";
      if (rel) {
        readout(g, PB + 62, [
          { mark: markDash(g), text: "E(S) = " + MS + " kg" },
          { text: "P(S > " + LIM + ") = " + fmt(pOver(), 3) },
          { text: "w symulacji: " + share }
        ]);
      } else {
        readout(g, PB + 62, [
          { text: "przeciążonych: " + st.over + " z " + tot + (tot ? " (" + fmt(100 * st.over / tot, 1) + "%)" : "") }
        ]);
      }
    }

    function render() {
      api.low.textContent = "";
      drawStage(st.last, st.last ? N : 0);
      if (!st.last) emptyNote(api.stage, 92, "Kabina czeka na pasażerów");
      if (api.step() >= 2) drawHist(); else drawLog();
    }

    return {
      render: render,
      reset: function () { fresh(); render(); },
      opt: function () {},
      go: function (done) {
        var o = one();
        tween(1400, function (uu) { drawStage(o, Math.min(N, Math.floor((N + 1) * uu))); }, function () {
          var j = binOf(o.sum);
          var land = function () { add(o); commit(o); render(); done(); };
          if (api.step() >= 2 && yfun) {
            drawStage(o, N);
            var h = api.step() >= 3 ? (st.counts[j] + 1) / ((st.k + 1) * BW) : st.counts[j] + 1;
            fly(api, RX, RY + 6, px(LO + (j + 0.5) * BW), Math.max(PT, yfun(h)) - 8, 420, land);
          } else land();
        });
      },
      many: function (m, done) {
        var o;
        for (var i = 0; i < m; i++) { o = one(); add(o); }
        commit(o); render(); done();
      }
    };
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
    if (!KINDS[cfg.kind]) return;
    var s = svg("svg", { class: "lc-sc-svg", role: "img", viewBox: "0 0 " + W + " " + (cfg.height || 420),
      "aria-label": cfg.aria || "Scena doświadczenia i wykres wyników" }, root);
    var api = {
      stage: svg("g", {}, s), low: svg("g", {}, s), fly: svg("g", {}, s), stepper: stepper,
      step: function () { return Number(stepper.getAttribute("data-lc-step")) || 1; }
    };
    var scene = KINDS[cfg.kind](cfg, api), busy = false;
    var labelBtn = stepper.querySelector("[data-sc-act='go']");
    var labels = labelBtn && labelBtn.getAttribute("data-labels")
      ? JSON.parse(labelBtn.getAttribute("data-labels")) : null;
    // stan początkowy przełączników: reset wraca do niego
    var opts0 = [];
    stepper.querySelectorAll("[data-sc-opt]").forEach(function (b) { opts0.push([b, b.getAttribute("aria-pressed")]); });

    function refresh() {
      scene.render();
      stepper.querySelectorAll("[data-sc-act], [data-sc-opt]").forEach(function (b) { b.disabled = busy; });
      if (labels && labelBtn) {
        var span = labelBtn.querySelector("span");
        if (span) span.textContent = (scene.label && scene.label()) || labels[Math.min(labels.length, api.step()) - 1];
      }
    }
    refresh();

    stepper.addEventListener("click", function (e) {
      var o = e.target.closest("[data-sc-opt]");
      if (o && stepper.contains(o)) {
        if (busy) return;
        var kv = o.getAttribute("data-sc-opt").split(":");
        o.parentNode.querySelectorAll("[data-sc-opt]").forEach(function (b) {
          b.setAttribute("aria-pressed", b === o ? "true" : "false");
        });
        scene.opt(kv[0], kv[1]);
        refresh();
        return;
      }
      var b = e.target.closest("[data-sc-act]");
      if (b && stepper.contains(b)) {
        if (busy) return;
        var a = b.getAttribute("data-sc-act");
        busy = true; refresh();
        var fin = function () { busy = false; refresh(); };
        if (a === "go") scene.go(fin); else scene.many(Number(a.replace("m", "")), fin);
        return;
      }
      if (e.target.closest('[data-lc-nav="reset"]')) {
        setTimeout(function () {
          opts0.forEach(function (p) { p[0].setAttribute("aria-pressed", p[1]); });
          scene.reset(); refresh();
        }, 0);
      }
    });

    new MutationObserver(function () { if (!busy) refresh(); })
      .observe(stepper, { attributes: true, attributeFilter: ["data-lc-step"] });
  }

  function scan() { document.querySelectorAll(".lc-sc:not([data-ready])").forEach(init); }
  document.addEventListener("DOMContentLoaded", scan);
  new MutationObserver(scan).observe(document.documentElement, { childList: true, subtree: true });
  scan();
})();
