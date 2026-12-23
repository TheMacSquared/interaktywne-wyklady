// Sceny wykładu 06: konkretne doświadczenie → werdykt testu → odsetek fałszywych alarmów.
// Kontener: .lc-sc[data-config] wewnątrz widgetu krokowego (.lc-stepper).
// config.kind (PROTOTYPY 6B–6E, 2026-11-09; 6A odrzucony):
//   "welch"   6D brygadzista mierzy dwie zmiany o tej samej średniej i różnym rozrzucie;
//             te same dane idą do testu Studenta i Welcha (dwie lampki, dwa liczniki)
//   "plots"   6E dwa nawozy na poletkach; rośliny jako obserwacje a średnie poletek
//   "qq"      6B kolejka 20 osób → idealna kolejka → wykres Q-Q (kadry)
//   "sw"      6C Shapiro-Wilk na tym samym rozkładzie przy n = 20 i n = 2000
// Numer kroku czyta z data-lc-step korzenia widgetu. Sterowanie:
//   [data-sc-act]  go | m10 | m100 | m1000 (przycisk go zmienia podpis wg kroku: data-labels)
//   [data-sc-opt]  "nazwa:wartość" (przełączniki opcji, np. test:welch)
// Rysuje SVG; serwer R nie bierze udziału (tekst kroków renderuje R).
// Silnik (init, tween, svg) skopiowany ze sceny wykładu 00.
(function () {
  var NS = "http://www.w3.org/2000/svg";
  var W = 640, H = 470;
  var REDUCE = typeof window !== "undefined" && window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  function svg(name, attrs, parent, text) {
    var e = document.createElementNS(NS, name);
    Object.keys(attrs || {}).forEach(function (k) { e.setAttribute(k, attrs[k]); });
    if (text !== undefined) e.textContent = text;
    if (parent) parent.appendChild(e);
    return e;
  }
  function fmt(x, d) { return x.toFixed(d); }
  function ease(u) { return u * u * (3 - 2 * u); }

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

  // --- rozkład t: regularyzowana niekompletna funkcja beta -------------------
  // lgamma: przybliżenie Lanczosa (g = 7, 9 współczynników), błąd względny < 1e-14.
  var LZ = [0.99999999999980993, 676.5203681218851, -1259.1392167224028, 771.32342877765313,
    -176.61502916214059, 12.507343278686905, -0.13857109526572012,
    9.9843695780195716e-6, 1.5056327351493116e-7];
  function lgamma(x) {
    if (x < 0.5) return Math.log(Math.PI / Math.abs(Math.sin(Math.PI * x))) - lgamma(1 - x);
    x -= 1;
    var a = LZ[0], t = x + 7.5;
    for (var i = 1; i < 9; i++) a += LZ[i] / (x + i);
    return 0.5 * Math.log(2 * Math.PI) + (x + 0.5) * Math.log(t) - t + Math.log(a);
  }
  // ułamek łańcuchowy (algorytm Lentza) dla I_x(a, b)
  function betacf(a, b, x) {
    var TINY = 1e-300, EPS = 1e-15;
    var qab = a + b, qap = a + 1, qam = a - 1, c = 1, d = 1 - qab * x / qap;
    if (Math.abs(d) < TINY) d = TINY;
    d = 1 / d;
    var h = d;
    for (var m = 1; m <= 300; m++) {
      var m2 = 2 * m, aa = m * (b - m) * x / ((qam + m2) * (a + m2));
      d = 1 + aa * d; if (Math.abs(d) < TINY) d = TINY;
      c = 1 + aa / c; if (Math.abs(c) < TINY) c = TINY;
      d = 1 / d; h *= d * c;
      aa = -(a + m) * (qab + m) * x / ((a + m2) * (qap + m2));
      d = 1 + aa * d; if (Math.abs(d) < TINY) d = TINY;
      c = 1 + aa / c; if (Math.abs(c) < TINY) c = TINY;
      d = 1 / d;
      var del = d * c;
      h *= del;
      if (Math.abs(del - 1) < EPS) break;
    }
    return h;
  }
  function ibeta(x, a, b) {
    if (x <= 0) return 0;
    if (x >= 1) return 1;
    var bt = Math.exp(lgamma(a + b) - lgamma(a) - lgamma(b) + a * Math.log(x) + b * Math.log(1 - x));
    return x < (a + 1) / (a + b + 2) ? bt * betacf(a, b, x) / a : 1 - bt * betacf(b, a, 1 - x) / b;
  }
  // dystrybuanta rozkładu t (jak pt() w R) i dwustronna p-wartość
  function pt(t, df) {
    var tail = 0.5 * ibeta(df / (df + t * t), df / 2, 0.5);
    return t < 0 ? tail : 1 - tail;
  }
  function p2(t, df) { return ibeta(df / (df + t * t), df / 2, 0.5); }

  function rnorm() {
    var u = 0, v = 0;
    while (u === 0) u = Math.random();
    while (v === 0) v = Math.random();
    return Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * v);
  }
  function meanVar(x) {
    var n = x.length, m = 0, s = 0, i;
    for (i = 0; i < n; i++) m += x[i];
    m /= n;
    for (i = 0; i < n; i++) s += (x[i] - m) * (x[i] - m);
    return { n: n, m: m, v: s / (n - 1) };
  }
  // test t dla dwóch grup: wersja Studenta (wspólna wariancja) i Welcha
  function ttest(a, b, welch) {
    var A = meanVar(a), B = meanVar(b), se, df;
    if (welch) {
      var va = A.v / A.n, vb = B.v / B.n;
      se = Math.sqrt(va + vb);
      df = (va + vb) * (va + vb) / (va * va / (A.n - 1) + vb * vb / (B.n - 1));
    } else {
      var sp2 = ((A.n - 1) * A.v + (B.n - 1) * B.v) / (A.n + B.n - 2);
      se = Math.sqrt(sp2 * (1 / A.n + 1 / B.n));
      df = A.n + B.n - 2;
    }
    var t = (A.m - B.m) / se;
    return { t: t, df: df, p: p2(t, df), ma: A.m, mb: B.m };
  }

  var KINDS = {};

  function axisX(g, x0, x1, y, ticks) {
    svg("line", { x1: x0, x2: x1, y1: y, y2: y, class: "lc-sc-axis" }, g);
    ticks.forEach(function (t) {
      svg("line", { x1: t.x, x2: t.x, y1: y, y2: y + 5, class: "lc-sc-axis" }, g);
      svg("text", { x: t.x, y: y + 19, "text-anchor": t.anchor || "middle", class: "lc-sc-tick" }, g, t.label);
    });
  }

  // --- wspólne elementy scen z werdyktem ----------------------------------
  // Lampka werdyktu: state = null (zgaszona), true (alarm), false (spokój).
  function lampAt(g, x, y, state, label, verdict) {
    var on = state === true || state === false;
    if (label) svg("text", { x: x, y: y - 22, "text-anchor": "middle", class: "lc-sc-th-t",style:"fill:var(--upwr-ink)" }, g, label);
    if (on && state) svg("circle", { cx: x, cy: y, r: 20, class: "lc-sc-glow" }, g);
    svg("rect", { x: x - 5, y: y + 12, width: 10, height: 7, rx: 2, class: "lc-sc-lamp-base" }, g);
    svg("circle", { cx: x, cy: y, r: 12,
      class: !on ? "lc-sc-lamp" : state ? "lc-sc-lamp is-alarm" : "lc-sc-lamp is-ok" }, g);
    if (on && verdict) {
      svg("text", { x: x, y: y + 36, "text-anchor": "middle",
        class: "lc-sc-verdict is-sm " + (state ? "is-alarm" : "is-ok") }, g, state ? verdict[0] : verdict[1]);
    }
  }

  // Licznik alarmów jako pasek. o: x0, x1, y, label, N, alarms, max, ticks, alpha,
  // showAlpha (krok „Poziom α”: linia α i kolor zgodności), dim (licznik nieaktywny).
  function gaugeRow(g, o) {
    var rate = o.N ? o.alarms / o.N : 0, cls = "lc-sc-n";
    if (o.showAlpha && o.N >= 300) {
      var tol = Math.max(0.01, 3 * Math.sqrt(o.alpha * (1 - o.alpha) / o.N));
      cls += Math.abs(rate - o.alpha) > tol ? " is-hit" : " is-good";
    }
    var gg = svg("g", { class: o.dim ? "lc-sc-dim" : "" }, g);
    svg("text", { x: o.x0, y: o.y - 8, class: cls }, gg,
      o.label + " · " + (o.unit || "pomiarów") + ": " + o.N + " · alarmów: " + (o.N ? fmt(100 * rate, 1) + "%" : "—"));
    var gx = function (r) { return o.x0 + (o.x1 - o.x0) * Math.min(r, o.max) / o.max; };
    svg("rect", { x: o.x0, y: o.y, width: o.x1 - o.x0, height: 12, rx: 3, class: "lc-sc-track" }, gg);
    if (o.N) svg("rect", { x: o.x0, y: o.y, width: Math.max(2, gx(rate) - o.x0), height: 12, rx: 3, class: "lc-sc-gauge" }, gg);
    (o.ticks || []).forEach(function (t, i, a) {
      svg("text", { x: gx(t), y: o.y + 26, "text-anchor": i === 0 ? "start" : i === a.length - 1 ? "end" : "middle",
        class: "lc-sc-tick" }, gg, fmt(100 * t, 0) + "%" + (i === a.length - 1 ? "+" : ""));
    });
    if (o.showAlpha) {
      var ax = gx(o.alpha);
      svg("line", { x1: ax, x2: ax, y1: o.y - 4, y2: o.y + 16, class: "lc-sc-param" }, gg);
    }
  }

  function personAt(g, x, y, sign) {
    svg("rect", { x: 14, y: 12, width: 150, height: 24, rx: 4, class: "lc-sc-sign" }, g);
    svg("text", { x: 89, y: 29, "text-anchor": "middle", class: "lc-sc-sign-t is-small" }, g, sign);
    svg("rect", { x: x - 13, y: y - 44, width: 26, height: 7, rx: 3, class: "lc-sc-helmet" }, g);
    svg("circle", { cx: x, cy: y - 30, r: 11, class: "lc-sc-person" }, g);
    svg("rect", { x: x - 15, y: y - 16, width: 30, height: 42, rx: 11, class: "lc-sc-person" }, g);
    svg("rect", { x: x - 11, y: y + 24, width: 9, height: 22, rx: 3, class: "lc-sc-person" }, g);
    svg("rect", { x: x + 2, y: y + 24, width: 9, height: 22, rx: 3, class: "lc-sc-person" }, g);
    svg("rect", { x: x + 12, y: y - 8, width: 20, height: 26, rx: 2, class: "lc-sc-clip" }, g);
    svg("line", { x1: x + 16, x2: x + 28, y1: y, y2: y, class: "lc-sc-axis" }, g);
    svg("line", { x1: x + 16, x2: x + 28, y1: y + 6, y2: y + 6, class: "lc-sc-axis" }, g);
  }

  function pFmt(p) { return p < 0.001 ? "< 0.001" : fmt(p, 3); }
  function pEq(p) { return p < 0.001 ? "p < 0.001" : "p = " + fmt(p, 3); }

  // Wspólny przebieg sceny z powtórzeniem: animowany pomiar, potem zapis.
  function repeater(api, st, measure, commit, render, drawStage) {
    function runOne(fast, done) {
      var d = measure(), step = api.step();
      tween(fast ? 160 : 1000, function (u) {
        api.stage.textContent = "";
        drawStage(api.stage, step, d, u);
      }, function () { commit(d); render(); done(); });
    }
    return {
      go: function (done) { runOne(false, done); },
      many: function (m, done) {
        if (m > 10) { for (var i = 0; i < m; i++) commit(measure()); render(); done(); return; }
        var left = m;
        (function next() { if (left-- <= 0) { done(); return; } runOne(true, next); })();
      }
    };
  }

  // =========================================================================
  // PROTOTYP 6D — WELCH: dwie zmiany w hali montażowej
  // Ta sama para pomiarów idzie do testu Studenta i Welcha (dwie lampki,
  // dwa liczniki). Klamry pod pasami: rozrzut zmiany (s) i rozrzut wspólny
  // (s_p), który zakłada test Studenta — to jest mechanizm błędu.
  // =========================================================================
  function casing(g,x,y,w,h) {
    svg("rect",{x:x,y:y,width:w,height:h,rx:9,fill:"var(--upwr-surface-sunken)",stroke:"var(--upwr-ink-subtle)","stroke-width":2},g);
    [x+9,x+w-9].forEach(function(cx){
      [y+9,y+h-9].forEach(function(cy){
        svg("circle",{cx:cx,cy:cy,r:3,fill:"var(--upwr-ink-subtle)"},g);
        svg("path",{d:"M"+(cx-2)+" "+cy+"h4",stroke:"var(--upwr-surface)"},g);
      });
    });
  }
  KINDS.welch = function (cfg, api) {
    var MU = cfg.mu || 100, SDA = cfg.sd_chaos || 20, SDB = cfg.sd_calm || 5;
    var LAY = cfg.layouts || { eq: [50, 50], few: [20, 80], many: [80, 20] };
    var ALPHA = cfg.alpha || 0.05;
    var SX0 = 190, SX1 = 610, XMIN = MU - 60, XMAX = MU + 60;
    var ROWA = 76, ROWB = 156, BAND = 15, AXY = 214;
    var st = { lay: cfg.layout || "few", runs: [], N: 0, aS: 0, aW: 0, last: null };

    function nA() { return LAY[st.lay][0]; }
    function nB() { return LAY[st.lay][1]; }
    function xOf(v) { return SX0 + (SX1 - SX0) * (Math.max(XMIN, Math.min(XMAX, v)) - XMIN) / (XMAX - XMIN); }
    function dx(s) { return (SX1 - SX0) * s / (XMAX - XMIN); }

    function measure() {
      var a = [], b = [], ja = [], jb = [], i;
      for (i = 0; i < nA(); i++) { a.push(MU + SDA * rnorm()); ja.push(Math.random() * 2 - 1); }
      for (i = 0; i < nB(); i++) { b.push(MU + SDB * rnorm()); jb.push(Math.random() * 2 - 1); }
      var A = meanVar(a), B = meanVar(b), S = ttest(a, b, false), Wl = ttest(a, b, true);
      var sp = Math.sqrt(((A.n - 1) * A.v + (B.n - 1) * B.v) / (A.n + B.n - 2));
      return { a: a, b: b, ja: ja, jb: jb, ma: A.m, mb: B.m, sa: Math.sqrt(A.v), sb: Math.sqrt(B.v), sp: sp,
        pS: S.p, pW: Wl.p, alS: S.p < ALPHA, alW: Wl.p < ALPHA };
    }

    function bracket(g, m, s, y, cls) {
      var x0 = xOf(m) - dx(s), x1 = xOf(m) + dx(s);
      svg("line", { x1: x0, x2: x1, y1: y, y2: y, class: cls }, g);
      svg("line", { x1: x0, x2: x0, y1: y - 4, y2: y + 4, class: cls }, g);
      svg("line", { x1: x1, x2: x1, y1: y - 4, y2: y + 4, class: cls }, g);
    }

    var factory;
    function assemblyHall(g) {
      if (factory) { g.appendChild(factory); return; }
      factory = svg("g", {transform:"translate(0 -164)",fill:"none",stroke:"#20394e","stroke-width":2,
        "stroke-linecap":"round","stroke-linejoin":"round","aria-hidden":"true"},g);
      function worker(x,y,shirt,angle) {
        return `<g transform="translate(${x} ${y}) rotate(${angle} 0 42)">
          <path fill="${shirt}" d="M-23 51L-20 19Q-20 9 -7 9H8L19 17L24 51Z"/>
          <path fill="#edb17c" d="M-8 9V-9H11L15 0H11Q12 10 5 8L3 15Z"/>
          <path fill="#293d4d" d="M-8 4L-13 -9H0L-3 -1L-7 -3Z"/>
          <path fill="#ffbe47" d="M-14 -8Q-12 -24 0 -23Q12 -23 13 -10L18 -7H-14Z"/>
          <path d="M7 -4v1M-1 -22L3 -11"/>
          <path fill="#edb17c" d="M20 42L30 40L38 44L36 49H22Z"/>
          <path fill="${shirt}" d="M-10 21L-5 41Q-5 48 3 49L24 50L25 40L5 37L1 20"/>
        </g>`;
      }
      function lineArt(calm) {
        var positions=calm?[15,65,115,165,215]:[10,40,118,184,215];
        return `<g transform="${calm?'translate(640 0) scale(-1 1)':'translate(0 0)'}">
          <path fill="#7897a1" d="M0 39H45V122H0ZM190 52H249V135H190Z"/>
          <path fill="#3c5965" d="M6 48H37V63H6ZM197 65H242V108H197Z"/>
          <path stroke="#d2e8e1" d="M11 53H29M11 58H23M205 73H234M205 80H234"/>
          ${worker(72,79,calm?'#387572':'#427797',calm?4:14)}
          ${worker(162,79,calm?'#387572':'#427797',calm?4:-6)}
          <path fill="#264454" d="M0 126H250V147H0Z"/>
          ${Array.from({length:13},(_,i)=>`<circle cx="${9+i*19}" cy="136" r="6" fill="#9fb4b4"/>`).join('')}
          ${positions.map((x,i)=>`<g transform="translate(${x} 125)">
            <path fill="#e1ae67" d="M0 0V-14H24V0Z"/>
            <path fill="#c6d6cf" d="M4 -14V-19H20V-14Z"/>
            ${calm || i%2 ? '<path fill="#557686" d="M9 -19V-24H15V-19ZM6 -9H18V-5H6Z"/>':''}
          </g>`).join('')}
        </g>`;
      }
      factory.innerHTML=`
        <path stroke="none" fill="#aec8c8" d="M0 0H640V164H0Z"/>
        <path stroke="none" fill="#587884" d="M0 90H640V164H0Z"/>
        <path fill="#d6edf0" stroke="#688691" d="M0 0H640V35H0Z"/>
        <path stroke-width="4" stroke="#425f6d" d="M0 2H640M0 34H640M0 2L40 34L80 2L120 34L160 2L200 34L240 2L280 34L320 2L360 34L400 2L440 34L480 2L520 34L560 2L600 34L640 2"/>
        <path stroke="#fffae2" stroke-width="6" d="M54 33H172M468 33H586"/>
        <path fill="none" stroke="#8c5944" stroke-width="6" d="M0 50H213V92M640 50H427V92"/>
        ${lineArt(false)}${lineArt(true)}
        <g transform="translate(320 0)" stroke-width="2.7">
          <path fill="#284c62" d="M-87 164L-74 104Q-70 85 -23 76H17Q61 80 70 106L85 164Z"/>
          <path fill="#eba844" d="M-55 86L-28 77L0 117L26 78L52 88L64 164H-64Z"/>
          <path fill="none" stroke="#fff1bc" stroke-width="8" d="M-42 85L-32 157M41 86L32 157M-58 146H59"/>
          <path fill="#efb17f" d="M-19 79V55L-23 35H20L22 49L28 59L22 61Q21 76 9 75V84L-3 100Z"/>
          <path fill="#303c47" d="M-20 66Q-34 60 -27 36H-7L-12 53L-20 49Z"/>
          <path fill="none" d="M7 48L15 47M12 67L20 66M0 118V164"/>
          <circle cx="12" cy="53" r="2" fill="#20394e"/>
          <path fill="#ffbc36" d="M-32 38Q-30 9 -3 9Q22 9 27 36L35 42H-33Z"/>
          <path stroke="#a56027" d="M-31 36H26M-8 10L-6 28M2 10L4 28"/>
          <path fill="#915538" d="M-49 100L-3 91L11 156L-36 164Z"/>
          <path fill="#fff5dc" d="M-43 104L-7 97L5 151L-32 158Z"/>
          <path fill="#8aa7aa" d="M-35 95L-17 91L-15 101L-33 105Z"/>
          <path d="M-32 117L-13 113M-30 125L-11 121M-28 133L-14 130"/>
          <path fill="#efb17f" d="M-54 132L-40 124Q-27 123 -36 132L-29 142L-46 151Z"/>
          <path fill="#315c70" d="M-69 103Q-82 124 -83 149Q-81 167 -64 164L-42 154L-52 131L-61 135L-56 120"/>
          <path fill="#efb17f" d="M68 110L62 92L66 74L81 72L89 87L84 111Z"/>
          <path fill="#315c70" d="M56 104L60 128L65 103L88 107L83 148Q79 163 65 164L50 164L40 123"/>
          <path fill="#eac072" d="M68 56H78V68H68Z"/>
          <circle cx="73" cy="81" r="18" fill="#fff5de"/>
          <path d="M73 68V81L82 85M61 81H64M73 94V91"/>
          <path fill="#efb17f" d="M87 95Q80 82 90 81Q97 85 88 100"/>
        </g>
        <g fill="#20394e" stroke="none" font-size="14" font-weight="700" text-anchor="middle">
          <path d="M0 143H235V164H0ZM405 143H640V164H405Z"/>
          <text x="117" y="158" fill="#fff8e4">Zmiana chaotyczna</text>
          <text x="523" y="158" fill="#fff8e4">Zmiana spokojna</text>
        </g>`;
    }
    function indicators(g,d) {
      casing(g,6,25,158,214);
      ["Student","Welch"].forEach(function(label,i){
        var y=78+i*100, alarm=d && (i?d.alW:d.alS);
        svg("text",{x:85,y:y-26,"text-anchor":"middle",class:"lc-sc-rowlab"},g,label);
        svg("circle",{cx:85,cy:y,r:21,fill:"#26414e",stroke:"#809697","stroke-width":3},g);
        svg("circle",{cx:85,cy:y,r:15,fill:!d?"#91a1ac":alarm?"#bc3039":"#257559"},g);
        svg("path",{d:!d?"M79 "+y+"h12":alarm?"M85 "+(y-8)+"v9m0 6v.5":"M77 "+y+"l5 5 10 -11",stroke:"white","stroke-width":3.5,"stroke-linecap":"round",fill:"none"},g);
        svg("text",{x:85,y:y+39,"text-anchor":"middle",class:"lc-sc-n"},g,!d?"—":alarm?"alarm":"brak alarmu");
      });
    }

    function drawStage(g, step, d, u) {
      var done = u === undefined || u >= 1;
      g.ownerSVGElement.setAttribute("viewBox",step===1?"0 -164 640 634":"0 0 640 470");
      if (step===1) assemblyHall(g);
      else indicators(g,done ? d : null);
      [["chaotyczna", nA(), ROWA, "is-chaos", d && d.a, d && d.ja, d && d.ma, d && d.sa],
       ["spokojna", nB(), ROWB, "is-calm", d && d.b, d && d.jb, d && d.mb, d && d.sb]].forEach(function (r) {
        svg("rect", { x: SX0, y: r[2] - BAND - 4, width: SX1 - SX0, height: 2 * BAND + 8, rx: 4, class: "lc-sc-band" }, g);
        svg("text", { x: SX0, y: r[2] - BAND - 10, class: "lc-sc-rowlab" }, g, r[0] + " · n = " + r[1]);
        if (!r[4]) return;
        var lim = done ? r[4].length : Math.round(u * r[4].length);
        for (var i = 0; i < lim; i++) {
          svg("circle", { cx: xOf(r[4][i]), cy: r[2] + r[5][i] * BAND, r: 3.4, class: "lc-sc-wdot " + r[3] }, g);
        }
        if (!done) return;
        var mx = xOf(r[6]);
        svg("line", { x1: mx, x2: mx, y1: r[2] - BAND - 3, y2: r[2] + BAND + 3, class: "lc-sc-mean" }, g);
        bracket(g, r[6], r[7], r[2] + BAND + 11, "lc-sc-sd " + r[3]);
        if (step >= 2) bracket(g, r[6], d.sp, r[2] + BAND + 18, "lc-sc-sdp");
      });
      var ticks = [];
      for (var v = XMIN; v <= XMAX; v += 20) ticks.push({ x: xOf(v), label: String(v) });
      axisX(g, SX0, SX1, AXY, ticks);
      svg("text", { x: SX1, y: AXY + 34, "text-anchor": "end", class: "lc-sc-axtitle" }, g, "czas montażu (min)");
      if (step >= 4) {
        var x = xOf(MU);
        svg("line", { x1: x, x2: x, y1: ROWA - BAND - 6, y2: AXY, class: "lc-sc-param" }, g);
      }
      if (d && done) {
        // odczyt: wzorzec klamer, wartości s i s_p
        var y = AXY + 52;
        svg("line", { x1: SX0, x2: SX0 + 20, y1: y - 4, y2: y - 4, class: "lc-sc-sd is-chaos" }, g);
        var t = "s = " + fmt(d.sa, 1) + " i " + fmt(d.sb, 1) + " min";
        svg("text", { x: SX0 + 26, y: y, class: "lc-sc-n" }, g, t);
        if (step >= 2) {
          svg("line", { x1: SX0 + 190, x2: SX0 + 210, y1: y - 4, y2: y - 4, class: "lc-sc-sdp" }, g);
          // „s_p” z indeksem dolnym: tekst w trzech częściach, środkowa obniżona.
          var tp = svg("text", { x: SX0 + 216, y: y, class: "lc-sc-n" }, g, "wspólne s");
          svg("tspan", { "baseline-shift": "sub", "font-size": "75%" }, tp, "p");
          svg("tspan", {}, tp, " = " + fmt(d.sp, 1) + " min");
        }
      }
    }

    function drawLow(g, step) {
      if (step >= 3) {
        casing(g,10,288,620,148);
        var T = [0, 0.1, 0.2, 0.3, 0.4, 0.5];
        gaugeRow(g, { x0: 60, x1: 610, y: 330, label: "Student", N: st.N, alarms: st.aS, max: 0.5, ticks: T,
          alpha: ALPHA, showAlpha: step >= 4 });
        gaugeRow(g, { x0: 60, x1: 610, y: 400, label: "Welch", N: st.N, alarms: st.aW, max: 0.5, ticks: T,
          alpha: ALPHA, showAlpha: step >= 4 });
        if (step >= 4) {
          svg("line", { x1: 60, x2: 82, y1: 452, y2: 452, class: "lc-sc-param" }, g);
          svg("text", { x: 90, y: 457, class: "lc-sc-n" }, g, "μ = " + MU + " min · α = " + fmt(100 * ALPHA, 0) + "%");
        }
        return;
      }
      if (!st.runs.length) return;
      svg("rect",{x:10,y:287,width:620,height:23,rx:4,fill:"var(--upwr-ink)"},g);
      var X = [30, 100, 220, 340, 470];
      svg("text", { x: X[0], y: 304, class: "lc-sc-th-t",style:"fill:var(--upwr-surface)" }, g, "pomiar");
      svg("text", { x: X[1], y: 304, class: "lc-sc-th-t",style:"fill:var(--upwr-surface)" }, g, "x̄ chaotyczna");
      svg("text", { x: X[2], y: 304, class: "lc-sc-th-t",style:"fill:var(--upwr-surface)" }, g, "x̄ spokojna");
      if (step >= 2) {
        svg("text", { x: X[3], y: 304, class: "lc-sc-th-t",style:"fill:var(--upwr-surface)" }, g, "p Studenta");
        svg("text", { x: X[4], y: 304, class: "lc-sc-th-t",style:"fill:var(--upwr-surface)" }, g, "p Welcha");
      }
      st.runs.slice(-6).reverse().forEach(function (d, i) {
        var y = 330 + i * 24, g2 = svg("g", { opacity: 1 - i * 0.13 }, g);
        svg("text", { x: X[0], y: y, class: "lc-sc-log" }, g2, String(d.no));
        svg("text", { x: X[1], y: y, class: "lc-sc-log" }, g2, fmt(d.ma, 1));
        svg("text", { x: X[2], y: y, class: "lc-sc-log" }, g2, fmt(d.mb, 1));
        if (step >= 2) {
          [[X[3], d.pS, d.alS], [X[4], d.pW, d.alW]].forEach(function (c) {
            svg("circle", { cx: c[0] + 6, cy: y - 5, r: 6, class: c[2] ? "lc-sc-lamp is-alarm" : "lc-sc-lamp is-ok" }, g2);
            svg("text", { x: c[0] + 18, y: y, class: "lc-sc-log" + (c[2] ? " is-alarm" : "") }, g2, pFmt(c[1]));
          });
        }
      });
    }

    function render() {
      var step = api.step();
      api.stage.textContent = ""; api.low.textContent = "";
      drawStage(api.stage, step, st.last);
      drawLow(api.low, step);
    }
    function commit(d) {
      st.N += 1; d.no = st.N;
      if (d.alS) st.aS += 1;
      if (d.alW) st.aW += 1;
      st.runs.push({ no: d.no, ma: d.ma, mb: d.mb, pS: d.pS, pW: d.pW, alS: d.alS, alW: d.alW });
      if (st.runs.length > 6) st.runs.shift();
      st.last = d;
    }
    var rep = repeater(api, st, measure, commit, render, drawStage);
    return {
      render: render,
      reset: function () { st.runs = []; st.N = 0; st.aS = 0; st.aW = 0; st.last = null; render(); },
      opt: function (name, v) { if (name === "n" && LAY[v]) st.lay = v; this.reset(); },
      go: rep.go, many: rep.many
    };
  };

  // =========================================================================
  // PROTOTYP 6E — POLE: dwa nawozy, 4 poletka na nawóz, 25 roślin na poletku
  // Nawozy działają tak samo. Te same dane analizujemy dwa razy: każda
  // roślina jako obserwacja (100 na grupę) albo średnia poletka (4 na grupę).
  // =========================================================================
  KINDS.plots = function (cfg, api) {
    var MU = cfg.mu || 50, TAU = cfg.tau || 3, SIG = cfg.sigma || 5, K = cfg.k || 4, M = cfg.m || 25;
    var ALPHA = cfg.alpha || 0.05;
    var SX0 = 340, SX1 = 620, XMIN = MU - 20, XMAX = MU + 20, ROWA = 84, ROWB = 160, BAND = 15, AXY = 212;
    var st = { runs: [], N: 0, aR: 0, aP: 0, last: null };

    function xOf(v) { return SX0 + (SX1 - SX0) * (Math.max(XMIN, Math.min(XMAX, v)) - XMIN) / (XMAX - XMIN); }

    function measure() {
      var plots = [], allA = [], allB = [], mA = [], mB = [];
      for (var p = 0; p < 2 * K; p++) {
        var eff = TAU * rnorm(), h = [], j = [];
        for (var i = 0; i < M; i++) { h.push(MU + eff + SIG * rnorm()); j.push(Math.random() * 2 - 1); }
        var mv = meanVar(h).m;
        plots.push({ h: h, j: j, m: mv });
        if (p < K) { allA = allA.concat(h); mA.push(mv); } else { allB = allB.concat(h); mB.push(mv); }
      }
      var R = ttest(allA, allB, false), P = ttest(mA, mB, false);
      return { plots: plots, ma: R.ma, mb: R.mb, pR: R.p, pP: P.p, alR: R.p < ALPHA, alP: P.p < ALPHA };
    }

    var landscape;
    function farm(g) {
      if (landscape) { g.appendChild(landscape); return; }
      landscape=svg("g",{transform:"translate(0 -164)",fill:"none",stroke:"#243b46","stroke-width":2.4,"stroke-linejoin":"round","stroke-linecap":"round","aria-hidden":"true"},g);
      landscape.innerHTML=`
        <g stroke="none">
          <path fill="#bbdce2" d="M0 0H640V164H0Z"/>
          <circle fill="#ffdb83" cx="523" cy="40" r="26"/>
          <path fill="#fff5da" d="M26 30Q44 13 61 24Q83 0 110 22Q135 17 147 30ZM358 40Q377 25 392 32Q416 6 441 29Q458 24 478 40Z"/>
          <path fill="#779e9a" d="M0 61Q97 32 183 66T380 58Q437 41 504 65T640 45V155H0Z"/>
          <path fill="#92af63" d="M0 98Q157 50 308 85T640 67V164H0Z"/>
          <path fill="#edc26b" d="M0 107Q193 67 355 95T640 82V147H0Z"/>
          <path fill="#66874b" d="M0 120Q185 86 354 111T640 96V164H0Z"/>
          <path fill="#c6a463" d="M289 164Q387 119 516 110Q398 128 357 164Z"/>
        </g>
        <path fill="#efe2b9" d="M446 99V66H548V99Z"/>
        <path fill="#aa4a34" d="M436 71L463 49H535L558 71Z"/>
        <path fill="#684739" d="M477 99V77H516V99Z"/>
        <path stroke="#e9b579" d="M479 79L514 97M514 79L479 97"/>
        <path fill="#a5bec1" d="M562 97V53Q579 29 596 53V97Z"/>
        <path d="M562 54H596M562 76H596"/>
        <g transform="translate(337 71)">
          <path fill="#bf4936" d="M6 48V23H54V32H91V52H6Z"/>
          <path fill="#e1efea" d="M14 23V1H45L54 27H14Z"/>
          <path fill="#96372e" d="M10 1V-4H49V1Z"/>
          <path d="M31 2V24M76 31V11H80M83 38H90M83 43H90"/>
          ${[20,78].map((x,i)=>`<circle cx="${x}" cy="${i?53:46}" r="${i?13:20}" fill="#243b46"/><circle cx="${x}" cy="${i?53:46}" r="${i?7:12}" fill="#f3bf58"/>`).join('')}
        </g>
        <g transform="translate(213 0)">
          <path fill="#46617a" d="M-21 92L-17 140H-5L0 108L9 140H22L18 92Z"/>
          <path fill="#254e47" d="M-21 124H-4V151H-31Q-33 144 -20 141ZM5 124H23V141L34 147V151H7Z"/>
          <path fill="#e7a537" d="M-29 92L-23 51L-10 43L13 43L24 54L28 95Z"/>
          <path fill="#326655" d="M-20 48L-13 44L-8 64H11L15 44L22 49L17 69L22 99H-23L-14 68Z"/>
          <path fill="#edaf7d" d="M-10 44V21H12L18 32L14 33Q14 42 5 41V46L0 54Z"/>
          <path fill="#563728" d="M-11 38L-15 19H1L-4 31L-8 28Z"/>
          <path fill="#ffcf78" d="M-26 22L-14 17L-10 6H9L16 17L25 22Z"/>
          <path d="M-13 17H16M8 28V29M8 36H13"/>
          <path fill="#ffcf6a" d="M40 43H48V152H40Z"/>
          ${Array.from({length:14},(_,j)=>`<path stroke-width="1.5" d="M40 ${49+j*7}h${j%3?3:6}"/>`).join('')}
          <path fill="#e7a537" d="M22 51L31 72L40 67L43 78Q29 92 23 84L15 69"/>
          <path fill="#edaf7d" d="M38 68Q49 59 50 70L47 76L40 78Z"/>
          <path fill="#fff5d9" d="M-25 64L-2 59L5 90L-18 96Z"/>
          <path d="M-16 71L-7 69M-14 77L-5 75"/>
          <path fill="#edaf7d" d="M-21 82Q-8 77 -12 88L-21 91Z"/>
          <path fill="#e7a537" d="M-23 51Q-34 57 -36 84Q-36 95 -18 92L-21 81L-26 80L-23 70"/>
        </g>
        ${[0,1].map(side=>`<g transform="translate(${side?640:0} 0) scale(${side?-1:1} 1)">
          <path fill="#98623f" d="M0 131L127 110L179 164H0Z"/>
          ${[0,1,2].map(j=>`<path stroke="#d8a267" stroke-width="6" d="M${j*43} 164L${72+j*27} 120"/>
          <path fill="#83ac54" d="M${24+j*50} 149q-25 -3 -20 -25q18 1 20 17q2 -21 19 -21q4 23 -19 29Z"/>`).join('')}
        </g>`).join('')}`;
    }

    function field(g,p,d,done,u) {
      var col=p%K, label=(p<K?"A":"B")+(col+1);
      var bed=svg("g",{transform:"translate("+(12+col*76)+" "+(p<K?57:145)+")","data-bed":p},g);
      svg("path",{d:"M7 0H61L68 62H0Z",fill:"#a16b46",stroke:"#583921","stroke-width":2},bed);
      for(var i=0;i<M;i++){
        var row=Math.floor(i/5), x=34+(i%5-2)*(10+row*.6), y=11+row*11.5;
        var grown=d && (done || i<Math.round(u*M));
        var scale=grown?Math.max(.5,Math.min(1.35,d.plots[p].h[i]/MU)):.74;
        svg("path",{transform:"translate("+x+" "+y+") scale(1 "+scale+")",
          d:"M0 0V-3Q-6 -3 -5 -9Q0 -9 0 -5Q1 -10 5 -10Q6 -4 0 -3Z",
          fill:grown?"#aed66a":"#86bc68",stroke:"#244b32","stroke-width":1.1},bed);
      }
      svg("rect",{x:15,y:-17,width:38,height:17,rx:3,class:"lc-sc-pl pc"+col,style:"opacity:1"},bed);
      svg("text",{x:34,y:-4,"text-anchor":"middle",style:"font:bold 14px sans-serif;fill:white;stroke:#233746;stroke-width:2;paint-order:stroke"},bed,label);
      if(!d || !done) return;
      var ring=svg("rect",{x:-2,y:-19,width:72,height:84,rx:5,stroke:"var(--upwr-accent)","stroke-width":3,fill:"transparent",visibility:"hidden"},bed);
      function show(on) {
        ring.setAttribute("visibility",on?"visible":"hidden");
        g.querySelectorAll("[data-sample]").forEach(function(el){
          var selected=Number(el.dataset.sample)===p;
          el.style.opacity=on?(selected?1:.1):"";
          if(on && selected) el.parentNode.appendChild(el);
        });
        g.querySelector(".plot-caption").textContent=on?label+" · 25 roślin · średnia "+fmt(d.plots[p].m,1)+" cm":"Pole doświadczalne";
      }
      bed.style.cursor="pointer";
      bed.setAttribute("tabindex","0");
      bed.setAttribute("aria-label","Poletko "+label+", 25 roślin, średnia "+fmt(d.plots[p].m,1)+" cm");
      svg("rect",{x:0,y:-17,width:68,height:79,fill:"transparent"},bed);
      ["pointerenter","focus","click"].forEach(function(type){bed.addEventListener(type,function(){show(true);});});
      ["pointerleave","blur"].forEach(function(type){bed.addEventListener(type,function(){show(false);});});
    }

    function fieldLights(g,d) {
      casing(g,9,220,294,69);
      ["100 roślin","4 poletka"].forEach(function(label,i){
        var box=svg("g",{transform:"translate("+(21+i*142)+" 250)"},g);
        var alarm=d && (i?d.alP:d.alR);
        svg("path",{d:i?"M1 -10H22L26 9H-3ZM8 -10L6 9M15 -10L17 9M0 -1H24":"M12 12V-2Q0 0 0 -11Q11 -12 12 -5Q14 -14 24 -13Q24 -2 12 -2",fill:"#93b775",stroke:"#254b43","stroke-width":2},box);
        svg("circle",{cx:48,cy:0,r:15,fill:!d?"#91a1ac":alarm?"#bc3039":"#257559",stroke:"#263e4d","stroke-width":4},box);
        svg("path",{d:!d?"M43 0H53":alarm?"M48 -7V1M48 6V7":"M41 0L46 5L55 -6",fill:"none",stroke:"white","stroke-width":3,"stroke-linecap":"round"},box);
        svg("text",{x:67,y:5,class:"lc-sc-tick",style:"font:600 13px var(--upwr-sans)"},box,i?"4 poletka":"100 roślin");
        svg("text",{x:68,y:29,"text-anchor":"middle",class:"lc-sc-tick"},box,!d?"—":alarm?"alarm":"brak alarmu");
      });
    }

    function drawStage(g, step, d, u) {
      var done=u===undefined || u>=1;
      g.ownerSVGElement.setAttribute("viewBox",step===1?"0 -164 640 634":"0 0 640 470");
      if(step===1)farm(g);
      svg("text",{x:156,y:23,"text-anchor":"middle",class:"lc-sc-n plot-caption"},g,"Pole doświadczalne");
      for(var p=0;p<2*K;p++)field(g,p,d,done,u);
      // pasy wysokości roślin; kolor = poletko
      [["nawóz A", ROWA, 0], ["nawóz B", ROWB, K]].forEach(function (r) {
        svg("rect", { x: SX0, y: r[1] - BAND - 4, width: SX1 - SX0, height: 2 * BAND + 8, rx: 4, class: "lc-sc-band" }, g);
        svg("text", { x: SX0, y: r[1] - BAND - 10, class: "lc-sc-rowlab" }, g, r[0] + " · " + K + " poletka · " + K * M + " roślin");
        if (!d || !done) return;
        for (var q = 0; q < K; q++) {
          var pl = d.plots[r[2] + q];
          for (var i = 0; i < M; i++) {
            svg("circle", { cx: xOf(pl.h[i]), cy: r[1] + pl.j[i] * BAND, r: 2.6, "data-sample":r[2]+q, class: "lc-sc-pl pc" + q }, g);
          }
        }
        for (q = 0; q < K; q++) {
          var mx = xOf(d.plots[r[2] + q].m);
          svg("rect", { x: mx - 5, y: r[1] - 5, width: 10, height: 10, transform: "rotate(45 " + mx + " " + r[1] + ")",
            "data-sample":r[2]+q, class: "lc-sc-pmean pc" + q }, g);
        }
      });
      var ticks = [];
      for (var v = XMIN; v <= XMAX; v += 10) ticks.push({ x: xOf(v), label: String(v) });
      axisX(g, SX0, SX1, AXY, ticks);
      svg("text", { x: SX1, y: AXY + 34, "text-anchor": "end", class: "lc-sc-axtitle" }, g, "wysokość rośliny (cm)");
      if (step >= 4) {
        var x0 = xOf(MU);
        svg("line", { x1: x0, x2: x0, y1: ROWA - BAND - 6, y2: AXY, class: "lc-sc-param" }, g);
      }
      if(step>=2) fieldLights(g,done?d:null);
    }

    function drawLow(g, step) {
      if (step >= 3) {
        casing(g,10,293,620,143);
        var T = [0, 0.2, 0.4, 0.6];
        gaugeRow(g, { x0: 60, x1: 610, y: 330, label: "każda roślina osobno", N: st.N, alarms: st.aR, max: 0.6, ticks: T,
          alpha: ALPHA, showAlpha: step >= 4, unit: "doświadczeń" });
        gaugeRow(g, { x0: 60, x1: 610, y: 400, label: "średnia poletka", N: st.N, alarms: st.aP, max: 0.6, ticks: T,
          alpha: ALPHA, showAlpha: step >= 4, unit: "doświadczeń" });
        if (step >= 4) {
          svg("line", { x1: 60, x2: 82, y1: 452, y2: 452, class: "lc-sc-param" }, g);
          svg("text", { x: 90, y: 457, class: "lc-sc-n" }, g, "μ = " + MU + " cm dla obu nawozów · α = " + fmt(100 * ALPHA, 0) + "%");
        }
        return;
      }
      if (!st.runs.length) return;
      svg("rect",{x:10,y:299,width:620,height:23,rx:4,fill:"var(--upwr-ink)"},g);
      var X = [30, 140, 260, 420];
      svg("text", { x: X[0], y: 316, class: "lc-sc-th-t",style:"fill:var(--upwr-surface)" }, g, "doświadczenie");
      svg("text", { x: X[1], y: 316, class: "lc-sc-th-t",style:"fill:var(--upwr-surface)" }, g, "x̄ A − x̄ B (cm)");
      if (step >= 2) {
        svg("text", { x: X[2], y: 316, class: "lc-sc-th-t",style:"fill:var(--upwr-surface)" }, g, "p (100 roślin)");
        svg("text", { x: X[3], y: 316, class: "lc-sc-th-t",style:"fill:var(--upwr-surface)" }, g, "p (4 poletka)");
      }
      st.runs.slice(-5).reverse().forEach(function (d, i) {
        var y = 342 + i * 24, g2 = svg("g", { opacity: 1 - i * 0.15 }, g);
        svg("text", { x: X[0], y: y, class: "lc-sc-log" }, g2, String(d.no));
        svg("text", { x: X[1], y: y, class: "lc-sc-log" }, g2, fmt(d.diff, 1));
        if (step >= 2) {
          [[X[2], d.pR, d.alR], [X[3], d.pP, d.alP]].forEach(function (c) {
            svg("circle", { cx: c[0] + 6, cy: y - 5, r: 6, class: c[2] ? "lc-sc-lamp is-alarm" : "lc-sc-lamp is-ok" }, g2);
            svg("text", { x: c[0] + 18, y: y, class: "lc-sc-log" + (c[2] ? " is-alarm" : "") }, g2, pFmt(c[1]));
          });
        }
      });
    }

    function render() {
      var step = api.step();
      api.stage.textContent = ""; api.low.textContent = "";
      drawStage(api.stage, step, st.last);
      drawLow(api.low, step);
    }
    function commit(d) {
      st.N += 1; d.no = st.N;
      if (d.alR) st.aR += 1;
      if (d.alP) st.aP += 1;
      st.runs.push({ no: d.no, diff: d.ma - d.mb, pR: d.pR, pP: d.pP, alR: d.alR, alP: d.alP });
      if (st.runs.length > 5) st.runs.shift();
      st.last = d;
    }
    var rep = repeater(api, st, measure, commit, render, drawStage);
    return {
      render: render,
      reset: function () { st.runs = []; st.N = 0; st.aR = 0; st.aP = 0; st.last = null; render(); },
      opt: function () {},
      go: rep.go, many: rep.many
    };
  };

  // =========================================================================
  // PROTOTYP 6B — KOLEJKA: jak powstaje wykres Q-Q (kadry, bez losowania
  // w krokach; przycisk ustawia nową grupę 20 osób)
  // =========================================================================
  KINDS.qq = function (cfg, api) {
    var Q = cfg.q, N = Q.length, MU = cfg.mu || 172, SD = cfg.sd || 9;
    var X0 = 70, SLOT = 26, BASE = 236, PX = 1.65, HMIN = 95;
    var PL = 150, PR = 520, PT = 294, PB = 428;
    var st = { h: (cfg.heights || []).slice() };
    if (st.h.length !== N) newGroup();

    function newGroup() {
      st.h = [];
      for (var i = 0; i < N; i++) st.h.push(Math.round((MU + SD * rnorm()) * 10) / 10);
    }
    function stats() {
      var mv = meanVar(st.h), order = st.h.map(function (v, i) { return i; });
      order.sort(function (a, b) { return st.h[a] - st.h[b]; });
      return { m: mv.m, s: Math.sqrt(mv.v), order: order };
    }
    function hpx(v) { return Math.max(10, (v - HMIN) * PX); }

    var previousStep = 0;
    function corridor(g) {
      function area(d, fill) { svg("path", {d:d, fill:fill}, g); }
      area("M0 0H640V240H0Z","#eee5cf");
      area("M0 146H640V215H0Z","#90b7af");
      area("M0 141H640V146H0ZM0 211H640V218H0Z","#426468");
      area("M0 218H640V240H0Z","#c0c8b9");
      area("M0 0H640V11H0Z","#b7ccc2");
      for (var i=0;i<3;i++) {
        svg("rect",{x:62+202*i,y:4,width:106,height:10,rx:3,fill:"#fffce1",stroke:"#829e99"},g);
      }
      for (i=0;i<2;i++) {
        var win=svg("g",{transform:"translate("+(i?365:72)+" 24)"},g);
        svg("rect",{width:216,height:104,fill:"#a9d2dc",stroke:"#45606b","stroke-width":3},win);
        if (i) svg("circle",{cx:160,cy:27,r:18,fill:"#ffe0a2"},win);
        svg("path",{d:"M0 69Q53 37 108 63T216 61V104H0Z",fill:"#80a7a5"},win);
        svg("path",{d:"M31 102V61H164V102Z",fill:"#cc926e"},win);
        svg("path",{d:"M21 62L44 45H152L176 62Z",fill:"#96533d"},win);
        for(var j=0;j<7;j++)svg("rect",{x:41+17*j,y:70,width:9,height:18,fill:"#4c6a7c"},win);
        for(j=0;j<10;j++)svg("circle",{cx:12+21*j,cy:93,r:10+j%3*3,fill:j%2?"#59867d":"#739c77"},win);
        svg("path",{d:"M0 26H216M54 0V104M108 0V104M162 0V104M-5 104H221",stroke:"#fff8de","stroke-width":5},win);
      }
      svg("circle",{cx:326,cy:48,r:23,fill:"#fff8de",stroke:"#274453","stroke-width":4},g);
      svg("path",{d:"M326 32V48L338 54",stroke:"#274453","stroke-width":3,fill:"none"},g);
      area("M5 210V34H58V210Z","#54473e");
      area("M9 210V38H54V210Z","#ad704f");
      area("M15 49H48V95H15Z","#a7d2d3");
      area("M39 133H52V137H39Z","#ffda84");
      svg("path",{d:"M612 208V80M607 208V80",stroke:"#fff2d6","stroke-width":3},g);
      for(i=0;i<17;i++)svg("path",{d:"M608 "+(80+i*8)+"h"+(i%5?6:11),stroke:"#38565a","stroke-width":1.6},g);
    }
    function person(g, x, h, id, marked, ideal) {
      var height=hpx(h), top=BASE-height, ink="#21394b";
      var jacket=marked?"#ae2541":["#367674","#48678a","#be8840","#755e80","#48788c","#58765b"][id%6];
      var hair=["#422f2c","#8a4932","#273648","#a36536","#593d32"][id%5];
      var skin=["#efb784","#cd865d","#985f45","#f4c299"][id%4];
      var row=svg("g",{transform:"translate("+x+" "+BASE+")","stroke-linejoin":"round","stroke-linecap":"round"},g);
      function shape(parent,d,color,width) {
        return svg("path",{d:d,fill:color||"none",stroke:ink,"stroke-width":width||1.35},parent);
      }
      svg("ellipse",{cx:0,cy:0,rx:11,ry:2,fill:"#889e97"},row);
      var hip=-height*.47;
      shape(row,"M-8 "+hip+"L-7 -4H-2L0 "+(hip+12)+"L2 -4H7L8 "+hip+"Z",id%3?"#354e64":"#514b4c");
      shape(row,"M-7 -6L-11 -2V0H-2V-5ZM2 -5V0H11V-2L7 -6Z","#fff7dc");
      var torso=svg("g",{transform:"translate(0 "+(22-height)+") scale(1 "+((height*.53-22)/44)+")"},row);
      shape(torso,"M-4 -6H4V6H-4Z",skin);
      shape(torso,"M-9 44L-10 10Q-10 2 -4 1L0 5L4 1Q10 2 10 10L9 44Z",jacket);
      if(id%3===0)shape(torso,"M-6 2L-2 10L0 6L3 10L6 2M0 6V43","#ffefd2",1);
      if(id%3===1)shape(torso,"M-8 3Q0 15 8 3M-3 9V16M3 9V16",null,1);
      if(id%3===2)shape(torso,"M-7 2L6 42M-6 29H6V38H-6Z","#b07645",1.4);
      [-1,1].forEach(function(side){
        var arm=svg("g",{transform:"scale("+side+" 1)"},torso);
        shape(arm,"M7 36L8 43Q13 46 12 36Z",skin);
        shape(arm,"M7 5Q11 6 11 15L12 37H7L6 15",jacket);
      });
      var face=svg("g",{transform:"translate(0 "+(-height)+")"},row);
      if(id%4===1)shape(face,"M-6 5Q-11 8 -9 24L-4 22L-2 6Z",hair);
      shape(face,"M-7 9Q-7 2 0 2T7 9V14Q6 21 0 21T-7 14Z",skin);
      shape(face,["M-7 13Q-11 0 0 0Q9 0 8 10L4 6L-4 9Z","M-7 14Q-11 1 0 0Q10 0 8 17L4 9L0 5L-5 10Z","M-7 13Q-12 8 -7 5Q-8 0 -3 1Q0 -1 3 1Q9 0 8 6Q11 11 6 12L4 7L-5 8Z","M-7 12Q-10 0 0 0Q7 0 8 6L-4 7Z"][id%4],hair);
      shape(face,"M-3 12v.7M3 12v.7M-2 17Q0 18 2 17",null,1.3);
      if(id%5===1)shape(face,"M-6 11H-1V15H-6ZM1 11H6V15H1ZM-1 12H1",null,.9);
      if(ideal!==undefined){
        var y=-hpx(ideal);
        var ghost=svg("g",{transform:"translate(7 "+y+") scale(1 "+(-y/130)+")"},row);
        svg("path",{d:"M-7 10Q-7 0 0 0T7 10Q7 18 4 20Q11 22 11 34L10 70H8V130H2L0 83L-2 130H-8V70H-10L-11 34Q-11 22 -4 20Q-7 18 -7 10Z",fill:"#f8feff","fill-opacity":.18,stroke:"#fff","stroke-width":2.5},ghost);
        svg("path",{d:ghost.firstChild.getAttribute("d"),fill:"none",stroke:"#204556","stroke-dasharray":"3 3","stroke-width":1.4},ghost);
        row.insertBefore(ghost,row.firstChild);
        svg("path",{d:"M5 "+y+"h11",stroke:"#fff","stroke-width":4},row);
        svg("path",{d:"M5 "+y+"h11",stroke:"#184658","stroke-width":2},row);
      }
      return top;
    }

    function motion(el,dx,dy,delay) {
      if(!el.animate || window.matchMedia("(prefers-reduced-motion: reduce)").matches)return;
      el.animate([{transform:"translate("+dx+"px,"+dy+"px)"},{transform:"translate(0,0)"}],
        {duration:850,delay:delay,fill:"backwards",easing:"ease-in-out"});
    }
    function render() {
      var step=api.step(), g=api.stage, lo=api.low, from=previousStep;
      previousStep=step;
      g.textContent=""; lo.textContent="";
      var S=stats(), tallest=S.order[N-1], shortest=S.order[0], people=[], dots=[], halos=[];
      corridor(g);
      for(var k=0;k<N;k++){
        var idx=step>=2?S.order[k]:k, x=X0+k*SLOT+SLOT/2;
        var group=svg("g",{},g);
        people.push(group);
        var top=person(group,x,st.h[idx],idx,idx===tallest||idx===shortest,step>=3?S.m+S.s*Q[k]:undefined);
        if(step===2 && from===1)motion(group,(idx-k)*SLOT,0,0);
        if(step===4){
          halos.push(svg("rect",{x:x-12,y:top-6,width:24,height:BASE-top+8,rx:8,stroke:"#ffcd42","stroke-width":3,fill:"none",visibility:"hidden"},group));
          svg("rect",{x:x-12,y:top-6,width:24,height:BASE-top+8,fill:"transparent"},group);
        }
      }
      svg("text", { x: X0 - 14, y: BASE + 22, class: "lc-sc-n" }, g,
        "20 osób · x̄ = " + fmt(S.m, 1) + " cm · s = " + fmt(S.s, 1) + " cm");
      if (step < 4) return;
      // wykres Q-Q: miejsce w idealnej kolejce (z) × wzrost
      var ys = st.h.concat([S.m + S.s * Q[0], S.m + S.s * Q[N - 1]]);
      var ymin = Math.floor(Math.min.apply(null, ys) / 5) * 5 - 2, ymax = Math.ceil(Math.max.apply(null, ys) / 5) * 5 + 2;
      var xq = function (z) { return PL + (PR - PL) * (z + 2.2) / 4.4; };
      var yq = function (v) { return PB - (PB - PT) * (v - ymin) / (ymax - ymin); };
      var ticks = [-2, -1, 0, 1, 2].map(function (z) { return { x: xq(z), label: String(z) }; });
      axisX(lo, PL, PR, PB, ticks);
      svg("line", { x1: PL, x2: PL, y1: PT, y2: PB, class: "lc-sc-axis" }, lo);
      for (var v = Math.ceil(ymin / 10) * 10; v <= ymax; v += 10) {
        svg("text", { x: PL - 8, y: yq(v) + 4, "text-anchor": "end", class: "lc-sc-tick" }, lo, String(v));
      }
      svg("text", { x: PR, y: PB + 34, "text-anchor": "end", class: "lc-sc-axtitle" }, lo, "miejsce w idealnej kolejce (z)");
      svg("text", { x: PL - 40, y: PT - 10, class: "lc-sc-axtitle" }, lo, "wzrost (cm)");
      svg("line", { x1: xq(-2.2), x2: xq(2.2), y1: yq(S.m - 2.2 * S.s), y2: yq(S.m + 2.2 * S.s), class: "lc-sc-qqline" }, lo);
      var info=svg("text",{x:610,y:280,"text-anchor":"end",class:"lc-sc-n"},lo);
      function highlight(i) {
        halos.forEach(function(box,j){
          box.setAttribute("visibility",i===j?"visible":"hidden");
          dots[j].setAttribute("r",i===j?7:4.5);
          dots[j].style.stroke=i===j?"#ffbb16":"none";
          dots[j].style.strokeWidth="3";
        });
        info.textContent=i<0?"":"Miejsce "+(i+1)+"   ·   z = "+fmt(Q[i],2)+"   ·   wzrost "+fmt(st.h[S.order[i]],1)+" cm";
      }
      function link(el,i){
        el.style.cursor="pointer";
        el.addEventListener("pointerenter",function(){highlight(i);});
        el.addEventListener("pointerleave",function(){highlight(-1);});
        el.addEventListener("click",function(){highlight(i);});
        el.addEventListener("focus",function(){highlight(i);});
        el.addEventListener("blur",function(){highlight(-1);});
      }
      S.order.forEach(function(id,i){
        var cx=xq(Q[i]),cy=yq(st.h[id]);
        var dot=svg("circle",{cx:cx,cy:cy,r:4.5,class:"lc-sc-qpt"+(id===tallest||id===shortest?" is-mark":"")},lo);
        dots.push(dot);
        people[i].setAttribute("tabindex","0");
        people[i].setAttribute("aria-label","Miejsce "+(i+1)+", wzrost "+fmt(st.h[id],1)+" cm, z "+fmt(Q[i],2));
        link(people[i],i);
        link(dot,i);
        if(from!==4)motion(dot,X0+(i+.5)*SLOT-cx,BASE-hpx(st.h[id])-7-cy,i*22);
      });
    }
    return {
      render: render,
      reset: function () { st.h = (cfg.heights || []).slice(); render(); },
      opt: function () {},
      go: function (done) { newGroup(); render(); done(); },
      many: function (m, done) { done(); }
    };
  };

  // =========================================================================
  // PROTOTYP 6C — DWA ŚWIATY: ten sam lekko skośny rozkład, n = 20 i n = 2000.
  // Losowania i wynik testu Shapiro-Wilka liczy R (pula w cfg.pool).
  // =========================================================================
  KINDS.sw = function (cfg, api) {
    var POOL = cfg.pool, YMIN = cfg.ymin, YMAX = cfg.ymax, ALPHA = cfg.alpha || 0.05;
    var PANELS = [[60, 300], [370, 610]], PT = 30, PB = 320;
    var st = { k: 0 };
    function xq(p, z) { return p[0] + (p[1] - p[0]) * (z + 3.8) / 7.6; }
    function yq(v) { return PB - (PB - PT) * (v - YMIN) / (YMAX - YMIN); }

    function fruit(g,x,y,r,i) {
      var a=svg("g",{transform:"translate("+x+" "+y+") scale("+r/10+")"},g);
      svg("path",{d:"M0 -7C-14 -14 -12 7 -4 9L0 8Q7 12 10 0Q11 -12 0 -7Z",fill:["#c73e2e","#ed6940","#a92831","#e4ae35"][i%4],stroke:"#522e27","stroke-width":1.3},a);
      svg("path",{d:"M0 -6Q0 -13 8 -12Q6 -6 0 -6",fill:"#486a37",stroke:"#294636"},a);
      svg("ellipse",{cx:-5,cy:-3,rx:1.6,ry:2.5,fill:"#ffd2a1"},a);
    }
    function crate(parent,x,y,scale) {
      var g=svg("g",{transform:"translate("+x+" "+y+") scale("+scale+")",stroke:"#503932","stroke-width":2,"stroke-linejoin":"round"},parent);
      svg("path",{d:"M0 5H100L109 45H-9Z",fill:"#805036"},g);
      for(var row=0;row<4;row++)for(var col=0;col<5;col++){
        fruit(g,12+19*col+(col-2)*row,5+11*row,9+row*.65,col+row*3);
      }
      svg("path",{d:"M0 1L-12 40V61L0 25ZM100 1L112 40V61L100 25Z",fill:"#ac6b39"},g);
      svg("path",{d:"M-12 40H112V62H-12Z",fill:"#e6a552"},g);
      svg("path",{d:"M-11 51H111M-3 41V62M103 41V62",fill:"none"},g);
      svg("rect",{x:37,y:45,width:26,height:6,rx:3,fill:"#805036"},g);
    }
    function harvest(g,p,big) {
      var x=p[0]+120;
      if(!big) crate(g,x-51,-72,1.02);
      else {
        svg("path",{d:"M412 -19H568V-10H556V-6H541V-10H500V-6H480V-10H439V-6H424V-10H412Z",fill:"#bf8248",stroke:"#493b30","stroke-width":2},g);
        for(var i=0;i<3;i++)for(var j=0;j<4;j++)crate(g,x-74+j*38,-74+18*i,.28);
      }
    }
    function orchard(parent) {
      var g=svg("svg",{x:333,y:-75,width:300,height:465,viewBox:"0 0 300 465","aria-hidden":"true"},parent);
      function shape(d,fill,stroke,w){
        svg("path",{d:d,fill:fill||"none",stroke:stroke||"none","stroke-width":w||2.6,"stroke-linejoin":"round","stroke-linecap":"round"},g);
      }
      var ink="#243e46",skin="#e4a36a";
      shape("M0 0H300V465H0Z","#b6dadd");
      svg("circle",{cx:222,cy:71,r:41,fill:"#ffda87"},g);
      shape("M115 53Q124 39 140 42Q155 13 182 38Q206 34 210 53ZM232 112Q259 79 284 99Q299 94 310 112Z","#fff5d9");
      shape("M0 170Q58 84 163 145Q248 100 300 145V260H0Z","#79a5a2");
      shape("M0 205Q151 100 325 198V296H0Z","#648d73");
      shape("M196 205V157H272V211Z","#eac693",ink);
      shape("M183 163L213 133H255L284 163Z","#a94935",ink);
      shape("M222 205V174H244V205M201 172H213V186H201Z","#4d6162",ink);
      shape("M0 235Q113 175 300 207V465H0Z","#aaba68");
      shape("M219 204Q186 266 307 436V465H217Q174 306 219 204Z","#e2c482");
      for(var i=0;i<5;i++){
        var x=240+i*19,y=219+i*23,r=12+i*7;
        shape("M"+x+" "+y+"v-"+r,null,"#694a35",4+i);
        svg("circle",{cx:x,cy:y-r*1.6,r:r,fill:i%2?"#396c50":"#558351"},g);
        fruit(g,x-r*.45,y-r*1.5,r*.18,i);
      }
      shape("M0 352Q78 298 181 354T300 358V465H0Z","#72984f");
      shape("M17 399Q48 333 35 218L-14 145L-4 108L46 176L68 62L84 111L66 213L132 150L142 172L65 259Q57 344 84 399Z","#84583d",ink,4);
      shape("M43 366L50 254M51 226L73 160",null,"#bd8751",5);
      [[16,53,70],[85,65,57],[25,112,69],[113,119,59],[42,171,56],[8,214,44],[121,178,42]].forEach(function(a,i){
        svg("circle",{cx:a[0],cy:a[1],r:a[2],fill:["#38694e","#548447","#719649"][i%3]},g);
      });
      [[24,25],[79,52],[113,31],[60,96],[133,102],[15,111],[101,147],[35,168],[17,221],[152,142]].forEach(function(a,i){fruit(g,a[0],a[1],11,i);});
      for(i=0;i<7;i++)shape("M"+(82+i*6)+" "+(255+i*24)+"h63",null,"#c08c4b",8);
      [78,141].forEach(function(a){var d="M"+a+" 236l46 190";shape(d,null,ink,12);shape(d,null,"#eeb766",6);});
      shape("M143 395L146 311L189 302L208 392L191 397L170 337L161 395Z","#344e62",ink);
      shape("M143 387L130 395V402H162V388ZM190 389L181 399V406H213L207 389Z","#5b4236",ink);
      // Dalsza ręka biegnie za barkiem, a palce znikają wśród liści.
      shape("M151 250L119 232L123 207Q134 201 131 191L116 186Q108 191 110 204L102 234Q100 244 110 248L146 264Z","#be7749",ink);
      shape("M114 231L119 232L117 237",null,"#884c35",1.6);
      shape("M134 236L160 244L153 270L125 257Z","#b26b29",ink);
      shape("M130 235L136 237L128 258L122 256Z","#c98330",ink);
      shape("M96 191Q99 176 115 178Q127 178 127 192Q118 188 111 200Q102 201 96 191Z","#396c50");
      fruit(g,122,187,11,0);
      shape("M120 200Q126 198 127 193Q133 193 130 200L124 206","#cb8655",ink,2);
      shape("M151 242L163 236L193 249L205 311L138 315L143 269Q142 251 151 242Z","#e1a13d",ink);
      shape("M157 242L162 222L181 221L181 246L170 259Z",skin,ink);
      shape("M185 216L177 191L151 196L150 207L143 217L150 218Q148 238 165 232L180 228Z",skin,ink);
      shape("M169 202L173 216L179 212L181 229Q197 210 184 192Z","#60392d",ink);
      shape("M134 201L149 191L153 174Q168 165 186 177L190 195L207 203Z","#f9ce70",ink);
      shape("M151 186L188 190L190 196L149 193Z","#9a4734",ink);
      svg("circle",{cx:157,cy:211,r:2.5,fill:ink},g);
      shape("M152 224L160 223",null,ink);
      shape("M186 249Q204 247 205 268L200 296L160 298L159 284L184 278L180 263","#e5a645",ink);
      shape("M160 285L147 280Q135 282 141 293L160 297Z",skin,ink);
      fruit(g,145,276,10,0);
      shape("M0 436Q106 394 300 435V465H0Z","#547847");
      crate(g,28,395,.95);
      fruit(g,245,431,13,1);fruit(g,269,422,11,2);
    }
    function panel(g, p, d) {
      svg("rect", { x: p[0], y: PT, width: p[1] - p[0], height: PB - PT, class: "lc-sc-frame" }, g);
      var ticks = [-3, -2, -1, 0, 1, 2, 3].map(function (z) { return { x: xq(p, z), label: String(z) }; });
      axisX(g, p[0], p[1], PB, ticks);
      for (var v = Math.ceil(YMIN / 20) * 20; v <= YMAX; v += 20) {
        svg("text", { x: p[0] - 6, y: yq(v) + 4, "text-anchor": "end", class: "lc-sc-tick" }, g, String(v));
      }
      var zMin = Math.max(-3.8, (YMIN - d.a) / d.b);
      var zMax = Math.min(3.8, (YMAX - d.a) / d.b);
      svg("line", { x1: xq(p, zMin), x2: xq(p, zMax), y1: yq(d.a + zMin * d.b), y2: yq(d.a + zMax * d.b), class: "lc-sc-qqline" }, g);
      var r = d.q.length > 50 ? 2.2 : 4.5;
      for (var i = 0; i < d.q.length; i++) {
        svg("circle", { cx: xq(p, d.q[i]), cy: yq(d.y[i]), r: r, class: "lc-sc-qpt" }, g);
      }
      var rej = d.p < ALPHA;
      svg("text", { x: p[0], y: PB + 44, class: "lc-sc-n" + (rej ? " is-hit" : " is-good") }, g,
        "n = " + d.n + " · W = " + fmt(d.W, 3) + " · " + pEq(d.p));
      svg("text", { x: p[0], y: PB + 64, class: "lc-sc-n" + (rej ? " is-hit" : " is-good") }, g,
        rej ? "odrzucamy normalność" : "brak podstaw do odrzucenia");
    }

    function render() {
      var step = api.step(), g = api.stage;
      g.textContent = ""; api.low.textContent = "";
      var d = POOL[st.k];
      g.setAttribute("transform","translate(0 80)");
      harvest(g,PANELS[0],false);
      panel(g,PANELS[0],d.small);
      if(step===1) orchard(g);
      else {
        harvest(g,PANELS[1],true);
        panel(g,PANELS[1],d.big);
      }
      svg("text", { x: PANELS[1][1], y: PB + 90, "text-anchor": "end", class: "lc-sc-axtitle" }, g,
        "oś pozioma: kwantyl teoretyczny (z) · oś pionowa: masa jabłka (g)");
    }
    return {
      render: render,
      reset: function () { st.k = 0; render(); },
      opt: function () {},
      go: function (done) { st.k = (st.k + 1) % POOL.length; render(); done(); },
      many: function (m, done) { done(); }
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
    var s = svg("svg", { class: "lc-sc-svg", role: "img", viewBox: "0 0 " + W + " " + (cfg.height || H),
      "aria-label": cfg.aria || "Scena doświadczenia i wykres wyników" }, root);
    var api = {
      stage: svg("g", {}, s), low: svg("g", {}, s), fly: svg("g", {}, s),
      step: function () { return Number(stepper.getAttribute("data-lc-step")) || 1; }
    };
    var scene = KINDS[cfg.kind](cfg, api), busy = false;
    var labelBtn = stepper.querySelector("[data-sc-act='go']");
    var labels = labelBtn && labelBtn.getAttribute("data-labels")
      ? JSON.parse(labelBtn.getAttribute("data-labels")) : null;

    function refresh() {
      scene.render();
      stepper.querySelectorAll("[data-sc-act]").forEach(function (b) { b.disabled = busy; });
      if (labels && labelBtn) {
        var span = labelBtn.querySelector("span");
        if (span) span.textContent = labels[Math.min(labels.length, api.step()) - 1];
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
      if (e.target.closest('[data-lc-nav="reset"]')) setTimeout(function () { scene.reset(); refresh(); }, 0);
    });

    new MutationObserver(refresh).observe(stepper, { attributes: true, attributeFilter: ["data-lc-step"] });
  }

  // do testów numerycznych w node (poza przeglądarką)
  if (typeof module !== "undefined" && module.exports) {
    module.exports = { pt: pt, p2: p2, ibeta: ibeta, ttest: ttest };
    return;
  }

  function scan() { document.querySelectorAll(".lc-sc:not([data-ready])").forEach(init); }
  document.addEventListener("DOMContentLoaded", scan);
  new MutationObserver(scan).observe(document.documentElement, { childList: true, subtree: true });
  scan();
})();
