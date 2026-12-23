// Silnik scen wykładu 09 „Analiza drzewa błędów” w przeglądarce, bez serwera R.
//
// Kontener .f9p-scene[data-scene][data-config]; sloty [data-f9p-out="…"],
// przyciski [data-f9p="…"] (R: f9p_scene_ui, f9p_button, f9p_seg w stop_proto_common.R).
// Wbudowane sceny:
//   kadry  — stałe kadry policzone w R (SVG i opis każdego kadru w config.frames);
//            JS tylko przełącza (Wstecz / Dalej).
//   drzewo — kadry albo widoki drzewa błędów: R podaje drzewa (config.trees) i dla
//            każdego kadru listę rysunków (panels: które liście zachodzą, liczby,
//            wyróżnienia); rysuje lcF9.util.tree. config.nav: "kadry" | "seg" | "none".
// Sceny interaktywne rejestrują pliki modules/proto_*.js:
//   lcF9.register({ nazwa: function (cfg, ui, rnd) { return { on: {akcja: fn(btn)}, render: fn }; } });
// ui: root, slot(name), set(name, html) → true gdy treść się zmieniła, ends(f, n).
// Po każdej akcji, ruchu suwaka (input[type=range]) i zmianie pola silnik woła render().
//
// Drzewo (JSON z R: f9p_gate, f9p_leaf):
//   liść    {id, label: [wiersze], sym, ev}          ev — zdarzenie bazowe (powtórzony
//                                                    liść ma inne id i to samo ev)
//   bramka  {id, label: [wiersze], gate: "and" | "or", short, children: [...]}
// Narzędzia rysunkowe i rachunkowe: lcF9.util (testy: tests/js/f9_sceny.test.js).
(function () {
  "use strict";

  function g(x) { return x === 0 ? "0" : String(Number(x.toPrecision(6))); }  // sprintf("%g")
  function esc(s) { return String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;"); }
  function fmt(x, d) { return Number(x).toFixed(d); }  // kropka dziesiętna
  function range(a, b) { var o = []; for (var i = a; i <= b; i++) o.push(i); return o; }
  // Liczba bez końcowych zer, najwyżej d miejsc po kropce (jak f9p_num w R).
  function num(x, d) {
    var s = Number(x).toFixed(d == null ? 6 : d);
    return s.indexOf(".") < 0 ? s : s.replace(/0+$/, "").replace(/\.$/, "");
  }
  // risk_fmt_p() z R/risk_block.R: trzy miejsca, dla małych p dwie cyfry znaczące.
  function fmtP(x) {
    if (!isFinite(x)) return "—";
    var d = 3;
    if (x > 0 && x < 0.01) d = Math.max(3, Math.min(12, Math.ceil(-Math.log10(x)) + 2));
    return x.toFixed(d);
  }

  function svgWrap(w, h, aria, body) {
    return '<svg class="f9p-svg" style="max-width:' + w + 'px" viewBox="0 0 ' + g(w) + " " + g(h) + '" role="img" aria-label="' + esc(aria) + '">' + body + "</svg>";
  }
  function head(name, step) {
    return '<div class="f9p-head"><span class="f9p-name">' + esc(name) + '</span><span class="f9p-step">' + esc(step) + "</span></div>";
  }
  // Przełącznik f9p_seg: zaznacza kliknięty przycisk w jego grupie, zwraca data-value.
  function press(btn) {
    btn.parentNode.querySelectorAll("button").forEach(function (b) { b.setAttribute("aria-pressed", b === btn ? "true" : "false"); });
    return btn.getAttribute("data-value");
  }
  function sliderValue(root, id, fallback) {
    var el = root.querySelector("#" + id);
    return el ? Number(el.value) : fallback;
  }

  // --- Logika i rachunek drzewa ---------------------------------------------------
  function isLeaf(n) { return !n.children || !n.children.length; }
  function evOf(n) { return n.ev || n.id; }
  function walk(n, fn, parent, depth) {
    fn(n, parent || null, depth || 0);
    (n.children || []).forEach(function (c) { walk(c, fn, n, (depth || 0) + 1); });
  }
  function leaves(tree) { var o = []; walk(tree, function (n) { if (isLeaf(n)) o.push(n); }); return o; }
  // Zdarzenia bazowe drzewa bez powtórzeń, w kolejności rysunku.
  function events(tree) {
    var o = [];
    leaves(tree).forEach(function (n) { if (o.indexOf(evOf(n)) < 0) o.push(evOf(n)); });
    return o;
  }
  // Stan każdego węzła przy zachodzących zdarzeniach bazowych lit: {id: true/false}.
  function evalTree(tree, lit) {
    var out = {};
    (function ev(n) {
      var v;
      if (isLeaf(n)) v = lit.indexOf(evOf(n)) >= 0;
      else {
        var k = n.children.map(ev);
        v = n.gate === "and" ? k.every(Boolean) : k.some(Boolean);
      }
      out[n.id] = v;
      return v;
    })(tree);
    return out;
  }
  // Rachunek bramka po bramce (każdy liść traktowany jak niezależny): {id: p}.
  // p: prawdopodobieństwa zdarzeń bazowych według ev. Poprawny, gdy żadne zdarzenie
  // się nie powtarza.
  function probTree(tree, p) {
    var out = {};
    (function pr(n) {
      var v;
      if (isLeaf(n)) v = p[evOf(n)];
      else {
        var k = n.children.map(pr);
        v = n.gate === "and" ? k.reduce(function (a, b) { return a * b; }, 1)
                             : 1 - k.reduce(function (a, b) { return a * (1 - b); }, 1);
      }
      out[n.id] = v;
      return v;
    })(tree);
    return out;
  }
  // Minimalne przekroje: rozwinięcie do sumy iloczynów, idempotentność, pochłanianie.
  function cutSets(tree) {
    function uniq(a) { return a.filter(function (x, i) { return a.indexOf(x) === i; }).sort(); }
    function subset(a, b) { return a.every(function (x) { return b.indexOf(x) >= 0; }); }
    function absorb(sets) {
      var keys = {}, u = [];
      sets.forEach(function (s) { var k = s.join("|"); if (!keys[k]) { keys[k] = 1; u.push(s); } });
      return u.filter(function (s) { return !u.some(function (t) { return t !== s && t.length < s.length && subset(t, s); }); });
    }
    function cs(n) {
      if (isLeaf(n)) return [[evOf(n)]];
      var kids = n.children.map(cs);
      if (n.gate === "or") return absorb([].concat.apply([], kids));
      return absorb(kids.reduce(function (acc, k) {
        var o = [];
        acc.forEach(function (a) { k.forEach(function (b) { o.push(uniq(a.concat(b))); }); });
        return o;
      }, [[]]));
    }
    return cs(tree).sort(function (a, b) { return a.length - b.length || a.join().localeCompare(b.join()); });
  }
  // Dokładne P(suma przekrojów) z zasady włączeń i wyłączeń (zdarzenia niezależne).
  function probCuts(cuts, p) {
    var total = 0, m = cuts.length;
    for (var mask = 1; mask < (1 << m); mask++) {
      var set = [], bits = 0;
      for (var j = 0; j < m; j++) if (mask & (1 << j)) {
        bits++;
        cuts[j].forEach(function (e) { if (set.indexOf(e) < 0) set.push(e); });
      }
      var prod = set.reduce(function (a, e) { return a * p[e]; }, 1);
      total += bits % 2 ? prod : -prod;
    }
    return total;
  }
  // Wszystkie podzbiory listy zdarzeń (do tabeli stanów), od pustego.
  function subsets(evs) {
    var o = [];
    for (var mask = 0; mask < (1 << evs.length); mask++) {
      o.push(evs.filter(function (e, i) { return mask & (1 << (evs.length - 1 - i)); }));
    }
    return o;
  }

  // --- Rysunek drzewa -------------------------------------------------------------
  var GEO = {
    full: { sx: 150, sy: 140, bw: 150, bh: 46, gw: 46, gh: 36, r: 26, padL: 8, padR: 64, padT: 6, leafH: 116, lab: 13, sym: 18 },
    // tight: kilka drzew obok siebie — węższe kolumny, te same napisy.
    tight: { sx: 112, sy: 132, bw: 128, bh: 44, gw: 44, gh: 34, r: 24, padL: 6, padR: 58, padT: 6, leafH: 110, lab: 12, sym: 17 },
    mini: { sx: 50, sy: 62, bw: 44, bh: 20, gw: 22, gh: 17, r: 13, padL: 4, padR: 4, padT: 3, leafH: 30, lab: 0, sym: 11 }
  };
  // Pozycje węzłów: liście zajmują kolejne kolumny, rodzic stoi nad środkiem dzieci.
  function layout(tree, mini) {
    var G = mini === "tight" ? GEO.tight : mini ? GEO.mini : GEO.full, slot = 0, nodes = [], maxY = 0;
    (function place(n, parent, depth) {
      var it = { n: n, parent: parent, depth: depth, leaf: isLeaf(n) };
      nodes.push(it);
      if (it.leaf) it.col = slot++;
      else {
        var kids = n.children.map(function (c) { return place(c, it, depth + 1); });
        it.kids = kids;
        it.col = (kids[0].col + kids[kids.length - 1].col) / 2;
      }
      it.y = G.padT + depth * G.sy;
      maxY = Math.max(maxY, it.y + (it.leaf ? G.leafH : G.bh + 8 + G.gh));
      return it;
    })(tree, null, 0);
    nodes.forEach(function (it) { it.x = G.padL + (it.col + 0.5) * G.sx; });
    return { nodes: nodes, w: G.padL + slot * G.sx + G.padR, h: maxY + 4, G: G };
  }
  function gatePath(kind, cx, yt, G) {
    var w = G.gw / 2, yb = yt + G.gh;
    if (kind === "and") {
      return "M" + g(cx - w) + "," + g(yb) + " L" + g(cx - w) + "," + g(yt + w) + " A" + g(w) + " " + g(w) + " 0 0 1 " +
        g(cx + w) + "," + g(yt + w) + " L" + g(cx + w) + "," + g(yb) + " Z";
    }
    return "M" + g(cx - w) + "," + g(yb) + " Q" + g(cx - w) + "," + g(yt + G.gh * 0.3) + " " + g(cx) + "," + g(yt) +
      " Q" + g(cx + w) + "," + g(yt + G.gh * 0.3) + " " + g(cx + w) + "," + g(yb) +
      " Q" + g(cx) + "," + g(yb - G.gh * 0.3) + " " + g(cx - w) + "," + g(yb) + " Z";
  }
  // Symbole wspólne dla drzew, schematów instalacji i kart.
  const icons = (() => {
    const flame = '<path fill="#e05229" stroke="none" d="M-9 12Q-19 4-10-6L-7-1Q1-8-3-18Q8-13 8-4L12-9Q19 5 8 12Z"/>' +
      '<path fill="#ffce88" stroke="none" d="M-5 12Q-9 7 0-5L3 3L6 0Q11 7 4 12Z"/>';
    const icons = {
      TOP: '<path fill="#eab478" d="M-19 14V-2L0-10L19-2V14Z"/><path fill="#365475" d="M-14 14V2H-3V14M3 14V2H14V14"/>' +
        '<g transform="translate(2 -7) scale(.8)">' + flame + '</g>',
      M: '<path fill="#adcfd6" d="M0-17L15-11Q15 9 0 18Q-15 9-15-11Z"/><path stroke="#942728" stroke-width="4" d="M-6-7L6 6M6-7L-6 6"/>',
      I: flame,
      D: '<path fill="#98bfce" d="M-18-6H18L14 5Q0 15-14 5Z"/><ellipse cy="-6" rx="18" ry="6" fill="#f3fbfd"/><ellipse cy="-6" rx="6" ry="2" fill="#609aa9"/><path d="M-9 1V5M-3 2V7M3 2V7M9 1V5"/>',
      S: '<path fill="#98bfce" d="M-19 0H19V9H-19Z"/><path fill="#fffdf3" d="M-11-4L11 13V-4L-11 13Z"/><path d="M0-10V3"/><rect x="-12" y="-15" width="24" height="6" rx="2" fill="#ed8544"/>'
    };
    return Object.assign(icons, {
      and: '<path fill="#adcfd6" d="M-15 13V0a15 15 0 0 1 30 0V13Z"/><path d="M-8 13V19M8 13V19"/>',
      or: '<path fill="#adcfd6" d="M-16 14Q-16-9 0-17Q16-9 16 14Q0 5-16 14Z"/><path d="M-8 11V19M8 11V19"/>',
      repeat: '<circle cx="-6" r="12" fill="#adcfd6"/><circle cx="6" r="12" fill="#f3c683" fill-opacity=".72"/>',
      subset: '<circle r="17" fill="#adcfd6"/><circle cx="4" r="8" fill="#f3c683"/>',
      valve: '<path fill="#94b7c2" d="M-19 6H19V15H-19Z"/><path fill="#ffe5ab" d="M-11 3L11 18V3L-11 18Z"/><path d="M0-6V10" stroke-width="3"/>'+
        '<circle cy="-7" r="10" fill="#fff3db"/><path stroke="#bc3026" stroke-width="3" d="M-9-7H9M0-16V2"/>'+
        '<circle cy="-7" r="10" stroke="#bc3026" stroke-width="4" fill="none"/><circle cy="-7" r="2" fill="#ffd47a"/>',
      power: '<path fill="#ffbc58" d="M1-18L-14 3H-2L-6 18L15-6H4L9-18Z"/>',
      panel: '<path fill="#a8cbd3" d="M-15-17H15V17H-15Z"/><path fill="#ffce88" d="M0-12L-11 5H11Z"/><path d="M0-6V-2M0 1v1M-7 11H7"/>',
      fan: '<circle r="18" fill="#ecf7f6"/>'+[0,120,240].map(a=>'<path transform="rotate('+a+')" fill="#6ba6b7" d="M0 0Q-16-16 1-15Q11-13 0 0Z"/>').join('')+'<circle r="4" fill="#ffb562"/>',
      signal: '<path fill="none" d="M-16-5Q0-21 16-5M-10 1Q0-9 10 1M-4 7Q0 3 4 7"/><circle cy="13" r="2"/><path stroke="#b53a2a" stroke-width="4" d="M-14 15L14-15"/>',
      nut: '<path fill="#eab478" d="M-3-7C8-27 28-6 10 3C3 6 6 19-9 16C-22 13-19-3-3-7Z"/><path d="M-10 3L-4 9M-11 10L-3 2M4-9L10-3"/>',
      heat: '<path fill="#fff" d="M-5 1V-12a5 5 0 0 1 10 0V1a9 9 0 1 1-10 0Z"/><circle fill="#e05229" cy="8" r="5"/><path stroke="#e05229" stroke-width="4" d="M0 7V-7"/><path d="M9-12H15M9-6H13"/>',
      check: '<path fill="#fffaf0" d="M-13-14H13V17H-13Z"/><path fill="#98bfce" d="M-6-17H6V-10H-6Z"/><path fill="none" stroke="#317667" stroke-width="4" d="M-7 3L-2 8L8-3"/>',
      lab: '<path fill="#d6ebed" d="M-6-16V-5L-17 14Q-17 17-11 17H12Q18 17 16 13L6-5V-16Z"/><path fill="#59a9aa" d="M-9 3H9L15 14H-15Z"/><path d="M-10-16H10"/>',
      pill: '<g transform="rotate(40)"><rect x="-9" y="-18" width="18" height="36" rx="9" fill="#fff"/><path fill="#e56a46" d="M-9 0H9V9a9 9 0 0 1-18 0Z"/></g>',
      scan: '<path stroke-width="3" d="M-14-10V10M-8-10V10M0-10V10M5-10V10M14-10V10"/><path stroke="#ec6239" stroke-width="3" d="M-19 0H19"/>',
      tank: '<path fill="#acd1db" d="M-16-11H16V12Q0 21-16 12Z"/><ellipse cy="-11" rx="16" ry="5" fill="#faf7ec"/><path stroke="#d65932" stroke-width="5" d="M-15 2Q0 7 15 2" fill="none"/>',
      gauge: '<circle r="17" fill="#fdf9ea"/><path d="M-12 0A12 12 0 0 1 12 0" fill="none" stroke="#db7440" stroke-width="4"/><path d="M0 4L8-5" stroke-width="3"/><circle cy="4" r="3"/>',
      lock: '<path d="M-9 0V-8a9 9 0 0 1 18 0V0" fill="none" stroke-width="4"/><path fill="#ffbc58" d="M-14-2H14V16H-14Z"/><path stroke-width="4" d="M0 4V10"/>',
      person: '<circle cy="-7" r="9" fill="#f0bc86"/><path fill="#609aa9" d="M-16 16Q-15 3 0 3Q15 3 16 16Z"/><path fill="#ffbc58" d="M-13-8Q0-27 13-8Z"/>',
      line: '<rect x="-18" y="1" width="36" height="13" rx="6" fill="#adcfd6"/><path fill="#eab478" d="M-12 0V-13H0V0M3 0V-13H15V0"/><path stroke-width="4" d="M-11 7h1M0 7h1M10 7h1"/>'
    });
  })();
  function icon(key, x, y, scale = 1) {
    return icons[key] ? '<g aria-hidden="true" class="f9p-event-icon" transform="translate('+x+' '+y+') scale('+scale+')" fill="none" stroke="var(--upwr-ink)" stroke-width="2" stroke-linejoin="round" stroke-linecap="round">'+icons[key]+'</g>' : '';
  }
  // Litery zdarzeń mają różne znaczenie w różnych studiach przypadku.
  const subjects = [
    [/pożar/i,'TOP'], [/zapłon/i,'I'], [/zabezpieczenia|gaszenie/i,'M'],
    [/brak (prądu|zasilania)|zwarcie|iskra|spawalnicze/i,'power'], [/czujka/i,'D'],
    [/zawór|instalacj/i,'S'], [/sygnał/i,'signal'], [/rozdzielnica/i,'panel'],
    [/wentylator|chłodzenie/i,'fan'], [/orzech/i,'nut'], [/partia|na linii|w produkcji/i,'line'],
    [/prażenie|czujnik/i,'heat'], [/badanie/i,'lab'], [/skan/i,'scan'],
    [/lekarz|farmaceuta|operator/i,'person'], [/lek |apteka|pacjent|łóżku/i,'pill'],
    [/zbiornik|dostawa|napełnianie/i,'tank'], [/blokada|zablokowany/i,'lock'],
    [/wyłącznik/i,'power'], [/wskaźnik|pływak|kalibracji|nastawa/i,'gauge'],
    [/przegląd|test|kontrola|dziennik|zlecenia/i,'check']
  ];
  function eventIcon(it, G) {
    const label = [].concat(it.n.label || []).join(' ');
    if (it.n.id === "V" && /zawór/i.test(label)) return icon("valve", it.x - G.r - 27, it.y + G.r + 2);
    const match = subjects.find(([pattern]) => pattern.test(label));
    if (!match) return '';
    const scale = G === GEO.tight ? .76 : 1;
    const x = it.x - (it.leaf ? G.r : G.bw / 2) - 27 * scale;
    const y = it.y + (it.leaf ? G.r + 2 : G.bh / 2);
    return icon(match[1], x, y, scale);
  }
  // Rysunek drzewa jako <svg>. view: {lit, no, mark, dim, ghost, hide, values, p, mini};
  // opts.click — nazwa akcji: liście stają się klikalne (data-f9p, data-value = ev).
  function tree(spec, view, opts) {
    view = view || {}; opts = opts || {};
    var L = layout(spec, view.mini ? true : view.tight ? "tight" : false), G = L.G, mini = !!view.mini;
    var on = evalTree(spec, view.lit || []);
    function has(list, it) { return !!list && (list.indexOf(it.n.id) >= 0 || (it.leaf && list.indexOf(evOf(it.n)) >= 0)); }
    function hidden(it) { return has(view.hide, it); }
    var edges = "", body = "";
    L.nodes.forEach(function (it) {
      if (it.leaf || hidden(it)) return;
      var yb = it.y + G.bh + 8 + G.gh, bus = it.y + G.sy - (mini ? 8 : 16);
      it.kids.forEach(function (c) {
        if (hidden(c)) return;
        var cls = "f9p-edge" + (on[c.n.id] ? " is-on" : "") + (has(view.ghost, c) ? " is-ghost" : "") + (has(view.dim, c) ? " is-dim" : "");
        var d = "M" + g(it.x) + "," + g(yb - 6) + " V" + g(bus) + " H" + g(c.x) + " V" + g(c.y + 2);
        // Zapalone gałęzie rysujemy na wierzchu.
        if (on[c.n.id]) edges += '<path class="' + cls + '" d="' + d + '"/>';
        else edges = '<path class="' + cls + '" d="' + d + '"/>' + edges;
      });
    });
    L.nodes.forEach(function (it) {
      if (hidden(it)) return;
      var n = it.n, cls = "f9p-node" + (on[n.id] ? " is-on" : "") + (has(view.no, it) ? " is-no" : "") +
        (has(view.mark, it) ? " is-mark" : "") + (has(view.dim, it) ? " is-dim" : "") + (has(view.ghost, it) ? " is-ghost" : "");
      var lines = n.label || [], s = mini || opts.icons === false ? "" : eventIcon(it, G), i;
      if (it.leaf) {
        var cy = it.y + G.r + 2, click = opts.click ? ' data-f9p="' + esc(opts.click) + '" data-value="' + esc(evOf(n)) + '" role="button" tabindex="0"' : "";
        s += '<circle class="f9p-shape" cx="' + g(it.x) + '" cy="' + g(cy) + '" r="' + g(G.r) + '"/>' +
          '<text class="f9p-sym" x="' + g(it.x) + '" y="' + g(cy + G.sym * 0.36) + '" font-size="' + G.sym + '">' + esc(n.sym || n.id) + "</text>";
        if (!mini) {
          for (i = 0; i < lines.length; i++) {
            s += '<text class="f9p-lab" x="' + g(it.x) + '" y="' + g(it.y + 2 * G.r + 22 + i * 16) + '">' + esc(lines[i]) + "</text>";
          }
          var pv = view.p && view.p[n.id] != null ? view.p[n.id] : (view.p && view.p[evOf(n)]);
          if (pv != null) s += '<text class="f9p-pv" x="' + g(it.x) + '" y="' + g(it.y + 2 * G.r + 22 + lines.length * 16 + 4) + '">' + esc(pv) + "</text>";
        }
        body += '<g class="' + cls + '"' + click + ">" + s + "</g>";
      } else {
        var gy = it.y + G.bh + 8;
        s += '<rect class="f9p-shape" x="' + g(it.x - G.bw / 2) + '" y="' + g(it.y) + '" width="' + g(G.bw) + '" height="' + g(G.bh) + '" rx="' + (mini ? 3 : 5) + '"/>';
        if (mini) {
          s += '<text class="f9p-sym" x="' + g(it.x) + '" y="' + g(it.y + G.bh * 0.72) + '" font-size="' + (G.sym - 1) + '">' + esc(n.short || n.id) + "</text>";
        } else {
          var y0 = it.y + G.bh / 2 + 5 - (lines.length - 1) * 8;
          for (i = 0; i < lines.length; i++) {
            s += '<text class="f9p-lab" x="' + g(it.x) + '" y="' + g(y0 + i * 16) + '" style="font-size:' + G.lab + 'px"' + (it.depth === 0 ? ' font-weight="700"' : "") + ">" + esc(lines[i]) + "</text>";
          }
        }
        s += '<line class="f9p-edge' + (on[n.id] ? " is-on" : "") + '" x1="' + g(it.x) + '" x2="' + g(it.x) + '" y1="' + g(it.y + G.bh) + '" y2="' + g(gy + 2) + '"/>' +
          '<path class="f9p-gate" d="' + gatePath(n.gate, it.x, gy, G) + '"/>';
        if (!mini) {
          s += '<text class="f9p-gate-t" x="' + g(it.x) + '" y="' + g(gy + G.gh * (n.gate === "and" ? 0.68 : 0.62)) + '">' + (n.gate === "and" ? "AND" : "OR") + "</text>";
          var val = view.values && view.values[n.id];
          if (val != null) s += '<text class="f9p-val" x="' + g(it.x + G.gw / 2 + 8) + '" y="' + g(gy + G.gh / 2 + 5) + '">' + esc(val) + "</text>";
        }
        body += '<g class="' + cls + '">' + s + "</g>";
      }
    });
    var lit = (view.lit || []).join(", ");
    var aria = opts.aria || ("Drzewo błędów: " + (spec.label || []).join(" ") + (lit ? "; zachodzą zdarzenia: " + lit : "") + ".");
    var out = svgWrap(L.w, L.h, aria, edges + body);
    return view.maxWidth ? out.replace("max-width:" + L.w + "px", "max-width:" + view.maxWidth + "px") : out;
  }
  // Jeden rysunek kadru: tytuł, drzewo (albo gotowy SVG z R) i wiersz pod spodem.
  function panel(trees, v, opts) {
    var pic = v.svg || tree(trees[v.tree || "main"], v, opts);
    return '<div class="f9p-cell' + (v.hit ? " is-hit" : "") + '"' + (v.grow ? ' style="flex-grow:' + Number(v.grow) + '"' : "") + ">" + (v.title ? "<h4>" + esc(v.title) + "</h4>" : "") + pic +
      (v.note ? '<p class="f9p-note">' + esc(v.note) + "</p>" : "") +
      (v.noteHtml ? '<div class="f9p-note">' + v.noteHtml + "</div>" : "") + "</div>";
  }
  function panels(trees, list, opts) {
    var mini = list.length && list.every(function (v) { return v.mini; });
    // Kilka rysunków w jednym kadrze: drzewa w węższej geometrii.
    if (list.length > 1) list.forEach(function (v) { if (!v.mini) v.tight = true; });
    return '<div class="f9p-row' + (mini ? " is-mini" : "") + '">' + list.map(function (v) { return panel(trees, v, opts); }).join("") + "</div>";
  }

  var scenes = {
    // Kadry policzone w R: config.frames = [{name, svg, body}].
    kadry: function (cfg, ui) {
      var f = 0, n = cfg.frames.length;
      return {
        on: {
          prev: function () { f = Math.max(0, f - 1); },
          next: function () { f = Math.min(n - 1, f + 1); }
        },
        render: function () {
          var fr = cfg.frames[f];
          ui.set("head", head(fr.name, "Kadr " + (f + 1) + " z " + n));
          ui.set("stage", fr.svg);
          ui.set("body", fr.body);
          ui.ends(f, n);
        }
      };
    },
    // Kadry albo widoki drzewa: config = {trees, frames: [{name, body, panels}], nav}.
    drzewo: function (cfg, ui) {
      var f = 0, n = cfg.frames.length;
      return {
        on: {
          prev: function () { f = Math.max(0, f - 1); },
          next: function () { f = Math.min(n - 1, f + 1); },
          view: function (btn) { f = Number(press(btn)); }
        },
        render: function () {
          var fr = cfg.frames[f];
          if (cfg.nav === "kadry") ui.set("head", head(fr.name, "Kadr " + (f + 1) + " z " + n));
          const approved = ui.root?.closest(".st-approved-b");
          const id = ui.root?.closest("[data-proto]")?.dataset.proto;
          const intro = id && f < 2 ? window.f9Story(id, f) : "";
          ui.set("stage", intro + panels(cfg.trees, fr.panels, {icons: !!approved}));
          ui.set("body", fr.body || "");
          ui.ends(f, n);
        }
      };
    }
  };

  function decorateStage(root, stage) {
    const id = root.closest("[data-proto]")?.dataset.proto;
    if (id === "P7") stage.querySelectorAll("rect.f9p-paper").forEach(box => {
      const x = Number(box.getAttribute("x")), y = Number(box.getAttribute("y"));
      box.nextElementSibling.setAttribute("x", x + 78);
      box.nextElementSibling.nextElementSibling.setAttribute("x", x + 78);
      box.insertAdjacentHTML("afterend", icon("fan", x + 16, y + 27, .61));
    });
    if (id === "P24") {
      const table = stage.querySelector("svg");
      if (!table) return;
      table.querySelectorAll('text[x="10"]').forEach(label => label.setAttribute("x", 43));
      ["I","D","S"].forEach((key,i) => table.insertAdjacentHTML("beforeend", icon(key, 19, 67 + i * 50, .78)));
    }
  }

  function init(root) {
    if (root.dataset.ready) return;
    var make = scenes[root.getAttribute("data-scene")];
    if (!make) return;
    root.dataset.ready = "1";
    var cfg = JSON.parse(root.getAttribute("data-config") || "{}");
    if (root.dataset.scene === "eksplorator") {
      const id = root.closest("[data-proto]").dataset.proto;
      root.insertAdjacentHTML("afterbegin", window.f9Story(id));
    }
    var ui = {
      root: root,
      slot: function (name) { return root.querySelector('[data-f9p-out="' + name + '"]'); },
      set: function (name, html) {
        var el = ui.slot(name);
        if (!el || el.innerHTML === html) return false;
        el.innerHTML = html;
        if (name === "stage") decorateStage(root, el);
        return true;
      },
      ends: function (f, n) {
        var prev = root.querySelector('[data-f9p="prev"]'), next = root.querySelector('[data-f9p="next"]');
        if (prev) prev.disabled = f === 0;
        if (next) next.disabled = f === n - 1;
      }
    };
    var scene = make(cfg, ui, Math.random);
    function act(el) {
      if (!el || !root.contains(el) || el.disabled) return;
      var fn = scene.on && scene.on[el.getAttribute("data-f9p")];
      if (!fn) return;
      fn(el);
      scene.render();
    }
    root.addEventListener("click", function (e) { act(e.target.closest && e.target.closest("[data-f9p]")); });
    // Klikalne węzły SVG (role=button) działają też z klawiatury.
    root.addEventListener("keydown", function (e) {
      if (e.key !== "Enter" && e.key !== " ") return;
      var el = e.target.closest && e.target.closest('[data-f9p][role="button"]');
      if (el) { e.preventDefault(); act(el); }
    });
    function outputs() {
      root.querySelectorAll("output[data-value]").forEach(function (out) {
        var input = root.querySelector("#" + out.getAttribute("data-value"));
        if (input) out.textContent = input.value;
      });
    }
    root.addEventListener("input", function (e) { if (e.target.type === "range") { outputs(); scene.render(); } });
    root.addEventListener("change", function (e) { if (e.target.type !== "range") scene.render(); });
    scene.render();
  }

  const cardIcons = {
    "Dwa minimalne przekroje drzewa Bananpolu": ["D","S"],
    "Dwie reguły porządkowania": ["repeat","subset"],
    "Trzy studia przypadków": ["nut","pill","tank"],
    "Pięć reguł drzewa błędów": ["check","and","or","repeat","M"]
  };
  function decorateCards(svg) {
    const keys = cardIcons[svg.getAttribute("aria-label")];
    if (!keys) return;
    svg.querySelectorAll("rect.f9p-paper").forEach((card,i) => {
      svg.insertAdjacentHTML("beforeend", icon(keys[i], Number(card.getAttribute("x"))+40, Number(card.getAttribute("y"))+94, .88));
    });
    svg.dataset.cardsReady = "1";
  }
  function scan() {
    if (typeof document === "undefined") return;
    document.querySelectorAll(".f9p-scene:not([data-ready])").forEach(init);
    document.querySelectorAll(".st-approved-b > svg.f9p-svg:not([data-cards-ready])").forEach(decorateCards);
  }
  function register(more) {
    Object.keys(more).forEach(function (k) { scenes[k] = more[k]; });
    scan();
  }

  (typeof window !== "undefined" ? window : globalThis).lcF9 = {
    register: register, scenes: scenes, init: init,
    util: { g: g, esc: esc, fmt: fmt, num: num, range: range, fmtP: fmtP, svgWrap: svgWrap, head: head,
            press: press, sliderValue: sliderValue, isLeaf: isLeaf, evOf: evOf, walk: walk, leaves: leaves,
            events: events, evalTree: evalTree, probTree: probTree, cutSets: cutSets, probCuts: probCuts,
            subsets: subsets, icon: icon, layout: layout, tree: tree, panel: panel, panels: panels }
  };

  if (typeof document === "undefined") return;
  document.addEventListener("DOMContentLoaded", scan);
  new MutationObserver(scan).observe(document.documentElement, { childList: true, subtree: true });
  scan();
})();
