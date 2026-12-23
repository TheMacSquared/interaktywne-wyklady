// Gra Monty Halla „Idź na całość” w przeglądarce, bez serwera R (dawniej
// monty_server.R). Kontener .w2-monty: sloty [data-mt="controls|doors|feedback"],
// panel symulacji [data-mt="sim"] z ryciną lcSF „w2_monty” (odsetek wygranych).
// Stan gry i symulacji trzyma kontener (root.__monty); rycina czyta go w prepare.
// Scena SVG ma własne oświetlenie w obu motywach.
// Funkcje gry są w window.lcW2Monty (testy: tests/js/w2_monty.test.js).
(function () {
  "use strict";
  var root = typeof window !== "undefined" ? window : globalThis;

  function pct(x) { return (100 * x).toFixed(1) + "%"; }  // scales::percent(x, accuracy = 0.1)
  function big(n) { return String(n).replace(/\B(?=(\d{3})+(?!\d))/g, " "); }
  function int3(rnd) { return 1 + Math.floor(rnd() * 3); }

  // --- Logika gry (jak warunki_monty_server w R) ---------------------------------

  function newGame(rnd) { return { prize: int3(rnd), chosen: null, opened: null, fin: null, strategy: null }; }
  function choose(g, door, rnd) {
    var zonks = [1, 2, 3].filter(function (k) { return k !== door && k !== g.prize; });
    g.chosen = door; g.opened = zonks[Math.floor(rnd() * zonks.length)]; g.fin = null; g.strategy = null;
  }
  function stay(g) { if (g.opened == null) return; g.fin = g.chosen; g.strategy = "pozostanie"; }
  function change(g) { if (g.opened == null) return; g.fin = 6 - g.chosen - g.opened; g.strategy = "zmiana"; }
  // Dograne partie: nagroda i pierwszy wybór losowe; „zostaję” wygrywa, gdy się pokrywają.
  function addGames(sim, n, rnd) {
    for (var i = 0; i < n; i++) { if (int3(rnd) === int3(rnd)) sim.stay++; else sim.sw++; }
    sim.n += n;
  }

  // Scena ma stałą geometrię. Trafienia obsługują natywne przyciski nad drzwiami.
  function presenter(g) {
    const won = g.fin != null && g.fin === g.prize;
    const smile = g.fin != null && !won ? 'M99 104q6-5 12-1' : 'M97 99q6 7 14 2';
    const arm = g.opened == null
      ? '<path fill="#354c72" d="M111 142Q126 137 132 161L145 215L123 221Z"/>'
      : '<path fill="#ecaa78" d="M152 146l12-17 26-9q6 2 0 7l-14 6 6 2q2 11-21 13Z"/><path fill="#fff5df" d="M143 144l13-10 10 16-11 9Z"/><path fill="#354c72" d="M107 137Q120 129 136 153L148 140 162 157 139 183Q133 188 126 181L110 161Z"/>';
    return `<g stroke="#142438" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">
      ${arm}
      <path fill="#253751" d="M48 211H129L139 305H104L90 241 78 305H39Z"/>
      <path fill="#101d32" d="M38 294H77L93 303V310H37ZM103 294H139L157 303V310H103Z"/>
      <path fill="#3c5983" d="M42 228L39 157Q38 132 73 125H103Q128 129 129 156L137 225L110 231L99 212L89 232Z"/>
      <path fill="#fff8e6" d="M71 126L98 195L109 129Z"/>
      <path fill="#233854" d="M71 125L52 147L68 150L62 159L98 201ZM107 126L122 146L113 150L120 158L98 201Z"/>
      <path fill="#efb17f" d="M72 127V100Q51 86 66 54L108 51L115 83L123 92L115 94Q116 117 101 116L98 130L90 137Z"/>
      <path fill="#342b37" d="M73 105Q48 92 55 59Q57 44 71 43Q97 22 119 43Q126 56 113 65L86 62L81 85Q65 74 73 95Z"/>
      <path fill="none" d="M99 74l9-1${smile}"/><circle cx="105" cy="82" r="2"/>
      <path fill="#d84e48" d="M78 129L92 135L105 128V144L92 139L79 145Z"/>
      <path stroke="#fff1cd" d="M110 175l11-2"/>
      <path stroke-width="9" d="M74 183L108 124"/><circle fill="#728a9d" cx="110" cy="120" r="10"/>
      <path fill="#efb17f" d="M61 171L80 150Q89 145 94 156L93 164L75 184Z"/>
      <path fill="#fff8e6" d="M54 174L66 162L82 178L72 191Z"/>
      <path fill="#486991" d="M54 143Q37 141 34 162L28 194Q31 214 48 207L77 184L61 165L53 171"/>
    </g>`;
  }

  const zonk = `<g stroke="#162639" stroke-width="3" stroke-linejoin="round" fill="#35455a">
    <path d="M24 26L19-24Q17-45 38-41" fill="none" stroke-width="11"/>
    <path d="M-31 34Q-35-16 0-23Q34-18 29 34Z"/><ellipse cy="15" rx="15" ry="20" fill="#fff1ce"/>
    <path d="M-31-31L-33-68L-12-52H13L34-68L30-29Q28-6 0-6Q-30-6-31-31Z"/>
    <path fill="#f3a286" stroke="none" d="M-28-58L-17-48L-27-45ZM28-58L17-48L27-45Z"/>
    ${[-13,13].map(x=>`<circle cx="${x}" cy="-34" r="9" fill="#ffda77"/><ellipse cx="${x}" cy="-34" rx="2" ry="5"/><ellipse cx="${x}" cy="32" rx="10" ry="6" fill="#fff1ce"/>`).join('')}
    <path fill="#f3a286" d="M-5-23H5L0-17Z"/><path stroke="#fff1ce" stroke-width="2" d="M-15-21l-26-4M-15-17l-26 5M15-21l26-4M15-17l26 5"/>
  </g>`;
  const car = `<g stroke="#162639" stroke-width="3" stroke-linejoin="round">
    <path fill="#162639" d="M-57 12H-35V35H-57ZM35 12H57V35H35Z"/>
    <path fill="#e2513d" d="M-62 23V-6L-49-16L-37-44Q0-52 37-44L49-16L62-6V23Z"/>
    <path fill="#91cddd" d="M-41-16L-32-39H32L41-16Z"/><path fill="#e0f2ed" stroke="none" d="M-32-18L-14-37H0L-18-18Z"/>
    <path fill="#fff6c1" d="M-55-6L-27-1L-30 7H-53ZM55-6L27-1L30 7H53Z"/>
    <path fill="#233854" d="M-23 6H23L18 17H-18Z"/>
  </g>`;

  function doorsHtml(g) {
    const first = g.chosen == null;
    const choices = [1,2,3];
    const center = d=>303+(d-1)*218;
    const stage = choices.map(d=>{
      const open = g.fin != null || g.opened === d;
      const selected = (g.fin || g.chosen) === d;
      const gold = selected ? '#ffcf55' : '#9db9ca';
      const prize = open && d === g.prize;
      return `<g transform="translate(${center(d)} 0)">
        <path fill="${open?'#ffdc86':'#92d3ec'}" opacity="${open?'.32':'.14'}" d="M-22 15H22L115 278H-115Z"/>
        <ellipse cy="19" rx="23" ry="8" fill="#fff1bb"/>
        <ellipse cy="280" rx="103" ry="23" fill="${selected?'#ffc654':'#182b42'}"/>
        <ellipse cy="275" rx="99" ry="19" fill="#547599"/>
        <rect x="-86" y="67" width="172" height="208" rx="9" fill="#14273f" stroke="${gold}" stroke-width="${selected?7:3}"/>
        ${open ? `<path fill="${prize?'#f8c763':'#a3d4d9'}" d="M-77 77H77V263H-77Z"/>
          <path fill="#fff5cb" opacity=".45" d="M0 220L-76 85V151ZM0 220L76 85V151ZM0 220L-16 77H16Z"/>
          <ellipse cy="243" rx="69" ry="10" fill="#20354b" opacity=".3"/>
          <g transform="translate(0 204)">${prize?car:zonk}</g>` :
          `<rect x="-76" y="78" width="152" height="186" rx="3" fill="${selected?'#8e3044':'#32547d'}"/>
          <path fill="none" stroke="${gold}" stroke-width="2" d="M-66 254V89H66V254Z"/>
          <circle cy="171" r="47" fill="#1c324f" stroke="#f4c163" stroke-width="3"/>
          <text y="194" font-size="68" font-weight="800" fill="#ffda78">${d}</text>`}
        ${open || selected ? `<rect x="-76" y="39" width="152" height="37" rx="5" fill="${selected?'#ffcf55':'#fef4d4'}"/><text y="65" font-size="21" font-weight="700" fill="#192d46">${open?d+' · '+(prize?'Nagroda':'Zonk'):'Twój wybór'}</text>` : ''}
        ${selected?'<path fill="#ffcf55" stroke="#18283f" stroke-width="3" d="M-18 303L0 282L18 303Z"/>':''}
      </g>`;
    }).join('');
    const buttons = first ? choices.map(d=>`<button type="button" class="mt-gate" data-mt-act="door${d}" aria-label="Bramka ${d}" style="left:${(center(d)-86)/9}%"></button>`).join('') : '';
    return `<div class="mt-studio"><svg viewBox="0 0 900 330" text-anchor="middle" role="img" aria-label="Studio teleturnieju. ${first?'Trzy zamknięte bramki.':g.fin?'Twój wybór '+g.fin+', samochód za bramką '+g.prize+'.':'Wybrano '+g.chosen+', Zonk za bramką '+g.opened+'.'}">
      <path fill="#14283f" d="M0 0H900V330H0Z"/>
      <path fill="#244266" d="M0 12H900V249H0Z"/>
      ${Array.from({length:24},(_,i)=>`<path stroke="#385777" stroke-width="14" d="M${i*40} 12v232"/>`).join('')}
      <path fill="#385679" d="M0 249H900V330H0Z"/>
      <path stroke="#a3d4e5" stroke-width="3" fill="none" d="M0 246H900M0 314Q450 336 900 314"/>
      <path fill="#893247" d="M0 0H163Q102 128 0 180ZM900 0H808Q844 108 900 135Z"/>
      <path fill="#b34b58" d="M0 0H112Q75 99 0 150ZM900 0H842Q863 77 900 108Z"/>
      <path stroke="#edba63" stroke-width="4" d="M0 11H900"/>
      ${stage}<ellipse cx="92" cy="307" rx="87" ry="12" fill="#192e48"/>${presenter(g)}
    </svg>${buttons}</div>`;
  }

  // --- Sterowanie i komunikaty -----------------------------------------------------

  var RESET = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" aria-hidden="true" focusable="false">' +
    '<path d="M3 12a9 9 0 1 0 3-6.7"></path><path d="M3 4v5h5"></path></svg>';
  function button(act, label) { return '<button type="button" class="lc-action is-solid" data-mt-act="' + act + '"><span>' + label + "</span></button>"; }
  function controlsHtml(g) {
    function head(step, title) { return '<div class="lc-eyebrow">Krok ' + step + " z 3</div><h4>" + title + "</h4>"; }
    if (g.chosen == null) {
      return head(1, "Wybierz jedną bramkę") + "<p>Za jedną jest nagroda, za dwiema pozostałymi — Zonk.</p>";
    }
    if (g.fin == null) {
      return head(2, "Wybrałeś bramkę " + g.chosen) +
        "<p>Prowadzący wiedział, gdzie jest nagroda, i odsłonił Zonka za bramką " + g.opened + ".</p><p>Co robisz z nową informacją?</p>" +
        '<div class="lc-toolbar">' + button("stay", "Zostaję przy wyborze") + button("switch", "Zmieniam bramkę") + "</div>";
    }
    return head(3, "Sprawdź wynik i zagraj ponownie") +
      '<button type="button" class="lc-action is-ghost is-icon" data-mt-act="new" aria-label="Nowa gra" title="Nowa gra">' + RESET + "</button>";
  }
  function feedbackHtml(g) {
    if (g.opened == null) return "";
    if (g.fin == null) {
      return '<div class="lc-status" role="status" aria-live="polite"><strong>Nowa informacja:</strong> bramka ' + g.opened +
        " na pewno nie zawiera nagrody. Zostajesz czy zmieniasz?</div>";
    }
    var won = g.fin === g.prize;
    return '<div class="lc-status" role="status" aria-live="polite"><span class="lc-status-' + (won ? "ok" : "warning") + '"><strong>' +
      (won ? "Nagroda!" : "Zonk.") + "</strong></span> Strategia: " + g.strategy + ". Nagroda była za bramką " + g.prize +
      ". Jedna gra nie rozstrzyga, która strategia jest lepsza — uruchom symulację.</div>";
  }

  root.lcW2Monty = { newGame: newGame, choose: choose, stay: stay, change: change, addGames: addGames,
                     doorsHtml: doorsHtml, controlsHtml: controlsHtml, feedbackHtml: feedbackHtml, pct: pct };
  if (typeof document === "undefined") return;

  function init(box) {
    if (box.dataset.ready) return;
    box.dataset.ready = "1";
    var rnd = Math.random, M = box.__monty = { g: newGame(rnd), sim: { n: 0, stay: 0, sw: 0 } };
    function slot(n) { return box.querySelector('[data-mt="' + n + '"]'); }
    // Rycina lcSF przerysowuje się po zdarzeniu na swojej kontrolce (ukryte pole).
    function redrawChart() {
      var t = box.querySelector('[data-mt="tick"]');
      if (t) t.dispatchEvent(new Event("input", { bubbles: true }));
    }
    function render() {
      slot("controls").innerHTML = controlsHtml(M.g);
      slot("doors").innerHTML = doorsHtml(M.g);
      slot("feedback").innerHTML = feedbackHtml(M.g);
      slot("sim").hidden = M.g.fin == null;
      redrawChart();
    }
    box.addEventListener("click", function (e) {
      var b = e.target.closest && e.target.closest("[data-mt-act]");
      if (!b) return;
      var a = b.getAttribute("data-mt-act");
      if (/^door\d$/.test(a)) choose(M.g, Number(a.slice(4)), rnd);
      else if (a === "stay") stay(M.g);
      else if (a === "switch") change(M.g);
      else if (a === "new") { M.g = newGame(rnd); M.sim = { n: 0, stay: 0, sw: 0 }; }
      render();
      if (/^(door[123]|stay|switch|new)$/.test(a)) box.querySelector("[data-mt-act]").focus({preventScroll:true});
    });
    render();
  }
  function scan() { document.querySelectorAll(".w2-monty:not([data-ready])").forEach(init); }
  document.addEventListener("DOMContentLoaded", scan);
  new MutationObserver(scan).observe(document.documentElement, { childList: true, subtree: true });
  scan();

  // --- Rycina: odsetek wygranych obu strategii ---------------------------------------

  var S = root.lcSF;
  if (!S) return;
  S.register({
    w2_monty: {
      prepare: function (state, v, vals, rootEl) {
        var box = rootEl.closest(".w2-monty");
        state.M = box && box.__monty;
      },
      act: function (state, a) {
        var n = { g1: 1, g10: 10, g100: 100, g1000: 1000 }[a];
        if (n && state.M && state.M.g.fin != null) addGames(state.M.sim, n, Math.random);
      },
      noteKey: function (vals, state) {
        var n = state.M ? state.M.sim.n : 0;
        return n === 0 ? "none" : n < 30 ? "few" : "many";
      },
      draw: function (v, P, k, state) {
        var sim = state.M ? state.M.sim : { n: 0, stay: 0, sw: 0 }, n = sim.n;
        if (!n) {
          return { x: [0, 2], y: [0, 118], xTicks: [], noXGrid: true, yName: "Odsetek wygranych",
                   yLabels: { 0: "0%", 25: "25%", 50: "50%", 75: "75%", 100: "100%" },
                   layers: [{ type: "text", x: 1, y: 65, text: "Dograj partie przyciskami powyżej", color: P.secondary, size: 1.2 }],
                   aria: "Wykres czeka na dograne partie." };
        }
        var res = [[sim.stay, P.ref], [sim.sw, P.accent]], layers = [];
        // Oś w procentach (0–118), żeby podziałki 25/50/75/100% miały etykiety.
        layers.push({ type: "bins", data: res.map(function (r, i) { return [i + 1 - 0.31, i + 1 + 0.31, 100 * r[0] / n]; }),
                      colors: res.map(function (r) { return r[1]; }) });
        [100 / 3, 200 / 3].forEach(function (y) {
          layers.push({ type: "line", data: [[0.4, y], [2.6, y]], color: P.ref, width: 1.2, dash: [2, 4] });
        });
        res.forEach(function (r, i) {
          layers.push({ type: "text", x: i + 1, y: 100 * r[0] / n, text: pct(r[0] / n) + "\n(" + r[0] + " z " + n + ")", color: P.ink, bold: true });
        });
        return { x: [0.4, 2.6], y: [0, 118], xLabels: { 1: "Zostaję", 2: "Zmieniam" }, noXGrid: true,
                 yLabels: { 0: "0%", 25: "25%", 50: "50%", 75: "75%", 100: "100%" }, layers: layers, yName: "Odsetek wygranych",
                 aria: "Porównanie odsetka wygranych przy pozostaniu przy pierwszej bramce i przy zmianie bramki." };
      },
      update: function (rootEl, state) {
        var sim = state.M ? state.M.sim : { n: 0 }, n = sim.n, reads = rootEl.querySelector(".lc-reads");
        if (reads) reads.style.display = n ? "" : "none";
        if (!n) return;
        S.setValue(rootEl, "games", big(n));
        S.setValue(rootEl, "stay", pct(sim.stay / n));
        S.setValue(rootEl, "switch", pct(sim.sw / n));
      }
    }
  });
})();
