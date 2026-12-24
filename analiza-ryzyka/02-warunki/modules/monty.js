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

  // Współrzędne bramek są także podstawą położenia przycisków.
  const gateCenters = [317, 532, 747];
  const cat = `<path d="M25 25Q72 1 43-34Q26-50 37-58" fill="none" stroke="#142842" stroke-width="13" stroke-linecap="round"/>
    <path d="M-39 33Q-31-9-18-22Q-42-24-38-88L-14-73H13L37-89Q42-27 19-22Q34-5 36 33Z" fill="#142842"/>
    <path d="M-15 33Q-26 5 0-19Q25 6 14 33Z" fill="#fffdf3"/>
    <path d="M-21-26L-4-21L17-27V-9L0-16L-21-9Z" fill="#e35838"/>
    ${[-1,1].map(side=>`<g transform="scale(${side} 1)">
      <path d="M6-52Q14-62 28-55Q22-39 6-52" fill="#ffce88"/>
      <ellipse cx="16" cy="-52" rx="2.5" ry="6" fill="#142842"/>
      <path d="M12-40L47-45M13-36L49-32" stroke="#fffdf3" stroke-width="2"/>
      <ellipse cx="23" cy="33" rx="15" ry="6" fill="#fffdf3"/></g>`).join('')}
    <path d="M-6-44H6L0-37Z" fill="#f59071"/>`;
  const car = `<path fill="#142842" d="M-56 12H-33V39H-56ZM33 12H56V39H33Z"/>
    <path fill="#aa3b30" d="M-68 24V-7L-49-25L-32-53Q0-60 32-53L49-25L68-7V24Z"/>
    <path fill="#ed6a3e" d="M-68-7L-46-25H46L68-7L45 4H-45Z"/>
    <path fill="#234862" d="M-42-25L-28-48H28L42-25Z"/>
    <path fill="#72acbf" d="M-40-26L-27-47H0L-24-26ZM-16-26L8-47H17L-8-26Z"/>
    <path fill="#142842" d="M-33 9H33L25 22H-25Z"/>
    <path fill="#fff0bd" d="M-63-7L-34-4L-30 6H-60ZM63-7L34-4L30 6H60Z"/>
    <path stroke="#adcbd8" stroke-width="5" d="M-67 24H67"/>`;

  function doorsHtml(g, portrait = '') {
    const first = g.chosen == null;
    const stage = gateCenters.map((x,i)=>{
      const d = i+1, open = g.fin != null || g.opened === d;
      const selected = (g.fin || g.chosen) === d;
      const prize = open && d === g.prize;
      const trim = selected ? '#ffbd47' : '#9ec5d5';
      return `<g transform="translate(${x} 0)">
        <path fill="#fff0bd" opacity=".14" d="M-19 20H19L109 279H-109Z"/>
        <ellipse cy="19" rx="24" ry="8" fill="#fff0bd"/>
        <ellipse cy="277" rx="103" ry="18" fill="#142842"/>
        <rect x="-86" y="66" width="172" height="210" rx="10" fill="${trim}"/>
        <path fill="#142842" d="M-79 74H79V270H-79Z"/>
        ${open ? `<path fill="${prize?'#ffcd79':'#9bc7d0'}" d="M-74 78H74V266H-74Z"/>
          <path fill="#fffdf3" opacity=".45" d="M0 213L-74 124V80ZM0 213L74 124V80ZM0 213L-17 78H17Z"/>
          <ellipse cy="244" rx="63" ry="10" fill="#142842" opacity=".25"/>
          <g transform="translate(0 205)">${prize?car:cat}</g>` :
          `<path fill="${selected?'#993e42':'#347789'}" d="M-74 78H74V266H-74Z"/>
          <path fill="#142842" opacity=".4" d="M0 78H74V266H0Z"/>
          <path fill="#fffdf3" opacity=".14" d="M-74 78H74L-74 202Z"/>
          <circle cy="174" r="52" fill="#142842" stroke="#ffce88" stroke-width="4"/>
          <text y="198" font-size="71" font-weight="800" fill="#fff0bd">${d}</text>`}
        ${open || selected ? `<rect x="-82" y="42" width="164" height="39" rx="6" fill="${selected?'#ffbd47':'#fffdf3'}"/>
          <text y="68" font-size="20" font-weight="700" fill="#142842">${open?d+' · '+(prize?'Nagroda':'Zonk'):'Twój wybór'}</text>` : ''}
        ${selected?'<path fill="#ffbd47" d="M-23 310L0 282L23 310Z"/>':''}
      </g>`;
    }).join('');
    const buttons = first ? gateCenters.map((x,i)=>`<button type="button" class="mt-gate" data-mt-act="door${i+1}" aria-label="Bramka ${i+1}" style="left:${(x-86)/9}%"></button>`).join('') : '';
    return `<div class="mt-studio"><svg viewBox="0 0 900 330" text-anchor="middle" role="img" aria-label="Studio teleturnieju. ${first?'Trzy zamknięte bramki.':g.fin?'Twój wybór '+g.fin+', samochód za bramką '+g.prize+'.':'Wybrano '+g.chosen+', Zonk za bramką '+g.opened+'.'}">
      <rect width="900" height="330" rx="19" fill="#142842"/>
      <path fill="#234661" d="M0 117Q459-39 900 117V259H0Z"/>
      <path fill="#416784" d="M0 254Q461 217 900 254V305H0Z"/>
      <path d="M0 266Q470 206 900 266M0 293Q470 340 900 293" fill="none" stroke="#adcbd8" stroke-width="4"/>
      <path fill="#943744" d="M0 20Q0 0 20 0H212Q146 125 0 194ZM900 20Q900 0 880 0H813Q841 82 900 142Z"/>
      <path fill="#c7553d" d="M0 23Q0 0 25 0H138Q106 90 0 139ZM900 24L868 0H845L900 104Z"/>
      ${stage}
      <g transform="translate(86 169) scale(1.34)">
        ${portrait}
        <path d="M-26 1L0 22L20 2L15 69Z" fill="#fffdf3"/>
        <path d="M-17 8L0 17L20 6V29L1 21L-17 31Z" fill="#cf4836"/>
        <path d="M-64 70Q-50 36-25 69L18 37L43 65L-28 116Q-65 128-64 70Z" fill="#50779c"/>
        <path d="M8 46L26 27L48 54L32 71Z" fill="#fffdf3"/>
        <path stroke="#101c2c" stroke-width="10" d="M28 52L63-4"/>
        <circle cx="64" cy="-6" r="13" fill="#142842"/><circle cx="67" cy="-10" r="10" fill="#82a8b7"/>
        <path fill="#f7b77f" d="M26 32L39 14Q49 8 57 23L52 37L43 49Z"/>
      </g>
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
      slot("doors").innerHTML = doorsHtml(M.g, box.dataset.presenter);
      // Przed decyzją prowadzący reaguje tak samo niezależnie od położenia nagrody.
      const mood = M.g.fin != null ? (M.g.fin === M.g.prize ? "pleased" : "worried")
        : M.g.chosen == null ? "smile" : "listening";
      slot("doors").querySelector('[data-expression="' + mood + '"]').removeAttribute("display");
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
