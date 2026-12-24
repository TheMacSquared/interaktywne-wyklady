// Scena „Serpuchów, 1983” (rozdział „Kierunek warunku”).
//
// Kontener .lc-sp[data-config] z listą kadrów (cfg.frames). Każdy kadr podaje liczbę
// sygnałów startu na ekranie (missiles), napis statusu (status, tone: "alarm" albo "calm"),
// karty widoczne po prawej (cards: klucze z CARDS), przygaszone karty (dim) i to,
// czy ekran pokazuje prawdziwą przyczynę: słońce odbite od chmur (reveal).
// Przyciski [data-sp="prev|next"].
//
// Całość działa w przeglądarce, bez serwera.
(function () {
  var NS = "http://www.w3.org/2000/svg";
  var VW = 720, VH = 340;
  var BASES = [117, 166, 215, 264, 313];
  var CARDS = {
    proc: "Procedura: zameldować atak",
    nowy: "System działa od niedawna",
    setki: "Atak to setki rakiet, nie pięć",
    radar: "Radary naziemne: cisza",
    decyzja: "Melduje: awaria systemu"
  };
  var CARD_Y = { proc: 108, nowy: 152, setki: 196, radar: 240, decyzja: 288 };

  function svg(name, attrs, parent, text) {
    var e = document.createElementNS(NS, name);
    Object.keys(attrs || {}).forEach(function (k) { e.setAttribute(k, attrs[k]); });
    if (text !== undefined) e.textContent = text;
    if (parent) parent.appendChild(e);
    return e;
  }

  function draw(root) {
    var s = svg("svg", { viewBox: "0 0 " + VW + " " + VH, class: "lc-sp-svg", "aria-hidden": "true" });

    // Kadr z bunkra. Pięć wskazań i odbicia korzystają z tych samych współrzędnych.
    s.innerHTML = `<rect width="720" height="340" rx="17" fill="#192e46"/>
      <path d="M0 40L720 2V282H0Z" fill="#32546b"/>
      <path d="M0 268L460 233L720 252V319H0Z" fill="#214457"/>
      <rect x="14" y="12" width="428" height="247" rx="16" fill="#0c1e30"/>
      <rect x="25" y="23" width="406" height="223" rx="10" fill="#17383f"/>
      <path d="M36 58H420M36 100H420M36 142H420M36 184H420M91 58V213M157 58V213M223 58V213M289 58V213M355 58V213" stroke="#326069" fill="none"/>
      <path d="M25 218Q213 143 431 220V237Q431 246 422 246H34Q25 246 25 237Z" fill="#316362"/>
      <path d="M25 218Q213 143 431 220" stroke="#91dac0" stroke-width="3" fill="none"/>
      <path d="M72 209L123 192L163 199L197 187L225 210L249 196L297 213L257 219L211 215L176 237L106 230Z" fill="#548974"/>
      <text x="40" y="47" class="lc-sp-mono">OKO</text>
      <text x="220" y="234" text-anchor="middle" fill="#c6f4ce" font-size="15">USA</text>
      <g transform="translate(85 86) rotate(-17)">
        <path d="M-45-10H45V10H-45Z" fill="#6693bb"/>
        <path d="M-33-10V10M-22-10V10M22-10V10M33-10V10M-45 0H45" stroke="#214457"/>
        <rect x="-12" y="-13" width="24" height="27" rx="4" fill="#fffdf3"/>
        <path d="M-14 14Q0 35 14 14Z" fill="#ffa646"/>
      </g>
      <path fill="#142842" d="M0 309L58 259H384L415 340H18Q0 340 0 318Z"/>
      <path fill="#648599" d="M58 262H340L367 304H13Z"/>
      <path fill="#142842" d="M62 268H279L288 296H29Z"/>
      <circle cx="308" cy="282" r="11" fill="#faab44"/>
      <circle cx="337" cy="282" r="8" fill="#183d4e"/>
      <g transform="translate(392 221) scale(-1 1)">
        ${root.dataset.officer}
        <path fill="#182c3f" d="M-25 2L0 21L21 3L12 47L0 25L-19 42Z"/>
        <path fill="#4a655e" d="M-35-43L-53-81Q-11-112 52-84L39-53Z"/>
        <path fill="#142842" d="M-36-57H42L68-43H-36Z"/>
        <path fill="#ffbf4a" d="M20-83L24-76H32L26-70L29-63L20-68L13-63L15-70L9-76H17Z"/>
        <path d="M-41 19L-55 38L-30 47L-16 29Z" fill="#b84b38"/>
        <path d="M-50 67Q-33 40-9 68L54 99V119H-26Q-67 113-50 67Z" fill="#698672"/>
        <path d="M54 99L79 96L99 112H54Z" fill="#f7b77f"/>
      </g>
      <path d="M456 0H699Q720 0 720 19V321Q720 340 699 340H456Z" fill="#d6edf0"/>
      <text x="590" y="39" text-anchor="middle" font-size="17" font-weight="700" fill="#142842">Serpuchów, 1983</text>
      <text x="590" y="66" text-anchor="middle" font-size="15" fill="#365475">dyżurny oficer</text>
      <path d="M484 82H693" stroke="#8eb4c2" stroke-width="2"/>`;
    var status = svg("text", {x:414,y:47,"text-anchor":"end"},s);
    var count = svg("text", {x:165,y:288,"text-anchor":"middle",fill:"#fff0bd","font-size":16,"font-weight":700},s);
    var missiles = [], reveal = svg("g",{class:"lc-sp-reveal"},s);
    svg("circle",{cx:385,cy:84,r:19,fill:"#ffce88"},reveal);
    BASES.forEach(function (x,i) {
      const y = 131 - i%2*34, base = 182 + (x-215)**2 / 1050;
      const signal = svg("g",{class:"lc-sp-missile"},s);
      svg("path",{d:`M${x} ${base}V${y+12}`,stroke:"#ff895d","stroke-width":3,"stroke-dasharray":"6 4"},signal);
      svg("path",{d:`M${x} ${y-8}l-9 24 9-5 9 5Z`,fill:"#ff613c"},signal);
      svg("circle",{cx:x,cy:base,r:5,fill:"#ffad63"},signal);
      missiles.push(signal);
      svg("path",{d:`M385 84L${x} ${y}L85 86`,fill:"none",stroke:"#ffce88","stroke-width":2,"stroke-dasharray":"4 4"},reveal);
      svg("path",{d:`M${x-24} ${y+7}q4-13 13-9 10-19 22-3 10-1 13 12Z`,fill:"#f3fbfd"},reveal);
    });

    var cards = {};
    Object.keys(CARDS).forEach(function (k) {
      var g = svg("g", { class: "lc-sp-card is-" + k, transform: "translate(472 " + CARD_Y[k] + ")" }, s);
      svg("rect", { x: 0, y: 0, width: 236, height: 34, rx: 6 }, g);
      svg("text", { x: 118, y: 22, "text-anchor": "middle" }, g, CARDS[k]);
      cards[k] = g;
    });

    root.querySelector(".lc-sp-stage").appendChild(s);
    return { status: status, missiles: missiles, reveal: reveal, count: count, cards: cards, screen: s };
  }

  function init(root) {
    if (root.dataset.ready) return;
    root.dataset.ready = "1";
    var cfg = JSON.parse(root.dataset.config || "{}");
    var frames = cfg.frames || [];
    var ui = draw(root);
    var caption = root.querySelector(".lc-sp-caption");
    var stage = root.querySelector(".lc-sp-stage");
    var nameEl = root.querySelector('[data-sp-out="name"]');
    var stepEl = root.querySelector('[data-sp-out="step"]');
    var prevBtn = root.querySelector('[data-sp="prev"]'), nextBtn = root.querySelector('[data-sp="next"]');
    var current = -1;

    function show(f) {
      var F = frames[f];
      ui.screen.querySelectorAll("[data-expression]").forEach(function (face) {
        face.setAttribute("display", face.dataset.expression === F.mood ? "inline" : "none");
      });
      ui.missiles.forEach(function (m, i) {
        m.classList.toggle("is-on", i < (F.missiles || 0));
        m.classList.toggle("is-ghost", !!F.reveal);
      });
      ui.reveal.classList.toggle("is-on", !!F.reveal);
      ui.status.textContent = F.status || "";
      ui.status.setAttribute("class", "lc-sp-status is-" + (F.tone || "alarm"));
      ui.count.textContent = F.missiles ? "Sygnały startu: " + F.missiles : "";
      Object.keys(ui.cards).forEach(function (k) {
        var on = (F.cards || []).indexOf(k) >= 0;
        ui.cards[k].classList.toggle("is-on", on);
        ui.cards[k].classList.toggle("is-dim", on && (F.dim || []).indexOf(k) >= 0);
      });
      if (nameEl) nameEl.textContent = F.name;
      if (stepEl) stepEl.textContent = "Kadr " + (f + 1) + " z " + frames.length;
      caption.textContent = F.text;
      stage.setAttribute("aria-label", F.name + ". " + F.text);
      prevBtn.disabled = f === 0;
      nextBtn.disabled = f === frames.length - 1;
      current = f;
    }

    prevBtn.addEventListener("click", function () { if (current > 0) show(current - 1); });
    nextBtn.addEventListener("click", function () { if (current < frames.length - 1) show(current + 1); });
    show(0);
  }

  function scan() { document.querySelectorAll(".lc-sp:not([data-ready])").forEach(init); }
  document.addEventListener("DOMContentLoaded", scan);
  new MutationObserver(scan).observe(document.documentElement, { childList: true, subtree: true });
  scan();
})();
