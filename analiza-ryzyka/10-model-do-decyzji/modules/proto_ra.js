// Prototypy punktów stop wykładu 10, grupa ra. Scena w przeglądarce, bez serwera R.
// Parametry przychodzą z R w data-config (i10p_cfg i times w stop_proto_ra.R).
//
//   zywotnosc — Scena „Wybór wentylatora przy tej samej średniej” (P7): dwa wentylatory
//               o MTTF 1500 h; student klika ten, który wybiera na 1000 h, potem na 3000 h.
//               Po kliknięciu ekrany pokazują, ile ze stu wentylatorów wciąż pracuje.
(function () {
  "use strict";
  var Z = window.lcI10;
  if (!Z) return;
  var U = Z.util;

  var NAMES = { exp: ["Psuje się przypadkowo", "wiek nie ma znaczenia"], weibull: ["Zużywa się", "im starszy, tym częściej się psuje"] };

  function fan(x, y, s) {
    var blades = [0, 90, 180, 270].map(function (a) {
      return '<path d="M0-5Q5-31 20-26Q24-14 5-1Z" fill="#adcbd8" transform="rotate(' + a + ')"/>';
    }).join("");
    return '<g transform="translate(' + x + " " + y + ") scale(" + s + ')"><rect x="-45" y="-43" width="90" height="86" rx="7" fill="#537595"/>' +
      '<circle r="37" fill="#142842"/><circle r="33" fill="#214d5f"/>' + blades + '<circle r="7" fill="#f7fcfc"/></g>';
  }
  // Ekran: sto wentylatorów, świecą te, które dotrwały do czasu t; bez odpowiedzi znak zapytania.
  function screen(alive) {
    var s = '<rect x="206" y="74" width="170" height="162" rx="8" fill="#142842"/>', j;
    if (alive === null) return s + '<text x="291" y="176" font-size="60" font-weight="700" text-anchor="middle" fill="#adcbd8">?</text>';
    for (j = 0; j < 100; j++) s += '<circle cx="' + (221 + (j % 10) * 15.5) + '" cy="' + (88 + Math.floor(j / 10) * 15) + '" r="5" ' +
      (j < alive ? 'fill="#ffce88"/>' : 'fill="none" stroke="#537595" stroke-width="1.5"/>');
    return s;
  }
  function badge(ok) {
    return '<circle cx="360" cy="34" r="17" fill="#fff"/><circle cx="360" cy="34" r="14" fill="' + (ok ? "#24704a" : "#931a34") + '"/>' +
      '<path d="' + (ok ? "M353 34L358 39L367 28" : "M354 28L366 40M366 28L354 40") + '" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round"/>';
  }
  function card(model, alive, mark) {
    return U.svgWrap(392, 300, NAMES[model][0] + ", " + NAMES[model][1] + (alive === null ? "." : ": pracuje " + alive + " na 100."),
      '<rect width="392" height="300" rx="8" fill="#365475"/><path d="M0 250H392V292a8 8 0 0 1 -8 8H8a8 8 0 0 1 -8 -8Z" fill="#214d5f"/><path d="M0 244H392V250H0Z" fill="#609aa9"/>' +
      '<text x="20" y="34" font-size="19" font-weight="700" fill="#ffffff">' + NAMES[model][0] + '</text><text x="20" y="55" font-size="14.5" fill="#d6edf0">' + NAMES[model][1] + "</text>" +
      fan(104, 158, 1.5) + screen(alive) + (mark === null ? "" : badge(mark)) +
      '<text x="20" y="282" font-size="18" font-weight="700" fill="#ffffff">' + (alive === null ? "średnio 1500 h pracy" : "pracuje " + alive + " na 100") + "</text>");
  }

  Z.register({
    zywotnosc: function (cfg, ui) {
      var t = cfg.times[0], picked = {};
      var alive = function (model, h) { return Math.round(100 * U.fanR(cfg, h, model)); };
      var best = function (h) { return alive("weibull", h) > alive("exp", h) ? "weibull" : "exp"; };
      var cards = ui.root.querySelectorAll('[data-i10p="pick"]');
      return {
        on: {
          time: function (btn) { t = Number(U.press(btn)); },
          pick: function (btn) { picked[t] = btn.getAttribute("data-value"); }
        },
        render: function () {
          var p = picked[t] || null, b = best(t);
          ["exp", "weibull"].forEach(function (m) { ui.set(m, card(m, p ? alive(m, t) : null, p === m ? m === b : null)); });
          cards.forEach(function (c) { c.setAttribute("aria-pressed", String(c.getAttribute("data-value") === p)); });
          var text = "Oba wentylatory pracują średnio 1500 h. Kliknij ten, który wybierasz do pracy przez " + t + " h bez awarii.";
          if (p) {
            var nums = alive(b, t) + " na 100, a z drugich " + alive(b === "exp" ? "weibull" : "exp", t);
            text = (p === b ? "<strong>Dobrze.</strong> " : "<strong>Lepszy jest drugi.</strong> ") + (b === "weibull"
              ? "Z wentylatorów, które się zużywają, po " + t + " h pracuje " + nums + ". Nowe psują się rzadko, bo nie zdążyły się zużyć."
              : "Z wentylatorów psujących się przypadkowo po " + t + " h pracuje " + nums + ". Te, które się zużywają, są już prawie wszystkie po awarii.");
            text += cfg.times.every(function (h) { return picked[h]; })
              ? " Średnia jest ta sama, a wybór zależy od wymaganego czasu pracy." : " Sprawdź jeszcze drugi czas pracy.";
          }
          ui.set("say", text);
        }
      };
    }
  });
})();
