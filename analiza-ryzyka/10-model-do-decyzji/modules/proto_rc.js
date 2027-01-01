// Prototypy punktów stop wykładu 10, grupa rc. Scena w przeglądarce, bez serwera R.
// Parametry przychodzą z R w data-config (i10p_cfg, start = P(I) na początku, system_r,
// operator = trzy rysunki osoby); w tym pliku nie ma liczb modelu, poza geometrią rysunku.
//
//   detektor — Piaskownica (P5B): operator z ekranem stu alarmów i drzewo błędów.
//              FPR zmienia tylko lewą stronę; czułość zmienia liść D i P(TOP);
//              P(I) jest suwakiem ćwiczeniowym, nie trafia do dalszych rozdziałów.
(function () {
  "use strict";
  var Z = window.lcI10;
  if (!Z) return;
  var U = Z.util;

  // Liczba przypadków na 100 okresów pracy, bez zbędnych zer: 0.5, 5, 95.
  function per100(x) { return String(Math.round(1000 * x) / 10); }
  function whole(x) { var k = Math.round(100 * x); return k === 0 && x > 0 ? "mniej niż 1" : String(k); }

  // Cztery miejsca po kropce, żeby mała zmiana czułości była widoczna w P(TOP).
  function topText(x) { return x < 0.01 ? U.fmtP(x) : x.toFixed(4); }

  // Lampka alarmu: „hit” — stoi za nią przegrzanie, „idle” — alarm niepotrzebny.
  function lamp(x, y, cls) {
    return '<g transform="translate(' + x + " " + y + ')" class="i10p5-' + cls + '"><path d="M3 17V11a8 8 0 0 1 16 0v6Z"/>' +
      '<rect x="1" y="17" width="20" height="4" rx="1.5"/></g>';
  }
  var WORDS = {
    low: ["Znowu alarm.", "Pewnie fałszywy."],
    mid: ["Może przegrzanie, a może", "nie. Muszę sprawdzić."],
    high: ["To pewnie przegrzanie.", "Idę do komory."]
  };
  function operator(cfg, post) {
    var mood = post < 0.3 ? "low" : post < 0.6 ? "mid" : "high", hits = Math.round(100 * post), s = "", j;
    for (j = 0; j < 100; j++) s += lamp((j % 10) * 30 + 4, Math.floor(j / 10) * 24 + 1, j < hits ? "hit" : "idle");
    return U.svgWrap(392, 372, "Operator przed ekranem ze stu alarmami. Za " + whole(post) + " z nich stoi przegrzanie.",
      '<rect width="392" height="372" rx="8" fill="#365475"/><path d="M0 176Q250 110 392 150V8a8 8 0 0 0 -8 -8H8a8 8 0 0 0 -8 8Z" fill="#456587"/>' +
      '<rect x="176" y="92" width="196" height="172" rx="8" fill="#142842"/><rect x="184" y="100" width="180" height="140" rx="4" fill="#f7fcfc"/>' +
      '<g transform="translate(192 104) scale(.545)">' + s + '</g><rect x="262" y="264" width="24" height="26" fill="#142842"/>' +
      '<g transform="translate(92 236) scale(1.02)">' + cfg.operator[mood] + "</g>" +
      '<path d="M0 300H392V364a8 8 0 0 1 -8 8H8a8 8 0 0 1 -8 -8Z" fill="#214d5f"/><path d="M0 290H392V300H0Z" fill="#609aa9"/>' +
      '<rect x="16" y="16" width="222" height="58" rx="8" fill="#fffdf3"/><path d="M84 73L90 93L110 73Z" fill="#fffdf3"/>' +
      '<text x="32" y="41" font-size="15" fill="#142842">' + WORDS[mood][0] + '</text><text x="32" y="61" font-size="15" fill="#142842">' + WORDS[mood][1] + "</text>" +
      '<text x="24" y="331" font-size="24" font-weight="700" fill="#ffffff">' + whole(post) + " na 100 alarmów</text>" +
      '<text x="24" y="355" font-size="15" fill="#d6edf0">to przegrzanie: P(I | alarm) = ' + U.fmtP(post) + "</text>");
  }

  function leaf(x, y, w, name, value, on) {
    return '<rect class="i10p5-leaf' + (on ? " is-on" : "") + '" x="' + (x - w / 2) + '" y="' + y + '" width="' + w + '" height="54" rx="6"/>' +
      '<text x="' + x + '" y="' + (y + 22) + '" font-size="14.5" text-anchor="middle" fill="#142842">' + name + "</text>" +
      '<text x="' + x + '" y="' + (y + 43) + '" font-size="17" font-weight="700" text-anchor="middle" fill="#142842">' + value + "</text>";
  }
  function gate(x, y, name) {
    return '<circle cx="' + x + '" cy="' + y + '" r="19" fill="#365475"/><text x="' + x + '" y="' + (y + 5) +
      '" font-size="14" font-weight="600" text-anchor="middle" fill="#ffffff">' + name + "</text>";
  }
  function edge(d, on) { return '<path class="i10p5-edge' + (on ? " is-on" : "") + '" d="' + d + '"/>'; }
  // Drzewo z wykładu 09; changed — suwak ruszony jako ostatni („init”, „sens”, „fpr”).
  function tree(cfg, v, changed) {
    var I = changed === "init", D = changed === "sens";
    return U.svgWrap(392, 372, "Drzewo błędów: P(I) = " + String(v.prev) + ", P(D | I) = " + U.fmtP(v.miss) +
      ", P(S | I) = " + U.fmtP(1 - cfg.system_r) + ", P(TOP) = " + topText(v.top) + ".",
      '<rect width="392" height="372" rx="8" fill="#fbf1da"/>' +
      edge("M196 112H80V222") + edge("M196 112H282V160") + edge("M282 160V226H208V290") + edge("M282 226H326V290") + edge("M196 76V112") +
      (I ? edge("M80 222V112H196V76", true) : "") + (D ? edge("M208 290V226H282V112H196V76", true) : "") +
      leaf(196, 22, 190, "utrata ochrony (TOP)", topText(v.top), I || D) + gate(196, 112, "i") + gate(282, 176, "lub") +
      leaf(80, 222, 124, "przegrzanie I", String(v.prev), I) +
      leaf(208, 290, 120, "przeoczenie D", U.fmtP(v.miss), D) + leaf(326, 290, 104, "awaria S", U.fmtP(1 - cfg.system_r), false));
  }

  var SAY = {
    none: "Przesuń jeden suwak i zobacz, po której stronie coś się zmieni.",
    fpr: "FPR zmienia tylko wiarygodność alarmu. Do drzewa nie wchodzi, więc P(TOP) zostaje bez zmian.",
    sens: "Czułość zmienia liczbę przeoczeń, a przez liść D także P(TOP). Wiarygodność alarmu zmienia się znacznie słabiej.",
    init: "Gdy przegrzania są częstsze, alarm jest bardziej wiarygodny. Rośnie też P(TOP), bo P(I) jest osobnym liściem drzewa. Odsetek przeoczeń się nie zmienia.",
    base: "W Bananpolu przegrzanie zdarza się średnio raz na 200 okresów pracy. Dlatego nawet dobry detektor daje głównie fałszywe alarmy."
  };

  Z.register({
    detektor: function (cfg, ui) {
      var IDS = { init: "i10p5_prev", fpr: "i10_fpr", sens: "i10_sens" }, last = "none";
      var input = function (k) { return ui.root.querySelector("#" + IDS[k]); };
      // Przed wspólną obsługą suwaków sceny: zapamiętaj, który suwak ruszył ostatnio.
      ui.root.addEventListener("input", function (e) {
        Object.keys(IDS).forEach(function (k) { if (e.target.id === IDS[k]) last = k; });
      }, true);
      return {
        on: {
          base: function () {
            Object.keys(IDS).forEach(function (k) {
              input(k).value = cfg[k];
              input(k).dispatchEvent(new Event("input", { bubbles: true }));  // czułość czytają też dalsze ryciny
            });
            last = "base";
          }
        },
        render: function () {
          var fpr = U.sliderValue(ui.root, IDS.fpr, cfg.fpr), sens = U.sliderValue(ui.root, IDS.sens, cfg.sens),
            prev = U.sliderValue(ui.root, IDS.init, cfg.start);
          var post = U.bayes(prev, sens, fpr), miss = 1 - sens;
          ui.set("operator", operator(cfg, isFinite(post) ? post : 0));
          ui.set("tree", tree(cfg, { prev: prev, miss: miss, top: prev * (1 - sens * cfg.system_r) }, last));
          ui.set("say", SAY[last]);
          ui.set("n_init", "<b>" + per100(prev) + "</b> na 100 okresów pracy");
          ui.set("n_fpr", "<b>" + per100(fpr) + "</b> na 100 okresów bez przegrzania");
          ui.set("n_sens", "<b>" + per100(sens) + "</b> na 100 przegrzań");
        }
      };
    }
  });
})();
