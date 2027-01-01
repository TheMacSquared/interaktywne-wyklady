// Prototypy punktów stop wykładu 10, grupa rb. Scena „rok” (P3) rejestrowana
// w silniku window.lcI10 (sceny.js). R podaje w data-config okna niesprawności
// wentylatorów (i10p3_cfg w stop_proto_rb.R); w tym pliku nie ma liczb modelu.
//
//   rok — Scena „Awaria to nie brak gotowości” (P3): oś roku, paski wentylatorów A i B
//         oraz układu chłodzenia; suwak wybiera chwilę przegrzania.
//         Układ jest niedostępny, gdy niesprawne są oba wentylatory naraz
//         (części wspólne okien A i B).
//   diagram — „Cztery okresy pracy na diagramie zdarzeń” (P2): student wybiera okres
//         i klika jego miejsce. Okresy i koła I, D, S przychodzą z R (i10p2_cases,
//         i10p2_circles). „Pokaż zapis” odsłania wzór każdego okresu i wskazanego pola.
(function () {
  "use strict";
  var Z = window.lcI10;
  if (!Z) return;
  var U = Z.util;

  var X0 = 170, W = 600, BH = 26;          // oś x: od X0 przez W pikseli
  var ROW_A = 50, ROW_B = 100, ROW_S = 150; // górne krawędzie pasków
  var AXIS_Y = 205, H = 250;

  // Czy dzień d leży w którymś z okien [od, do].
  function down(windows, d) {
    return windows.some(function (w) { return d >= w[0] && d <= w[1]; });
  }
  // Części wspólne okien A i B (układ niedostępny).
  function common(wa, wb) {
    var out = [];
    wa.forEach(function (a) {
      wb.forEach(function (b) {
        var lo = Math.max(a[0], b[0]), hi = Math.min(a[1], b[1]);
        if (lo <= hi) out.push([lo, hi]);
      });
    });
    return out;
  }
  // Suma długości okien (dni).
  function total(windows) {
    return windows.reduce(function (s, w) { return s + (w[1] - w[0]); }, 0);
  }

  Z.register({
    rok: function (cfg, ui) {
      var days = cfg.days;
      var sys = common(cfg.a, cfg.b);
      var xOf = function (d) { return X0 + d / days * W; };

      // Pasek: od 0 do end w klasie cls; okna w klasie warn/bad.
      function row(y, windows, cls) {
        var base = '<rect class="i10p-fill-ok" x="' + U.g(xOf(0)) + '" y="' + y + '" width="' +
          U.g(xOf(days) - xOf(0)) + '" height="' + BH + '" rx="3"/>';
        return base + windows.map(function (w) {
          return '<rect class="' + cls + '" x="' + U.g(xOf(w[0])) + '" y="' + y + '" width="' +
            U.g(xOf(w[1]) - xOf(w[0])) + '" height="' + BH + '" rx="3"/>';
        }).join("");
      }

      function label(y, text) {
        return '<text x="0" y="' + (y + 18) + '" font-size="14">' + U.esc(text) + "</text>";
      }

      function sentence(d) {
        var aDown = down(cfg.a, d), bDown = down(cfg.b, d);
        var head = "Dzień " + d + ": ";
        if (aDown && bDown) return head + "A i B w naprawie. Ochrony brak.";
        if (aDown) return head + "A w naprawie, B pracuje. Ochrona jest.";
        if (bDown) return head + "B w naprawie, A pracuje. Ochrona jest.";
        return head + "oba wentylatory sprawne. Ochrona jest.";
      }

      return {
        on: {},
        render: function () {
          var d = U.sliderValue(ui.root, "i10p3_day", cfg.day);
          var ticks = [0, 60, 120, 180, 240, 300, 360];
          var limitX = xOf(d);
          var anchor = d > days * 0.8 ? "end" : "middle";
          var body =
            label(ROW_A, "Wentylator A") + row(ROW_A, cfg.a, "i10p-fill-warn") +
            label(ROW_B, "Wentylator B") + row(ROW_B, cfg.b, "i10p-fill-warn") +
            label(ROW_S, "Układ chłodzenia") + row(ROW_S, sys, "i10p-fill-bad") +
            U.axis(xOf, AXIS_Y, ticks, "dzień", ticks.map(String)) +
            '<line class="i10p-limit" x1="' + U.g(limitX) + '" x2="' + U.g(limitX) + '" y1="32" y2="' + AXIS_Y + '"/>' +
            '<text class="i10p-subtle" x="' + U.g(limitX) + '" y="24" font-size="12" text-anchor="' + anchor + '">przegrzanie</text>';
          ui.set("stage", U.svgWrap(800, H,
            "Okna niesprawności wentylatorów A i B oraz braku gotowości układu w roku; przegrzanie w dniu " + d + ".",
            body));
          ui.set("status",
            '<p class="i10p-read">' + U.esc(sentence(d)) + "</p>" +
            '<p class="i10p-caption">' + U.esc("A niesprawny przez " + total(cfg.a) + " dni w roku, układ niedostępny przez " +
              total(sys) + " dni.") + "</p>");
        }
      };
    },

    diagram: function (cfg, ui) {
      var root = ui.root, stage = ui.slot("stage"), E = ["I", "D", "S"], W = 470, HV = 300;
      var placed = {}, now = cfg.cases[0].k, miss = null, last = "", notation = false;
      var byKey = function (k) { return cfg.cases.filter(function (c) { return c.k === k; })[0]; };
      // Które zdarzenia zachodzą w punkcie (x, y) diagramu.
      function zone(x, y) {
        var z = {};
        E.forEach(function (e) { var c = cfg.circles[e]; z[e] = Math.hypot(x - c[0], y - c[1]) < c[2]; });
        return z;
      }
      var HINT = {
        I: ["To miejsce leży poza I, a w tym okresie komora się przegrzała.", "To miejsce leży w I, a w tym okresie temperatura była w normie."],
        D: ["To miejsce leży poza D, a detektor milczał.", "To miejsce leży w D, a przegrzanie wykryto."],
        S: ["To miejsce leży poza S, a chłodzenie nie wytrzymało do końca.", "To miejsce leży w S, a układ chłodzenia był sprawny."]
      };
      function put(x, y) {
        var c = byKey(now), z = zone(x, y);
        if (placed[now]) return;
        var wrong = E.filter(function (e) { return z[e] !== c[e]; })[0];
        if (wrong) { miss = [x, y]; last = "Okres " + now + ". " + HINT[wrong][c[wrong] ? 0 : 1]; return; }
        placed[now] = true; miss = null;
        last = "Okres " + now + ". " + c.why;
        var next = cfg.cases.filter(function (q) { return !placed[q.k]; })[0];
        if (next) now = next.k;
      }
      function circle(e, cls) {
        var c = cfg.circles[e];
        return '<circle class="' + cls + '" cx="' + c[0] + '" cy="' + c[1] + '" r="' + c[2] + '"/>';
      }
      // Pola dostępne z klawiatury: po jednym punkcie w każdym obszarze diagramu.
      var KEYS = [[48, 150, "poza wszystkimi kołami"], [200, 50, "tylko I"], [150, 190, "I oraz D"], [238, 178, "I, D oraz S"],
        [300, 185, "I oraz S"], [376, 150, "tylko S"]];
      function pos(e) {
        var q = stage.querySelector("svg").getBoundingClientRect();
        return [(e.clientX - q.left) / q.width * W, (e.clientY - q.top) / q.height * HV];
      }
      stage.addEventListener("click", function (e) {
        if (!e.target.closest("svg")) return;
        var p = pos(e); put(p[0], p[1]); api.render();
      });
      stage.addEventListener("keydown", function (e) {
        var i = e.target.getAttribute("data-key");
        if (i === null || (e.key !== "Enter" && e.key !== " ")) return;
        e.preventDefault(); put(KEYS[i][0], KEYS[i][1]); api.render();
        stage.querySelector('[data-key="' + i + '"]').focus({ preventScroll: true });
      });
      function name(p) {
        if (!p) return '<span class="i10p-caption">Wskaż pole na diagramie, żeby zobaczyć jego zapis.</span>';
        var z = zone(p[0], p[1]);
        return "wskazane pole: " + E.map(function (e) { return "<em>" + e + "</em>" + (z[e] ? "" : "<sup>c</sup>"); }).join(" ∩ ") +
          (z.I && (z.D || z.S) ? " (w TOP)" : " (poza TOP)");
      }
      stage.addEventListener("pointermove", function (e) { if (notation && e.target.closest("svg")) ui.set("pole", name(pos(e))); });

      var api = {
        on: {
          pick: function (b) { now = b.getAttribute("data-case"); miss = null; last = placed[now] ? "Okres " + now + ". " + byKey(now).why : ""; },
          zapis: function () { notation = !notation; }
        },
        render: function () {
          var n = Object.keys(placed).length, all = n === cfg.cases.length;
          root.querySelectorAll("[data-case]").forEach(function (b) {
            var k = b.getAttribute("data-case");
            b.setAttribute("aria-pressed", String(k === now && !all));
            b.classList.toggle("is-placed", !!placed[k]);
          });
          root.querySelectorAll(".i10p2-zapis").forEach(function (el) { el.hidden = !notation; });
          var t = root.querySelector('[data-i10p="zapis"]');
          t.setAttribute("aria-pressed", String(notation));
          t.textContent = notation ? "Ukryj zapis" : "Pokaż zapis";
          if (notation && !ui.slot("pole").innerHTML) ui.set("pole", name(null));
          var body = '<defs><clipPath id="i10p2-clip">' + circle("I", "") + '</clipPath></defs>' +
            '<rect class="i10p-paper" x="1" y="1" width="' + (W - 2) + '" height="' + (HV - 2) + '" rx="8"/>' +
            '<g clip-path="url(#i10p2-clip)">' + circle("D", "zone") + circle("S", "zone") + "</g>" +
            E.map(function (e) { return circle(e, "ring"); }).join("") +
            '<g font-size="18" font-weight="700" text-anchor="middle"><text x="280" y="50">I</text><text x="160" y="126">D</text><text x="379" y="156">S</text></g>' +
            '<text class="i10p-subtle" x="14" y="287" font-size="14">wszystkie okresy pracy</text>' +
            '<text class="i10p-bad" x="456" y="287" font-size="14" font-weight="700" text-anchor="end">kolorowe pole: TOP</text>' +
            KEYS.map(function (k, i) { return '<circle class="key" data-key="' + i + '" tabindex="0" role="button" aria-label="Pole: ' + k[2] + '" cx="' + k[0] + '" cy="' + k[1] + '" r="14"/>'; }).join("") +
            (miss ? '<path class="miss" d="M' + U.g(miss[0] - 7) + " " + U.g(miss[1] - 7) + "l14 14m0-14l-14 14" + '"/>' : "") +
            cfg.cases.filter(function (c) { return placed[c.k]; }).map(function (c) {
              return '<circle class="pin" cx="' + c.at[0] + '" cy="' + c.at[1] + '" r="15"/><text class="i10p-inv" x="' + c.at[0] + '" y="' + (c.at[1] + 6) +
                '" font-size="17" font-weight="700" text-anchor="middle">' + c.k + "</text>"; }).join("");
          ui.set("stage", U.svgWrap(W, HV, "Diagram: koło I, w nim koło D, koło S częściowo poza I. Kolorowe pole to część wspólna I oraz sumy D i S, czyli TOP.", body)
            .replace('class="i10p-svg"', 'class="i10p-svg i10p2-venn"'));
          var todo = all ? "Wszystkie okresy są na miejscu. W polu TOP leżą a i d."
            : placed[now] ? "" : miss ? "Spróbuj jeszcze raz." : "Kliknij na diagramie miejsce okresu " + now + ".";
          ui.set("say", U.esc((last ? last + " " : "") + todo));
        }
      };
      return api;
    }
  });
})();
