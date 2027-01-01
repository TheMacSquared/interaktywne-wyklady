// Prototypy punktów stop wykładu 10, grupa rb. Sceny rejestrowane w silniku
// window.lcI10 (sceny.js); dane i teksty przychodzą z R (stop_proto_rb.R).
//
//   granica — „Co model liczy, a co pomija” (P3): student klika w rysunku dojrzewalni
//         elementy, które model uwzględnia; odpowiedź od razu. „Pokaż granicę”
//         odsłania ramkę i przygasza wszystko poza nią.
//   diagram — „Cztery okresy pracy na diagramie zdarzeń” (P2): student wybiera okres
//         i klika jego miejsce. Okresy i koła I, D, S przychodzą z R (i10p2_cases,
//         i10p2_circles). „Pokaż zapis” odsłania wzór każdego okresu i wskazanego pola.
//   wybor — „Dobór modelu do pytania” (P4): student prowadzi pytanie przez drzewo wyboru
//         do modelu. Pytania i gałęzie przychodzą z R (i10p4_items, i10p4_tree). Po
//         ośmiu pytaniach wyróżnione są modele, których wyniki trafią do drzewa błędów.
(function () {
  "use strict";
  var Z = window.lcI10;
  if (!Z) return;
  var U = Z.util;

  Z.register({
    granica: function (cfg, ui) {
      var root = ui.root, seen = {}, now = null, border = false;
      var inside = cfg.items.filter(function (x) { return x.inside; });
      function byId(id) { return cfg.items.filter(function (x) { return x.id === id; })[0]; }
      function nodes() { return root.querySelectorAll("[data-item]"); }
      function pick(el) { now = el.getAttribute("data-item"); seen[now] = true; api.render(); }
      nodes().forEach(function (el) {
        el.addEventListener("click", function () { pick(el); });
        el.addEventListener("keydown", function (e) {
          if (e.key !== "Enter" && e.key !== " ") return;
          e.preventDefault(); pick(el);
        });
      });
      var api = {
        on: { granica: function () { border = !border; } },
        render: function () {
          nodes().forEach(function (el) {
            var x = byId(el.getAttribute("data-item")), on = seen[x.id] || border;
            el.classList.toggle("is-in", !!(on && x.inside));
            el.classList.toggle("is-out", !!(on && !x.inside));
            el.classList.toggle("is-now", x.id === now);
            el.setAttribute("aria-label", x.name + (on ? (x.inside ? ", w modelu" : ", poza modelem") : ""));
          });
          root.classList.toggle("is-bordered", border);
          var b = root.querySelector('[data-i10p="granica"]');
          b.setAttribute("aria-pressed", String(border));
          b.textContent = border ? "Ukryj granicę" : "Pokaż granicę";
          var x = now && byId(now);
          ui.set("say", x
            ? '<p><strong class="' + (x.inside ? "i10p3-yes" : "i10p3-no") + '">' + U.esc(x.name) + (x.inside ? ": w modelu." : ": poza modelem.") + "</strong> " + U.esc(x.text) + "</p>" +
              (x.need ? "<p>" + U.esc(x.need) + "</p>" : "")
            : "<p>Kliknij element, który Twoim zdaniem model uwzględnia.</p>");
          var n = inside.filter(function (q) { return seen[q.id]; }).length;
          ui.set("count", "Znalezione elementy modelu: " + n + " z " + inside.length);
        }
      };
      return api;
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
    },

    wybor: function (cfg, ui) {
      var items = cfg.items, tree = cfg.tree, N = items.length, i = 0, done = {}, path = [], bad = null;
      var root = { x: 10, w: 96, y: 205 }, ask = { x: 308, w: 112 }, leaf = { x: 650, w: 242 }, map = ui.slot("map");
      function byId(id) { return items.filter(function (x) { return x.id === id; })[0]; }
      function full(id) {
        for (var j = 0; j < tree.length; j++) {
          if (tree[j].id === id) return [j];
          for (var k = 0; k < (tree[j].to || []).length; k++) if (tree[j].to[k].id === id) return [j, k];
        }
      }
      function open(n) { i = n; bad = null; path = done[items[i].id] ? full(items[i].id) : []; }
      function choose(key) {
        var p = key.split("-").map(Number), goal = full(items[i].id);
        if (p.every(function (v, k) { return v === goal[k]; })) {
          path = p; bad = null;
          if (p.length === goal.length) done[items[i].id] = true;
        } else bad = key;
      }
      function act(e) {
        var b = e.target.closest("[data-key]");
        if (!b) return;
        e.preventDefault(); choose(b.getAttribute("data-key")); api.render();
        if (e.type === "keydown") { var next = map.querySelector("[data-key]"); if (next) next.focus({ preventScroll: true }); }
      }
      map.addEventListener("click", act);
      map.addEventListener("keydown", function (e) { if (e.key === "Enter" || e.key === " ") act(e); });

      function cls(base, o) { return base + Object.keys(o).filter(function (k) { return o[k]; }).map(function (k) { return " is-" + k; }).join(""); }
      function edge(x1, y1, x2, y2, on) {
        return '<path class="' + cls("edge", { on: on }) + '" d="M' + x1 + " " + y1 + "C" + (x1 + 32) + " " + y1 + " " + (x1 + 12) + " " + y2 + " " + (x1 + 48) + " " + y2 + "H" + x2 + '"/>';
      }
      function text(x, y, t) { return '<text x="' + x + '" y="' + y + '" text-anchor="middle">' + U.esc(t) + "</text>"; }
      function askNode(x, w, y, t, on) {
        return '<g class="' + cls("node ask", { on: on }) + '"><rect x="' + x + '" y="' + (y - 25) + '" width="' + w + '" height="50" rx="25"/>' + text(x + w / 2, y - 3, t[0]) + text(x + w / 2, y + 15, t[1]) + "</g>";
      }
      function leafNode(id, y, on, all) {
        return '<g class="' + cls("node leaf", { on: on, tree: all && byId(id).tree }) + '"><rect x="' + leaf.x + '" y="' + (y - 19) + '" width="' + leaf.w + '" height="38" rx="7"/>' + text(leaf.x + leaf.w / 2, y + 5, byId(id).model) + "</g>";
      }
      function label(x, w, y, t, key, on, active) {
        return '<g class="' + cls("lab", { on: on, bad: bad === key, act: active }) + '"' + (active ? ' data-key="' + key + '" tabindex="0" role="button" aria-label="' + U.esc(t) + '"' : "") + '><rect x="' + x + '" y="' + (y - 15) + '" width="' + w + '" height="30" rx="6"/>' + text(x + w / 2, y + 5, t) + "</g>";
      }
      function far(on, body) { return "<g" + (on ? ' class="is-far"' : "") + ">" + body + "</g>"; }

      var api = {
        on: {
          prev: function () { if (i > 0) open(i - 1); },
          next: function () { if (i < N - 1) open(i + 1); },
          goto: function (b) { open(Number(b.getAttribute("data-value"))); }
        },
        render: function () {
          var x = items[i], ok = !!done[x.id], all = Object.keys(done).length === N, body = "";
          tree.forEach(function (b, j) {
            var on = path[0] === j;
            body += edge(root.x + root.w, root.y, b.id ? leaf.x : ask.x, b.y, on);
            (b.to || []).forEach(function (c, k) {
              var hit = on && path[1] === k, key = j + "-" + k;
              body += far(!on && !all, edge(ask.x + ask.w, b.y, leaf.x, c.y, hit) +
                label(ask.x + ask.w + 46, 172, c.y, c.label, key, hit, on && !ok) + leafNode(c.id, c.y, hit, all));
            });
            body += b.id ? far(!on && !all, leafNode(b.id, b.y, on, all)) : askNode(ask.x, ask.w, b.y, b.ask, on);
            body += label(root.x + root.w + 46, 146, b.y, b.label, String(j), on, !path.length);
          });
          body += askNode(root.x, root.w, root.y, ["O co", "pytamy?"], true);
          ui.set("dots", '<div class="i10p4-dots" role="group" aria-label="Pytania">' + items.map(function (q, j) {
            return '<button type="button" data-i10p="goto" data-value="' + j + '" class="' + (done[q.id] ? "is-done" : "") + '" aria-current="' + (j === i) + '" aria-label="Pytanie ' + (j + 1) + (done[q.id] ? ", rozwiązane" : "") + '">' + (j + 1) + "</button>"; }).join("") + "</div>");
          ui.set("card", '<div class="i10p4-card"><svg viewBox="-2 -2 66 62" aria-hidden="true"><g fill="none" stroke="var(--ink)" stroke-width="2.3" stroke-linejoin="round" stroke-linecap="round">' + x.icon + "</g></svg><p>" + U.esc(x.q) + "</p></div>");
          ui.set("map", U.svgWrap(900, 405, "Drzewo wyboru modelu", body).replace('role="img"', 'role="group"').replace('class="i10p-svg"', 'class="i10p-svg i10p4-map"'));
          var b = tree[path[0]], say;
          if (ok) say = "<strong>" + U.esc(x.model + ", " + x.lecture) + ".</strong> " + U.esc(x.need);
          else if (bad !== null) say = "Ta gałąź nie prowadzi do odpowiedzi. " + (b ? U.esc(b.hint) + " Sprawdź inną gałąź." : "Zastanów się, czego dotyczy pytanie: informacji, liczby, pomiaru czy przetrwania.");
          else say = b ? U.esc(b.hint) + " Wybierz następną gałąź." : "Kliknij gałąź, która pasuje do pytania.";
          ui.set("say", "<p>" + say + "</p>" + (all ? "<p>Wyniki trzech wyróżnionych modeli trafią do drzewa błędów: " +
            items.filter(function (q) { return q.tree; }).map(function (q) { return U.esc(q.tree); }).join(", ") + ".</p>" : ""));
          ui.ends(i, N);
        }
      };
      return api;
    }
  });
})();
