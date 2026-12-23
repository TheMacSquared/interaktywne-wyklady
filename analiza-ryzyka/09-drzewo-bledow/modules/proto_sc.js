// Prototypy punktów stop wykładu 09, grupa „sc”: sceny interaktywne.
// Kontenery w R: stop_proto_sc.R (f9p_scene_ui, lc_sf_figure).
//
//   lancuch     — P4B: dwa światy obok siebie (łańcuch i zapas), klikane elementy
//   stany       — P6A: klikane drzewo Bananpolu i tabela ośmiu kombinacji
//   parametry   — P9: suwaki, liczby na drzewie, siatka 10 000 magazyno-lat
(function () {
  "use strict";
  var F = window.lcF9;
  if (!F) return;
  var U = F.util, g = U.g, esc = U.esc;

  // Schemat jednego świata sceny „lancuch”: start → elementy → koniec.
  // broken: [bool, bool]; elementy klikane (data-f9p="toggle", data-value="w-i").
  function worldSvg(w, wi, broken) {
    var fails = w.type === "chain" ? broken[0] || broken[1] : broken[0] && broken[1];
    function box(i, x, y) {
      var bad = broken[i], p = w.parts[i];
      return '<g class="f9p4-part' + (bad ? " is-bad" : "") + '" data-f9p="toggle" data-value="' + wi + "-" + i + '" role="button" tabindex="0" aria-pressed="' + bad + '">' +
        '<rect x="' + x + '" y="' + y + '" width="132" height="58" rx="6"/>' +
        U.icon(w.type === "chain" && i === 0 ? "D" : "S", x + 17, y + 29, .62) +
        '<text x="' + (x + 78) + '" y="' + (y + 25) + '" font-size="15" font-weight="700" text-anchor="middle">' + esc(p.name) + "</text>" +
        '<text class="f9p4-state" x="' + (x + 78) + '" y="' + (y + 45) + '" font-size="13" text-anchor="middle">' + esc(bad ? p.bad : p.ok) + "</text></g>";
    }
    function wire(d, live) { return '<path class="f9p4-wire' + (live ? " is-live" : "") + '" d="' + d + '"/>'; }
    var s = "";
    if (w.type === "chain") {
      s += wire("M22,80 H62", true) + wire("M194,80 H226", !broken[0]) + wire("M358,80 H398", !fails) + box(0, 62, 51) + box(1, 226, 51);
    } else {
      s += wire("M22,80 H60 M60,40 V120", true) + wire("M60,40 H144", true) + wire("M60,120 H144", true) +
        wire("M276,40 H360 V80", !broken[0]) + wire("M276,120 H360 V80", !broken[1]) + wire("M360,80 H398", !fails) +
        box(0, 144, 11) + box(1, 144, 91);
    }
    s += '<circle class="f9p4-start" cx="14" cy="80" r="8"/><text class="f9p-subtle" x="14" y="' + (w.type === "chain" ? 108 : 150) + '" font-size="12" text-anchor="start">' + esc(w.start) + "</text>" +
      '<circle class="f9p4-end' + (fails ? " is-bad" : "") + '" cx="410" cy="80" r="12"/>' +
      '<text class="' + (fails ? "f9p-bad" : "f9p-ok") + '" x="422" y="' + (w.type === "chain" ? 112 : 150) + '" font-size="13" font-weight="700" text-anchor="end">' + esc(fails ? w.end_bad : w.end_ok) + "</text>";
    return { svg: U.svgWrap(430, 158, w.title + ": " + (fails ? w.bad : w.ok), s), fails: fails };
  }
  // Cztery układy usterek: żadna, pierwsza, druga, obie; bieżący obwiedziony.
  function combos(w, broken) {
    var names = ["bez usterek", w.parts[0].name.toLowerCase(), w.parts[1].name.toLowerCase(), "obie"];
    var sets = [[false, false], [true, false], [false, true], [true, true]], bad = 0;
    var chips = sets.map(function (st, k) {
      var f = w.type === "chain" ? st[0] || st[1] : st[0] && st[1];
      if (f) bad++;
      var now = st[0] === broken[0] && st[1] === broken[1];
      return '<span class="f9p4-chip' + (f ? " is-bad" : "") + (now ? " is-now" : "") + '">' + esc(names[k]) + "</span>";
    }).join("");
    return '<div class="f9p4-chips">' + chips + '</div><p class="f9p-read">' + esc(w.count) + " w " + bad + " z 4 układów usterek</p>";
  }

  F.register({
    lancuch: function (cfg, ui) {
      var broken = cfg.worlds.map(function () { return [false, false]; });
      return {
        on: {
          toggle: function (el) {
            var v = el.getAttribute("data-value").split("-");
            broken[+v[0]][+v[1]] = !broken[+v[0]][+v[1]];
          }
        },
        render: function () {
          ui.set("stage", '<div class="f9p-row">' + cfg.worlds.map(function (w, wi) {
            var r = worldSvg(w, wi, broken[wi]);
            return '<div class="f9p-cell"><h4>' + esc(w.title) + "</h4>" + r.svg +
              '<p class="f9p4-verdict' + (r.fails ? " is-bad" : "") + '">' + esc(r.fails ? w.bad : w.ok) + "</p>" + combos(w, broken[wi]) + "</div>";
          }).join("") + "</div>");
        }
      };
    },

    stany: function (cfg, ui) {
      var evs = U.events(cfg.tree), all = U.subsets(evs), lit = [], seen = {};
      function key(s) { return evs.filter(function (e) { return s.indexOf(e) >= 0; }).join(""); }
      return {
        on: {
          leaf: function (el) {
            var id = el.getAttribute("data-value"), k = lit.indexOf(id);
            if (k >= 0) lit.splice(k, 1); else lit.push(id);
          },
          clear: function () { lit = []; },
          reset: function () { lit = []; seen = {}; }
        },
        render: function () {
          seen[key(lit)] = true;
          var nSeen = 0, nTop = 0;
          var rows = all.map(function (s) {
            var k = key(s), vis = !!seen[k], top = U.evalTree(cfg.tree, s)[cfg.tree.id];
            if (vis) { nSeen++; if (top) nTop++; }
            return '<tr class="' + (k === key(lit) ? "is-now" : "") + (vis && top ? " is-hit" : "") + '">' +
              evs.map(function (e) { return '<td class="n">' + (s.indexOf(e) >= 0 ? "●" : "·") + "</td>"; }).join("") +
              '<td class="f9p6-top">' + (vis ? (top ? "tak" : "nie") : "?") + "</td></tr>";
          }).join("");
          var table = '<table class="lc-tbl f9p6-tbl"><thead><tr>' + evs.map(function (e) { return '<th scope="col" class="n">' + esc(e) + "</th>"; }).join("") +
            '<th scope="col">pożar (TOP)</th></tr></thead><tbody>' + rows + "</tbody></table>";
          ui.set("stage", '<div class="f9p-row"><div class="f9p-cell" style="flex-grow:2">' + U.tree(cfg.tree, { lit: lit }, { click: "leaf" }) +
            '</div><div class="f9p-cell f9p6-side">' + table + "</div></div>");
          ui.set("body", '<p class="f9p-read">sprawdzone ' + nSeen + " z " + all.length + " kombinacji; pożar w " + nTop + "</p>");
        }
      };
    },

    // P25: budowa drzewa — numerowane nazwy elementów albo klikanie i odkrywanie pojęć.
    budowa: function (cfg, ui) {
      var st = { mode: "nazwy", sel: null };
      var T = cfg.terms, order = Object.keys(T);
      function hot(term, x, y, w, h) {
        return '<rect class="f9p25-hot' + (st.sel === term ? " is-sel" : "") + '" data-f9p="pick" data-value="' + term + '" role="button" tabindex="0" aria-label="' +
          esc(T[term].name) + '" x="' + U.g(x) + '" y="' + U.g(y) + '" width="' + U.g(w) + '" height="' + U.g(h) + '" rx="5"/>';
      }
      function badge(term, x, y) {
        var k = order.indexOf(term) + 1;
        return '<g class="f9p25-badge" data-f9p="pick" data-value="' + term + '"><circle cx="' + U.g(x) + '" cy="' + U.g(y) + '" r="11"/><text x="' + U.g(x) + '" y="' + U.g(y + 4.5) + '">' + k + "</text></g>";
      }
      return {
        on: {
          mode: function (btn) { st.mode = U.press(btn); st.sel = null; },
          pick: function (el) { var t = el.getAttribute("data-value"); st.sel = st.sel === t ? null : t; }
        },
        render: function () {
          var tree = cfg.tree, L = U.layout(tree, false), G = L.G, hots = "", badges = "", done = {};
          var svg = U.tree(tree, { p: cfg.p, values: cfg.values });
          L.nodes.forEach(function (it) {
            if (it.leaf) {
              var cy = it.y + G.r + 2, nl = (it.n.label || []).length, py = it.y + 2 * G.r + 22 + nl * 16 + 4;
              hots += hot("lisc", it.x - G.r - 2, cy - G.r - 2, 2 * G.r + 4, 2 * G.r + 4 + nl * 16 + 8);
              hots += hot("p", it.x - 30, py - 14, 60, 19);
              if (!done.lisc && it.n.id === cfg.badgeLeaf) { badges += badge("lisc", it.x + G.r + 4, cy - G.r + 2); done.lisc = 1; }
              if (!done.p && it.n.id === cfg.badgeLeaf) { badges += badge("p", it.x + 38, py - 5); done.p = 1; }
            } else {
              var term = it.depth === 0 ? "szczyt" : "posrednie", gy = it.y + G.bh + 8;
              hots += hot(term, it.x - G.bw / 2 - 2, it.y - 2, G.bw + 4, G.bh + 4);
              hots += hot("bramka", it.x - G.gw / 2 - 2, gy - 2, G.gw + 4, G.gh + 4);
              hots += hot("wartosc", it.x + G.gw / 2 + 4, gy + 2, 72, G.gh - 4);
              if (!done[term]) { badges += badge(term, it.x + G.bw / 2 + 4, it.y + 4); done[term] = 1; }
              if (!done.bramka && it.depth > 0) { badges += badge("bramka", it.x - G.gw / 2 - 16, gy + G.gh / 2); done.bramka = 1; }
              if (!done.wartosc && it.depth === 0) { badges += badge("wartosc", it.x + G.gw / 2 + 84, gy + G.gh / 2); done.wartosc = 1; }
              var bus = it.y + G.sy - 16;
              it.kids.forEach(function (c) {
                hots += hot("galaz", c.x - 7, bus - 2, 14, c.y - bus + 2);
                if (!done.galaz && c.n.id === cfg.badgeEdge) { hots += hot("galaz", Math.min(c.x, it.x), bus - 7, Math.abs(it.x - c.x), 14); badges += badge("galaz", (c.x + it.x) / 2, bus - 14); done.galaz = 1; }
              });
            }
          });
          svg = svg.replace("</svg>", hots + (st.mode === "nazwy" ? badges : "") + "</svg>");
          var side;
          if (st.mode === "nazwy") {
            side = '<ol class="f9p25-legend">' + order.map(function (t) {
              return '<li class="' + (st.sel === t ? "is-sel" : "") + '"><button type="button" data-f9p="pick" data-value="' + t + '">' + esc(T[t].name) + "</button></li>";
            }).join("") + "</ol>";
          } else {
            side = '<p class="f9p-ex-hint">Kliknij dowolny element drzewa: prostokąt, bramkę, koło, liczbę albo linię.</p>';
          }
          var card = st.sel ? '<div class="f9p25-card"><p class="f9p25-name">' + esc(T[st.sel].name) + '</p><p>' + esc(T[st.sel].def) + "</p>" +
            (T[st.sel].ex ? '<p class="f9p25-ex">W drzewie Bananpolu: ' + esc(T[st.sel].ex) + "</p>" : "") + "</div>" : "";
          ui.set("stage", '<div class="f9p-row"><div class="f9p-cell" style="flex-grow:2.2">' + svg + '</div><div class="f9p-cell f9p25-side">' + side + card + "</div></div>");
        }
      };
    },

    parametry: function (cfg, ui) {
      var base = cfg.base, top0 = base.i * (1 - (1 - base.d) * (1 - base.s));
      function grid(nInit, nTop) {
        var c = 3, side = 100 * c, s = '<rect class="f9p-grid-bg" x="1" y="1" width="' + side + '" height="' + side + '"/>', lines = "";
        for (var k = 1; k < 10; k++) lines += "M" + (1 + k * 10 * c) + ",1 V" + (side + 1) + " M1," + (1 + k * 10 * c) + " H" + (side + 1);
        s += '<path class="f9p-grid-line" d="' + lines + '"/>';
        for (var i = 0; i < nInit; i++) {
          s += '<rect class="' + (i < nTop ? "f9p-grid-top" : "f9p-grid-init") + '" x="' + ((i % 10) * c + 1) + '" y="' + (Math.floor(i / 10) * c + 1) + '" width="' + c + '" height="' + c + '"/>';
        }
        return U.svgWrap(side + 2, side + 2, "Siatka 10 000 magazyno-lat: " + nInit + " z zapłonem, " + nTop + " z nieopanowanym pożarem.", s);
      }
      return {
        on: {
          base: function () {
            [["f9p9_i", base.i], ["f9p9_d", base.d], ["f9p9_s", base.s]].forEach(function (p) {
              var el = ui.root.querySelector("#" + p[0]);
              if (el) el.value = p[1];
            });
            ui.root.querySelectorAll("output[data-value]").forEach(function (o) {
              var el = ui.root.querySelector("#" + o.getAttribute("data-value"));
              if (el) o.textContent = el.value;
            });
          }
        },
        render: function () {
          var i = U.sliderValue(ui.root, "f9p9_i", base.i), d = U.sliderValue(ui.root, "f9p9_d", base.d), s = U.sliderValue(ui.root, "f9p9_s", base.s);
          var or = 1 - (1 - d) * (1 - s), top = i * or;
          var view = { p: { I: U.num(i, 3), D: U.num(d, 2), S: U.num(s, 2) }, values: { M: U.fmt(or, 3), TOP: U.fmt(top, 6) } };
          var nInit = Math.round(10000 * i), nTop = Math.round(10000 * top);
          ui.set("stage", '<div class="f9p-row"><div class="f9p-cell" style="flex-grow:2">' + U.tree(cfg.tree, view) +
            '</div><div class="f9p-cell"><h4>10 000 magazyno-lat</h4>' + grid(nInit, nTop) +
            '<p class="f9p-note">' + nInit + " z zapłonem, " + U.num(10000 * top, 1) + " nieopanowanych</p></div></div>");
          ui.set("body", '<p class="f9p-read">P(D ∪ S | I) = ' + U.fmt(or, 3) + "; P(TOP) = " + U.fmt(top, 6) +
            "; względem stanu bazowego ×" + U.fmt(top / top0, 2) + "</p>");
        }
      };
    }
  });

})();
