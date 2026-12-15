// Grupa „cs” wykładu 09: eksplorator drzewa błędów do studiów przypadków.
//
// Scena „eksplorator” (R: f9p_explorer_ui w stop_proto_cs.R). Jedno drzewo
// (albo kilka zapisów tego samego zdarzenia szczytowego) i tryby:
//   stany      — klikane liście; drzewo pokazuje, które bramki zachodzą
//   przekroje  — lista minimalnych przekrojów; klik zaznacza przekrój na drzewie
//   rachunek   — wartości przy bramkach, gdy żadne zdarzenie się nie powtarza;
//                przy powtórzeniu tylko wynik dokładny i ostrzeżenie
//   istotnosc  — istotność Birnbauma i krytyczna każdego zdarzenia bazowego
//   parametry  — klik w liść i suwak mnożnika jego prawdopodobieństwa
// P(TOP) zawsze dokładnie: suma po wszystkich stanach zdarzeń bazowych.
(function () {
  var F = window.lcF9;
  if (!F) return;
  var U = F.util, esc = U.esc;

  // Trzy cyfry znaczące, bez zapisu wykładniczego.
  function sig(x) {
    if (!isFinite(x)) return "—";
    if (x === 0) return "0";
    var d = Math.max(0, Math.min(20, 2 - Math.floor(Math.log10(Math.abs(x)))));
    var s = x.toFixed(d);
    return s.indexOf(".") < 0 ? s : s.replace(/0+$/, "").replace(/\.$/, "");
  }
  function pct(x) { return (x * 100 < 10 ? (x * 100).toFixed(1) : Math.round(x * 100)) + "%"; }

  // Dokładne P(TOP) przez wyliczenie stanów; fix: {ev: 0|1} ustala zdarzenie.
  function exact(tree, evs, p, fix) {
    var free = evs.filter(function (e) { return !fix || fix[e] == null; }), total = 0;
    for (var mask = 0; mask < (1 << free.length); mask++) {
      var lit = [], w = 1;
      free.forEach(function (e, i) {
        var on = !!(mask & (1 << i));
        if (on) lit.push(e);
        w *= on ? p[e] : 1 - p[e];
      });
      if (fix) Object.keys(fix).forEach(function (e) { if (fix[e]) lit.push(e); });
      if (U.evalTree(tree, lit)[tree.id]) total += w;
    }
    return total;
  }
  function repeated(tree) {
    var seen = {}, rep = [];
    U.leaves(tree).forEach(function (n) { var e = U.evOf(n); if (seen[e] && rep.indexOf(e) < 0) rep.push(e); seen[e] = 1; });
    return rep;
  }
  function names(tree) {
    var o = {};
    U.leaves(tree).forEach(function (n) { o[U.evOf(n)] = { sym: n.sym || n.id, label: (n.label || []).join(" ") }; });
    return o;
  }
  function setText(evs, nm) { return "{" + evs.map(function (e) { return nm[e].sym; }).join(", ") + "}"; }

  F.register({
    eksplorator: function (cfg, ui) {
      var keys = cfg.variants.map(function (v) { return v.key; });
      var st = { v: 0, mode: cfg.mode || "przekroje", lit: [], cut: null, ev: null, sel: null };
      var slider = ui.root.querySelector('input[type="range"]');
      var sliderBox = slider ? slider.closest(".lc-grp") : null;

      function per(x) {
        if (!cfg.per || !x) return "";
        var years = 1 / (cfg.per.n * x), r = Number(years.toPrecision(2));
        return "; przy " + cfg.per.n + " " + cfg.per.what + " rocznie raz na około " + r.toLocaleString("pl-PL").replace(/ /g, " ") + " lat";
      }

      return {
        on: {
          variant: function (btn) { st.v = Number(U.press(btn)); st.cut = null; },
          mode: function (btn) { st.mode = U.press(btn); st.cut = null; st.lit = []; st.sel = null; },
          leaf: function (el) {
            var id = el.getAttribute("data-value");
            if (st.mode === "stany") {
              var k = st.lit.indexOf(id);
              if (k >= 0) st.lit.splice(k, 1); else st.lit.push(id);
            } else if (st.mode === "parametry") {
              st.sel = id;
              if (slider) { slider.value = 0; slider.dispatchEvent(new Event("input", { bubbles: true })); }
            } else if (st.mode === "istotnosc") {
              st.sel = st.sel === id ? null : id;
            }
          },
          cut: function (btn) { var i = Number(btn.getAttribute("data-value")); st.cut = st.cut === i ? null : i; },
          clear: function () { st.lit = []; st.cut = null; st.sel = null; if (slider) slider.value = 0; }
        },
        render: function () {
          var tree = cfg.trees[keys[st.v]], evs = U.events(tree), nm = names(tree), rep = repeated(tree);
          var p = Object.assign({}, cfg.p), mult = slider ? Math.pow(10, Number(slider.value)) : 1;
          if (st.mode === "parametry" && st.sel) p[st.sel] = Math.min(1, cfg.p[st.sel] * mult);
          var top = exact(tree, evs, p), top0 = exact(tree, evs, cfg.p);
          // Elementy przekroju w kolejności liści na rysunku; przekroje od najbardziej prawdopodobnego.
          var cuts = U.cutSets(tree).map(function (c) { return c.slice().sort(function (a, b) { return evs.indexOf(a) - evs.indexOf(b); }); })
            .sort(function (a, b) {
              var pa = a.reduce(function (x, e) { return x * p[e]; }, 1), pb = b.reduce(function (x, e) { return x * p[e]; }, 1);
              return pb - pa;
            });
          var view = { p: {} }, side = "", read = "", click = null;
          evs.forEach(function (e) { view.p[e] = sig(p[e]); });
          if (sliderBox) sliderBox.style.display = st.mode === "parametry" && st.sel ? "" : "none";

          if (st.mode === "stany") {
            view.lit = st.lit; click = "leaf";
            var on = U.evalTree(tree, st.lit)[tree.id];
            side = '<p class="f9p-ex-big ' + (on ? "is-bad" : "is-good") + '">' + esc(cfg.topName) + ": " + (on ? "tak" : "nie") + "</p>" +
              '<p class="f9p-ex-hint">Kliknij liść, żeby zdarzenie zaszło. Powtórzony liść zapala się w obu miejscach naraz.</p>';
            read = st.lit.length ? "zachodzą: " + setText(st.lit, nm) + "; zdarzenie szczytowe " + (on ? "zachodzi" : "nie zachodzi") : "żadne zdarzenie bazowe nie zachodzi";
          } else if (st.mode === "przekroje") {
            var probs = cuts.map(function (c) { return c.reduce(function (a, e) { return a * p[e]; }, 1); });
            var sum = probs.reduce(function (a, b) { return a + b; }, 0);
            side = '<p class="f9p-ex-hint">Minimalne przekroje (' + cuts.length + "). Kliknij, żeby zaznaczyć na drzewie.</p>" +
              '<div class="f9p-ex-cuts">' + cuts.map(function (c, i) {
                return '<button type="button" class="f9p-ex-cut' + (st.cut === i ? " is-sel" : "") + '" data-f9p="cut" data-value="' + i + '">' +
                  '<span class="f9p-ex-set">' + esc(setText(c, nm)) + '</span><span class="f9p-ex-p">' + sig(probs[i]) + " (" + pct(probs[i] / sum) + ")</span>" +
                  '<span class="f9p-ex-bar" style="width:' + (100 * probs[i] / Math.max.apply(null, probs)).toFixed(1) + '%"></span></button>';
              }).join("") + "</div>";
            if (st.cut != null) {
              var c = cuts[st.cut];
              view.lit = c;
              read = "przekrój " + setText(c, nm) + ": P = " + c.map(function (e) { return sig(p[e]); }).join(" · ") + " = " + sig(probs[st.cut]) +
                " (" + pct(probs[st.cut] / sum) + " sumy przekrojów)";
            } else {
              read = "suma przekrojów " + sig(sum) + "; dokładnie P(TOP) = " + sig(top) + " " + cfg.unit;
            }
          } else if (st.mode === "rachunek") {
            if (rep.length) {
              view.mark = rep;
              side = '<p class="f9p-ex-warn">Zdarzenie ' + rep.map(function (e) { return nm[e].sym; }).join(", ") +
                " występuje w drzewie więcej niż raz. Ten zapis jest poprawny, ale nie liczymy go bramka po bramce: bramki traktowałyby powtórzenia jak niezależne zdarzenia.</p>" +
                (keys.length > 1 ? '<p class="f9p-ex-hint">Przełącz zapis drzewa, żeby policzyć od dołu.</p>' : "");
              read = "dokładnie (z przekrojów) P(TOP) = " + sig(top) + " " + cfg.unit + per(top);
            } else {
              var pr = U.probTree(tree, p);
              view.values = {};
              U.walk(tree, function (n) { if (!U.isLeaf(n)) view.values[n.id] = sig(pr[n.id]); });
              side = '<p class="f9p-ex-hint">Każde zdarzenie bazowe ma jeden liść, więc liczymy od dołu: AND mnoży, OR liczy przez dopełnienie.</p>';
              read = "P(TOP) = " + sig(top) + " " + cfg.unit + per(top);
            }
          } else if (st.mode === "istotnosc") {
            click = "leaf";
            var rows = evs.map(function (e) {
              var fix1 = {}, fix0 = {}; fix1[e] = 1; fix0[e] = 0;
              var ib = exact(tree, evs, p, fix1) - exact(tree, evs, p, fix0);
              return { e: e, ib: ib, icr: p[e] * ib / top };
            }).sort(function (a, b) { return b.icr - a.icr; });
            side = '<table class="lc-tbl f9p-ex-tbl"><thead><tr><th scope="col">liść</th><th scope="col" class="n">P</th><th scope="col" class="n">I<sub>B</sub></th><th scope="col">I<sub>CR</sub></th></tr></thead><tbody>' +
              rows.map(function (r) {
                return '<tr class="' + (st.sel === r.e ? "is-sel" : "") + '"><td>' + esc(nm[r.e].sym) + '</td><td class="n">' + sig(p[r.e]) + '</td><td class="n">' + sig(r.ib) +
                  '</td><td><span class="f9p-ex-ibar" style="width:' + (100 * r.icr).toFixed(1) + '%"></span><span class="f9p-ex-p">' + sig(r.icr) + "</span></td></tr>";
              }).join("") + "</tbody></table>";
            if (st.sel) {
              view.mark = [st.sel];
              var rs = rows.filter(function (r) { return r.e === st.sel; })[0];
              read = nm[st.sel].sym + " (" + nm[st.sel].label + "): I_B = " + sig(rs.ib) + "; I_CR = " + sig(rs.icr) + ", czyli zmniejszenie P(" + nm[st.sel].sym + ") o połowę obniża P(TOP) o " + pct(rs.icr / 2);
            } else {
              read = "kolejność według istotności krytycznej: " + rows.map(function (r) { return nm[r.e].sym; }).join(", ") + "; kliknij liść, żeby zobaczyć szczegóły";
            }
          } else if (st.mode === "parametry") {
            click = "leaf";
            if (st.sel) {
              view.mark = [st.sel];
              side = '<p class="f9p-ex-hint">Suwak mnoży prawdopodobieństwo zaznaczonego liścia (od 1/100 do 100 razy). Struktura drzewa się nie zmienia.</p>' +
                '<p class="f9p-ex-big">' + esc(nm[st.sel].sym) + ": " + sig(cfg.p[st.sel]) + " → " + sig(p[st.sel]) + "</p>";
              read = "P(TOP): " + sig(top0) + " → " + sig(top) + " " + cfg.unit + " (×" + sig(top / top0) + ")" + per(top);
            } else {
              side = '<p class="f9p-ex-hint">Kliknij liść, którego prawdopodobieństwo chcesz zmienić.</p>';
              read = "P(TOP) = " + sig(top) + " " + cfg.unit + per(top);
            }
          }
          ui.set("stage", '<div class="f9p-ex-row"><div class="f9p-ex-tree">' + U.tree(tree, view, { click: click }) +
            '</div><div class="f9p-ex-side">' + side + "</div></div>");
          ui.set("body", '<p class="f9p-read">' + esc(read).replace(/I_(B|CR)/g, "I<sub>$1</sub>") + "</p>");
        }
      };
    }
  });
})();
