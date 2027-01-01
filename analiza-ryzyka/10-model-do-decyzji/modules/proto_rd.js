// Prototypy punktów stop wykładu 10: drzewo, interwencje, scenariusze, kryterium.
// Parametry modelu przychodzą z R w data-config (i10p_cfg) — tu nie ma liczb modelu.
//
//   scena drzewo        — P13B: drzewo błędów w stylu wykładu 09; działania z config.variants.
//   i10_scen            — P14: przedział optymistyczny–ostrożny dla każdej opcji.
//   i10_odwrocenie      — P15: P(TOP) w scenariuszu ostrożnym jako funkcja u.
//   i10_kryterium       — P16: limit z suwaka na tle przedziałów.
(function () {
  "use strict";
  var C = window.lcCharts, S = window.lcSF, Z = window.lcI10;
  if (!Z) return;
  var U = Z.util;

  // ---- Scena „drzewo”: które miejsce zmienia każde działanie -------------------
  var INK = ' style="fill:#142842"';
  // Układ chłodzenia za kołem S; element dodany przez działanie jest wyróżniony.
  function cooling(id) {
    var zs = id === "power" ? [294, 342] : [318], fans = id === "fan" ? [280, 318, 356] : [294, 342];
    function link(d) { return '<path d="' + d + '" fill="none" stroke="#142842" stroke-width="1.6"/>'; }
    function block(x, y, label, added) {
      return '<rect class="i10rd-block' + (added ? " is-added" : "") + '" x="' + x + '" y="' + (y - 14) + '" width="46" height="28" rx="5"/>' +
        '<text x="' + (x + 23) + '" y="' + (y + 5) + '"' + INK + ' font-size="14" font-weight="600" text-anchor="middle">' + label + "</text>";
    }
    function group(x, ys, labels, added) {
      var a = x - 12, b = x + 58, bars = ys.length > 1 ? "M" + a + "," + ys[0] + " V" + ys[ys.length - 1] + " M" + b + "," + ys[0] + " V" + ys[ys.length - 1] + " " : "";
      return link(bars + ys.map(function (y) { return "M" + a + "," + y + " H" + b; }).join(" ")) +
        ys.map(function (y, i) { return block(x, y, labels[i], added && i === ys.length - 1); }).join("");
    }
    return '<path d="M451,314 H486" fill="none" stroke="var(--upwr-ink-soft)" stroke-width="1.6" stroke-dasharray="4 4"/>' +
      '<rect class="i10re-group" x="486" y="232" width="282" height="150" rx="10"/>' +
      '<text x="627" y="253"' + INK + ' font-size="13" text-anchor="middle">Układ chłodzenia, czyli koło S</text>' +
      link("M496,318 H508 M578,318 H594 M664,318 H680 M750,318 H758") +
      group(520, zs, zs.length > 1 ? ["Z 1", "Z 2"] : ["Z"], id === "power") + group(606, [318], ["C"]) + group(692, fans, ["1", "2", "3"], id === "fan");
  }
  // Ryzyko przed działaniem i po nim na wspólnej skali.
  function effect(base, top, acted) {
    function bar(y, v, fill, label) {
      return '<rect x="486" y="' + y + '" width="' + (200 * v / base).toFixed(1) + '" height="22" rx="4" fill="' + fill + '"/>' +
        '<text x="494" y="' + (y + 15) + '"' + INK + ' font-size="12">' + label + "</text>" +
        '<text class="i10p-mono" x="694" y="' + (y + 16) + '" font-size="14" font-weight="700">' + U.fmtP(v) + "</text>";
    }
    return '<text x="486" y="20" font-size="13" font-weight="700">Ryzyko utraty ochrony</text>' + bar(30, base, "#e3eaef", "bez działania") +
      (acted ? bar(58, top, "#eab08f", "po działaniu") +
        '<text x="486" y="108" font-size="19" font-weight="700">spadek o ' + Math.round(100 * (1 - top / base)) + "%</text>" : "");
  }
  Z.register({
    drzewo: function (cfg, ui) {
      var k = 0;
      function calc(v) { return U.mission(cfg, { intervention: v.intervention }); }
      var base = calc(cfg.variants[0]);
      return {
        on: { variant: function (btn) { k = Number(U.press(btn)); } },
        render: function () {
          var T = window.lcI10Tree, v = cfg.variants[k], m = calc(v);
          function or(x) { return 1 - (1 - x.miss) * x.system_r; }
          function was(a, b) { return Math.abs(a - b) > 1e-12 ? b : null; }
          ui.set("stage", U.svgWrap(780, 418, "Drzewo błędów: utrata ochrony " + U.fmtP(m.top) + ", przegrzanie " + U.fmtP(m.initiation) +
            ", niewykrycie " + U.fmtP(m.miss) + ", awaria chłodzenia " + U.fmtP(m.cooling_failure) + ".",
            '<path class="i10p-link" d="M237,92 V128 M125,146 V128 H350 V146 M350,227 V268 M275,288 V268 H425 V288"/>' +
            T.box(237, 6, ["Utrata ochrony", "w okresie pracy"], m.top, "AND", "top", true, was(m.top, base.top)) +
            T.leaf(125, 144, "I", ["Przegrzanie", "komory"], m.initiation, "heat", was(m.initiation, base.initiation)) +
            T.box(350, 146, ["Brak detekcji", "lub chłodzenia"], or(m), "OR", "shield", false, was(or(m), or(base))) +
            T.leaf(275, 286, "D", ["Przegrzanie", "niewykryte"], m.miss, "detector", was(m.miss, base.miss)) +
            T.leaf(425, 286, "S", ["Chłodzenie", "nie wytrzyma"], m.cooling_failure, "fan", was(m.cooling_failure, base.cooling_failure)) +
            cooling(v.intervention) + effect(base.top, m.top, k > 0)));
          ui.set("read", '<p class="i10p-caption">' + U.esc(v.note) + '</p><p class="i10p-read">P(TOP) = ' + U.fmtP(m.initiation) + " · [1 − " + U.fmtP(1 - m.miss) + " · " +
            U.fmtP(m.system_r) + "] = " + U.fmtP(m.top) + "</p>");
        }
      };
    }
  });

  if (!C || !S) return;

  // ---- Wspólne rachunki rycin ----------------------------------------------------
  function top(cfg, id, stress, model) { return U.mission(cfg, { intervention: id, stress: stress, model: model }).top; }
  function wrap(label) { var i = label.indexOf(" "); return i < 0 ? label : label.slice(0, i) + "\n" + label.slice(i + 1); }
  // Wiersze od góry: opcje w kolejności tabeli interwencji (pozycja y malejąca).
  function rows(cfg, withNone) {
    var list = (withNone ? [{ id: "none", label: "Bez działania", cost: 0 }] : []).concat(cfg.interventions);
    return list.map(function (x, i) { return { id: x.id, label: x.label, cost: x.cost, y: list.length - i }; });
  }
  function yLabels(rs) { var o = {}; rs.forEach(function (r) { o[r.y] = wrap(r.label); }); return o; }

  S.register({
    i10_scen: {
      draw: function (v, P, k, state, vals) {
        var cfg = state.config, u = Number(vals.i10p14_u), model = vals.i10p14_model;
        var rs = rows(cfg, true), layers = [];
        rs.forEach(function (r) {
          r.lo = top(cfg, r.id, 1 - u, model); r.mid = top(cfg, r.id, 1, model); r.hi = top(cfg, r.id, 1 + u, model);
        });
        var acts = rs.filter(function (r) { return r.id !== "none"; });
        var best = acts.reduce(function (a, b) { return b.mid < a.mid ? b : a; });
        state.spread = best.hi - best.lo;
        state.gap = Math.max.apply(null, acts.map(function (r) { return r.mid; })) - best.mid;
        layers.push({ type: "vline", x: cfg.limit, color: P.ink, width: 1.6, dash: [6, 4] });
        layers.push({ type: "text", x: cfg.limit, y: "top", text: "limit " + U.fmtP(cfg.limit), color: P.ink, align: "left", mono: true });
        layers.push({ type: "segs", width: 9, items: rs.map(function (r) {
          return { from: [r.lo, r.y], to: [r.hi, r.y], color: r.id === "none" ? P.subtle : P.niebo }; }) });
        layers.push({ type: "points", data: rs.map(function (r) { return [r.mid, r.y]; }), color: P.ink, size: 11 });
        rs.forEach(function (r) {
          layers.push({ type: "text", x: Math.min(r.hi, cfg.top_axis * 0.86), y: r.y, text: U.fmtP(r.lo) + " – " + U.fmtP(r.hi), color: P.soft,
            align: "left", valign: "middle", mono: true, size: 0.85 });
        });
        return { x: [0, cfg.top_axis], y: [0.4, rs.length + 0.9], yLabels: yLabels(rs), noYGrid: true, layers: layers,
          legend: [{ text: "od scenariusza optymistycznego do ostrożnego", color: P.niebo }, { text: "scenariusz bazowy", color: P.ink, box: true }],
          xName: "P(TOP) na okres pracy po działaniu",
          aria: "Przedziały ryzyka po działaniu w trzech scenariuszach przy zakresie niepewności " + u + "." };
      },
      update: function (root, state) {
        S.setValue(root, "spread", U.fmtP(state.spread));
        S.setValue(root, "gap", U.fmtP(state.gap));
      }
    },

    i10_odwrocenie: {
      draw: function (v, P, k, state, vals) {
        var cfg = state.config, u = Number(vals.i10p15_u), model = vals.i10p15_model, layers = [];
        var a = cfg.pair[0], b = cfg.pair[1];
        function curve(id) {
          var pts = [];
          for (var i = 0; i <= 100; i++) { var x = cfg.u_max * i / 100; pts.push([x, top(cfg, id, 1 + x, model)]); }
          return pts;
        }
        // Przecięcie linii pary (bisekcja po zmianie znaku różnicy).
        function diff(x) { return top(cfg, a, 1 + x, model) - top(cfg, b, 1 + x, model); }
        var cross = null;
        for (var i = 1; i <= 100 && cross == null; i++) {
          var x0 = cfg.u_max * (i - 1) / 100, x1 = cfg.u_max * i / 100;
          if (diff(x0) < 0 && diff(x1) >= 0) {
            for (var j = 0; j < 30; j++) { var xm = (x0 + x1) / 2; if (diff(xm) < 0) x0 = xm; else x1 = xm; }
            cross = (x0 + x1) / 2;
          }
        }
        cfg.interventions.forEach(function (it) {
          if (it.id !== a && it.id !== b) layers.push({ type: "line", data: curve(it.id), color: P.rule, width: 1.4 });
        });
        if (cross != null) {
          layers.push({ type: "vline", x: cross, color: P.subtle, width: 1.2, dash: [3, 3] });
          layers.push({ type: "text", x: cross, y: "top", text: "przecięcie u ≈ " + U.fmt(cross, 2), color: P.subtle, align: "right", mono: true });
        }
        layers.push({ type: "line", data: curve(a), color: P.accent, width: 2.6 });
        layers.push({ type: "line", data: curve(b), color: P.niebo, width: 2.6 });
        var ta = top(cfg, a, 1 + u, model), tb = top(cfg, b, 1 + u, model);
        state.ta = ta; state.tb = tb; state.cross = cross;
        layers.push({ type: "vline", x: u, color: P.ink, width: 1.6, dash: [6, 4] });
        layers.push({ type: "point", x: u, y: ta, color: P.accent, size: 11 });
        layers.push({ type: "point", x: u, y: tb, color: P.niebo, size: 11 });
        var name = {}; cfg.interventions.forEach(function (it) { name[it.id] = it.label.toLowerCase(); });
        return { x: [0, cfg.u_max], y: [0, cfg.axis], layers: layers,
          legend: [{ text: name[a], color: P.accent }, { text: name[b], color: P.niebo }, { text: "pozostałe działania", color: P.rule }],
          xName: "Zakres niepewności u (scenariusz ostrożny: m = 1 + u)", yName: "P(TOP) po działaniu",
          aria: "Ryzyko po działaniu w scenariuszu ostrożnym jako funkcja zakresu niepewności; przy u = " + u + " wartości " +
                U.fmtP(ta) + " i " + U.fmtP(tb) + "." };
      },
      update: function (root, state) {
        var cfg = state.config, lab = {};
        cfg.interventions.forEach(function (it) { lab[it.id] = it.label; });
        S.setValue(root, "prev", U.fmtP(state.ta));
        S.setValue(root, "fan", U.fmtP(state.tb));
        S.setValue(root, "win", lab[state.ta <= state.tb ? cfg.pair[0] : cfg.pair[1]]);
      }
    },

    i10_kryterium: {
      draw: function (v, P, k, state, vals) {
        var cfg = state.config, limit = Number(vals.i10p16_limit), rs = rows(cfg, false), layers = [], best = null;
        rs.forEach(function (r) {
          r.lo = top(cfg, r.id, 1 - cfg.u, "exp"); r.mid = top(cfg, r.id, 1, "exp"); r.hi = top(cfg, r.id, 1 + cfg.u, "exp");
          r.ok = r.cost <= cfg.budget; r.meets = r.hi <= limit;
          if (r.ok && (!best || r.mid < best.mid)) best = r;
        });
        state.best = best; state.limit = limit;
        layers.push({ type: "segs", width: 9, items: rs.map(function (r) {
          return { from: [r.lo, r.y], to: [r.hi, r.y], color: !r.ok ? C.alpha(P.subtle, 0.35) : r.meets ? P.szalwia : P.accent }; }) });
        layers.push({ type: "points", data: rs.map(function (r) { return [r.mid, r.y]; }),
          colors: rs.map(function (r) { return r.ok ? P.ink : P.subtle; }), size: 11 });
        rs.forEach(function (r) {
          layers.push({ type: "text", x: Math.max(r.hi, limit), y: r.y,
            text: !r.ok ? "poza budżetem" : (r.meets ? "spełnia: " : "nie spełnia: ") + U.fmtP(r.hi),
            color: !r.ok ? P.subtle : r.meets ? P.szalwia : P.accent, align: "left", valign: "middle", mono: true, bold: r.ok });
        });
        layers.push({ type: "vline", x: limit, color: P.ink, width: 1.8, dash: [6, 4] });
        layers.push({ type: "text", x: limit, y: "top", text: "limit " + U.fmtP(limit), color: P.ink, align: "left", mono: true });
        return { x: [0, cfg.top_axis], y: [0.4, rs.length + 0.9], yLabels: yLabels(rs), noYGrid: true, layers: layers,
          legend: [{ text: "najgorszy scenariusz w limicie", color: P.szalwia }, { text: "najgorszy scenariusz ponad limitem", color: P.accent },
                   { text: "scenariusz bazowy", color: P.ink, box: true }],
          xName: "P(TOP) na okres pracy po działaniu",
          aria: "Przedziały ryzyka po działaniu na tle limitu " + U.fmtP(limit) + "." };
      },
      update: function (root, state) {
        var b = state.best;
        S.setValue(root, "best", b.label);
        S.setValue(root, "worst", U.fmtP(b.hi));
        S.setValue(root, "verdict", b.meets ? "spełnione" : "niespełnione");
      }
    }
  });
})();
