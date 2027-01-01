// Ryciny wykładu 10 „Od modelu do decyzji” liczone w przeglądarce (dawniej wykresy
// ggplot i odczyty z serwera). Silnik: window.lcSF (shared/lc_stat_figures.js),
// funkcje kursu: window.lcRisk (R/risk_figures.js). Przedrostek i10m_ odróżnia je
// od rycin prototypów punktów stop (modules/proto_*.js).
//
// Wszystkie panele liczą na jednym kontrakcie okresu pracy (mission(), odpowiednik
// risk_mission_analysis() z R/risk_math.R). Ustawienia — wymagany czas pracy, model wentylatora,
// R zasilania i sterownika, P(I), czułość, budżet, zakres u — stoją na kartach w różnych
// rozdziałach; settings() czyta je z całego dokumentu, a zmiana dowolnego z nich
// odświeża wszystkie ryciny (zdarzenie lc:sf-redraw).
//
//   i10m_inspection     — Dodatek: partia zaworów (same odczyty)
//   i10m_life           — Karta 2: oba modele czasu życia wentylatora
//   i10m_system         — Redukcja: elementy systemu w tym samym okresie pracy (schemat blokowy)
//   i10m_fta            — Integracja: drzewo błędów z bieżącymi P(I), P(D | I), P(S | I) i P(TOP)
//   i10m_interventions  — Opcje: P(TOP) po każdym działaniu, budżet
//   i10m_scenarios      — Niepewność: opcje w trzech scenariuszach
//   i10m_memo           — Notatka: wynik, działanie, kryterium (kartka z pięcioma punktami)
//
// Funkcje liczące są w window.lcI10Charts (testy: tests/testthat/test-i10-wykresy.R).
(function () {
  "use strict";
  var root = typeof window !== "undefined" ? window : globalThis;
  var R = root.lcRisk;

  // risk_parallel_reliability(rep(r, k)).
  function parallel(r, k) { var q = 1; for (var i = 0; i < k; i++) q *= 1 - r; return 1 - q; }
  function lifeCurve(model, t) { var x = t / 1693; return model === "exp" ? Math.exp(-t / 1500) : Math.exp(-(x * x)); }
  // risk_mission_analysis(): jeden kontrakt okresu pracy dla kart, interwencji, scenariuszy i rekomendacji.
  // s: {time, model, power, controller, init, sens}; id: "none" albo interwencja; stress: mnożnik scenariusza.
  function mission(s, id, stress) {
    var m = stress == null ? 1 : stress;
    // Scenariusz skaluje skumulowany hazard, zachowując spójność czasu.
    var fan = Math.pow(lifeCurve(s.model, s.time), m);
    var power = Math.pow(s.power, s.time / 1000 * m), controller = Math.pow(s.controller, s.time / 1000 * m);
    var init = Math.min(1, s.init * m), miss = Math.min(1, (1 - s.sens) * m);
    // Założona skuteczność działania: 50% bazowo, słabsza w ostrożnym scenariuszu.
    var efficacy = Math.max(0, Math.min(1, 0.5 * (2 - m))), branches = 2;
    if (id === "detector") miss = miss * (1 - efficacy);
    else if (id === "prevention") init = init * (1 - efficacy);
    else if (id === "power") power = parallel(power, 2);
    else if (id === "fan") branches = 3;
    var par = parallel(fan, branches), system = power * controller * par;
    return { fan_r: fan, power_r: power, controller_r: controller, parallel_r: par, system_r: system,
             initiation: init, miss: miss, cooling_failure: 1 - system,
             top: init * (1 - (1 - miss) * (1 - (1 - system))), efficacy: efficacy };
  }
  // risk_bayes(), risk_at_least_one(), risk_zero_failure_upper(n, 0.95).
  function bayes(prev, sens, fpr) { var den = sens * prev + fpr * (1 - prev); return den === 0 ? NaN : sens * prev / den; }
  function atLeastOne(n, p) { return 1 - Math.pow(1 - p, n); }
  function zeroFailureUpper(n) { return -Math.expm1(Math.log1p(-0.95) / n); }
  // risk_format_probability(): liczba i procent w nawiasie.
  function formatProbability(x) {
    if (typeof x !== "number" || !isFinite(x)) return "—";
    var d = 3;
    if (x > 0 && x < 0.01) d = Math.max(3, Math.min(12, Math.ceil(-Math.log10(x)) + 2));
    return R.fixed(x, d) + " (" + R.fixed(100 * x, Math.max(1, d - 2)) + "%)";
  }
  // Wyniki trzech scenariuszy (optymistyczny, bazowy, ostrożny) dla każdej interwencji.
  function scenarios(s, ids, u) {
    return [1 - u, 1, 1 + u].map(function (m) { return ids.map(function (id) { return mission(s, id, m).top; }); });
  }
  // Najlepsze działania w budżecie w jednym scenariuszu; równe wyniki razem („A / B”).
  function winners(results, options, budget) {
    var ok = options.map(function (o, i) { return i; }).filter(function (i) { return options[i].cost_index <= budget; });
    if (!ok.length) return "";
    var best = Math.min.apply(null, ok.map(function (i) { return results[i]; }));
    return ok.filter(function (i) { return Math.abs(results[i] - best) < 1e-12; }).map(function (i) { return options[i].label; }).join(" / ");
  }
  function settingsLabel(s) {
    return (s.model === "exp" ? "wykładniczy" : "Weibull") + ", " + s.time + " h, P(I) " + R.fmtP(s.init) + ", czułość " + R.fmtP(s.sens);
  }
  root.lcI10Charts = { mission: mission, lifeCurve: lifeCurve, bayes: bayes, atLeastOne: atLeastOne,
    zeroFailureUpper: zeroFailureUpper, formatProbability: formatProbability, scenarios: scenarios,
    winners: winners, settingsLabel: settingsLabel, parallel: parallel };

  var C = root.lcCharts, S = root.lcSF;
  if (!C || !S || !R) return;

  var DASH = [6, 5], figures = {};
  var DEFAULTS = { i10_time: 1000, i10_life_model: "exp", i10_power: 0.98, i10_controller: 0.95, i10_init: 0.005,
                   i10_sens: 0.95, i10_budget: 2, i10_uncertainty: 0.2 };
  function control(id) {
    var el = document.getElementById(id);
    if (!el) return DEFAULTS[id];
    if (el.classList.contains("lc-seg-input")) return el.querySelector("input:checked").value;  // lc_segmented()
    return el.tagName === "SELECT" ? el.value : Number(el.value);
  }
  // Ustawienia kart z całego dokumentu.
  function settings() {
    return { time: control("i10_time"), model: control("i10_life_model"), power: control("i10_power"),
             controller: control("i10_controller"), init: control("i10_init"), sens: control("i10_sens") };
  }
  // Zmiana ustawienia na dowolnej karcie odświeża wszystkie ryciny wykładu.
  function refresh(e) {
    // Opcje lc_segmented() nie mają id, tylko wspólną nazwę.
    if (!e.target || !Object.prototype.hasOwnProperty.call(DEFAULTS, e.target.id || e.target.name)) return;
    document.querySelectorAll('.lc-sf[data-fig^="i10m_"]').forEach(function (fig) {
      if (!fig.contains(e.target)) fig.dispatchEvent(new CustomEvent("lc:sf-redraw"));
    });
  }
  // Panele układu, drzewa i scenariuszy powtarzają wcześniejsze kontrolki; wszystkie kopie mają tę samą wartość.
  var TWINS = [["i10_time", "i10_sys_time"], ["i10_life_model", "i10_sys_model", "i10_fta_model", "i10_scen_model"], ["i10_sens", "i10_fta_sens"],
               ["i10_budget", "i10_scen_budget"], ["i10_target", "i10p16_limit"]];
  function mirror(e) {
    var key = e.target && (e.target.id || e.target.name);
    TWINS.forEach(function (ids) {
      if (ids.indexOf(key) >= 0) ids.forEach(function (id) { if (id !== key) copyTo(id, e); });
    });
  }
  function copyTo(id, e) {
    var other = document.getElementById(id);
    if (!other) return;
    if (other.classList.contains("lc-seg-input")) {
      other = other.querySelector('input[value="' + e.target.value + '"]');
      if (other.checked) return;
      other.checked = true;
    } else {
      if (other.value === e.target.value) return;
      other.value = e.target.value;
    }
    other.dispatchEvent(new Event(e.type, { bubbles: true }));
  }
  document.addEventListener("input", mirror);
  document.addEventListener("change", mirror);
  document.addEventListener("input", refresh);
  document.addEventListener("change", refresh);

  function byId(options, id) { return options.filter(function (o) { return o.id === id; })[0]; }
  function ids(options) { return options.map(function (o) { return o.id; }); }

  figures.i10m_inspection = {
    update: function (el) {
      var n = Number(el.querySelector("#i10_n").value), p = Number(el.querySelector("#i10_p").value);
      S.setValue(el, "insp_mean", R.rnd(n * p, 2));
      S.setValue(el, "insp_any", R.fmtP(atLeastOne(n, p)));
      S.setValue(el, "insp_upper", R.fmtP(zeroFailureUpper(n)));
    }
  };

  // Oba modele na stałych osiach (0–3000 h, 0–1) i w stałych kolorach; model przekazany
  // dalej ma grubszą linię. Kreska pionowa: przecięcie krzywych (config.cross).
  figures.i10m_life = {
    draw: function (v, P, k, state) {
      var s = settings(), cross = state.config.cross, left = s.time > 2400;
      var M = [{ id: "exp", name: "wykładniczy", color: "#d7633c" }, { id: "weibull", name: "Weibull", color: P.ink }];
      var layers = [{ type: "vline", x: cross, color: P.ref, width: 1.2, dash: [3, 3] },
                    { type: "text", x: cross, y: "top", text: "przecięcie " + Math.round(cross) + " h", color: P.subtle, align: "left", mono: true }];
      M.forEach(function (m) {
        layers.push({ type: "line", data: R.curve(function (t) { return lifeCurve(m.id, t); }, 0, 3000, 400), color: m.color, width: m.id === s.model ? 3.6 : 1.8 });
      });
      layers.push({ type: "vline", x: s.time, color: P.ref, width: 1.4, dash: DASH });
      M.forEach(function (m) {
        var y = lifeCurve(m.id, s.time), top = y >= lifeCurve(m.id === "exp" ? "weibull" : "exp", s.time);
        layers.push({ type: "point", x: s.time, y: y, color: m.color, size: 11 });
        layers.push({ type: "text", x: s.time, y: y, text: R.fmtP(y), color: m.color, align: left ? "right" : "left", valign: top ? "bottom" : "top", mono: true, bold: true, halo: true });
      });
      return { x: [0, 3000], y: [0, 1], xTicks: [0, 500, 1000, 1500, 2000, 2500, 3000],
        handles: [{ id: "i10_time", x: s.time, y: lifeCurve(s.model, s.time) }], layers: layers,
        legend: M.map(function (m) { return { color: m.color, text: m.name + (m.id === s.model ? " (przekazany dalej)" : "") }; }),
        xName: "Czas (h)", yName: "R(t)",
        aria: "Krzywe obu modeli czasu życia wentylatora; model przekazany dalej grubszą linią, z zaznaczonym wymaganym czasem pracy." };
    },
    update: function (el) {
      var s = settings(), d = lifeCurve("weibull", s.time) - lifeCurve("exp", s.time);
      S.setValue(el, "life_r", R.fmtP(mission(s, "none").fan_r));
      S.setValue(el, "life_diff", (d >= 0 ? "+" : "−") + Math.abs(d).toFixed(3));
    }
  };

  // Schemat blokowy z bieżącymi niezawodnościami. Paski w blokach mają stałą skalę 0–1.
  function sysBlock(x, y, name, r) {
    return '<rect class="i10p-box" x="' + x + '" y="' + y + '" width="170" height="80" rx="8"/>' +
      '<text x="' + (x + 85) + '" y="' + (y + 21) + '" font-size="14" text-anchor="middle">' + name + "</text>" +
      '<text class="i10p-mono" x="' + (x + 85) + '" y="' + (y + 48) + '" font-size="21" font-weight="700" text-anchor="middle">' + R.fmtP(r) + "</text>" +
      '<rect class="i10re-track" x="' + (x + 12) + '" y="' + (y + 60) + '" width="146" height="9" rx="4.5"/>' +
      '<rect class="i10re-bar" x="' + (x + 12) + '" y="' + (y + 60) + '" width="' + (146 * r).toFixed(1) + '" height="9" rx="4.5"/>';
  }
  function sysStage(b, time) {
    var link = function (d) { return '<path class="i10p-link" d="' + d + '"/>'; };
    return '<svg class="i10p-svg" style="max-width:800px" viewBox="0 0 800 320" role="img" aria-label="Schemat układu przy czasie pracy ' + time +
      " h: zasilanie " + R.fmtP(b.power_r) + ", sterownik " + R.fmtP(b.controller_r) + ", wentylatory po " + R.fmtP(b.fan_r) +
      ", oba razem " + R.fmtP(b.parallel_r) + ", układ " + R.fmtP(b.system_r) + '.">' +
      '<rect class="i10re-group" x="474" y="6" width="260" height="226" rx="10"/>' +
      '<text x="604" y="26" fill="#142842" font-size="13" text-anchor="middle">oba wentylatory razem: <tspan class="i10p-mono" font-size="16" font-weight="700">' + R.fmtP(b.parallel_r) + "</tspan></text>" +
      link("M24,130 H52 M222,130 H258 M428,130 H492 M492,82 V178 M492,82 H519 M492,178 H519 M689,82 H716 M689,178 H716 M716,82 V178 M716,130 H776") +
      '<circle class="i10p-ink" cx="18" cy="130" r="6"/><circle class="i10p-ink" cx="782" cy="130" r="6"/>' +
      sysBlock(52, 90, "Zasilanie Z", b.power_r) + sysBlock(258, 90, "Sterownik C", b.controller_r) +
      sysBlock(519, 42, "Wentylator 1", b.fan_r) + sysBlock(519, 138, "Wentylator 2", b.fan_r) +
      '<text x="52" y="276" font-size="15" font-weight="600">Cały układ</text>' +
      '<rect class="i10re-track" x="150" y="260" width="500" height="20" rx="10"/>' +
      '<rect class="i10re-bar is-sys" x="150" y="260" width="' + (500 * b.system_r).toFixed(1) + '" height="20" rx="10"/>' +
      '<text class="i10p-mono" x="668" y="277" font-size="21" font-weight="700">' + R.fmtP(b.system_r) + "</text>" +
      [0, 0.5, 1].map(function (v) { return '<text class="i10p-subtle" x="' + (150 + 500 * v) + '" y="300" font-size="12" text-anchor="middle">' + v + "</text>"; }).join("") +
      "</svg>";
  }
  figures.i10m_system = {
    update: function (el) {
      var s = settings(), b = mission(s, "none");
      el.querySelector('[data-role="stage"]').innerHTML = sysStage(b, s.time);
      S.setValue(el, "sys_line", "R układu = " + [b.power_r, b.controller_r, b.parallel_r].map(R.fmtP).join(" · ") + " = " + R.fmtP(b.system_r) +
        ", czyli P(S | I) = " + R.fmtP(b.cooling_failure));
      S.setValue(el, "sys_note", s.time === 1000
        ? "Przy 1000 h niezawodności zasilania i sterownika są takie jak w danych."
        : "Gdyby zasilanie i sterownik zostały przy danych dla 1000 h, wyszłoby " + R.fmtP(s.power * s.controller * b.parallel_r) +
          (s.time > 1000 ? ", czyli za dużo." : ", czyli za mało."));
    }
  };

  // Drzewo błędów z bieżącymi liczbami, rysowane jak w wykładzie 09 (09-drzewo-bledow/modules/sceny.js):
  // prostokąty zdarzeń, bramki AND i OR, liście w kołach, symbol po lewej, liczba po prawej albo pod opisem.
  var TREE_ICONS = {
    top: '<path fill="#eab478" d="M-19 14V-2L0-10L19-2V14Z"/><path fill="#365475" d="M-14 14V2H-5V14M5 14V2H14V14"/>' +
      '<g transform="translate(0 -4) scale(.8)"><path fill="#fff" d="M-5 1V-12a5 5 0 0 1 10 0V1a9 9 0 1 1-10 0Z"/><circle fill="#e05229" cy="8" r="5"/><path stroke="#e05229" stroke-width="4" d="M0 7V-7"/></g>',
    heat: '<path fill="#fff" d="M-5 1V-12a5 5 0 0 1 10 0V1a9 9 0 1 1-10 0Z"/><circle fill="#e05229" cy="8" r="5"/><path stroke="#e05229" stroke-width="4" d="M0 7V-7"/><path d="M9-12H15M9-6H13"/>',
    shield: '<path fill="#adcfd6" d="M0-17L15-11Q15 9 0 18Q-15 9-15-11Z"/><path stroke="#942728" stroke-width="4" d="M-6-7L6 6M6-7L-6 6"/>',
    detector: '<path fill="#98bfce" d="M-18-6H18L14 5Q0 15-14 5Z"/><ellipse cy="-6" rx="18" ry="6" fill="#f3fbfd"/><ellipse cy="-6" rx="6" ry="2" fill="#609aa9"/><path d="M-9 1V5M-3 2V7M3 2V7M9 1V5"/>',
    fan: '<circle r="18" fill="#ecf7f6"/>' + [0, 120, 240].map(function (a) { return '<path transform="rotate(' + a + ')" fill="#6ba6b7" d="M0 0Q-16-16 1-15Q11-13 0 0Z"/>'; }).join("") + '<circle r="4" fill="#ffb562"/>'
  };
  function treeIcon(key, x, y) {
    return '<g transform="translate(' + x + " " + y + ')" fill="none" stroke="var(--upwr-ink)" stroke-width="2" stroke-linejoin="round" stroke-linecap="round">' + TREE_ICONS[key] + "</g>";
  }
  function treeLines(x, y, lines, bold) {
    return lines.map(function (t, i) { return '<text x="' + x + '" y="' + (y + 16 * i) + '" font-size="13" text-anchor="middle"' + (bold ? ' font-weight="700"' : "") + ">" + t + "</text>"; }).join("");
  }
  function treeValue(x, y, p, anchor, size) {
    return '<text class="i10p-mono" x="' + x + '" y="' + y + '" font-size="' + size + '" font-weight="700" text-anchor="' + anchor + '">' + R.fmtP(p) + "</text>";
  }
  // Zdarzenie z bramką pod spodem; (x, y) to środek górnej krawędzi.
  // was: poprzednia liczba pokazana pod bieżącą, gdy działanie ją zmieniło.
  function treeWas(x, y, was, anchor) {
    return was == null ? "" : '<text class="i10p-mono i10p-subtle" x="' + x + '" y="' + y + '" font-size="12" text-anchor="' + anchor + '">było ' + R.fmtP(was) + "</text>";
  }
  function treeBox(x, y, lines, p, gate, icon, bold, was) {
    var t = y + 54, b = t + 36;
    var shape = gate === "AND"
      ? "M" + (x - 23) + "," + b + " V" + (t + 23) + " A23 23 0 0 1 " + (x + 23) + "," + (t + 23) + " V" + b + " Z"
      : "M" + (x - 23) + "," + b + " Q" + (x - 23) + "," + (t + 11) + " " + x + "," + t + " Q" + (x + 23) + "," + (t + 11) + " " + (x + 23) + "," + b + " Q" + x + "," + (b - 11) + " " + (x - 23) + "," + b + " Z";
    return '<path class="i10p-link" d="M' + x + "," + (y + 46) + " V" + t + '"/>' +
      '<rect class="i10re-event" x="' + (x - 75) + '" y="' + y + '" width="150" height="46" rx="5"/>' + treeLines(x, y + 20, lines, bold) +
      '<path class="i10re-gate" d="' + shape + '"/><text x="' + x + '" y="' + (b - 12) + '" font-size="11" font-weight="700" text-anchor="middle">' + gate + "</text>" +
      treeIcon(icon, x - 102, y + 23) + treeValue(x + 84, y + 29, p, "start", bold ? 19 : 16) + treeWas(x + 84, y + 46, was, "start");
  }
  function treeLeaf(x, y, letter, lines, p, icon, was) {
    var hit = was != null;
    return '<circle class="i10re-event' + (hit ? " is-hit" : "") + '" cx="' + x + '" cy="' + (y + 28) + '" r="26"/><text x="' + x + '" y="' + (y + 34) + '"' + (hit ? ' style="fill:#142842"' : "") + ' font-size="18" font-weight="700" text-anchor="middle">' + letter + "</text>" +
      treeLines(x, y + 73, lines) + treeIcon(icon, x - 53, y + 28) + treeValue(x, y + 110, p, "middle", 16) + treeWas(x, y + 127, was, "middle");
  }
  // Te same symbole rysuje scena „drzewo” (modules/proto_rd.js).
  root.lcI10Tree = { box: treeBox, leaf: treeLeaf };
  function treeStage(b) {
    var or = 1 - (1 - b.miss) * b.system_r;
    return '<svg class="i10p-svg" style="max-width:700px" viewBox="0 0 560 402" role="img" aria-label="Drzewo błędów: utrata ochrony ' + R.fmtP(b.top) +
      ", przegrzanie " + R.fmtP(b.initiation) + ", niewykrycie " + R.fmtP(b.miss) + ", awaria chłodzenia " + R.fmtP(b.cooling_failure) + '.">' +
      '<path class="i10p-link" d="M237,92 V128 M125,146 V128 H350 V146 M350,227 V268 M275,288 V268 H425 V288"/>' +
      treeBox(237, 6, ["Utrata ochrony", "w okresie pracy"], b.top, "AND", "top", true) +
      treeLeaf(125, 144, "I", ["Przegrzanie", "komory"], b.initiation, "heat") +
      treeBox(350, 146, ["Brak detekcji", "lub chłodzenia"], or, "OR", "shield") +
      treeLeaf(275, 286, "D", ["Przegrzanie", "niewykryte"], b.miss, "detector") +
      treeLeaf(425, 286, "S", ["Chłodzenie", "nie wytrzyma"], b.cooling_failure, "fan") + "</svg>";
  }
  figures.i10m_fta = {
    update: function (el) {
      var s = settings(), b = mission(s, "none");
      var base = mission({ time: DEFAULTS.i10_time, model: DEFAULTS.i10_life_model, power: DEFAULTS.i10_power,
        controller: DEFAULTS.i10_controller, init: DEFAULTS.i10_init, sens: DEFAULTS.i10_sens }, "none").top;
      var change = Math.round(100 * (b.top / base - 1));
      el.querySelector('[data-role="stage"]').innerHTML = treeStage(b);
      S.setValue(el, "fta_top", R.fmtP(b.top)); S.setValue(el, "fta_freq", R.naturalFrequency(b.top, 10000));
      S.setValue(el, "fta_line", "P(TOP) = " + R.fmtP(b.initiation) + " · [1 − " + R.fmtP(1 - b.miss) + " · " + R.fmtP(b.system_r) + "] = " + R.fmtP(b.top));
      S.setValue(el, "fta_note", Math.abs(b.top - base) < 1e-12 ? "To wynik dla danych Bananpolu."
        : "Dla danych Bananpolu P(TOP) wynosi " + R.fmtP(base) + "; przy tych ustawieniach jest " +
          (change ? "o " + Math.abs(change) + "% " + (change < 0 ? "mniejsze" : "większe") : "prawie takie samo") + ".");
    }
  };

  figures.i10m_interventions = {
    draw: function (v, P, k, state, vals) {
      var s = settings(), options = state.config.options, budget = Number(vals.i10_budget), base = mission(s, "none").top;
      var layers = [], labels = {}, n = options.length, INK = "#142842";
      // Kolejność wierszy jak w przełączniku, więc słupek nie zmienia miejsca.
      options.forEach(function (o, i) {
        var y = n - i, top = mission(s, o.id).top, ok = o.cost_index <= budget;
        labels[y] = o.wrapped;
        layers.push({ type: "hbins", data: [[y - 0.36, y + 0.36, top]], color: ok ? "#ffce88" : "#e3eaef",
                      stroke: o.id === vals.i10_intervention ? "#d7633c" : undefined, lineWidth: 3 });
        layers.push({ type: "text", x: 0, y: y, text: " " + R.fmtP(top) + ", koszt " + o.cost_index,
                      color: INK, align: "left", valign: "middle", mono: true, bold: ok });
      });
      layers.push({ type: "vline", x: base, color: P.ink, width: 1.6, dash: DASH });
      layers.push({ type: "text", x: base, y: "top", text: "bez działania " + R.fmtP(base), color: P.ink, align: "right", mono: true });
      return { x: [0, base * 1.06], y: [0.4, n + 0.9], layers: layers, yLabels: labels, noYGrid: true,
        legend: [{ color: "#ffce88", text: "W budżecie", box: true }, { color: "#e3eaef", text: "Poza budżetem", box: true }],
        xName: "P(TOP) na okres pracy po działaniu", yName: "",
        aria: "Ryzyko po czterech działaniach z oznaczeniem dostępności w budżecie; bez działania " + R.fmtP(base) + "." };
    },
    update: function (el, state) {
      var o = byId(state.config.options, control("i10_intervention")), s = settings();
      var base = mission(s, "none").top, top = mission(s, o.id).top;
      S.setValue(el, "int_top", R.fmtP(top));
      S.setValue(el, "int_cut", Math.round(100 * (1 - top / base)) + "%");
      S.setValue(el, "int_cost", String(o.cost_index)); S.setValue(el, "int_feasibility", o.feasibility);
      S.setValue(el, "int_unit", ((base - top) / o.cost_index).toFixed(5));
    }
  };

  var SCENARIOS = ["optymistycznym", "bazowym", "ostrożnym"];
  // Odcinek od wyniku optymistycznego do ostrożnego, kropka to wynik bazowy.
  figures.i10m_scenarios = {
    draw: function (v, P, k, state) {
      var s = settings(), budget = control("i10_budget"), u = control("i10_uncertainty"), layers = [], labels = {};
      var rows = [{ id: "none", wrapped: "Bez działania", cost_index: 0 }].concat(state.config.options), n = rows.length;
      // Stała oś: największy wynik przy u = 0.5 dla bieżących ustawień kart, więc
      // suwak u zmienia długość odcinków, a nie skalę.
      var max = mission(s, "none", 1.5).top, items = [], points = [];
      rows.forEach(function (o, i) {
        var y = n - i, r = [1 - u, 1, 1 + u].map(function (m) { return mission(s, o.id, m).top; }), ok = o.cost_index <= budget;
        labels[y] = o.wrapped;
        items.push({ from: [r[0], y], to: [r[2], y], color: o.id === "none" ? "#9fb3c4" : ok ? "#ff9f45" : "#dbe3e9" });
        points.push([r[1], y]);
        layers.push({ type: "text", x: r[2], y: y, text: R.fmtP(r[2]), color: P.soft, align: "left", valign: "middle", mono: true });
      });
      layers.unshift({ type: "segs", width: 13, items: items });
      layers.push({ type: "points", data: points, color: "#142842", size: 10 });
      return { x: [0, max * 1.25], y: [0.4, n + 0.6], layers: layers, yLabels: labels, noYGrid: true,
        legend: [{ color: "#ff9f45", text: "w budżecie", box: true }, { color: "#dbe3e9", text: "poza budżetem", box: true }],
        xName: "P(TOP) na okres pracy: od scenariusza optymistycznego do ostrożnego", yName: "",
        aria: "Przedziały ryzyka po każdym działaniu w trzech scenariuszach przy u = " + u + "." };
    },
    update: function (el, state) {
      var s = settings(), options = state.config.options, budget = control("i10_budget");
      var best = scenarios(s, ids(options), control("i10_uncertainty")).map(function (row) { return winners(row, options, budget); });
      var same = best.every(function (b) { return b === best[0]; });
      S.setValue(el, "scen_text", "Najmniejsze ryzyko w budżecie " + budget + (same
        ? " daje w każdym scenariuszu: " + best[0] + "."
        : " zależy od scenariusza. " + SCENARIOS.map(function (name, j) { return (j ? "w " : "W ") + name + ": " + best[j]; }).join("; ") + "."));
      S.setValue(el, "scen_settings", "Kropka to scenariusz bazowy, liczba z prawej to wynik w scenariuszu ostrożnym. Ustawienia z poprzednich rozdziałów: " + settingsLabel(s) + ".");
    }
  };

  // Punkty 4 i 5 notatki zależą od rodzaju działania.
  var MEMO = {
    detector: ["Skuteczność czujnika (EFF mniej przeoczeń) jest założona i wymaga pilotażu.", "sprawdza, ile przegrzań nowy czujnik wykrył."],
    prevention: ["Skuteczność działania (EFF mniej przegrzań) jest założona i wymaga pilotażu.", "mierzy, jak często komora się przegrzewa. Jeśli spadek jest mniejszy niż 25%, notatka wraca do przeglądu."],
    power: ["Zakładamy, że drugie zasilanie zawodzi niezależnie od pierwszego.", "sprawdza, czy oba zasilania nie mają wspólnej przyczyny awarii."],
    fan: ["Zakładamy, że trzeci wentylator zawodzi niezależnie od pozostałych.", "sprawdza, czy wentylatory nie mają wspólnej przyczyny awarii."]
  };
  figures.i10m_memo = {
    update: function (el, state) {
      var s = settings(), cfg = state.config, options = cfg.options, budget = control("i10_budget"), u = control("i10_uncertainty");
      var o = byId(options, control("i10_recommend")), target = control("i10_target"), top = mission(s, "none").top;
      var all = scenarios(s, ids(options), u), at = options.indexOf(o), r = all.map(function (row) { return row[at]; });
      var affordable = o.cost_index <= budget, meets = r[2] <= target, best = winners(all[1], options, budget);
      S.setValue(el, "memo_1", "Bez działania ochrona zawodzi w " + Math.round(1e4 * top) + " okresach pracy na 10 000 (P(TOP) = " + R.fmtP(top) +
        "). Przy " + cfg.missions + " okresach w roku, każdym z nowymi elementami, daje to rocznie " + R.fmtP(atLeastOne(cfg.missions, top)) + ".");
      S.setValue(el, "memo_2", o.label + ", koszt " + o.cost_index + (affordable ? ", mieści się w budżecie " : ", przekracza budżet ") + budget +
        ". P(TOP) po działaniu: " + R.fmtP(r[1]) + ", a w scenariuszach od " + R.fmtP(r[0]) + " do " + R.fmtP(r[2]) + "." +
        (best.split(" / ").indexOf(o.label) < 0 ? " Mniejsze ryzyko w tym budżecie daje: " + best + "." : ""));
      S.setValue(el, "memo_3", "Limit " + R.fmtP(target) + (meets ? " jest spełniony" : " nie jest spełniony") + ": scenariusz ostrożny daje " + R.fmtP(r[2]) + ".");
      S.setValue(el, "memo_4", "Elementy są nowe na początku okresu pracy i nie są w nim naprawiane, a detekcja i chłodzenie zawodzą niezależnie. " +
        MEMO[o.id][0].replace("EFF", Math.round(100 * cfg.efficacy) + "%") + " Model nie obejmuje skutków utraty ochrony.");
      S.setValue(el, "memo_5", "Kierownik utrzymania. Po pierwszych okresach pracy " + MEMO[o.id][1] + " Przegląd także po każdej zmianie instalacji.");
      S.setValue(el, "memo_verdict", affordable && meets ? "Można rekomendować" : affordable ? "Limit przekroczony" : "Poza budżetem");
      el.querySelector('[data-role="verdict"]').classList.toggle("is-ok", affordable && meets);
      S.setValue(el, "memo_settings", "Ustawienia z poprzednich rozdziałów: " + settingsLabel(s) + "; budżet " + budget + "; u = " + u + ".");
    }
  };

  S.register(figures);
})();
