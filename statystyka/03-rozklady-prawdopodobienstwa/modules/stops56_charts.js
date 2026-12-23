// Punkty stop rozdziałów 5–6 (stops_ch5.R, stops_ch6.R): Ryc. 5.9, 6.6.
// Silnik: window.lcSF, rozkłady i losowanie: window.lcDist, pomocniki: window.lc03Sim (sim_charts.js).
//
//   s3p-normal  — Ryc. 5.9 „Normalny czy nie?”: zmienne z ankiety (config) na tle N(m, s)
//   s3p-friends — Ryc. 6.6 „Grupka przyjaciół”: średnie z zależnych ocen a obietnica CTG
(function () {
  "use strict";
  var C = window.lcCharts, S = window.lcSF, D = window.lcDist, U = window.lc03Sim;
  if (!C || !S || !D || !U) return;
  var fmt = S.fmt;
  function pct(x, d) { return fmt(100 * x, d == null ? 1 : d) + "%"; }

  // Słupki w skali gęstości: [[l, r, gęstość]].
  function density(bins, n) { return bins.map(function (b) { return [b.l, b.r, b.n / (n * (b.r - b.l))]; }); }

  // ---- Ryc. 5.9: Normalny czy nie? ------------------------------------------
  // Statystyki jak w R: s = sd() (mianownik n − 1), skośność mean((v − m)³) / s³.
  function stats5d(v) {
    var m = U.mean(v), s = U.sd(v), out = 0, m3 = 0;
    v.forEach(function (t) { if (Math.abs(t - m) > 2 * s) out++; m3 += Math.pow(t - m, 3); });
    return { m: m, s: s, tail: out / v.length, skew: m3 / v.length / Math.pow(s, 3) };
  }

  var NORMAL = {
    prepare: function (state, v) {
      var it = state.config.vars[v] || state.config.vars.hk;
      if (state.key !== v) {
        state.key = v;
        state.x = it.x.filter(function (t) { return t != null && isFinite(t); });
        state.st = stats5d(state.x);
      }
      state.lab = it.lab;
    },
    draw: function (v, P, k, state) {
      var x = state.x, st = state.st, m = st.m, s = st.s;
      var hd = density(S.binsGgplot(x, 30), x.length);
      var lo = Math.min(U.min(x), m - 3.5 * s), hi = Math.max(U.max(x), m + 3.5 * s);
      var curve = D.seq(lo, hi, 400).map(function (t) { return [t, D.dnorm(t, m, s)]; });
      var a = Math.min(lo, hd[0][0]), b = Math.max(hi, hd[hd.length - 1][1]), pad = (b - a) * 0.03;
      var top = Math.max(U.max(hd.map(function (r) { return r[2]; })), D.dnorm(m, m, s)) * 1.06;
      return { x: [a - pad, b + pad], y: [0, top], noXGrid: true, xName: state.lab, yName: "Gęstość",
               layers: [{ type: "bins", data: hd, color: P.secondary, alpha: 0.75, stroke: P.surface },
                        { type: "line", data: curve, color: P.accent, width: 2.6 }],
               legend: [{ text: "Słupki: dane z ankiety", color: P.secondary, box: true },
                        { text: "Krzywa: rozkład normalny o tej samej średniej i SD", color: P.accent }],
               aria: "Histogram gęstości: " + state.lab + " (" + x.length + " osób) na tle rozkładu normalnego o tej samej średniej i SD; poza μ ± 2σ leży " +
                     pct(st.tail) + " obserwacji, model normalny przewiduje 4.6%" };
    },
    update: function (root, state) {
      S.setValue(root, "tail", pct(state.st.tail));
      S.setValue(root, "skew", fmt(state.st.skew, 2));
    }
  };

  // ---- Ryc. 6.6: Grupka przyjaciół -------------------------------------------
  // 3000 grupek po n osób: wspólny składnik g (zgodność grupki, ρ) i własne oceny e.
  // Ocena prowadzącego w skali 1–10: μ = 6, σ = 2. Stałe ziarno: te same ustawienia
  // dają te same słupki (jak set.seed(3602) w R).
  var GROUPS = 3000, MU = 6, SIGMA = 2;
  function friendsMeans(rho, n, example) {
    var g = D.rng(3602), common = g.many(GROUPS, g.norm), out = new Array(GROUPS);
    var a = Math.sqrt(rho), b = Math.sqrt(1 - rho);
    for (var i = 0; i < GROUPS; i++) {
      var e = 0;
      for (var j = 0; j < n; j++) {
        var individual = g.norm();
        e += individual;
        if (example && i === 0 && j < 5) example[j] = MU + SIGMA * (a * common[i] + b * individual);
      }
      out[i] = MU + SIGMA * (a * common[i] + b * e / n);
    }
    return out;
  }
  function friendsVals(vals) {
    var rho = Number(vals.s3p_6b_rho), n = Number(vals.s3p_6b_n);
    return { rho: isFinite(rho) ? rho : 0, n: n > 0 ? n : 10 };
  }

  // Pięć osób z pierwszej symulowanej grupki. Podziałka pod sceną obejmuje całe n.
  function cafe(root, state, effective) {
    var panel = root.querySelector(".lc-cafe");
    if (!panel) {
      panel = document.createElement("div");
      panel.className = "lc-cafe";
      root.querySelector(".lc-sf-legend").before(panel);
    }
    var key = state.n + "/" + state.rho;
    if (panel.dataset.scene === key) return;
    panel.dataset.scene = key;
    var ink = "#213b4d", n = state.n;
    var people = ["#a64b45", "#45768b", "#da9237", "#796383", "#427978"];
    function student(coat, i) {
      var talk = state.rho >= [0.2,0.2,0.6,0.4,0.4][i];
      var skin = ["#f1bc86","#bd774f","#e9ac78","#efb683","#a96948"][i];
      var hair = ["#593937",ink,"#944c32","#443035",ink][i];
      var x = 70 + 125*i, mark = fmt(state.example[i],1);
      return '<g transform="translate('+x+' 0)">'+
        '<g transform="scale('+(i===1 || i>=3?-1:1)+' 1)">'+
        '<rect x="-40" y="88" width="48" height="55" rx="9" fill="#795344"/>'+
        (i%2===0?'<path fill="'+hair+'" d="M-19 57Q-35 106 -16 105H4V66Z"/>':'')+
        '<g transform="rotate('+(talk?0:18)+' 0 84)">'+
        '<path fill="'+skin+'" d="M-12 94V75Q-31 43 2 44Q17 44 17 61L22 68L17 69Q18 81 5 79V93Z"/>'+
        '<path fill="'+hair+'" d="M-12 75Q-30 65 -20 48Q-12 33 9 40Q23 40 20 53L3 51L-5 65Q-13 57 -12 69Z"/>'+
        (i===0?'<circle cx="-19" cy="47" r="10" fill="'+hair+'"/>':'')+
        (i===1||i===3?'<path fill="none" d="M-4 60H3M3 57H17V62Q13 71 4 64Z"/>':'')+
        '<circle cx="10" cy="61" r="1.7" fill="'+ink+'" stroke="none"/>'+
        (talk?'<path fill="#fff3dc" d="M8 72H17Q13 79 8 72Z"/>':'<path d="M10 73L16 72"/>')+'</g>'+
        '<path fill="'+coat+'" d="M-32 137L-28 100Q-26 88 -12 85L0 96L7 85Q21 87 25 113L28 137Z"/>'+
        '<path fill="#fff3de" d="M-15 86L0 96L7 85L10 90L1 105L-19 90Z"/>'+
        '<path fill="#fff9ef" d="M-4 140L10 119H48L37 140Z"/><path stroke="#938e83" d="M17 125H37M14 130H34M11 135H31"/>'+
        '<path stroke="#273d50" stroke-width="4" d="M10 105L21 130"/>'+
        '<path fill="'+skin+'" d="M-1 116L9 111Q14 108 19 116L21 123L14 126L1 125Z"/>'+
        '<path fill="'+coat+'" d="M-28 99Q-42 139 -20 134L6 127L2 113L-13 116L-10 107"/>'+
        '<path fill="#ffefd0" d="M-51 119H-32L-34 138H-49ZM-32 122Q-21 124 -33 132"/><path stroke="#965537" d="M-48 122H-35"/></g>'+
        (talk?'<path fill="#fffdf4" d="M-29 5H29Q35 5 35 12V26Q35 33 29 33H8L0 39L-1 33H-29Q-35 33 -35 26V12Q-35 5 -29 5Z"/><text x="0" y="25" text-anchor="middle" fill="'+ink+'" font-size="18" stroke="none" font-weight="700">'+mark+'</text>':'')+'</g>';
    }
    var scene = '<svg aria-hidden="true" viewBox="0 0 640 150" style="width:100%;display:block" stroke="'+ink+'" stroke-width="2" stroke-linejoin="round" stroke-linecap="round">'+
      '<g stroke="none"><path fill="#f3e3c9" d="M0 0H640V150H0Z"/><path fill="#acd5de" d="M19 0H621V95H19Z"/><circle cx="497" cy="34" r="24" fill="#ffdb8d"/>'+
      '<path fill="#769897" d="M19 56Q72 23 122 58T247 56T389 59T549 50T621 50V93H19Z"/>'+
      '<path stroke="#fffae5" stroke-width="6" d="M19 35H621M132 0V92M257 0V92M382 0V92M507 0V92"/>'+
      '<path fill="#955e44" d="M0 89H640V99H0Z"/><path fill="#d7a46d" d="M0 114H640V150H0Z"/></g>'+
      [132,382].map(function(x){return '<path d="M'+x+' 0v24"/><path fill="#355261" d="M'+(x-20)+' 43q20 -40 40 0Z"/><path stroke="#ffe293" stroke-width="4" d="M'+(x-16)+' 44h32"/>';}).join('')+
      people.map(student).join('')+'<path fill="#a96c48" d="M0 142H640V150H0Z"/></svg>';
    var row = "";
    for (var j=0;j<n;j++) {
      var fraction = Math.min(1,Math.max(0,effective-j));
      var shape = '<path d="M0 6a5 5 0 1 0 10 0a5 5 0 1 0 -10 0M-3 23v-3a8 7 0 0 1 16 0v3Z"/>';
      row += '<g transform="translate('+(315+(j-(n-1)/2)*20)+' 0)"><g fill="currentColor" opacity=".17">'+shape+'</g>'+
        (fraction?'<svg x="-3" width="'+(16*fraction)+'" height="24" overflow="hidden"><g transform="translate(3 0)" fill="var(--upwr-accent)">'+shape+'</g></svg>':'')+'</g>';
    }
    panel.innerHTML = scene+'<div style="font-size:.87em;text-align:center;margin:5px 0">'+
      (n===5?'5 osób':'5 z '+n+' osób')+' z pierwszej grupki · odpowiednik niezależnych ocen: <b>'+fmt(effective,2)+'</b></div>'+
      '<svg aria-hidden="true" viewBox="0 0 640 25" style="width:100%;display:block;margin-bottom:10px">'+row+'</svg>';
  }

  var FRIENDS = {
    prepare: function (state, v, vals) {
      var p = friendsVals(vals);
      state.rho = p.rho; state.n = p.n;
      U.resample(state, p.rho + "|" + p.n, function () { state.example = []; return friendsMeans(p.rho, p.n, state.example); });
    },
    draw: function (v, P, k, state) {
      var m = state.data, n = state.n, se = SIGMA / Math.sqrt(n), X = [2, 10];
      // coord_cartesian(xlim = c(2, 10)): słupki przycięte do zakresu osi.
      var hd = density(S.binsWidth(m, 0.1), m.length)
        .filter(function (r) { return r[1] > X[0] && r[0] < X[1]; })
        .map(function (r) { return [Math.max(X[0], r[0]), Math.min(X[1], r[1]), r[2]]; });
      var curve = D.seq(X[0], X[1], 400).map(function (t) { return [t, D.dnorm(t, MU, se)]; });
      var top = Math.max(U.max(hd.map(function (r) { return r[2]; })), D.dnorm(MU, MU, se)) * 1.06;
      return { x: X, y: [0, top], xTicks: [2, 4, 6, 8, 10], noXGrid: true,
               xName: "Średnia ocena prowadzącego w grupce (1–10)", yName: "Gęstość",
               layers: [{ type: "bins", data: hd, color: P.secondary, alpha: 0.75, stroke: P.surface },
                        { type: "line", data: curve, color: P.accent, width: 2.6 }],
               legend: [{ text: "Słupki: " + GROUPS + " grupek", color: P.secondary, box: true },
                        { text: "Krzywa: obietnica CTG, N(μ, σ/√n)", color: P.accent }],
               aria: "Histogram średnich ocen z " + GROUPS + " grupek po " + n + " osób przy ρ = " + fmt(state.rho, 1) +
                     " na tle krzywej N(6, 2/√" + n + "); SE z symulacji " + fmt(U.sd(m), 2) + ", σ/√n = " + fmt(se, 2) };
    },
    update: function (root, state) {
      var n = state.n;
      S.setValue(root, "se_sim", fmt(U.sd(state.data), 2));
      S.setValue(root, "se_ctg", fmt(SIGMA / Math.sqrt(n), 2));
      var effective = n / (1 + (n - 1) * state.rho);
      S.setValue(root, "n_eff", fmt(effective, 2));
      cafe(root, state, effective);
    },
    // Podpis: niezależne oceny (ρ = 0) albo zgodna grupka (ρ > 0).
    noteKey: function (vals) { return friendsVals(vals).rho === 0 ? "indep" : "dep"; }
  };

  window.lc03Stops56 = { stats5d: stats5d, friendsMeans: friendsMeans };
  S.register({ "s3p-normal": NORMAL, "s3p-friends": FRIENDS });
})();
