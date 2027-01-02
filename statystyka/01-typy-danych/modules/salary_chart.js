// Pensje w firmie: histogram + pasek obserwacji ze średnią, medianą i (opcjonalnie)
// średnią uciętą liczonymi na żywo („Zarobki w firmie: średnia vs mediana” i „Odporność: średnia vs mediana vs średnia ucięta”). Kliknięcie na którymkolwiek
// wykresie dopisuje pensję w tym miejscu; punkt prezesa („Zarobki w firmie: średnia vs mediana”) przeciąga się po pasku.
// Kontener .lc-salary[data-config] z <div class="lc-ec" data-role="hist">,
// <div class="lc-ec" data-role="strip">, przyciskami [data-s-act="ceo|out1|out5|reset"]
// i odczytami [data-role=...]. data-config (JSON z R): {n, shape, scale, shift, trim,
// ceo, ceo_value, hi, hi_wide, bin, bin_wide, snap}. Wymaga chart_utils.js (window.lc01).
// ECharts: oba wykresy mają stałe marginesy siatki, więc osie x są wyrównane.
(function () {
  var Charts = window.lcCharts;
  var U = window.lc01;
  if (!U) return;

  // „Zarobki w firmie: średnia vs mediana”. Pracownicy tworzą tło, liczebność próby odczytujemy z wykresu.
  function office(hist, handle) {
    var head = '<path fill="#edb581" d="M-9 12Q-10 0 3 2Q14 2 11 17L7 22V28H-5V21Q-10 21 -9 16L-13 15Z"/>'+
      '<path fill="#a5adb0" d="M-10 9Q-14 3 -5 1Q7 -4 12 5Q15 12 8 19L6 12L3 15L1 7Q-5 10 -10 9Z"/>'+
      '<path fill="#f3e8cd" d="M-11 11H-3V15Q-7 19 -10 15Z"/><path d="M-3 12L5 11M-8 18L-5 19"/>'+
      '<path fill="#263e56" d="M-18 46L-16 32Q-16 27 -6 24L1 29L7 23Q17 25 18 34L19 46Z"/>'+
      '<path fill="#fffdf3" d="M-6 24L1 29L7 23L1 44Z"/><path fill="#903449" stroke="none" d="M-2 29H4L2 33L3 39L1 44L-2 38L0 33Z"/>';
    function desk(x, flip, shirt, hair, skin, bun) {
      return '<g transform="translate('+x+' 0) scale('+(flip?-1:1)+' 1)">'+
        '<rect x="-47" y="58" width="31" height="49" rx="8" fill="#4a6070"/>'+
        (bun?'<circle cx="-38" cy="33" r="9" fill="'+hair+'"/>':'')+
        '<path fill="'+skin+'" d="M-31 60L-31 46Q-42 26 -20 26Q-11 26 -11 38L-7 43L-11 44Q-10 52 -21 50V60Z"/>'+
        '<path fill="'+hair+'" d="M-32 49Q-48 24 -26 22Q-10 20 -9 32L-23 30L-25 39L-30 37Z"/>'+
        '<circle cx="-16" cy="38" r="1.5" stroke="none"/><path d="M-11 46L-15 47"/>'+
        '<path fill="'+shirt+'" d="M-39 99L-38 66Q-38 55 -31 53L-22 60L-20 54Q-12 57 -11 71L-7 99Z"/>'+
        '<path fill="'+skin+'" d="M-1 82Q10 77 17 86H-1Z"/><path fill="'+shirt+'" d="M-35 67L-30 86H1V78L-19 76L-24 64"/>'+
        '<path fill="#384e5d" d="M14 48H57L51 76H8ZM29 76H36V84H45V87H20V84H29Z"/><path stroke="#b6ced0" d="M18 53H51"/>'+
        '<path fill="#d3a377" d="M-51 87H69V96H-51Z"/><path fill="#926849" d="M-44 96H-35V112H-44ZM55 96H63V112H55Z"/></g>';
    }
    hist.insertAdjacentHTML('beforebegin',
      '<svg viewBox="0 0 640 112" aria-hidden="true" style="display:block;width:100%;margin:12px 0" stroke="#223b4c" stroke-width="1.7" stroke-linejoin="round" stroke-linecap="round">'+
      '<g stroke="none"><path fill="#eadfc7" d="M0 0H640V112H0Z"/><path fill="#a3c6c7" d="M0 65H640V102H0Z"/><path fill="#ad9d89" d="M0 102H640V112H0Z"/>'+
      '<path fill="#aed4e2" d="M14 8H443V74H14Z"/><circle cx="301" cy="32" r="19" fill="#ffda87"/>'+
      '<path fill="#7795a2" d="M14 43H60V56H91V34H152V47H195V28H233V61H270V42H318V54H385V26H426V51H443V74H14Z"/>'+
      '<path stroke="#fff9e6" stroke-width="5" fill="none" d="M14 8H443V74H14ZM14 26H443M112 8V74M224 8V74M341 8V74"/>'+
      '<path fill="#694c40" d="M498 6H600V103H498Z"/><path fill="#95b5bd" d="M504 12H594V102H504Z"/></g>'+
      desk(78,false,'#bf7940','#533830','#edb98b',true)+desk(224,true,'#52778c','#253745','#bd794c',false)+desk(364,false,'#94475a','#733f31','#edb17b',false)+
      '<path fill="#507875" d="M467 86Q437 81 440 54Q459 57 467 86Q453 41 472 33Q481 53 470 80Q480 49 493 58Q493 78 467 86Z"/><path fill="#bf7549" d="M453 81H484L479 106H458Z"/>'+
      '<g data-office-door=""><path fill="#af714c" d="M504 12H594V102H504Z"/><path fill="#ffebbc" d="M518 30H580V47H518Z"/><text x="549" y="42" stroke="none" fill="#24394b" text-anchor="middle" font-weight="700" font-size="10">PREZES</text><path stroke="#ffe0a2" stroke-width="4" d="M514 64H529"/></g>'+
      '<g data-office-boss="" style="display:none"><path fill="#b77950" d="M594 12L628 2V111L594 102Z"/><path stroke="#ffdc8a" stroke-width="4" d="M611 62L622 63"/>'+
      '<g transform="translate(538 14)"><path fill="#354a5b" d="M-14 43H15L20 89H10L1 59L-9 90H-21Z"/><path d="M-21 85H-10V91H-28ZM9 85H20V91H4Z" fill="#253442"/>'+
      '<path fill="#263e56" d="M-16 33H16L19 56H-18Z"/>'+head+
      '<path fill="#efb880" d="M10 58H19V64Q16 70 11 64Z"/><path fill="#263e56" d="M18 33L20 59H9L8 37"/><path fill="none" d="M9 69V64H21V69"/><rect x="0" y="68" width="31" height="17" rx="2" fill="#995338"/><path stroke="#f1c47e" d="M2 75H29"/></g></g></svg>');
    var scene = hist.previousElementSibling;
    if (handle) {
      handle.element.insertAdjacentHTML('beforeend','<svg aria-hidden="true" viewBox="-25 -5 50 55" style="position:absolute;left:50%;bottom:calc(50% + 6px);transform:translateX(-50%);width:32px;height:36px;overflow:visible" stroke="#25394b" stroke-width="2" stroke-linejoin="round"><path fill="#fff6de" stroke="var(--upwr-accent)" stroke-width="3" d="M0 52L-8 42A23 23 0 1 1 8 42Z"/><g transform="translate(0 1) scale(.84)">'+head+'</g></svg>');
      handle.element.parentElement.style.minHeight = 'max(148px, 9em)';
    }
    var door = scene.querySelector('[data-office-door]'), boss = scene.querySelector('[data-office-boss]');
    return function (present) {
      if (present === (boss.style.display !== 'none')) return;
      door.style.display = present ? 'none' : '';
      boss.style.display = present ? '' : 'none';
      if (present && boss.animate && !matchMedia('(prefers-reduced-motion: reduce)').matches)
        boss.lastElementChild.animate([{transform:'translate(559px, 14px)',opacity:0},{transform:'translate(538px, 14px)',opacity:1}], {duration:420,easing:'ease-out'});
    };
  }

  function init(root) {
    var cfg = JSON.parse(root.dataset.config || "{}");
    var eHist = root.querySelector('.lc-ec[data-role="hist"]');
    var eStrip = root.querySelector('.lc-ec[data-role="strip"]');
    if (!eHist || !eStrip) return false;
    var TRIM = cfg.trim || 0, SNAP = cfg.snap || 100;
    var read = {};
    ["mean", "median", "diff", "n", "trim", "count",
     "t-mean", "t-median", "t-trim", "d-mean", "d-median", "d-trim"].forEach(function (k) {
      read[k] = root.querySelector('[data-role="' + k + '"]');
    });
    var btn = {};
    root.querySelectorAll("[data-s-act]").forEach(function (b) { btn[b.dataset.sAct] = b; });

    // Obserwacje: {v, j (rozrzut pionowy na pasku), kind: "base" | "add" | "ceo"}.
    var items = [], baseStats = null;
    function jitter() { return U.runif(-0.55, 0.55); }
    function generate() {
      items = [];
      for (var i = 0; i < cfg.n; i++) {
        items.push({ v: Math.round(U.rgammaInt(cfg.shape, cfg.scale) + cfg.shift), j: jitter(), kind: "base" });
      }
      var b = items.map(function (it) { return it.v; });
      baseStats = { mean: U.mean(b), median: U.median(b), trim: TRIM ? U.trimMean(b, TRIM) : NaN };
    }
    function values() { return items.map(function (it) { return it.v; }); }
    function ceo() { for (var i = 0; i < items.length; i++) if (items[i].kind === "ceo") return items[i]; return null; }

    var hi = cfg.hi, dragging = null, yTop = 5;
    function axisMax() {
      var wide = cfg.hi_wide && items.some(function (it) { return it.v > cfg.hi; });
      return wide ? cfg.hi_wide : cfg.hi;
    }

    var layer = cfg.ceo ? Charts.handleLayer(root) : null, bossHandle = null;
    if (layer) bossHandle = layer.add(eStrip, {
      label: "Pensja prezesa",
      hint: "Strzałki zmieniają pensję; Shift zwiększa krok dziesięciokrotnie. Home i End: krańce zakresu.",
      onKey: function (event) {
        var boss = ceo(); if (!boss) return false;
        var value = Charts.keyValue(event, boss.v, SNAP, cfg.hi_wide || cfg.hi, SNAP, 10 * SNAP);
        if (value === null) return false;
        boss.v = value; refresh();
        layer.announce("Pensja prezesa " + Charts.fmt(boss.v, 0, true) + " zł. Średnia " + Charts.fmt(root.lcState.mean, 0, true) + ", mediana " + Charts.fmt(root.lcState.median, 0, true) + " zł.");
        return true;
      },
      onPointerDown: function (event) {
        if (!ceo()) return;
        dragging = ceo(); eStrip.setPointerCapture(event.pointerId); event.preventDefault();
      }
    });
    if (bossHandle) bossHandle.element.hidden = true;
    var showBoss = btn.ceo ? office(eHist.parentElement, bossHandle) : null;
    function positionBoss() {
      var boss = ceo(); if (!bossHandle || !boss) return;
      var q = chStrip.convertToPixel({ gridIndex: 0 }, [boss.v, boss.j]);
      if (q) bossHandle.position(q[0], q[1]);
    }

    var histStyle = { fill: "#ccc", gap: "#fff" };
    function vl(id, dash) {
      return { id: id, type: "line", data: [], symbol: "none", silent: true, animation: false,
               lineStyle: { width: 2.5, type: dash || "solid" } };
    }
    function money(v) { return Charts.fmt(v, 0, true); }
    var chHist = Charts.chart(eHist, {
      animation: false, aria: { enabled: false },
      grid: { left: 58, right: 20, top: 8, bottom: 28, outerBoundsMode: "none" },
      xAxis: { type: "value", min: 0, max: hi, axisLabel: { formatter: money } },
      yAxis: { type: "value", min: 0, max: 5, minInterval: 1, name: "Liczba osób" },
      series: [U.histSeries("hist", histStyle), vl("m"), vl("med", [7, 4]), vl("tr", [2, 3])]
    });
    var chStrip = Charts.chart(eStrip, {
      animation: false, aria: { enabled: false },
      grid: { left: 58, right: 20, top: 8, bottom: 48, outerBoundsMode: "none" },
      xAxis: { type: "value", min: 0, max: hi, axisLabel: { formatter: money }, name: "Zarobki (zł)" },
      yAxis: { type: "value", min: -1, max: 1, show: false },
      series: [
        { id: "kept", type: "scatter", data: [], symbolSize: 8, silent: true, animation: false },
        { id: "cut", type: "scatter", data: [], symbolSize: 8, silent: true, animation: false },
        { id: "boss", type: "scatter", data: [], symbolSize: 16, silent: true, animation: false, clip: false },
        vl("m"), vl("med", [7, 4]), vl("tr", [2, 3])
      ]
    }, { onResize: positionBoss });

    var P = null;
    function paint() {
      P = Charts.palette();
      var fs = Charts.axisFontSize(root), left = Math.ceil(fs * 5), right = Math.ceil(fs * 2.6);  // miejsce na „60 000”
      var x = Charts.ecAxis(P, fs, { nameGap: Math.round(fs * 1.9), splitNumber: 6 });
      x.axisLabel.formatter = money;
      var y = Charts.ecAxis(P, fs, { nameGap: Math.round(fs * 2.6) });
      chHist.setOption({ grid: { left: left, right: right, bottom: Math.ceil(fs * 2) }, xAxis: x, yAxis: y });
      chStrip.setOption({ grid: { left: left, right: right, bottom: Math.ceil(fs * 3.6) }, xAxis: x });
      histStyle.fill = Charts.alpha(P.ref, 0.55); histStyle.gap = P.surface;
      var colors = [P.accent, P.niebo, P.szalwia], ids = ["m", "med", "tr"], upd = [{ id: "hist", renderItem: U.histSeries("hist", histStyle).renderItem }];
      ids.forEach(function (id, k) { upd.push({ id: id, lineStyle: { color: colors[k] } }); });
      chHist.setOption({ series: upd });
      var added = function (d) { return d.value[2]; };
      chStrip.setOption({ series: [
        { id: "kept", itemStyle: { color: function (d) { return added(d) ? Charts.alpha(P.terakota, 0.8) : Charts.alpha(P.secondary, 0.55); },
                                   borderColor: function (d) { return added(d) ? P.terakota : P.secondary; }, borderWidth: 1.5 } },
        { id: "cut", itemStyle: { color: "transparent",
                                  borderColor: function (d) { return added(d) ? P.terakota : P.subtle; }, borderWidth: 1.5 } },
        { id: "boss", itemStyle: { color: P.terakota, borderColor: P.surface, borderWidth: 2.5 } }
      ].concat(ids.map(function (id, k) { return { id: id, lineStyle: { color: colors[k] } }; })) });
    }

    function setAxis(max) {
      hi = max;
      var ax = { max: max, interval: max > 30000 ? 10000 : 5000 };
      chHist.setOption({ xAxis: ax }); chStrip.setOption({ xAxis: ax });
    }

    function draw() {
      var x = values(), n = x.length;
      var m = U.mean(x), med = U.median(x), tr = TRIM ? U.trimMean(x, TRIM) : NaN;
      // Które obserwacje odpadają przy średniej uciętej (po tyle samo z każdej strony).
      var cut = TRIM ? Math.floor(n * TRIM) : 0;
      var order = items.map(function (it, i) { return i; }).sort(function (a, b) { return items[a].v - items[b].v; });
      var trimmed = {};
      for (var q = 0; q < cut; q++) { trimmed[order[q]] = true; trimmed[order[n - 1 - q]] = true; }

      var bw = hi > cfg.hi ? (cfg.bin_wide || cfg.bin) : cfg.bin;
      var b = U.bins(x, 0, hi, bw), top = 0;
      b.forEach(function (bb) { top = Math.max(top, bb.n); });
      yTop = Math.max(5, Math.ceil(top * 1.15 / 5) * 5);
      var stats = [m, med, tr], ids = ["m", "med", "tr"];
      chHist.setOption({ yAxis: { max: yTop }, series: [{ id: "hist", data: U.histData(b) }].concat(ids.map(function (id, k) {
        return { id: id, data: U.vline(stats[k], yTop) };
      })) });
      var kept = [], cutPts = [], boss = [];
      items.forEach(function (it, i) {
        var pt = [it.v, it.j, it.kind !== "base" ? 1 : 0];
        if (it.kind === "ceo") boss.push(pt);
        else if (trimmed[i]) cutPts.push(pt); else kept.push(pt);
      });
      chStrip.setOption({ series: [
        { id: "kept", data: kept }, { id: "cut", data: cutPts }, { id: "boss", data: boss }
      ].concat(ids.map(function (id, k) {
        return { id: id, data: isFinite(stats[k]) ? [[stats[k], -1], [stats[k], 1]] : [] };
      })) });

      function set(k, t) { if (read[k]) read[k].textContent = t; }
      set("mean", Charts.fmt(m, 0, true) + " zł");
      set("median", Charts.fmt(med, 0, true) + " zł");
      set("trim", Charts.fmt(tr, 0, true) + " zł");
      set("n", String(n));
      var d = m - med;
      set("diff", Charts.fmt(d, 0, true) + " zł");
      if (read.diff) read.diff.closest(".lc-read").style.setProperty("--lc-read-color",
        Math.abs(d) < 500 ? "var(--upwr-cat-szalwia)" : "var(--upwr-cat-bursztyn)");
      set("count", String(items.filter(function (it) { return it.kind !== "base"; }).length));
      set("t-mean", Charts.fmt(m, 0, true)); set("t-median", Charts.fmt(med, 0, true)); set("t-trim", Charts.fmt(tr, 0, true));
      if (baseStats) {
        set("d-mean", Charts.fmtSigned(m - baseStats.mean, 0, true));
        set("d-median", Charts.fmtSigned(med - baseStats.median, 0, true));
        set("d-trim", Charts.fmtSigned(tr - baseStats.trim, 0, true));
      }
      if (btn.ceo) { btn.ceo.disabled = !!ceo(); showBoss(btn.ceo.disabled); }
      if (bossHandle) {
        var bs = ceo(); bossHandle.element.hidden = !bs;
        if (bs) {
          bossHandle.value(bs.v, SNAP, cfg.hi_wide || cfg.hi, Charts.fmt(bs.v, 0, true) + " zł");
          positionBoss();
        }
      }
      root.lcState = { values: x, mean: m, median: med, trim: tr, axisMax: hi };
    }

    function refresh() { setAxis(axisMax()); draw(); }

    function snap(v) { return Math.max(SNAP, Math.min(hi, Math.round(v / SNAP) * SNAP)); }

    function nearCeo(chart, el, e) {
      var c = ceo(); if (!c || chart !== chStrip) return false;
      var r = el.getBoundingClientRect(), q = chStrip.convertToPixel({ gridIndex: 0 }, [c.v, c.j]);
      return Math.abs(e.clientX - r.left - q[0]) <= 14 && Math.abs(e.clientY - r.top - q[1]) <= 16;
    }

    function attach(el, chart) {
      el.style.touchAction = "none";
      el.style.cursor = "copy";
      function at(e) { return U.valueAt(chart, el, e, [0, hi]).x; }
      Charts.listen(el, "pointerdown", function (e) {
        var v = snap(at(e));
        if (nearCeo(chart, el, e)) {
          dragging = ceo();
          el.setPointerCapture(e.pointerId);
          el.style.cursor = "grabbing";
        } else {
          items.push({ v: v, j: jitter(), kind: "add" });
          refresh();
        }
        e.preventDefault();
      });
      Charts.listen(el, "pointermove", function (e) {
        if (dragging) {
          dragging.v = snap(at(e));
          draw();
        } else if (chart === chStrip) {
          el.style.cursor = nearCeo(chart, el, e) ? "grab" : "copy";
        }
      });
      ["pointerup", "pointercancel"].forEach(function (t) {
        Charts.listen(el, t, function () {
          if (!dragging) return;
          dragging = null;
          el.style.cursor = "copy";
          refresh();
        });
      });
    }
    attach(eHist, chHist);
    attach(eStrip, chStrip);

    Charts.listen(root, "click", function (e) {
      var b = e.target.closest("[data-s-act]");
      if (!b || !root.contains(b)) return;
      var act = b.dataset.sAct;
      if (act === "ceo" && !ceo()) items.push({ v: cfg.ceo_value || 50000, j: 0, kind: "ceo" });
      if (act === "out1" || act === "out5") {
        for (var i = 0; i < (act === "out5" ? 5 : 1); i++) {
          items.push({ v: Math.round(50000 + U.runif(-5000, 5000)), j: jitter(), kind: "add" });
        }
      }
      if (act === "reset") generate();
      refresh();
    });

    generate();
    paint();
    refresh();
    Charts.onTheme(root, function () { paint(); draw(); });
  }

  Charts.onReady(".lc-salary", init);
})();
