// ============================================================================
// Tryb focus: powiększenie elementu na cały ekran (pod rzutnik)
// ============================================================================
// Kliknięcie definicji, zasady albo wzoru numerowanego, albo przycisk
// „Powiększ” w rogu panelu (scena, punkt stop, ćwiczenie, rycina) pokazuje
// ten element na środku ekranu, powiększony tak, by wypełnił ekran. Esc,
// kliknięcie tła albo przycisk „Zamknij” wraca do tekstu.
//
// Element zostaje w swoim miejscu w dokumencie (nie jest klonowany ani
// przenoszony), więc stan widgetu, wykresy i obsługa zdarzeń działają dalej.
// Na czas powiększenia wchodzi do warstwy górnej przeglądarki (popover),
// a powiększa go CSS `zoom` liczony z rozmiaru ekranu: układ widgetu jest ten
// sam co w tekście, tylko większy. Miejsce w tekście trzyma pusty element
// o tej samej wysokości, więc strona pod spodem nie przeskakuje.
//
// Tylko desktop: mysz (pointer: fine, hover) i ekran od 1024 px. Na telefonie
// i tablecie nie ma przycisków ani wskazówek, a kliknięcie nic nie robi.
// Style: sekcja „Tryb focus” w shared_styles.css.
//
// Elementy do powiększenia (zewnętrzny wygrywa, gdy jeden leży w drugim):
//   .lc-figure-panel            panele: sceny, punkty stop, ćwiczenia, ryciny
//   .lc-stepper                 widget krokowy poza panelem
//   .lc-note[data-lc-anchor^="def-"]  definicje numerowane
//   .lc-note-rule               „Zasada”
//   [data-lc-formula]           wzory numerowane
//   [data-lc-focus]             dowolny inny element (opt-in w kursie)
// Panele i widgety krokowe otwiera tylko przycisk (wewnątrz są kontrolki);
// notki i wzory także kliknięcie w dowolne miejsce poza linkiem i przyciskiem.
(function () {
  "use strict";

  var PANEL = ".lc-figure-panel, .lc-stepper";
  var TEXT = '.lc-note[data-lc-anchor^="def-"], .lc-note-rule, [data-lc-formula], [data-lc-focus]';
  var TARGET = PANEL + ", " + TEXT;
  // Tu nie powiększamy: szuflada pojęć, jej źródło, okienka podglądu.
  var SKIP = ".lc-drawer, .lc-drawer-src, .lc-dpop, .lc-focus-ph";
  // Kontrolki w notce lub wzorze. Wzory MathJax mają tabindex="0" (menu
  // MathJaxa), ale nie są kontrolką: kliknięcie wzoru też go powiększa.
  var INTERACTIVE = "a, button, input, select, textarea, label, summary, details, " +
    "[role='button'], [tabindex]:not([tabindex='-1']):not(.MathJax_SVG):not(.MathJax):not(mjx-container), .lc-ref";
  var MAX_ZOOM = 3.2;
  var desktop = window.matchMedia("(hover: hover) and (pointer: fine) and (min-width: 1024px)");

  var active = null;   // { el, ph, button, prevFocus, hadTabindex }

  function isTarget(el) {
    if (!el.matches(TARGET) || el.closest(SKIP)) return false;
    // Tylko najbardziej zewnętrzny cel: wzór w panelu powiększamy z panelem.
    var parent = el.parentElement && el.parentElement.closest(TARGET);
    return !parent || !!parent.closest(SKIP);
  }

  function makeButton() {
    var b = document.createElement("button");
    b.type = "button";
    b.className = "lc-focus-btn";
    b.setAttribute("data-lc-focus-btn", "");
    setButtonState(b, false);
    b.innerHTML =
      '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" ' +
      'stroke-linecap="round" stroke-linejoin="round" aria-hidden="true" focusable="false">' +
      '<path class="lc-focus-ico-open" d="M4 9V4h5M20 9V4h-5M4 15v5h5M20 15v5h-5"></path>' +
      '<path class="lc-focus-ico-close" d="M6 6l12 12M18 6L6 18"></path></svg>';
    return b;
  }

  function setButtonState(b, open) {
    var label = open ? "Zamknij powiększenie (Esc)" : "Powiększ na cały ekran";
    b.setAttribute("aria-label", label);
    b.setAttribute("title", label);
    b.setAttribute("aria-expanded", open ? "true" : "false");
  }

  // Przyciski dokładamy raz, przy starcie i po zmianie trybu na desktopowy.
  // Bez desktopu nie ma przycisków ani klas wskazówek w DOM.
  function decorate() {
    if (!desktop.matches) return;
    document.querySelectorAll(TARGET).forEach(function (el) {
      if (el.hasAttribute("data-lc-focusable") || !isTarget(el)) return;
      el.setAttribute("data-lc-focusable", el.matches(PANEL) ? "panel" : "text");
      el.appendChild(makeButton());
    });
  }

  // Zmiana skali elementu bez zmiany jego rozmiaru w CSS: ResizeObserver jej
  // nie widzi, więc rysunki liczone z pomiarów (strzałki wzorów
  // w lc_formula.js) dostają zdarzenie, by narysować się od nowa.
  function notify(el) {
    var ev;
    try { ev = new CustomEvent("lc-focus-change", { bubbles: true }); }
    catch (e) { ev = document.createEvent("Event"); ev.initEvent("lc-focus-change", true, false); }
    el.dispatchEvent(ev);
  }

  function availableBox() {
    var pad = Math.max(24, Math.min(window.innerWidth, window.innerHeight) * 0.04);
    return { w: window.innerWidth - 2 * pad, h: window.innerHeight - 2 * pad };
  }

  // Skala: element wypełnia ekran wzdłuż ciaśniejszego wymiaru. Notka
  // może przy tym dostać węższą kolumnę (krótsze wiersze, więcej
  // wierszy), jeśli to daje większe litery. Gdy nawet w skali 1 element nie
  // mieści się w pionie, przewija się w środku.
  function zoomFor(el, box) {
    var w = el.offsetWidth, h = el.offsetHeight;
    if (el.scrollWidth > el.clientWidth + 1) return 0;   // treść się nie mieści
    return Math.min(box.w / w, box.h / h, MAX_ZOOM);
  }

  //
  // keep = true: treść zmieniła wysokość w trakcie powiększenia (kolejny kadr,
  // odsłonięta odpowiedź). Skala może wtedy tylko zmaleć: wyższy kadr mieści się
  // na ekranie, a wielkość liter nie skacze przy każdym kroku.
  function fit(keep) {
    if (!active) return;
    var el = active.el, box = availableBox();
    var limit = keep === true ? active.zoom : MAX_ZOOM, before = active.zoom;
    var scrollTop = el.scrollTop;
    el.style.setProperty("--lc-focus-zoom", "1");
    el.style.removeProperty("--lc-focus-max-h");
    el.classList.remove("lc-focus-scroll");
    var widths = [active.width];
    // Węższa kolumna tylko dla notek: wzór ze znacznikami (lc_formula.js)
    // układa opisy pod szerokość, którą miał przy ostatnim rysowaniu.
    if (el.matches(".lc-note")) {
      [0.85, 0.72, 0.6].forEach(function (f) {
        if (active.width * f >= 420) widths.push(Math.round(active.width * f));
      });
    }
    var best = { zoom: -1, width: active.width };
    widths.forEach(function (w) {
      el.style.setProperty("--lc-focus-w", w + "px");
      var z = zoomFor(el, box);
      if (z > best.zoom + 0.02) best = { zoom: z, width: w };
    });
    el.style.setProperty("--lc-focus-w", best.width + "px");
    var zoom = Math.min(best.zoom, limit);
    if (!(zoom > 1)) {
      zoom = Math.min(1, box.w / el.offsetWidth);
      el.style.setProperty("--lc-focus-max-h", Math.floor(box.h / zoom) + "px");
      el.classList.add("lc-focus-scroll");
    }
    el.style.setProperty("--lc-focus-zoom", String(Math.round(zoom * 1000) / 1000));
    active.zoom = zoom;
    if (keep === true && scrollTop) el.scrollTop = scrollTop;
    if (keep !== true || zoom !== before) notify(el);
  }

  // Zmiana wysokości elementu w trakcie powiększenia. Pomiar w następnej
  // klatce, żeby nie zmieniać rozmiaru w środku obsługi obserwatora.
  var contentFrame = null;
  var contentObserver = window.ResizeObserver ? new ResizeObserver(function () {
    if (!active || contentFrame !== null) return;
    contentFrame = requestAnimationFrame(function () { contentFrame = null; fit(true); });
  }) : null;

  function open(el) {
    if (active) close();
    if (!desktop.matches) return;
    var cs = getComputedStyle(el);
    var ph = document.createElement("div");
    ph.className = "lc-focus-ph";
    ph.setAttribute("aria-hidden", "true");
    ph.style.height = el.offsetHeight + "px";
    ph.style.marginTop = cs.marginTop;
    ph.style.marginBottom = cs.marginBottom;
    el.parentNode.insertBefore(ph, el);

    active = {
      el: el, ph: ph,
      button: el.querySelector(":scope > [data-lc-focus-btn]"),
      prevFocus: document.activeElement,
      hadTabindex: el.hasAttribute("tabindex"),
      width: Math.round(el.getBoundingClientRect().width)
    };
    el.style.setProperty("--lc-focus-w", active.width + "px");
    el.classList.add("lc-focus-on");
    el.setAttribute("role", el.getAttribute("role") || "dialog");
    el.setAttribute("aria-modal", "true");
    if (!active.hadTabindex) el.setAttribute("tabindex", "-1");
    // Warstwa górna: element nad wszystkim, niezależnie od przodków
    // (overflow, transform, z-index). Starsze przeglądarki: position: fixed.
    if (typeof el.showPopover === "function") {
      el.setAttribute("popover", "manual");
      try { el.showPopover(); } catch (e) { /* zostaje position: fixed */ }
    }
    document.documentElement.classList.add("lc-focus-open");
    if (active.button) setButtonState(active.button, true);
    fit();
    if (contentObserver) {
      // W trybie przewijania wysokość elementu stoi w miejscu, więc patrzymy też na dzieci.
      contentObserver.observe(el);
      Array.prototype.forEach.call(el.children, function (c) { contentObserver.observe(c); });
    }
    el.focus({ preventScroll: true });
  }

  function close() {
    if (!active) return;
    var a = active;
    active = null;
    if (contentObserver) contentObserver.disconnect();
    var el = a.el;
    if (el.hasAttribute("popover")) {
      try { el.hidePopover(); } catch (e) { /* już ukryty */ }
      el.removeAttribute("popover");
    }
    el.classList.remove("lc-focus-on", "lc-focus-scroll");
    if (el.getAttribute("role") === "dialog") el.removeAttribute("role");
    el.removeAttribute("aria-modal");
    if (!a.hadTabindex) el.removeAttribute("tabindex");
    ["--lc-focus-w", "--lc-focus-zoom", "--lc-focus-max-h"].forEach(function (p) {
      el.style.removeProperty(p);
    });
    a.ph.remove();
    notify(el);
    document.documentElement.classList.remove("lc-focus-open");
    if (a.button) setButtonState(a.button, false);
    // Fokus z wnętrza elementu (np. kliknięty wzór MathJaxa) wraca na przycisk,
    // żeby wzór w tekście nie dostał obwódki.
    var back = a.prevFocus && document.contains(a.prevFocus) && a.prevFocus !== document.body &&
      !el.contains(a.prevFocus) ? a.prevFocus : a.button;
    if (back && typeof back.focus === "function") back.focus({ preventScroll: true });
  }

  function insideRect(el, x, y) {
    var r = el.getBoundingClientRect();
    return x >= r.left && x <= r.right && y >= r.top && y <= r.bottom;
  }

  // Faza przechwytywania: kliknięcie tła nie może trafić do strony pod spodem.
  document.addEventListener("click", function (e) {
    var btn = e.target.closest && e.target.closest("[data-lc-focus-btn]");
    if (active) {
      if (btn && active.el.contains(btn)) {
        e.preventDefault(); e.stopPropagation(); close(); return;
      }
      // Tło: poza elementem albo na jego ::backdrop (cel = sam element).
      if (!active.el.contains(e.target) || !insideRect(active.el, e.clientX, e.clientY)) {
        e.preventDefault(); e.stopPropagation(); close(); return;
      }
      // Notkę i wzór zamyka też kliknięcie w treść (bez kontrolek w środku).
      if (active.el.getAttribute("data-lc-focusable") === "text" &&
          !e.target.closest(INTERACTIVE) && !hasSelection()) {
        close();
      }
      return;
    }
    if (!desktop.matches) return;
    if (btn) {
      var host = btn.parentElement;
      if (host && host.hasAttribute("data-lc-focusable")) {
        e.preventDefault(); e.stopPropagation(); open(host);
      }
      return;
    }
    var target = e.target.closest && e.target.closest('[data-lc-focusable="text"]');
    if (!target || e.target.closest(INTERACTIVE) || hasSelection()) return;
    open(target);
  }, true);

  // Zaznaczanie tekstu myszą nie powinno otwierać powiększenia.
  function hasSelection() {
    var s = window.getSelection && window.getSelection();
    return !!(s && !s.isCollapsed && String(s).trim());
  }

  document.addEventListener("keydown", function (e) {
    if (!active || e.key !== "Escape") return;
    e.preventDefault();
    e.stopPropagation();
    close();
  }, true);

  var resizeFrame = null;
  window.addEventListener("resize", function () {
    if (!active || resizeFrame !== null) return;
    resizeFrame = requestAnimationFrame(function () { resizeFrame = null; fit(); });
  });

  // Zmiana okna na wąskie (albo podłączenie ekranu dotykowego) wyłącza tryb.
  function onModeChange() {
    if (!desktop.matches) close(); else decorate();
  }
  if (desktop.addEventListener) desktop.addEventListener("change", onModeChange);
  else if (desktop.addListener) desktop.addListener(onModeChange);

  // Treść dokładana później (np. warianty, kroki) dostaje przyciski po
  // chwili spokoju w DOM; animacje wykresów nie wywołują przeglądu co klatkę.
  var pending = null;
  function schedule() {
    if (pending !== null) clearTimeout(pending);
    pending = setTimeout(function () { pending = null; decorate(); }, 300);
  }

  function start() {
    decorate();
    if (window.MutationObserver) {
      new MutationObserver(function (records) {
        for (var i = 0; i < records.length; i++) {
          if (records[i].addedNodes.length) { schedule(); return; }
        }
      }).observe(document.body, { childList: true, subtree: true });
    }
  }

  window.lcFocus = { open: open, close: close };

  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
  else start();
})();
