// ============================================================================
// Powiększanie rysunków na telefonie
// ============================================================================
// Rysunek SVG o stałym układzie zmniejsza się z ekranem i na telefonie jego
// napisy mają po kilka pikseli. Panel, w którym najmniejszy napis ma mniej niż
// MIN_TEXT, dostaje przycisk „Powiększ”. Otwiera on okno na cały ekran z kopią
// rysunku w bieżącym stanie, w skali, w której najmniejszy napis jest czytelny;
// rysunek przesuwa się palcem. Kopia służy do czytania, kontrolki zostają
// w panelu. Rysunek poza panelem włącza atrybut data-lc-zoom na jego
// kontenerze. Na szerszym ekranie działa tryb focus (lc_focus.js).
// Style: sekcja „Powiększanie rysunku na telefonie” w shared_styles.css.
(function () {
  "use strict";

  var MIN_TEXT = 9;       // px; poniżej pojawia się przycisk
  var TARGET_TEXT = 12;   // px; najmniejszy napis po powiększeniu
  var MAX_SCALE = 4;
  var HOST = ".lc-figure-panel, [data-lc-zoom]";
  var SKIP = ".lc-zoom, .lc-drawer, .lc-drawer-src, .lc-formula-box, .MathJax, .MathJax_SVG, mjx-container";
  // Style z arkuszy wykładu zależą od miejsca w dokumencie, a kopia stoi poza
  // panelem, więc przepisujemy wartości wyliczone.
  var PROPS = ["fill", "fill-opacity", "fill-rule", "stroke", "stroke-width", "stroke-opacity",
    "stroke-dasharray", "stroke-dashoffset", "stroke-linecap", "stroke-linejoin", "paint-order",
    "opacity", "display", "visibility", "color", "font-family", "font-size", "font-weight",
    "font-style", "font-variant-numeric", "letter-spacing", "word-spacing", "text-anchor",
    "text-transform", "text-decoration", "dominant-baseline", "alignment-baseline",
    "transform", "transform-box", "transform-origin", "clip-path", "mask", "filter",
    "marker-start", "marker-mid", "marker-end", "rx", "ry", "mix-blend-mode",
    "stop-color", "stop-opacity"];

  var phone = window.matchMedia("(max-width: 768px)");
  var dialog = null, title, body, opener = null;

  function smallestText(svg) {
    var min = Infinity;
    svg.querySelectorAll("text").forEach(function (t) {
      if (!t.textContent.trim() || !t.getBoundingClientRect().width) return;
      var m = t.getScreenCTM();
      if (!m) return;
      min = Math.min(min, parseFloat(getComputedStyle(t).fontSize) * Math.hypot(m.a, m.b));
    });
    return min;
  }

  function smallDrawings(host) {
    return Array.prototype.filter.call(host.querySelectorAll("svg"), function (svg) {
      return !svg.closest(SKIP) && !svg.parentElement.closest("svg") &&
        svg.getBoundingClientRect().width > 0 && smallestText(svg) < MIN_TEXT;
    });
  }

  function snapshot(svg) {
    var copy = svg.cloneNode(true);
    var from = [svg].concat(Array.prototype.slice.call(svg.querySelectorAll("*")));
    var to = [copy].concat(Array.prototype.slice.call(copy.querySelectorAll("*")));
    from.forEach(function (node, i) {
      var cs = getComputedStyle(node), out = to[i];
      PROPS.forEach(function (p) {
        // Układ samego rysunku ustala okno, nie panel.
        if (i === 0 && /^(display|transform|opacity)/.test(p)) return;
        out.style.setProperty(p, cs.getPropertyValue(p));
      });
      out.style.setProperty("animation", "none");
      out.style.setProperty("transition", "none");
      out.removeAttribute("tabindex");
    });
    var box = svg.getBoundingClientRect();
    var scale = Math.min(MAX_SCALE, Math.max(1, TARGET_TEXT / smallestText(svg)));
    copy.style.width = Math.round(box.width * scale) + "px";
    copy.style.height = Math.round(box.height * scale) + "px";
    copy.style.pointerEvents = "none";
    return copy;
  }

  function build() {
    dialog = document.createElement("dialog");
    dialog.className = "lc-zoom";
    dialog.setAttribute("aria-labelledby", "lc-zoom-title");
    dialog.innerHTML = '<div class="lc-zoom-bar"><div class="lc-zoom-title" id="lc-zoom-title"></div>' +
      '<button type="button" class="lc-zoom-close" aria-label="Zamknij powiększenie">×</button></div>' +
      '<div class="lc-zoom-body" tabindex="0" role="group" aria-label="Rysunek; przesuń, żeby zobaczyć całość"></div>';
    title = dialog.querySelector(".lc-zoom-title");
    body = dialog.querySelector(".lc-zoom-body");
    dialog.querySelector(".lc-zoom-close").addEventListener("click", function () { dialog.close(); });
    dialog.addEventListener("close", function () {
      body.textContent = "";
      if (opener && document.contains(opener)) opener.focus({ preventScroll: true });
      opener = null;
    });
    document.body.appendChild(dialog);
  }

  function open(host, button) {
    var drawings = smallDrawings(host);
    if (!drawings.length) return;
    if (!dialog) build();
    var heading = host.querySelector(".lc-figure-panel-title, .lc-stepper-title");
    title.textContent = "";
    if (heading) {
      // Tytuł może zawierać złożony wzór: kopiujemy węzły bez skryptów MathJaxa.
      var copy = heading.cloneNode(true);
      copy.querySelectorAll("script, .MathJax_Preview").forEach(function (n) { n.remove(); });
      while (copy.firstChild) title.appendChild(copy.firstChild);
    }
    if (!title.textContent.trim()) title.textContent = "Rysunek";
    body.textContent = "";
    drawings.forEach(function (svg) { body.appendChild(snapshot(svg)); });
    opener = button;
    dialog.showModal();
    body.scrollTo(0, 0);
  }

  function makeButton(host) {
    var b = document.createElement("button");
    b.type = "button";
    b.className = "lc-zoom-btn";
    b.textContent = "Powiększ";
    b.setAttribute("aria-label", "Powiększ rysunek");
    b.addEventListener("click", function () { open(host, b); });
    return b;
  }

  function decorate() {
    document.querySelectorAll(HOST).forEach(function (host) {
      // Panel ukrytego rozdziału zostaje bez zmian do jego otwarcia.
      if (!host.getClientRects().length) return;
      var button = host.querySelector(":scope > .lc-zoom-btn");
      var needed = phone.matches && smallDrawings(host).length > 0;
      if (needed && !button) {
        host.classList.add("lc-zoom-host");
        host.appendChild(makeButton(host));
      } else if (!needed && button) {
        button.remove();
      }
    });
  }

  var pending = null;
  function schedule() {
    if (pending !== null) return;
    pending = setTimeout(function () { pending = null; decorate(); }, 400);
  }

  function onMode() {
    if (!phone.matches && dialog && dialog.open) dialog.close();
    schedule();
  }

  function start() {
    if (typeof HTMLDialogElement === "undefined") return;
    schedule();
    window.addEventListener("resize", schedule);
    if (phone.addEventListener) phone.addEventListener("change", onMode);
    // Rozdziały odsłania atrybut hidden, a kroki widgetów dokładają elementy.
    new MutationObserver(function () { if (phone.matches) schedule(); })
      .observe(document.body, { childList: true, subtree: true, attributes: true, attributeFilter: ["hidden"] });
  }

  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
  else start();
})();
