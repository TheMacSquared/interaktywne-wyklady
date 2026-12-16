// lecture_nav.js
// Per-chapter navigation: setActiveChapter + TOC discovery + within-chapter scroll-spy

(function () {
  "use strict";

  var sidebar = null;
  var main    = null;
  var scrollSpyChapterId = null;
  var scrollTicking = false;

  // -------------------------------------------------------------------------
  // Init — ustawia scroll-spy na #lc-main
  // -------------------------------------------------------------------------
  function init() {
    sidebar = document.getElementById("lc-sidebar");
    main    = document.getElementById("lc-main");
    if (!main) return;

    main.addEventListener("scroll", function () {
      if (!scrollTicking) {
        window.requestAnimationFrame(function () {
          updateScrollSpy();
          scrollTicking = false;
        });
        scrollTicking = true;
      }
    });
  }

  // -------------------------------------------------------------------------
  // setActiveChapter — aktualizuje sidebar (aktywny przycisk), resetuje TOC
  // -------------------------------------------------------------------------
  function setActiveChapter(chapterId) {
    if (!sidebar) {
      sidebar = document.getElementById("lc-sidebar");
    }
    if (!main) {
      main = document.getElementById("lc-main");
    }

    // Scroll do góry przy zmianie rozdziału
    if (main) main.scrollTop = 0;

    if (!sidebar) return;

    var activeIdx = 0;
    var total = 0;
    var navChapters = sidebar.querySelectorAll("[data-lc-chapter]");
    navChapters.forEach(function (navCh, idx) {
      total += 1;
      var chId  = navCh.getAttribute("data-lc-chapter");
      var btn   = navCh.querySelector(".lc-nav-chapter-btn");
      var toc   = navCh.querySelector(".lc-nav-toc");
      var isAct = (chId === chapterId);

      if (isAct) activeIdx = idx + 1;
      if (btn) btn.classList.toggle("lc-active", isAct);
      // TOC zawsze zamykamy — buildTOC otworzy właściwy po wczytaniu DOM
      if (toc) {
        toc.classList.remove("lc-toc-open");
        toc.innerHTML = "";
      }
    });

    // Update progress bar (X/N + wypełnienie)
    if (total > 0 && activeIdx > 0) {
      var fill = document.getElementById("lc-nav-progress-fill");
      var current = document.getElementById("lc-nav-progress-current");
      if (fill) fill.style.width = (activeIdx / total * 100) + "%";
      if (current) current.textContent = String(activeIdx);
    }

    scrollSpyChapterId = null; // zatrzymaj poprzedni scroll-spy
  }

  // -------------------------------------------------------------------------
  // buildTOC — odkrywa h2 w aktywnym rozdziale i wypełnia TOC w sidebarze
  // Wywoływane po przełączeniu rozdziału
  // -------------------------------------------------------------------------
  function headingShown(h) {
    return !h.closest("[data-lc-variant][hidden], [data-lc-toggle-state][hidden]");
  }

  function buildTOC(chapterId) {
    if (!sidebar) sidebar = document.getElementById("lc-sidebar");
    if (!main)    main    = document.getElementById("lc-main");
    if (!sidebar || !main) return;

    var tocList = sidebar.querySelector("[data-lc-toc-for='" + chapterId + "']");
    if (!tocList) return;

    // Sekcja rozdziału w #lc-main. Kurs z chapter_mode "all" ma w stronie wszystkie
    // rozdziały, więc szukamy po id; przy "single" jest jedna sekcja, a zanim renderUI
    // podmieni treść, może to być jeszcze poprzedni rozdział.
    var section = document.getElementById(chapterId) ||
      main.querySelector("[data-lc-chapter-content]");
    tocList.replaceChildren();

    // Nagłówki w ukrytym wariancie treści (lc_variants) nie trafiają do spisu.
    var headings = section
      ? Array.from(section.querySelectorAll(
          "h2[data-lc-section], h2.lc-h2[id]"
        )).filter(headingShown)
      : [];

    headings.forEach(function (h) {
      var secId    = h.getAttribute("data-lc-section") || h.id;
      var secNum   = h.getAttribute("data-lc-section-num")   || "";
      var secTitle = h.getAttribute("data-lc-section-title") || h.textContent.trim();

      var li = document.createElement("li");
      var a  = document.createElement("a");
      a.href = "#" + secId;
      a.setAttribute("data-lc-sec-target", secId);

      if (secNum) {
        var numSpan = document.createElement("span");
        numSpan.className = "lc-nav-toc-num";
        numSpan.textContent = "§ " + secNum;
        a.appendChild(numSpan);
      }
      a.appendChild(document.createTextNode(secTitle));

      a.addEventListener("click", function (e) {
        e.preventDefault();
        var target = document.getElementById(secId);
        if (target) target.scrollIntoView({ behavior: "smooth", block: "start" });
      });

      li.appendChild(a);
      tocList.appendChild(li);
    });

    if (headings.length > 0) {
      tocList.classList.add("lc-toc-open");
    }

    scrollSpyChapterId = chapterId;
    updateScrollSpy();
  }

  // -------------------------------------------------------------------------
  // Scroll-spy — podświetla aktywną sekcję w TOC aktywnego rozdziału
  // -------------------------------------------------------------------------
  function updateScrollSpy() {
    if (!main || !sidebar || !scrollSpyChapterId) return;

    var scrollTop = main.scrollTop + 80;
    var section   = document.getElementById(scrollSpyChapterId) ||
      main.querySelector("[data-lc-chapter-content]");
    if (!section) return;

    var headings = Array.from(
      section.querySelectorAll(
        "h2[data-lc-section], h2.lc-h2[id]"
      )
    ).filter(headingShown);

    var activeSectionId = null;
    headings.forEach(function (h) {
      if (h.offsetTop <= scrollTop) {
        activeSectionId = h.getAttribute("data-lc-section") || h.id;
      }
    });

    sidebar
      .querySelectorAll("[data-lc-toc-for='" + scrollSpyChapterId + "'] a")
      .forEach(function (a) {
        a.classList.toggle(
          "lc-active",
          a.getAttribute("data-lc-sec-target") === activeSectionId
        );
      });
  }

  // -------------------------------------------------------------------------
  // Strona statyczna (scripts/build_static.R): wszystkie rozdziały są
  // w dokumencie jako section[data-lc-static-chapter]; pokazujemy jeden naraz.
  // -------------------------------------------------------------------------
  function staticChapters() {
    return document.querySelectorAll("section[data-lc-static-chapter]");
  }

  function isStatic() {
    return staticChapters().length > 0;
  }

  function showStaticChapter(chapterId, updateHash) {
    var sections = staticChapters();
    var target = document.getElementById(chapterId);
    if (!target || !target.hasAttribute("data-lc-static-chapter")) target = sections[0];
    if (!target) return;
    sections.forEach(function (s) {
      var on = s === target;
      s.hidden = !on;
      // Skrypty wykładu i spis sekcji szukają aktywnego rozdziału po tym atrybucie.
      if (on) s.setAttribute("data-lc-chapter-content", "true");
      else s.removeAttribute("data-lc-chapter-content");
    });
    setActiveChapter(target.id);
    buildTOC(target.id);
    if (updateHash !== false) {
      try { history.replaceState(null, "", "#" + target.id); } catch (e) {}
    }
    // Wykresy w rozdziale ukrytym przy starcie mierzą się dopiero teraz.
    setTimeout(function () { window.dispatchEvent(new Event("resize")); }, 50);
    document.dispatchEvent(new CustomEvent("lc:chapter", { detail: { id: target.id } }));
  }

  function initStatic() {
    document.addEventListener("click", function (e) {
      var btn = e.target.closest && e.target.closest(".lc-nav-chapter-btn");
      var ch = btn && btn.closest("[data-lc-chapter]");
      if (ch) showStaticChapter(ch.getAttribute("data-lc-chapter"));
    });
    // Adres z kotwicą rozdziału albo sekcji otwiera właściwy rozdział.
    var hash = decodeURIComponent((window.location.hash || "").slice(1));
    var el = hash && document.getElementById(hash);
    var section = el && el.closest("section[data-lc-static-chapter]");
    showStaticChapter(section ? section.id : "", false);
    if (el && section && el !== section) el.scrollIntoView();
  }

  // Zmiana wariantu treści (lc_variants) może zmienić zestaw sekcji rozdziału.
  document.addEventListener("lc:variants", function () {
    if (scrollSpyChapterId) buildTOC(scrollSpyChapterId);
  });

  // Przełączenie rozdziału z treści (lc_chapter_next(), skrypty wykładu).
  window.lcGoToChapter = function (chapterId) {
    if (isStatic()) showStaticChapter(chapterId);
  };

  // -------------------------------------------------------------------------
  // Menu rozdziałów na wąskich ekranach: lewy pasek jako wysuwany panel.
  // Przycisk .lc-chapters-toggle w górnym pasku; zamyka tło, ×, Escape,
  // wybór rozdziału albo sekcji. Na szerokim ekranie panel jest zwykłym paskiem.
  // -------------------------------------------------------------------------
  var navMedia = window.matchMedia ? window.matchMedia("(max-width: 768px)") : null;

  function navToggle() {
    return document.querySelector(".lc-chapters-toggle");
  }

  function navIsOpen() {
    return document.documentElement.classList.contains("lc-nav-open");
  }

  function setNavOpen(open, restoreFocus) {
    var root = document.documentElement;
    if (open === navIsOpen()) return;
    root.classList.toggle("lc-nav-open", open);
    var toggle = navToggle();
    if (toggle) toggle.setAttribute("aria-expanded", open ? "true" : "false");
    if (open) {
      if (!sidebar) sidebar = document.getElementById("lc-sidebar");
      var active = sidebar && (sidebar.querySelector(".lc-nav-chapter-btn.lc-active") ||
        sidebar.querySelector(".lc-nav-chapter-btn"));
      if (active) {
        active.scrollIntoView({ block: "center" });
        try { active.focus({ preventScroll: true }); } catch (e) { active.focus(); }
      }
    } else if (restoreFocus && toggle) {
      toggle.focus();
    }
  }

  function initNavMenu() {
    document.addEventListener("click", function (e) {
      if (!e.target.closest) return;
      if (e.target.closest(".lc-chapters-toggle")) {
        setNavOpen(!navIsOpen(), false);
        return;
      }
      if (!navIsOpen()) return;
      if (e.target.closest("[data-lc-nav-close]")) {
        setNavOpen(false, true);
      } else if (e.target.closest(".lc-nav-chapter-btn, .lc-nav-toc a")) {
        setNavOpen(false, false);
      }
    });
    document.addEventListener("keydown", function (e) {
      if (e.key === "Escape" && navIsOpen()) setNavOpen(false, true);
    });
    // Po poszerzeniu okna pasek wraca na stałe miejsce: zdejmij stan „otwarty”.
    if (navMedia) {
      var onChange = function () { if (!navMedia.matches) setNavOpen(false, false); };
      if (navMedia.addEventListener) navMedia.addEventListener("change", onChange);
      else if (navMedia.addListener) navMedia.addListener(onChange);
    }
  }

  // -------------------------------------------------------------------------
  // Start
  // -------------------------------------------------------------------------
  function start() {
    init();
    initNavMenu();
    if (isStatic()) initStatic();
  }
  if (document.readyState === "complete" || document.readyState === "interactive") {
    start();
  } else {
    document.addEventListener("DOMContentLoaded", start);
  }

  // ===========================================================================
  // Image zoom — kliknięcie w <img> wewnątrz .lc-figure-panel powiększa
  // obrazek na overlayu. ESC lub klik w tło zamyka.
  // CSS dla .lc-zoom-overlay i .lc-figure-panel img w shared_styles.css.
  // ===========================================================================

  var zoomOverlay = null;
  var zoomImg = null;
  var zoomPreviousFocus = null;

  function ensureZoomOverlay() {
    if (zoomOverlay) return zoomOverlay;
    zoomOverlay = document.createElement("div");
    zoomOverlay.className = "lc-zoom-overlay";
    zoomOverlay.setAttribute("role", "dialog");
    zoomOverlay.setAttribute("aria-modal", "true");
    zoomOverlay.setAttribute("aria-label", "Powiększony obrazek");
    zoomOverlay.setAttribute("tabindex", "-1");
    zoomImg = document.createElement("img");
    zoomImg.alt = "";
    zoomOverlay.appendChild(zoomImg);
    document.body.appendChild(zoomOverlay);
    zoomOverlay.addEventListener("click", function (e) {
      // Klik gdziekolwiek w overlay zamyka — także w samym obrazku.
      // (Klikalna powierzchnia obrazka i tak nie ma żadnej innej akcji.)
      closeZoom();
    });
    return zoomOverlay;
  }

  function openZoom(src, alt) {
    var overlay = ensureZoomOverlay();
    zoomPreviousFocus = document.activeElement;
    zoomImg.src = src;
    zoomImg.alt = alt || "";
    // Force reflow przed dodaniem klasy, żeby transition zadziałało
    void overlay.offsetWidth;
    overlay.classList.add("is-open");
    document.body.style.overflow = "hidden";
    overlay.focus();
  }

  function closeZoom() {
    if (!zoomOverlay) return;
    zoomOverlay.classList.remove("is-open");
    document.body.style.overflow = "";
    if (zoomPreviousFocus && typeof zoomPreviousFocus.focus === "function") {
      zoomPreviousFocus.focus();
    }
    zoomPreviousFocus = null;
  }

  // Event delegation — łapiemy kliki tylko w statyczne <img> które są
  // bezpośrednim dzieckiem .lc-figure-panel, lub explicit opt-in przez
  // klasę .lc-zoomable.
  document.addEventListener("click", function (e) {
    var img = e.target.closest(
      ".lc-figure-panel > img, .lc-figure-panel .lc-zoomable img"
    );
    if (!img) return;
    openZoom(img.currentSrc || img.src, img.alt);
  });

  document.addEventListener("keydown", function (e) {
    var img = e.target.closest && e.target.closest(
      ".lc-figure-panel > img, .lc-figure-panel .lc-zoomable img"
    );
    if (img && (e.key === "Enter" || e.key === " ")) {
      e.preventDefault();
      openZoom(img.currentSrc || img.src, img.alt);
      return;
    }
    if (e.key === "Escape" && zoomOverlay && zoomOverlay.classList.contains("is-open")) {
      closeZoom();
    }
  });

})();

// ============================================================================
// Plot fullscreen — natywny Fullscreen API dla lc_plot_fullscreen()
// ============================================================================
(function () {
  "use strict";

  function fullscreenElement() {
    return document.fullscreenElement ||
      document.webkitFullscreenElement ||
      document.mozFullScreenElement ||
      document.msFullscreenElement;
  }

  function requestFullscreen(el) {
    if (el.requestFullscreen) return el.requestFullscreen();
    if (el.webkitRequestFullscreen) return el.webkitRequestFullscreen();
    if (el.mozRequestFullScreen) return el.mozRequestFullScreen();
    if (el.msRequestFullscreen) return el.msRequestFullscreen();
    return null;
  }

  function exitFullscreen() {
    if (document.exitFullscreen) return document.exitFullscreen();
    if (document.webkitExitFullscreen) return document.webkitExitFullscreen();
    if (document.mozCancelFullScreen) return document.mozCancelFullScreen();
    if (document.msExitFullscreen) return document.msExitFullscreen();
    return null;
  }

  document.addEventListener("click", function (event) {
    var button = event.target.closest("[data-lc-fullscreen-toggle]");
    if (!button) return;

    var wrap = button.closest(".lc-plot-fullscreen-wrap");
    if (!wrap) return;

    event.preventDefault();

    if (fullscreenElement()) {
      exitFullscreen();
    } else {
      requestFullscreen(wrap);
    }
  });

  document.addEventListener("fullscreenchange", function () {
    document.querySelectorAll("[data-lc-fullscreen-toggle]").forEach(function (button) {
      var active = !!fullscreenElement();
      button.setAttribute("aria-pressed", active ? "true" : "false");
      button.setAttribute("title", active ? "Zamknij pełny ekran" : "Pełny ekran");
      button.setAttribute("aria-label", active ? "Zamknij pełny ekran" : "Pełny ekran");
    });
  });
})();

// ============================================================================
// Theme switcher — sidebar light/dark, persisted per browser.
// ============================================================================
(function () {
  "use strict";

  var storageKey = "lc-theme";
  var allowed = { light: true, dark: true };
  // Tryb sezonowy jest dozwolony tylko w sezonie (daty: season.js). Poza nim
  // zapisany wybór jest ignorowany i strona wraca do trybu jasnego.
  var season = window.lcSeason ? window.lcSeason() : null;
  if (season) allowed[season] = true;

  function getStoredTheme() {
    try {
      return window.localStorage.getItem(storageKey);
    } catch (e) {
      return null;
    }
  }

  function storeTheme(theme) {
    try {
      window.localStorage.setItem(storageKey, theme);
    } catch (e) {
      // localStorage can be unavailable in restrictive browser settings.
    }
  }

  function setTheme(theme, persist) {
    if (!allowed[theme]) theme = "light";
    document.documentElement.setAttribute("data-lc-theme", theme);

    document.querySelectorAll(".lc-theme-option[data-lc-theme]").forEach(function (button) {
      var isActive = button.getAttribute("data-lc-theme") === theme;
      button.classList.toggle("lc-active", isActive);
      button.setAttribute("aria-pressed", isActive ? "true" : "false");
    });

    if (persist) storeTheme(theme);
  }

  function initThemeSwitcher() {
    document.querySelectorAll(".lc-theme-option[data-lc-season]").forEach(function (button) {
      if (button.getAttribute("data-lc-season") !== season) button.remove();
    });
    setTheme(getStoredTheme() || (window.lcDomyslnyTryb ? window.lcDomyslnyTryb() : "light"), false);

    document.addEventListener("click", function (event) {
      var button = event.target.closest(".lc-theme-option[data-lc-theme]");
      if (!button) return;
      setTheme(button.getAttribute("data-lc-theme"), true);
    });
  }

  if (document.readyState === "complete" || document.readyState === "interactive") {
    initThemeSwitcher();
  } else {
    document.addEventListener("DOMContentLoaded", initThemeSwitcher);
  }
})();

// ============================================================================
// Font size switcher — sidebar S/M/L, persisted per browser.
// ============================================================================
(function () {
  "use strict";

  var storageKey = "lc-font-size";
  var allowed = { small: true, medium: true, large: true };

  function getStoredSize() {
    try {
      return window.localStorage.getItem(storageKey);
    } catch (e) {
      return null;
    }
  }

  function storeSize(size) {
    try {
      window.localStorage.setItem(storageKey, size);
    } catch (e) {
      // localStorage can be unavailable in restrictive browser settings.
    }
  }

  function setSize(size, persist) {
    if (!allowed[size]) size = "medium";
    document.documentElement.setAttribute("data-lc-font-size", size);

    document.querySelectorAll(".lc-font-size-option[data-lc-font-size]").forEach(function (button) {
      var isActive = button.getAttribute("data-lc-font-size") === size;
      button.classList.toggle("lc-active", isActive);
      button.setAttribute("aria-pressed", isActive ? "true" : "false");
    });

    if (persist) storeSize(size);
  }

  function initFontSizeSwitcher() {
    setSize(getStoredSize() || "medium", false);

    document.addEventListener("click", function (event) {
      var button = event.target.closest(".lc-font-size-option[data-lc-font-size]");
      if (!button) return;
      setSize(button.getAttribute("data-lc-font-size"), true);
    });
  }

  if (document.readyState === "complete" || document.readyState === "interactive") {
    initFontSizeSwitcher();
  } else {
    document.addEventListener("DOMContentLoaded", initFontSizeSwitcher);
  }
})();

// ============================================================================
// Glossary popups — obsługa .lc-gloss
// ============================================================================
(function () {
  "use strict";

  var popup = null;
  var activeSpan = null;

  function ensurePopup() {
    if (popup) return popup;
    popup = document.createElement("div");
    popup.className = "lc-gloss-popup";
    popup.innerHTML =
      '<div class="lc-gloss-term"></div><div class="lc-gloss-def"></div>';
    document.body.appendChild(popup);
    return popup;
  }

  function showGloss(span) {
    var p = ensurePopup();
    p.querySelector(".lc-gloss-term").textContent =
      span.dataset.term || span.textContent;
    p.querySelector(".lc-gloss-def").textContent = span.dataset.def || "";
    activeSpan = span;

    // Pozycjonowanie: poniżej terminu, nie wychodź za prawy/dolny brzeg
    var rect = span.getBoundingClientRect();
    var top  = rect.bottom + 6;
    var left = rect.left;
    var vpW  = window.innerWidth;
    var vpH  = window.innerHeight;

    // Wymuś display:block żeby zmierzyć wymiary popupu
    p.style.visibility = "hidden";
    p.style.display = "block";
    var pw = p.offsetWidth;
    var ph = p.offsetHeight;
    p.style.display = "";
    p.style.visibility = "";

    if (left + pw > vpW - 8) left = vpW - pw - 8;
    if (top  + ph > vpH - 8) top  = rect.top - ph - 6;
    left = Math.max(8, left);

    p.style.top  = top  + "px";
    p.style.left = left + "px";
    p.classList.add("is-visible");
  }

  function hideGloss() {
    if (popup) popup.classList.remove("is-visible");
    activeSpan = null;
  }

  document.addEventListener("click", function (e) {
    var span = e.target.closest(".lc-gloss");
    if (span) {
      e.stopPropagation();
      if (activeSpan === span) {
        hideGloss();
      } else {
        showGloss(span);
      }
    } else {
      hideGloss();
    }
  });

  document.addEventListener("keydown", function (e) {
    if (e.key === "Escape") hideGloss();
  });

})();
