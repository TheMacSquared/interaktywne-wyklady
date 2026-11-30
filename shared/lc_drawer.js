// lc_drawer.js — szuflada pojęć i wzorów
//
// Panel z kartami pojęć (treść z lc_drawer() w R) i wzorów numerowanych
// (elementy z atrybutem data-lc-formula). Strona statyczna nie ma MathJaxa:
// wzory są złożone przy budowaniu, więc karty pojęć powstają z gotowego HTML-a
// źródła szuflady, a karty wzorów z klonów wzorów w tekście. Karta pojawia się,
// gdy czytelnik dojdzie do jej kotwicy (data-lc-anchor); widać to, co padło
// do bieżącego miejsca czytania (bez zapamiętywania). Numery wzorów w tekście,
// np. „(7.4)”, stają się odnośnikami: kliknięcie pokazuje kartę w dymku.
// Karty można przypiąć w rogu ekranu. Skrót klawiszowy: P.

(function () {
  "use strict";

  var CHAPTER_SEL = "section[data-lc-static-chapter]";
  var NOREF_SEL = "script,style,textarea,button,a,svg,select,label," +
    ".MathJax,.MathJax_Display,.MathJax_Preview,.MathJax_SVG,.MathJax_CHTML," +
    ".lc-formula-num,.lc-dcard-head,[data-lc-noref]";
  var MAX_PINS = 3;

  var items = [];          // karty w kolejności wykładu
  var byRef = {};          // "wzor-7.4" / "term:R" -> item
  var anchors = [];        // kotwice w kolejności dokumentu
  var anchorIndex = {};    // id kotwicy -> indeks
  var level = -1;          // karty z kotwicą o indeksie <= level są widoczne
  var chapterId = null;    // rozdział, w którym liczymy postęp
  var chapterBest = -1;    // najdalsza kotwica osiągnięta w tym rozdziale
  var showAll = false;     // „Pokaż wszystko” (do przygotowania zajęć)
  var drawer, toggle, badge, listEl, emptyEl, pop, dock;
  var newCount = 0;
  var filter = "all";
  var popRef = null;

  // ---------------------------------------------------------------------------
  // Pomocnicze
  // ---------------------------------------------------------------------------
  function el(tag, cls, html) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (html != null) e.innerHTML = html;
    return e;
  }

  function esc(s) {
    return String(s == null ? "" : s)
      .replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
  }

  function withMathJax(fn) {
    if (window.MathJax && MathJax.Hub && MathJax.Hub.Register) fn();
    else setTimeout(function () { withMathJax(fn); }, 200);
  }

  function typeset(node, done) {
    withMathJax(function () {
      MathJax.Hub.Queue(["Typeset", MathJax.Hub, node]);
      if (done) MathJax.Hub.Queue(done);
    });
  }

  function chapterOf(node) {
    return node.closest(CHAPTER_SEL);
  }

  function chapterLabel(section) {
    if (!section) return "";
    var nav = document.querySelector('.lc-nav-chapter[data-lc-chapter="' + section.id + '"]');
    if (!nav) return "";
    var num = nav.querySelector(".lc-nav-chapter-num");
    var title = nav.querySelector(".lc-nav-chapter-title");
    return (num ? num.textContent.trim() + " · " : "") + (title ? title.textContent.trim() : "");
  }

  // ---------------------------------------------------------------------------
  // Karta (wspólna dla szuflady, dymka i przypiętych)
  // ---------------------------------------------------------------------------
  // Klon złożonego wzoru bez numeru, skryptów i powtórzonych id.
  function cleanClone(node) {
    var c = node.cloneNode(true);
    c.querySelectorAll(".lc-formula-num, script, .MathJax_Preview").forEach(function (x) { x.remove(); });
    c.removeAttribute("id");
    // Id wewnątrz SVG zostają: <use> wskazuje ścieżki glifów z <defs>, a kopie są
    // identyczne z oryginałem, więc powtórzone id niczego nie psują.
    c.querySelectorAll("[id]").forEach(function (x) { if (!x.closest("svg")) x.removeAttribute("id"); });
    return c;
  }

  function makeCard(item, extraClass) {
    var card = el("article", "lc-dcard" + (extraClass ? " " + extraClass : ""));
    card.setAttribute("data-lc-item", item.ref);
    card.setAttribute("data-kind", item.kind);
    var head = el("div", "lc-dcard-head");
    if (item.kind === "formula") {
      head.appendChild(el("span", "lc-dcard-num", "(" + esc(item.num) + ")"));
    } else {
      // Pojęcie z numerowanej definicji pokazuje jej numer (jak w tekście).
      var defNum = /^def-(.+)$/.exec(item.at);
      if (defNum) head.appendChild(el("span", "lc-dcard-num", "def.&nbsp;" + esc(defNum[1])));
      if (item.sym) head.appendChild(cleanClone(item.sym));
    }
    head.appendChild(el("span", "lc-dcard-name", esc(item.name || "Wzór")));
    head.appendChild(el("span", "lc-dcard-actions",
      '<button type="button" class="lc-dcard-btn" data-lc-dact="go" title="Pokaż w tekście" aria-label="Pokaż w tekście">↩</button>' +
      '<button type="button" class="lc-dcard-btn" data-lc-dact="pin" title="Przypnij w rogu ekranu" aria-label="Przypnij">⌖</button>'));
    card.appendChild(head);
    var body = el("div", "lc-dcard-body");
    if (item.def) body.appendChild(cleanClone(item.def));
    if (item.tex) {
      var tex = cleanClone(item.tex);
      tex.className = "lc-dcard-tex";
      body.appendChild(tex);
    }
    card.appendChild(body);
    return card;
  }

  // Dymek i przypięte karty to klony karty z szuflady (już złożonej).
  function cloneCard(item, extraClass) {
    var card = cleanClone(item.card);
    card.hidden = false;
    card.classList.remove("is-new", "is-filtered", "is-collapsed");
    var h = card.querySelector(".lc-dcard-head");
    h.removeAttribute("role"); h.removeAttribute("tabindex"); h.removeAttribute("aria-expanded");
    if (extraClass) card.classList.add(extraClass);
    return card;
  }

  // ---------------------------------------------------------------------------
  // Zbieranie kart
  // ---------------------------------------------------------------------------
  function collect(src, main) {
    // Kotwice: miejsca wprowadzenia (data-lc-anchor: definicje, wzory, lc_anchor())
    // oraz nagłówki sekcji lc_h2() (data-lc-section, klucz = id sekcji).
    anchors = Array.prototype.slice.call(main.querySelectorAll("[data-lc-anchor], [data-lc-section]"));
    anchors.forEach(function (a, i) {
      var id = a.getAttribute("data-lc-anchor") || a.getAttribute("data-lc-section");
      if (!(id in anchorIndex)) anchorIndex[id] = i;
    });

    var names = {};
    var json = src.querySelector(".lc-drawer-formulas");
    try { if (json) names = JSON.parse(json.textContent); } catch (e) { console.warn("[lc_drawer] Złe podpisy wzorów", e); }

    main.querySelectorAll("[data-lc-formula]").forEach(function (node) {
      var num = node.getAttribute("data-lc-formula");
      var ref = "wzor-" + num;
      if (byRef[ref]) return;
      var tex = node.querySelector(".lc-formula-tex, .lc-fa-tex");
      if (!tex) return;
      items.push({ kind: "formula", ref: ref, num: num, name: names[num] || "", tex: tex, at: ref });
      byRef[ref] = items[items.length - 1];
    });

    src.querySelectorAll(".lc-dterm").forEach(function (t) {
      var at = t.getAttribute("data-at"), name = t.getAttribute("data-name");
      if (!(at in anchorIndex)) {
        console.warn("[lc_drawer] Pojęcie „" + name + "” ma nieznaną kotwicę: " + at);
        return;
      }
      var item = { kind: "term", ref: "term:" + t.getAttribute("data-id"), name: name, at: at,
                   sym: t.querySelector(".lc-dcard-sym"), def: t.querySelector(".lc-dcard-def"),
                   tex: t.querySelector(".lc-dcard-tex") };
      items.push(item);
      byRef[item.ref] = item;
    });

    // Kolejność wykładu; przy wspólnej kotwicy pojęcie przed wzorem.
    items.forEach(function (it, i) { it.idx = anchorIndex[it.at]; it.order = i; });
    items.sort(function (a, b) {
      return (a.idx - b.idx) || ((a.kind === "formula") - (b.kind === "formula")) || (a.order - b.order);
    });
  }

  // ---------------------------------------------------------------------------
  // Interfejs
  // ---------------------------------------------------------------------------
  function build() {
    toggle = el("button", "lc-drawer-toggle");
    toggle.type = "button";
    toggle.setAttribute("aria-controls", "lc-drawer");
    toggle.setAttribute("aria-expanded", "false");
    toggle.title = "Pojęcia i wzory (P)";
    toggle.innerHTML = '<span class="lc-drawer-toggle-l">Pojęcia</span>';
    badge = el("span", "lc-drawer-badge");
    badge.hidden = true;
    toggle.appendChild(badge);

    drawer = el("aside", "lc-drawer");
    drawer.id = "lc-drawer";
    drawer.setAttribute("aria-label", "Pojęcia i wzory");
    // Panel jest przezroczysty: widać tylko pasek filtrów, karty i stopkę,
    // każde jako osobny dymek nad treścią wykładu.
    drawer.innerHTML =
      '<div class="lc-drawer-head lc-drawer-pill">' +
        '<div class="lc-drawer-filter" role="group" aria-label="Pokaż">' +
          '<button type="button" data-lc-dfilter="all" class="is-on">Wszystko</button>' +
          '<button type="button" data-lc-dfilter="term">Pojęcia</button>' +
          '<button type="button" data-lc-dfilter="formula">Wzory</button>' +
        '</div>' +
        '<button type="button" class="lc-drawer-close" aria-label="Zamknij (P)" title="Zamknij (P)">×</button>' +
      '</div>' +
      '<div class="lc-drawer-list"></div>' +
      '<div class="lc-drawer-empty lc-drawer-pill">Karty pojawią się tutaj, gdy pojęcia padną na wykładzie.</div>' +
      '<div class="lc-drawer-foot lc-drawer-pill">' +
        '<button type="button" data-lc-dall>Pokaż wszystko</button>' +
      '</div>';
    listEl = drawer.querySelector(".lc-drawer-list");
    emptyEl = drawer.querySelector(".lc-drawer-empty");

    var group = null, groupSection;
    items.forEach(function (item) {
      var section = chapterOf(anchors[item.idx]);
      if (!group || section !== groupSection) {
        groupSection = section;
        group = el("div", "lc-drawer-group");
        group.hidden = true;
        group.appendChild(el("div", "lc-drawer-ch", esc(chapterLabel(section))));
        listEl.appendChild(group);
      }
      item.card = makeCard(item);
      item.card.hidden = true;
      // W szufladzie karta jest zwinięta do linii z numerem i tytułem;
      // kliknięcie w nagłówek rozwija definicję i wzór.
      item.card.classList.add("is-collapsed");
      var head = item.card.querySelector(".lc-dcard-head");
      head.setAttribute("role", "button");
      head.setAttribute("tabindex", "0");
      head.setAttribute("aria-expanded", "false");
      item.group = group;
      group.appendChild(item.card);
    });

    pop = el("div", "lc-ref-pop");
    pop.hidden = true;
    pop.setAttribute("role", "dialog");
    dock = el("div", "lc-pin-dock");

    document.body.appendChild(toggle);
    document.body.appendChild(drawer);
    document.body.appendChild(pop);
    document.body.appendChild(dock);
  }

  // ---------------------------------------------------------------------------
  // Postęp
  // ---------------------------------------------------------------------------
  // Widać to, co już padło do bieżącego miejsca czytania: wszystkie
  // wcześniejsze rozdziały i bieżący do najdalszego przewiniętego punktu.
  // Powrót do wcześniejszego rozdziału chowa karty z dalszych; postępu nie
  // zapamiętujemy, więc każde otwarcie wykładu zaczyna się od pustej szuflady.
  function setLevel(n, quiet) {
    if (showAll) n = anchors.length - 1;
    if (n === level) return;
    level = n;
    var fresh = 0, shown = 0;
    items.forEach(function (item) {
      var on = item.idx <= level;
      if (on && item.card.hidden) {
        shown += 1;
        item.card.hidden = false;
        if (!quiet) { item.card.classList.add("is-new"); fresh += 1; }
      } else if (!on && !item.card.hidden) {
        item.card.hidden = true;
        item.card.classList.remove("is-new");
      }
    });
    listEl.querySelectorAll(".lc-drawer-group").forEach(function (g) {
      g.hidden = !g.querySelector(".lc-dcard:not([hidden])");
    });
    // Wzory składamy dopiero w odsłoniętych kartach: MathJax źle mierzy elementy
    // z display:none (zamknięta szuflada ma tylko visibility:hidden).
    if (shown) typeset(listEl);
    if (fresh && !drawer.classList.contains("is-open")) {
      newCount += fresh;
      badge.textContent = "+" + newCount;
      badge.hidden = false;
      toggle.classList.remove("is-pulse");
      void toggle.offsetWidth;
      toggle.classList.add("is-pulse");
    }
    refreshEmpty();
  }

  function scan(quiet) {
    var current = document.querySelector(CHAPTER_SEL + "[data-lc-chapter-content]");
    if (!current || !anchors.length) return;
    if (current.id !== chapterId) {
      // Nowy rozdział: punkt wyjścia to ostatnia kotwica przed nim.
      chapterId = current.id;
      chapterBest = -1;
      for (var j = 0; j < anchors.length; j++) {
        var sec = chapterOf(anchors[j]);
        if (sec && sec !== current && (current.compareDocumentPosition(sec) & Node.DOCUMENT_POSITION_PRECEDING)) chapterBest = j;
      }
    }
    var limit = window.innerHeight * 0.8;
    for (var i = chapterBest + 1; i < anchors.length; i++) {
      var a = anchors[i];
      if (chapterOf(a) !== current) continue;
      // Kotwica niewidoczna (zwinięty element, ukryty wariant) nie liczy się sama.
      if (!a.getClientRects().length) continue;
      if (a.getBoundingClientRect().top < limit) chapterBest = i;
    }
    setLevel(chapterBest, quiet);
  }

  function refreshEmpty() {
    var any = false;
    items.forEach(function (item) {
      var on = !item.card.hidden && (filter === "all" || item.kind === filter);
      item.card.classList.toggle("is-filtered", !on);
      if (on) any = true;
    });
    listEl.querySelectorAll(".lc-drawer-group").forEach(function (g) {
      g.classList.toggle("is-filtered", !g.querySelector(".lc-dcard:not([hidden]):not(.is-filtered)"));
    });
    emptyEl.hidden = any;
  }

  // ---------------------------------------------------------------------------
  // Otwieranie, przypinanie, skok do tekstu
  // ---------------------------------------------------------------------------
  function setOpen(open) {
    drawer.classList.toggle("is-open", open);
    toggle.setAttribute("aria-expanded", open ? "true" : "false");
    toggle.classList.toggle("is-open", open);
    if (open) {
      // Dymki zaczynają się pod górnym paskiem wykładów, żeby go nie zasłaniać.
      var bar = document.querySelector(".lc-tabs");
      drawer.style.top = bar ? Math.round(bar.getBoundingClientRect().bottom) + "px" : "";
      newCount = 0;
      badge.hidden = true;
      var first = listEl.querySelector(".lc-dcard.is-new:not(.is-filtered)");
      if (first) first.scrollIntoView({ block: "nearest" });
      // „Nowe” znika przy następnym zamknięciu, nie od razu.
    } else {
      listEl.querySelectorAll(".lc-dcard.is-new").forEach(function (c) { c.classList.remove("is-new"); });
    }
  }

  function goTo(item) {
    var anchor = anchors[item.idx];
    if (!anchor) return;
    var section = chapterOf(anchor);
    var switched = !!(section && section.hidden && window.lcGoToChapter);
    if (switched) window.lcGoToChapter(section.id);
    if (window.innerWidth < 1200) setOpen(false);
    hidePop();
    // Po zmianie rozdziału ryciny przerysowują się (resize po 50 ms) i zmieniają
    // wysokość treści, więc skaczemy później i bez animacji.
    setTimeout(function () {
      anchor.scrollIntoView({ block: "center", behavior: switched ? "auto" : "smooth" });
      anchor.classList.remove("lc-anchor-flash");
      void anchor.offsetWidth;
      anchor.classList.add("lc-anchor-flash");
    }, switched ? 300 : 80);
  }

  function pin(item) {
    var existing = dock.querySelector('[data-lc-item="' + item.ref + '"]');
    if (existing) { existing.classList.remove("is-flash"); void existing.offsetWidth; existing.classList.add("is-flash"); return; }
    var card = cloneCard(item, "lc-dcard-pinned");
    card.querySelector('[data-lc-dact="pin"]').remove();
    var close = el("button", "lc-dcard-btn", "×");
    close.type = "button";
    close.setAttribute("data-lc-dact", "unpin");
    close.title = "Odepnij";
    close.setAttribute("aria-label", "Odepnij");
    card.querySelector(".lc-dcard-actions").appendChild(close);
    dock.appendChild(card);
    while (dock.children.length > MAX_PINS) dock.removeChild(dock.firstChild);
    hidePop();
    typeset(card);
  }

  // ---------------------------------------------------------------------------
  // Dymek dla odnośników w tekście
  // ---------------------------------------------------------------------------
  function showPop(ref, anchorEl) {
    var item = byRef[ref];
    if (!item) return;
    popRef = anchorEl;
    pop.innerHTML = "";
    pop.appendChild(cloneCard(item, "lc-dcard-pop"));
    pop.hidden = false;
    pop.style.visibility = "hidden";
    typeset(pop, function () { placePop(); pop.style.visibility = ""; });
  }

  function placePop() {
    if (!popRef || pop.hidden) return;
    var r = popRef.getBoundingClientRect();
    var pw = pop.offsetWidth, ph = pop.offsetHeight;
    var top = r.bottom + 8, left = r.left - 12;
    if (left + pw > window.innerWidth - 12) left = window.innerWidth - pw - 12;
    if (top + ph > window.innerHeight - 12) top = r.top - ph - 8;
    pop.style.left = Math.max(12, left) + "px";
    pop.style.top = Math.max(12, top) + "px";
  }

  function hidePop() {
    pop.hidden = true;
    popRef = null;
  }

  // ---------------------------------------------------------------------------
  // Numery wzorów w tekście → odnośniki
  // ---------------------------------------------------------------------------
  function linkFormulaRefs(main) {
    var known = {};
    items.forEach(function (it) { if (it.kind === "formula") known[it.num] = true; });
    var re = /\((\d+\.\d+)\)/g;
    var walker = document.createTreeWalker(main, NodeFilter.SHOW_TEXT, {
      acceptNode: function (node) {
        if (!re.test(node.nodeValue)) return NodeFilter.FILTER_REJECT;
        re.lastIndex = 0;
        var parent = node.parentElement;
        if (!parent || parent.closest(NOREF_SEL)) return NodeFilter.FILTER_REJECT;
        return NodeFilter.FILTER_ACCEPT;
      }
    });
    var nodes = [];
    while (walker.nextNode()) nodes.push(walker.currentNode);
    nodes.forEach(function (node) {
      var text = node.nodeValue, last = 0, m, frag = null;
      re.lastIndex = 0;
      while ((m = re.exec(text))) {
        if (!known[m[1]]) continue;
        frag = frag || document.createDocumentFragment();
        frag.appendChild(document.createTextNode(text.slice(last, m.index)));
        var b = el("button", "lc-ref lc-ref-formula");
        b.type = "button";
        b.setAttribute("data-lc-ref", "wzor-" + m[1]);
        b.textContent = m[0];
        frag.appendChild(b);
        last = m.index + m[0].length;
      }
      if (!frag) return;
      frag.appendChild(document.createTextNode(text.slice(last)));
      node.parentNode.replaceChild(frag, node);
    });
  }

  // ---------------------------------------------------------------------------
  // Zdarzenia
  // ---------------------------------------------------------------------------
  function bind(main) {
    toggle.addEventListener("click", function () { setOpen(!drawer.classList.contains("is-open")); });
    drawer.querySelector(".lc-drawer-close").addEventListener("click", function () { setOpen(false); toggle.focus(); });

    drawer.querySelector(".lc-drawer-filter").addEventListener("click", function (e) {
      var b = e.target.closest("[data-lc-dfilter]");
      if (!b) return;
      filter = b.getAttribute("data-lc-dfilter");
      this.querySelectorAll("button").forEach(function (x) { x.classList.toggle("is-on", x === b); });
      refreshEmpty();
    });
    drawer.querySelector("[data-lc-dall]").addEventListener("click", function () {
      showAll = !showAll;
      this.textContent = showAll ? "Tylko to, co już było" : "Pokaż wszystko";
      level = null;
      scan(true);
    });

    function toggleCard(head) {
      var card = head.closest(".lc-dcard");
      var open = card.classList.toggle("is-collapsed") === false;
      head.setAttribute("aria-expanded", open ? "true" : "false");
      if (open) typeset(card);
    }
    listEl.addEventListener("click", function (e) {
      var head = e.target.closest(".lc-dcard-head[role=button]");
      if (head && !e.target.closest(".lc-dcard-actions, .lc-ref")) toggleCard(head);
    });
    listEl.addEventListener("keydown", function (e) {
      var head = e.target.closest(".lc-dcard-head[role=button]");
      if (head && e.target === head && (e.key === "Enter" || e.key === " ")) {
        e.preventDefault();
        toggleCard(head);
      }
    });

    document.addEventListener("click", function (e) {
      var act = e.target.closest("[data-lc-dact]");
      if (act) {
        var card = act.closest("[data-lc-item]");
        var item = card && byRef[card.getAttribute("data-lc-item")];
        var what = act.getAttribute("data-lc-dact");
        if (what === "unpin") card.remove();
        else if (item && what === "pin") pin(item);
        else if (item && what === "go") goTo(item);
        return;
      }
      var ref = e.target.closest(".lc-ref[data-lc-ref]");
      if (ref) {
        e.preventDefault();
        if (popRef === ref && !pop.hidden) hidePop();
        else showPop(ref.getAttribute("data-lc-ref"), ref);
        return;
      }
      if (!pop.hidden && !e.target.closest(".lc-ref-pop")) hidePop();
      // Kliknięcie poza dymkami szuflady ją zamyka (panel jest przezroczysty,
      // więc klik między kartami trafia w treść wykładu i też ją zamyka).
      if (drawer.classList.contains("is-open") &&
          !e.target.closest(".lc-drawer, .lc-drawer-toggle, .lc-ref-pop, .lc-pin-dock")) {
        setOpen(false);
      }
    });

    document.addEventListener("keydown", function (e) {
      if (e.key === "Escape") {
        if (!pop.hidden) { hidePop(); return; }
        if (drawer.classList.contains("is-open")) setOpen(false);
        return;
      }
      if ((e.key === "p" || e.key === "P") && !e.ctrlKey && !e.metaKey && !e.altKey) {
        var t = e.target;
        if (t && (/^(INPUT|SELECT|TEXTAREA)$/.test(t.tagName) || t.isContentEditable)) return;
        e.preventDefault();
        setOpen(!drawer.classList.contains("is-open"));
      }
    });

    var ticking = false;
    function onScroll() {
      if (!pop.hidden) placePop();
      if (ticking) return;
      ticking = true;
      // setTimeout, nie requestAnimationFrame: ten drugi nie działa w karcie
      // w tle (np. okno rzutnika bez fokusu).
      setTimeout(function () { ticking = false; scan(); }, 80);
    }
    main.addEventListener("scroll", onScroll, { passive: true });
    window.addEventListener("resize", onScroll);
    document.addEventListener("lc:chapter", function () { setTimeout(scan, 60); });
  }

  // ---------------------------------------------------------------------------
  // Start
  // ---------------------------------------------------------------------------
  function start() {
    var src = document.getElementById("lc-drawer-data");
    var main = document.getElementById("lc-main");
    if (!src || !main) return;

    collect(src, main);
    if (!items.length) return;
    build();
    src.remove();
    bind(main);
    // Numer wzoru w tekście dzielimy tylko poza wzorami: przy żywym MathJaksie
    // (build --no-math) ograniczniki \( \) zostają w jednym węźle tekstu.
    linkFormulaRefs(main);
    linkFormulaRefs(listEl);

    scan(true);
  }

  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
  else start();
})();
