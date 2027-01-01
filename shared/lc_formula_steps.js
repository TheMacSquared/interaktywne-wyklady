// Wzór z objaśnieniami krokowymi (lc_formula_steps w lecture_layout.R).
// Pasek kart pod wzorem: krok 0 to cały wzór, kroki 1…n barwią część k
// (zakreślacz, reszta wzoru bledsza), krok n + 1 barwi wszystkie części. Karty przewija
// przeglądarka (scroll-snap), więc na telefonie przesuwa się je palcem;
// przyciski, kreski i strzałki klawiatury przewijają do wskazanej karty.
(function () {
  'use strict';

  function cards(box) { return box.querySelectorAll('.lc-fs-card'); }
  function partK(el) {
    var m = (el.getAttribute('class') || '').match(/lc-fs-p(\d+)/);
    return m ? +m[1] : 0;
  }

  // Tło zakreślacza: prostokąt pod każdą częścią, na spodzie rysunku SVG, żeby
  // nie zakrywał sąsiednich znaków. Rozmiar da się zmierzyć dopiero w widocznym
  // rozdziale, więc wzór ukryty czeka na ResizeObserver.
  var PAD_X = 110, PAD_Y = 70;   // jednostki SVG wzoru (1000 = 1 em)
  function addHighlights(box) {
    if (box._lcFsHl || !box.offsetWidth) return;
    var parts = box.querySelectorAll('.lc-fs-tex svg g[class*="lc-fs-p"]');
    // Zwinięte <details> ma szerokość, ale jego wzory nie mają jeszcze wymiarów.
    if (!parts.length || !parts[0].getBBox().width) return;
    box._lcFsHl = true;
    // Od końca: każdy prostokąt trafia na spód, więc tło części zewnętrznej
    // ląduje pod tłem części, która stoi w jej środku.
    Array.prototype.slice.call(parts).reverse().forEach(function (g) {
      var svg = g.ownerSVGElement;
      while (svg.ownerSVGElement) svg = svg.ownerSVGElement;
      var root = svg.querySelector(':scope > g');
      var b = g.getBBox();
      if (!root || !b.width) return;
      var m = root.getScreenCTM().inverse().multiply(g.getScreenCTM());
      var p = new DOMPoint(b.x, b.y).matrixTransform(m);
      var q = new DOMPoint(b.x + b.width, b.y + b.height).matrixTransform(m);
      var r = document.createElementNS('http://www.w3.org/2000/svg', 'rect');
      r.setAttribute('x', Math.min(p.x, q.x) - PAD_X);
      r.setAttribute('y', Math.min(p.y, q.y) - PAD_Y);
      r.setAttribute('width', Math.abs(q.x - p.x) + 2 * PAD_X);
      r.setAttribute('height', Math.abs(q.y - p.y) + 2 * PAD_Y);
      r.setAttribute('rx', 110);
      r.setAttribute('class', 'lc-fs-hl lc-fs-p' + partK(g) + (g.classList.contains('is-on') ? ' is-on' : ''));
      root.insertBefore(r, root.firstChild);
    });
  }

  function show(box, s) {
    var n = +box.dataset.n;
    if (+box.dataset.step === s) return;
    box.dataset.step = s;
    box.classList.toggle('is-pick', s >= 1 && s <= n);
    box.classList.toggle('is-all', s === n + 1);
    box.querySelectorAll('.lc-fs-tex [class*="lc-fs-p"]').forEach(function (el) {
      el.classList.toggle('is-on', partK(el) === s);
    });
    box.querySelectorAll('.lc-fs-dot').forEach(function (d) {
      var on = +d.dataset.lcFsDot === s;
      d.classList.toggle('is-on', on);
      if (on) d.setAttribute('aria-current', 'step'); else d.removeAttribute('aria-current');
    });
    addHighlights(box);
    fit(box, s);
    box.querySelector('[data-lc-fs-go="-1"]').disabled = s === 0;
    box.querySelector('[data-lc-fs-go="1"]').disabled = s === n + 1;
  }

  // Wysokość paska = wysokość bieżącej karty (bez pustego miejsca po krótkich
  // kartach, gdy najdłuższa jest karta zbiorcza).
  function fit(box, s) {
    var c = cards(box)[s], t = box.querySelector('.lc-fs-track');
    if (c && c.offsetHeight) t.style.height = c.offsetHeight + 'px';
  }

  // Kliknięcie: krok zmienia się od razu, a w czasie płynnego przewijania
  // sync() go nie nadpisuje (bez migania kolorów po drodze).
  function goTo(box, s) {
    var c = cards(box);
    s = Math.max(0, Math.min(c.length - 1, s));
    box._lcFsLock = s;
    clearTimeout(box._lcFsLockT);
    box._lcFsLockT = setTimeout(function () { box._lcFsLock = null; }, 900);
    box.querySelector('.lc-fs-track').scrollTo({ left: c[s].offsetLeft - c[0].offsetLeft, behavior: 'smooth' });
    show(box, s);
  }
  function current(box) { return box._lcFsLock != null ? box._lcFsLock : +box.dataset.step; }

  function sync(box) {
    var t = box.querySelector('.lc-fs-track'), c = cards(box), best = 0, d = Infinity;
    if (!t.clientWidth) return;
    if (t.scrollLeft > 0 && t.scrollLeft + t.clientWidth >= t.scrollWidth - 2) best = c.length - 1;
    else c.forEach(function (el, i) {
      var x = Math.abs(el.offsetLeft - c[0].offsetLeft - t.scrollLeft);
      if (x < d) { d = x; best = i; }
    });
    if (box._lcFsLock != null) { if (best === box._lcFsLock) box._lcFsLock = null; return; }
    show(box, best);
  }

  function init() {
    document.querySelectorAll('.lc-fs:not([data-lc-fs-ready])').forEach(function (box) {
      box.setAttribute('data-lc-fs-ready', '1');
      box.dataset.step = -1;
      show(box, 0);
      var t = box.querySelector('.lc-fs-track'), raf = 0;
      // Pokazanie rozdziału i zmiana szerokości zmieniają wysokość kart. Pasek jest
      // obserwowany, więc jego wysokość ustawiamy w następnej klatce; ustawiona
      // wprost w obserwatorze daje błąd „ResizeObserver loop”.
      var resizeRaf = 0;
      if (window.ResizeObserver) new ResizeObserver(function () {
        cancelAnimationFrame(resizeRaf);
        resizeRaf = requestAnimationFrame(function () { addHighlights(box); fit(box, +box.dataset.step); });
      }).observe(t);
      t.addEventListener('scroll', function () {
        cancelAnimationFrame(raf);
        raf = requestAnimationFrame(function () { sync(box); });
      }, { passive: true });
      t.addEventListener('keydown', function (e) {
        if (e.key === 'ArrowRight') { goTo(box, current(box) + 1); e.preventDefault(); }
        if (e.key === 'ArrowLeft') { goTo(box, current(box) - 1); e.preventDefault(); }
      });
    });
  }

  document.addEventListener('click', function (e) {
    var b = e.target.closest && e.target.closest('[data-lc-fs-go], [data-lc-fs-dot]');
    if (!b) return;
    var box = b.closest('.lc-fs');
    if (!box) return;
    if (b.hasAttribute('data-lc-fs-go')) goTo(box, current(box) + (+b.getAttribute('data-lc-fs-go')));
    else goTo(box, +b.getAttribute('data-lc-fs-dot'));
  });

  // Rozdziały trafiają do strony dopiero przy przełączeniu: nowe wzory
  // podpinamy po zmianach w dokumencie (raz na klatkę).
  var pending = false;
  new MutationObserver(function () {
    if (pending) return;
    pending = true;
    requestAnimationFrame(function () { pending = false; init(); });
  }).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener('DOMContentLoaded', init);

})();
