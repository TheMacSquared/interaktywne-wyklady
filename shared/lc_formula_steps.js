// Wzór z objaśnieniami krokowymi (lc_formula_steps w lecture_layout.R).
// Pasek kart pod wzorem: krok 0 to cały wzór, kroki 1…n barwią część k
// (reszta wzoru szara), krok n + 1 barwi wszystkie części. Karty przewija
// przeglądarka (scroll-snap), więc na telefonie przesuwa się je palcem;
// przyciski, kreski i strzałki klawiatury przewijają do wskazanej karty.
(function () {
  'use strict';

  function cards(box) { return box.querySelectorAll('.lc-fs-card'); }
  function partK(el) {
    var m = (el.getAttribute('class') || '').match(/lc-fs-p(\d+)/);
    return m ? +m[1] : 0;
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
      // Pokazanie rozdziału i zmiana szerokości zmieniają wysokość kart.
      if (window.ResizeObserver) new ResizeObserver(function () { fit(box, +box.dataset.step); }).observe(t);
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
