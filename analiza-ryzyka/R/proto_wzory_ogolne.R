# PROTOTYPY ZAPISU WZORÓW, wersja ogólna (2026-12-15) -------------------------
#
# Te same warianty objaśniania fragmentów dla dowolnego wzoru zapisanego jak
# w risk_formula(notes = …): fragmenty w TeX-u jako ⟦k|…⟧ (fragment może
# powtarzać się w kilku miejscach, np. n i p we wzorze 4.5). Warianty
# statyczne (B, C, E) i dynamiczne (F, G, H, I). Wszystko składa MathJax przy
# budowaniu; JS (wzg_assets) tylko przełącza klasy i ustawia dymek.
# Tymczasowe: po wyborze wariantu zostaje jedna funkcja w rdzeniu.
#
# parts: lista list(name, short, long, color, brace), w kolejności k = 1, 2, …
#   name  — nazwa fragmentu (etykieta w tabeli i w dymku),
#   short — odczyt do ok. 8 słów, long — pełniejsze zdanie (warianty F, G, I),
#   color — nazwa z upwr_cat albo "accent", brace — 1–2 słowa pod klamrą (E).

wzg_color <- function(color) if (color == "accent") "var(--upwr-accent)" else paste0("var(--upwr-cat-", color, ")")
wzg_vars <- function(parts) paste0("--wzg-", seq_along(parts), ":", vapply(parts, function(p) wzg_color(p$color), ""), collapse = ";")

# Pierwsze wystąpienie fragmentu k (do tabeli i do dymka).
wzg_fragment <- function(tex, k) {
  m <- regmatches(tex, regexpr(paste0("⟦", k, "\\|(.*?)⟧"), tex, perl = TRUE))
  sub(paste0("^⟦", k, "\\|(.*)⟧$"), "\\1", m, perl = TRUE)
}

# TeX z fragmentami opakowanymi w \class{wzg-pk}{…}; wrap pozwala dodać
# numer (B) albo klamrę (E) wokół fragmentu.
wzg_tex <- function(tex, wrap = function(x, k) x) {
  ks <- as.integer(regmatches(tex, gregexpr("(?<=⟦)[0-9]+(?=\\|)", tex, perl = TRUE))[[1]])
  for (k in unique(ks)) {
    repeat {
      m <- regexpr(paste0("⟦", k, "\\|(.*?)⟧"), tex, perl = TRUE)
      if (m < 0) break
      inner <- sub(paste0("^⟦", k, "\\|(.*)⟧$"), "\\1", regmatches(tex, m), perl = TRUE)
      regmatches(tex, m) <- paste0("\\class{wzg-p", k, "}{", wrap(inner, k), "}")
    }
  }
  tex
}

# Wiersz wzoru: TeX dzielony przy „=” i \\qquad jak w lc_formula_annotated(break_eq),
# żeby na wąskim ekranie kawałki przechodziły do nowej linii.
wzg_row <- function(tex, num, wrap = function(x, k) x) tags$div(class = "lc-formula-row",
  tags$div(class = "lc-formula-tex wzg-chunks", lapply(.lc_tex_chunks(tex), function(ch)
    tags$span(class = paste("wzg-chunk", if (ch$gap) "is-gap"),
      withMathJax(paste0("\\(\\displaystyle ", wzg_tex(ch$tex, wrap), "\\)"))))),
  if (!is.null(num)) tags$div(class = "lc-formula-num", paste0("(", num, ")")))

wzg_table <- function(tex, parts, text = "short") tags$div(class = "wzg-table",
  lapply(seq_along(parts), function(k) {
    p <- parts[[k]]
    tags$div(class = "wzg-trow", style = paste0("--wz-c:var(--wzg-", k, ")"),
      tags$div(class = "wzg-ttex", withMathJax(paste0("\\(\\displaystyle ", wzg_fragment(tex, k), "\\)"))),
      tags$div(class = "wzg-ttext", tags$div(tags$span(class = "wzg-name", p$name), tags$br(class = "wzg-br"),
        tags$span(class = "wzg-desc", p[[text]]))))
  }))

wzg_label <- function(letter, name, pros, cons) {
  lc_caption(tone = "info",
    tags$strong(paste0("Wariant ", letter, ":")), " ", name, tags$br(),
    tags$span(class = "wz-pc", tags$strong("Za:"), " ", pros, " ",
      tags$strong("Przeciw:"), " ", cons))
}

wzg_variant <- function(mode, tex, parts, num = NULL) {
  n <- length(parts)
  box <- function(cls, ...) lc_formula_box(class = paste("wzg", cls), style = wzg_vars(parts), ...)
  switch(mode,
    # B: numery pod fragmentami, lista pod wzorem
    B = box("wzg-on wzg-b",
      wzg_row(tex, num, function(x, k) paste0("\\underset{\\class{wzg-mark}{\\scriptsize ", k, "}}{", x, "}")),
      tags$ol(class = "wzg-list", lapply(seq_len(n), function(k) tags$li(style = paste0("--wz-c:var(--wzg-", k, ")"),
        HTML(paste0("<span class=\"wzg-name\">", parts[[k]]$name, "</span> — ", parts[[k]]$short, ".")))))),
    # C: wzór w kolorach i tabela: fragment, nazwa, odczyt
    C = box("wzg-on wzg-c", wzg_row(tex, num), wzg_table(tex, parts)),
    # E: klamry z hasłami
    E = box("wzg-on wzg-e", wzg_row(tex, num, function(x, k)
      paste0("\\underbrace{", x, "}_{\\textstyle\\text{", parts[[k]]$brace, "}}"))),
    # F: wzór bez kolorów; fragment albo przycisk z nazwą pokazuje jeden opis
    F = box("wzg-f", `data-wzg` = "pick",
      wzg_row(tex, num),
      tags$div(class = "wzg-chips", lapply(seq_len(n), function(k) tags$button(type = "button",
        class = "wzg-chip", `data-k` = k, style = paste0("--wz-c:var(--wzg-", k, ")"),
        withMathJax(paste0("\\(", wzg_fragment(tex, k), "\\)")), " ", parts[[k]]$name))),
      tags$div(class = "wzg-out", `aria-live` = "polite",
        tags$div(class = "wzg-msg is-on", `data-k` = "0", "Wskaż fragment wzoru albo przycisk pod nim."),
        lapply(seq_len(n), function(k) tags$div(class = "wzg-msg", `data-k` = k,
          style = paste0("--wz-c:var(--wzg-", k, ")"),
          tags$span(class = "wzg-name", paste0(parts[[k]]$name, ":")), " ", parts[[k]]$long)))),
    # G: krokowo, karta na krok: cały wzór, części po kolei (reszta wzoru
    # szara), na końcu wszystkie części razem. Karty przesuwa się palcem
    # (przewijanie z przyciąganiem) albo przyciskami i kropkami.
    G = box("wzg-g", `data-wzg` = "steps", `data-n` = n,
      wzg_row(tex, num),
      tags$div(class = "wzg-track", role = "region", `aria-label` = "Kroki objaśnienia wzoru", tabindex = "0",
        tags$div(class = "wzg-card", `data-k` = "0",
          tags$div(class = "wzg-card-h", "Cały wzór"),
          tags$div("Dalej: jego części po kolei.")),
        lapply(seq_len(n), function(k) tags$div(class = "wzg-card", `data-k` = k,
          style = paste0("--wz-c:var(--wzg-", k, ")"),
          tags$div(class = "wzg-card-h", paste0(k, ". ", parts[[k]]$name)),
          tags$div(parts[[k]]$long))),
        tags$div(class = "wzg-card wzg-card-all", `data-k` = n + 1,
          tags$div(class = "wzg-card-h", "Wszystkie części razem"),
          tags$ul(lapply(seq_len(n), function(k) tags$li(style = paste0("--wz-c:var(--wzg-", k, ")"),
            HTML(paste0("<span class=\"wzg-name\">", parts[[k]]$name, "</span> — ", parts[[k]]$short, "."))))))),
      tags$div(class = "wzg-nav",
        tags$button(type = "button", `data-wzg-go` = "-1", `aria-label` = "Wstecz", "‹", tags$span(class = "wzg-btxt", " Wstecz")),
        tags$span(class = "wzg-dots", lapply(0:(n + 1), function(i)
          tags$button(type = "button", class = "wzg-dot", `data-wzg-dot` = i, `aria-label` = paste("Krok", i + 1)))),
        tags$button(type = "button", `data-wzg-go` = "1", `aria-label` = "Dalej", tags$span(class = "wzg-btxt", "Dalej "), "›"))),
    # H: objaśnienia schowane; przycisk włącza kolory i tabelę
    H = box("wzg-h", `data-wzg` = "toggle",
      wzg_row(tex, num),
      tags$div(class = "wzg-hbar", tags$button(type = "button", class = "wzg-toggle",
        `aria-expanded` = "false", "Objaśnij wzór")),
      tags$div(class = "wzg-hbody", wzg_table(tex, parts, "long"))),
    # I: kolory widoczne, dymek nad wskazanym fragmentem
    I = box("wzg-on wzg-i", `data-wzg` = "tip",
      wzg_row(tex, num),
      tags$div(class = "wzg-hint", "Wskaż kolorowy fragment wzoru."),
      lapply(seq_len(n), function(k) tags$div(class = "wzg-tip", `data-k` = k, role = "tooltip",
        style = paste0("--wz-c:var(--wzg-", k, ")"),
        tags$span(class = "wzg-name", parts[[k]]$name), tags$br(), parts[[k]]$short)))
  )
}

# Zestaw wariantów z podpisami. skip: warianty pominięte, z powodem w podpisie.
wzg_set <- function(tex, parts, num, title, modes = c("B", "C", "E", "F", "G", "H", "I"), note = NULL) {
  info <- list(
    B = list("numery pod fragmentami, opisy w liście",
      "nic się nie rozjeżdża; numer stoi pod fragmentem, więc nie miesza się z potęgami.",
      "oko skacze między numerem a listą; powtórzony fragment ma kilka numerów."),
    C = list("wzór w kolorach i tabela: fragment, nazwa, odczyt",
      "opis może być długi; fragment powtórzony w tabeli wiąże kolor z treścią; na telefonie wiersze się zawijają.",
      "zajmuje miejsce w pionie; przy jednym długim wzorze tabela bywa dłuższa niż wzór."),
    E = list("klamry TeX z hasłami",
      "zapis podręcznikowy, nic się nie rozjeżdża.",
      "pod krótkim fragmentem (n, p) hasło rozpycha wzór; mieszczą się tylko hasła."),
    F = list("wzór bez kolorów; fragment albo przycisk z nazwą pokazuje jeden opis",
      "wzór czysty; na telefonie zamiast celować w literę p klika się przycisk; opis może być długi.",
      "student czytający sam musi klikać; w druku opisów nie widać."),
    G = list("krokowo: cały wzór, jego części po kolei (reszta wzoru szara), na końcu wszystkie razem; na telefonie karty przesuwa się palcem",
      "jeden fragment, jedna myśl; dobre na rzutnik; ostatnia karta zbiera całość dla czytającego samodzielnie.",
      "przy samodzielnej lekturze trzeba przejść kroki; przesuwanie trzeba zauważyć (kropki, brzeg następnej karty)."),
    H = list("objaśnienia schowane pod przyciskiem „Objaśnij wzór”",
      "kto zna wzór, widzi czysty zapis; kto chce, rozwija tabelę z pełnymi zdaniami.",
      "jedno kliknięcie więcej; łatwo przeoczyć, że objaśnienia są."),
    I = list("dymek nad wskazanym fragmentem (najechanie myszą albo dotknięcie)",
      "opis pojawia się dokładnie przy fragmencie, bez strzałek i bez miejsca pod wzorem.",
      "dymek zasłania część strony; na telefonie małe fragmenty trudno trafić palcem.")
  )
  tagList(
    lc_caption(tone = "info", tags$strong(paste0("Prototypy zapisu wzoru (", num, ").")), " ", title, note),
    lapply(modes, function(m) tagList(do.call(wzg_label, c(list(m), info[[m]])), wzg_variant(m, tex, parts, num)))
  )
}

wzg_assets <- tagList(tags$style(HTML("
  .wz-pc { color: var(--upwr-ink-soft); font-size: .95em; }
  .wzg { container-type: inline-size; position: relative; overflow: visible; }
  .wzg-list, .wzg-ttext, .wzg-out, .wzg-tip, .wzg-hint, .wzg-chip { font-family: var(--upwr-sans); }
  /* kolory fragmentów: zawsze w B, C, E, I; w F, G, H tylko gdy włączone */
  .wzg-on .wzg-p1, .wzg .wzg-p1.is-on { color: var(--wzg-1); }
  .wzg-on .wzg-p2, .wzg .wzg-p2.is-on { color: var(--wzg-2); }
  .wzg-on .wzg-p3, .wzg .wzg-p3.is-on { color: var(--wzg-3); }
  .wzg-on .wzg-p4, .wzg .wzg-p4.is-on { color: var(--wzg-4); }
  .wzg .wzg-mark { font-family: var(--upwr-sans); font-weight: 700; }
  .wzg-name { color: var(--wz-c); font-weight: 600; }
  /* B */
  .wzg-list { list-style: none; counter-reset: wzg; margin: .6em auto 0; padding: 0; max-width: 38em; text-align: left;
    font-size: calc(16px * var(--lc-font-scale)); color: var(--upwr-ink-soft); }
  .wzg-list li { counter-increment: wzg; position: relative; padding-left: 2em; margin: .3em 0; }
  .wzg-list li::before { content: counter(wzg); position: absolute; left: 0; top: .05em; width: 1.45em; height: 1.45em;
    border-radius: 50%; background: var(--wz-c); color: #fff; font: 700 .8em/1.45em var(--upwr-sans); text-align: center; }
  /* C, H: tabela */
  .wzg-table { margin: .6em auto 0; max-width: 40em; text-align: left; display: grid;
    grid-template-columns: minmax(4em, max-content) 1fr; column-gap: 1.2em; }
  .wzg-trow { display: contents; }
  .wzg-trow > div { padding: .45em 0; border-top: 1px solid var(--upwr-rule); align-self: stretch;
    display: flex; flex-direction: column; justify-content: center; }
  .wzg-ttex { color: var(--wz-c); font-size: 1.15em; align-items: center; }
  .wzg-ttext { font-size: calc(16px * var(--lc-font-scale)); color: var(--upwr-ink-soft); line-height: 1.4; }
  .wzg-br { display: none; }
  .wzg-name + .wzg-br + .wzg-desc::before { content: ' — '; }
  /* F */
  .wzg-chips { display: flex; flex-wrap: wrap; justify-content: center; gap: .4em; margin-top: .5em; }
  .wzg-chip { font-size: calc(14px * var(--lc-font-scale)); background: var(--upwr-surface); color: var(--upwr-ink-soft);
    border: 1.5px solid var(--wz-c); border-radius: 999px; padding: .25em .8em; cursor: pointer; }
  .wzg-chip.is-on { background: var(--wz-c); color: #fff; }
  .wzg-out { min-height: 3.2em; margin: .6em auto 0; max-width: 40em; text-align: center;
    font-size: calc(16px * var(--lc-font-scale)); color: var(--upwr-ink-soft); }
  .wzg-msg { display: none; } .wzg-msg.is-on { display: block; }
  .wzg-msg[data-k='0'] { color: var(--upwr-ink-subtle); font-style: italic; }
  .wzg [class*='wzg-p'] { transition: color .2s, opacity .2s; }
  .wzg-f .lc-formula-tex [class*='wzg-p'], .wzg-i .lc-formula-tex [class*='wzg-p'] { cursor: pointer; }
  .wzg.has-pick .lc-formula-tex { color: var(--upwr-ink-subtle); }
  /* G */
  .wzg-nav { display: flex; justify-content: center; align-items: center; gap: .6em; margin-top: .4em; }
  .wzg-track { display: flex; align-items: flex-start; gap: 12px; overflow-x: auto; scroll-snap-type: x mandatory; overscroll-behavior-x: contain;
    scrollbar-width: none; margin: .6em auto 0; max-width: 40em; font-family: var(--upwr-sans); }
  .wzg-track::-webkit-scrollbar { display: none; }
  .wzg-track:focus-visible { outline: 2px solid var(--upwr-accent); outline-offset: 2px; }
  .wzg-card { flex: 0 0 100%; box-sizing: border-box; scroll-snap-align: start; padding: .3em .6em; text-align: center;
    font-size: calc(16px * var(--lc-font-scale)); line-height: 1.45; color: var(--upwr-ink-soft); }
  .wzg-card-h { font-weight: 600; color: var(--wz-c, var(--upwr-ink)); }
  .wzg-card-all ul { list-style: none; margin: .2em 0 0; padding: 0; }
  .wzg-card-all li { margin: .15em 0; }
  .wzg-dots { display: inline-flex; }
  .wzg-nav .wzg-dot { width: 22px; height: 22px; padding: 0; border: 0; background: none; cursor: pointer; position: relative; }
  .wzg-dot::after { content: ''; position: absolute; inset: 7px; border-radius: 50%; background: var(--upwr-rule); transition: background .2s, inset .2s; }
  .wzg-dot.is-on::after { background: var(--upwr-ink-soft); inset: 6px; }
  .wzg-nav button, .wzg-toggle { font: 600 calc(13px * var(--lc-font-scale)) var(--upwr-sans); background: var(--upwr-surface);
    color: var(--upwr-ink-soft); border: 1px solid var(--upwr-rule); border-radius: 6px; padding: .35em .9em; cursor: pointer; }
  .wzg-nav button:disabled { opacity: .4; cursor: default; }
  /* H */
  .wzg-hbar { text-align: center; margin-top: .3em; }
  .wzg-toggle::before { content: '＋ '; } .wzg-h.is-open .wzg-toggle::before { content: '− '; }
  .wzg-hbody { display: grid; grid-template-rows: 0fr; transition: grid-template-rows .25s; }
  .wzg-hbody > .wzg-table { overflow: hidden; min-height: 0; }
  .wzg-h.is-open .wzg-hbody { grid-template-rows: 1fr; }
  .wzg-h.is-open .wzg-p1 { color: var(--wzg-1); } .wzg-h.is-open .wzg-p2 { color: var(--wzg-2); }
  .wzg-h.is-open .wzg-p3 { color: var(--wzg-3); } .wzg-h.is-open .wzg-p4 { color: var(--wzg-4); }
  /* I */
  .wzg-hint { text-align: center; font-size: calc(13px * var(--lc-font-scale)); color: var(--upwr-ink-subtle); font-style: italic; }
  .wzg-tip { position: absolute; z-index: 5; display: none; max-width: 15em; padding: .45em .7em; border-radius: 8px;
    background: var(--upwr-surface); border: 2px solid var(--wz-c); box-shadow: 0 4px 14px rgba(0,0,0,.15);
    font-size: calc(14px * var(--lc-font-scale)); line-height: 1.35; color: var(--upwr-ink-soft); text-align: left; }
  .wzg-tip.is-on { display: block; }
  .wzg-tip::after { content: ''; position: absolute; left: var(--ax, 50%); bottom: -8px; width: 12px; height: 12px;
    background: var(--upwr-surface); border-right: 2px solid var(--wz-c); border-bottom: 2px solid var(--wz-c);
    transform: translateX(-50%) rotate(45deg); }
  .wzg-chunks { display: flex; flex-wrap: wrap; justify-content: center; align-items: baseline; column-gap: 0; }
  .wzg-chunk { white-space: nowrap; margin: .2em 0; }
  .wzg-chunk.is-gap { margin-left: 1.6em; }
  @container (max-width: 560px) {
    .wzg-card { flex-basis: 86%; text-align: left; padding: .6em .8em; background: var(--upwr-surface);
      border: 1px solid var(--upwr-rule); border-left: 4px solid var(--wz-c, var(--upwr-ink-subtle)); border-radius: 8px; }
    .wzg-btxt { display: none; }
    .wzg-table { grid-template-columns: 1fr; }
    .wzg-ttext { border-top: 0 !important; padding-top: 0 !important; }
    .wzg-ttex { align-items: flex-start !important; }
    .wzg-br { display: inline; } .wzg-name + .wzg-br + .wzg-desc::before { content: none; }
    .wzg .lc-formula-row { flex-wrap: wrap; }
    .wzg .lc-formula-row > .lc-formula-num { order: -1; width: 100%; text-align: right; }
  }
")), tags$script(HTML("
(function () {
  function parts(box, k) { return box.querySelectorAll('.lc-formula-tex .wzg-p' + k); }
  function kOf(el) { var m = (el.getAttribute('class') || '').match(/wzg-p(\\d+)/); return m ? m[1] : null; }
  function pick(box, k) {
    box.querySelectorAll('.lc-formula-tex [class*=wzg-p]').forEach(function (el) { el.classList.toggle('is-on', kOf(el) === k); });
    box.querySelectorAll('.wzg-chip').forEach(function (c) { c.classList.toggle('is-on', c.dataset.k === k); });
    box.querySelectorAll('.wzg-msg').forEach(function (m) { m.classList.toggle('is-on', m.dataset.k === (k || '0')); });
    box.classList.toggle('has-pick', !!k);
  }
  function cards(box) { return box.querySelectorAll('.wzg-card'); }
  function state(box, s) {
    var n = +box.dataset.n; if (+box.dataset.step === s) return; box.dataset.step = s;
    pick(box, s >= 1 && s <= n ? String(s) : null);
    box.classList.toggle('wzg-on', s === n + 1);
    box.querySelectorAll('.wzg-dot').forEach(function (d) { d.classList.toggle('is-on', +d.dataset.wzgDot === s); });
    box.querySelector('[data-wzg-go=\"-1\"]').disabled = s === 0;
    box.querySelector('[data-wzg-go=\"1\"]').disabled = s === n + 1;
  }
  function goTo(box, s) {
    var c = cards(box); s = Math.max(0, Math.min(c.length - 1, s));
    // Podczas płynnego przewijania sync() nie zmienia kroku (bez migania kolorów).
    box._lock = s; clearTimeout(box._lockT); box._lockT = setTimeout(function () { box._lock = null; }, 900);
    box.querySelector('.wzg-track').scrollTo({ left: c[s].offsetLeft - c[0].offsetLeft, behavior: 'smooth' });
    state(box, s);
  }
  function sync(box) {
    var t = box.querySelector('.wzg-track'), c = cards(box), best = 0, d = Infinity;
    if (t.scrollLeft + t.clientWidth >= t.scrollWidth - 2) best = c.length - 1;
    else c.forEach(function (el, i) { var x = Math.abs(el.offsetLeft - c[0].offsetLeft - t.scrollLeft); if (x < d) { d = x; best = i; } });
    if (box._lock != null) { if (best === box._lock) box._lock = null; return; }
    state(box, best);
  }
  function cur(box) { return box._lock != null ? box._lock : +box.dataset.step; }
  function tip(box, k) {
    box.querySelectorAll('.wzg-tip').forEach(function (t) { t.classList.remove('is-on'); });
    if (!k) return;
    var t = box.querySelector('.wzg-tip[data-k=\"' + k + '\"]'), el = parts(box, k)[0];
    if (!t || !el) return;
    t.classList.add('is-on');
    var b = box.getBoundingClientRect(), r = el.getBoundingClientRect(), w = t.offsetWidth, h = t.offsetHeight;
    var cx = r.left + r.width / 2 - b.left, left = Math.max(6, Math.min(b.width - w - 6, cx - w / 2));
    t.style.left = left + 'px'; t.style.top = (r.top - b.top - h - 12) + 'px';
    t.style.setProperty('--ax', (cx - left) + 'px');
  }
  document.addEventListener('click', function (e) {
    var box = e.target.closest('.wzg');
    document.querySelectorAll('.wzg-i').forEach(function (b) { if (b !== box) tip(b, null); });
    if (!box) return;
    var chip = e.target.closest('.wzg-chip');
    var frag = e.target.closest('.lc-formula-tex [class*=wzg-p]');
    var mode = box.dataset.wzg;
    if (mode === 'pick' && (chip || frag)) {
      var k = chip ? chip.dataset.k : kOf(frag);
      pick(box, box.querySelector('.wzg-chip.is-on[data-k=\"' + k + '\"]') ? null : k); return;
    }
    if (mode === 'tip') { tip(box, frag ? kOf(frag) : null); return; }
    var go = e.target.closest('[data-wzg-go]');
    if (go) { goTo(box, cur(box) + (+go.dataset.wzgGo)); return; }
    var dot = e.target.closest('[data-wzg-dot]');
    if (dot) { goTo(box, +dot.dataset.wzgDot); return; }
    var tg = e.target.closest('.wzg-toggle');
    if (tg) { var open = box.classList.toggle('is-open'); tg.setAttribute('aria-expanded', open);
      tg.textContent = open ? 'Schowaj objaśnienia' : 'Objaśnij wzór'; }
  });
  document.addEventListener('mouseover', function (e) {
    var frag = e.target.closest && e.target.closest('.wzg-i .lc-formula-tex [class*=wzg-p]');
    if (frag) tip(frag.closest('.wzg'), kOf(frag));
  });
  function init() {
    document.querySelectorAll('[data-wzg=steps]:not([data-ready])').forEach(function (b) {
      b.dataset.ready = 1; b.dataset.step = -1; state(b, 0);
      var t = b.querySelector('.wzg-track'), raf = 0;
      t.addEventListener('scroll', function () { cancelAnimationFrame(raf); raf = requestAnimationFrame(function () { sync(b); }); });
      t.addEventListener('keydown', function (e) {
        if (e.key === 'ArrowRight') { goTo(b, cur(b) + 1); e.preventDefault(); }
        if (e.key === 'ArrowLeft') { goTo(b, cur(b) - 1); e.preventDefault(); }
      });
    });
  }
  new MutationObserver(init).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener('DOMContentLoaded', init);
})();
")))
