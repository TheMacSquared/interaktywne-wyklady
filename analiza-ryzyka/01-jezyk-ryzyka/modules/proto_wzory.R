# PROTOTYPY ZAPISU WZORÓW (2026-12-15) — na przykładzie aksjomatów (1.7) ---------
#
# Kilka sposobów objaśniania fragmentów wzoru do porównania na rzutniku i na
# telefonie. Wszystko statyczne: TeX składa MathJax przy budowaniu, JS
# (wz_js) tylko przełącza klasy. Po wyborze wariantu zostaje jeden, a reszta
# znika razem z tym plikiem.
#
# Wspólne treści: trzy aksjomaty, każdy z nazwą, krótkim odczytem (do ~8 słów)
# i ewentualnie dłuższym dopowiedzeniem. Kolory: indygo, terakota, szałwia.

wz_parts <- list(
  list(tex = "P(A)\\ge 0", name = "Nieujemność", color = "indygo",
       short = "żadne zdarzenie nie ma ujemnej szansy",
       long = "Prawdopodobieństwo może być równe zero, ale nigdy nie jest mniejsze."),
  list(tex = "P(\\Omega)=1", name = "Unormowanie", color = "terakota",
       short = "któryś z wyników na pewno zajdzie",
       long = "Ω zawiera wszystkie możliwe wyniki, więc zdarzenie Ω jest pewne."),
  list(tex = "P\\Big(\\bigcup_{i} A_i\\Big)=\\sum_{i} P(A_i)", name = "Addytywność", color = "szalwia",
       short = "dla zdarzeń rozłącznych szanse się dodaje",
       long = "Gdy żadne dwa ze zdarzeń A₁, A₂, … nie mogą zajść razem, szansa, że zajdzie któreś z nich, to suma ich szans.")
)
wz_var <- function(color) paste0("var(--upwr-cat-", color, ")")
wz_style <- function(k) paste0("--wz-c:", wz_var(wz_parts[[k]]$color))

# Podpis wariantu: litera, nazwa i jedna linijka „za i przeciw”.
wz_label <- function(letter, name, pros, cons) {
  lc_caption(tone = "info",
    tags$strong(paste0("Wariant ", letter, ":")), " ", name, tags$br(),
    tags$span(class = "wz-pc", tags$strong("Za:"), " ", pros, " ",
      tags$strong("Przeciw:"), " ", cons))
}

wz_num <- tags$div(class = "lc-formula-num", "(1.7)")

# --- A. Obecne strzałki (lc_formula_annotated, jak w wykładzie 05) ------------
wz_a <- risk_formula(
  "⟦1|P(A)\\ge 0⟧,\\qquad ⟦2|P(\\Omega)=1⟧,\\qquad P\\Big(⟦3|\\bigcup_{i} A_i⟧\\Big)=⟦4|\\sum_{i} P(A_i)⟧",
  notes = list(
    "żadne zdarzenie nie ma ujemnej szansy",
    "któryś z wyników na pewno zajdzie",
    "zaszło któreś z rozłącznych zdarzeń A₁, A₂, …",
    "suma ich prawdopodobieństw"),
  note_colors = c("indygo", "terakota", "szalwia", "bursztyn"))

# --- B. Numerowane znaczniki, opisy w liście pod wzorem ----------------------
wz_b <- lc_formula_box(class = "wz-box wz-b",
  tags$div(class = "lc-formula-row",
    tags$div(class = "lc-formula-tex wz-e-tex", lapply(seq_along(wz_parts), function(k)
      tags$span(class = "wz-e-chunk", withMathJax(paste0("\\(\\displaystyle \\class{wz-p", k, "}{",
        wz_parts[[k]]$tex, "}\\,{}^{\\class{wz-mark wz-p", k, "}{\\scriptsize ", k, "}}\\)"))))),
    wz_num),
  tags$ol(class = "wz-b-list", lapply(seq_along(wz_parts), function(k) {
    p <- wz_parts[[k]]
    tags$li(style = wz_style(k), HTML(paste0("<span class=\"wz-b-name\">", p$name, "</span> — ", p$short, ".")))
  })),
  tags$div(class = "lc-formula-legend",
    HTML("\\(A_1, A_2, \\ldots\\) — zdarzenia parami rozłączne: żadne dwa nie mogą zajść razem."))
)

# --- C. Wzór rozpisany w tabeli: aksjomat na wiersz ---------------------------
wz_c <- lc_formula_box(class = "wz-box wz-c",
  tags$div(class = "wz-c-head", tags$span("Aksjomaty Kołmogorowa"), wz_num),
  lapply(seq_along(wz_parts), function(k) {
    p <- wz_parts[[k]]
    tags$div(class = "wz-c-row", style = wz_style(k),
      tags$div(class = "wz-c-name", p$name),
      tags$div(class = "wz-c-tex", withMathJax(paste0("\\(\\displaystyle ", p$tex, "\\)"))),
      tags$div(class = "wz-c-text", p$short,
        if (k == 3) tags$span(class = "wz-c-sub", HTML(" (\\(A_i\\) parami rozłączne)"))))
  })
)

# --- D. Podpis pod fragmentem: kolumny bez strzałek ---------------------------
wz_d <- lc_formula_box(class = "wz-box wz-d",
  tags$div(class = "wz-d-grid", lapply(seq_along(wz_parts), function(k) {
    p <- wz_parts[[k]]
    tags$div(class = "wz-d-col", style = wz_style(k),
      tags$div(class = "wz-d-tex", withMathJax(paste0("\\(\\displaystyle ", p$tex, "\\)"))),
      tags$div(class = "wz-d-text", p$short))
  })),
  tags$div(class = "wz-d-foot", "(1.7)")
)

# --- E. Klamry TeX z jednym, dwoma słowami ------------------------------------
wz_e <- lc_formula_box(class = "wz-box wz-e",
  tags$div(class = "lc-formula-row",
    tags$div(class = "lc-formula-tex wz-e-tex", lapply(seq_along(wz_parts), function(k) {
      p <- wz_parts[[k]]
      lab <- c("nieujemność", "zdarzenie pewne", "suma rozłącznych")[k]
      tags$span(class = "wz-e-chunk", style = wz_style(k),
        withMathJax(paste0("\\(\\displaystyle \\underbrace{", p$tex, "}_{\\textstyle\\text{", lab, "}}\\)")))
    })), wz_num)
)

# --- F. Dotknij fragmentu: jeden opis naraz ----------------------------------
wz_f <- lc_formula_box(class = "wz-box wz-f", `data-wz` = "pick",
  tags$div(class = "lc-formula-row",
    tags$div(class = "lc-formula-tex",
      tags$span(class = "wz-f-tex", lapply(seq_along(wz_parts), function(k)
        tags$button(type = "button", class = "wz-f-part", `data-k` = k, style = wz_style(k),
          `aria-label` = wz_parts[[k]]$name,
          withMathJax(paste0("\\(\\displaystyle ", wz_parts[[k]]$tex, "\\)")))))),
    wz_num),
  tags$div(class = "wz-f-out", `aria-live` = "polite",
    tags$div(class = "wz-f-msg is-on", `data-k` = "0",
      "Wskaż fragment wzoru, żeby zobaczyć, co mówi."),
    lapply(seq_along(wz_parts), function(k) {
      p <- wz_parts[[k]]
      tags$div(class = "wz-f-msg", `data-k` = k, style = wz_style(k),
        tags$span(class = "wz-f-name", paste0(p$name, ":")), " ", p$long)
    })),
  tags$div(class = "wz-f-all", tags$button(type = "button", class = "wz-f-allbtn", "Pokaż wszystkie opisy")),
  tags$ol(class = "wz-b-list wz-f-list", lapply(seq_along(wz_parts), function(k) {
    p <- wz_parts[[k]]
    tags$li(style = wz_style(k), tags$span(class = "wz-b-name", p$name), " — ", p$long)
  }))
)

# --- G. Odsłanianie krokowe: aksjomat po aksjomacie ---------------------------
wz_g <- lc_formula_box(class = "wz-box wz-g", `data-wz` = "steps", `data-step` = "1",
  tags$div(class = "lc-formula-row",
    tags$div(class = "lc-formula-tex",
      lapply(seq_along(wz_parts), function(k)
        tags$span(class = "wz-g-part", `data-k` = k, style = wz_style(k),
          withMathJax(paste0("\\(\\displaystyle ", wz_parts[[k]]$tex, "\\)"))))),
    wz_num),
  tags$div(class = "wz-g-out", lapply(seq_along(wz_parts), function(k) {
    p <- wz_parts[[k]]
    tags$div(class = "wz-g-msg", `data-k` = k, style = wz_style(k),
      tags$span(class = "wz-f-name", paste0(k, ". ", p$name, ":")), " ", p$long)
  })),
  tags$div(class = "wz-g-nav",
    tags$button(type = "button", `data-wz-go` = "-1", "‹ Wstecz"),
    tags$span(class = "wz-g-count", "1 / 3"),
    tags$button(type = "button", `data-wz-go` = "1", "Dalej ›"))
)

wz_css <- tags$style(HTML("
  .wz-pc { color: var(--upwr-ink-soft); font-size: .95em; }
  .wz-box { container-type: inline-size; }
  .wz-b-list, .wz-c-text, .wz-c-name, .wz-d-text, .wz-f-out, .wz-g-out { font-family: var(--upwr-sans); }
  .wz-c-row, .wz-b-list { text-align: left; }
  .wz-b .wz-e-chunk { padding-right: .3em; }
  @container (max-width: 560px) {
    .wz-box .lc-formula-row { flex-wrap: wrap; }
    .wz-box .lc-formula-row > .lc-formula-num { order: -1; width: 100%; text-align: right; }
  }
  .wz-box .wz-p1 { color: var(--upwr-cat-indygo); }
  .wz-box .wz-p2 { color: var(--upwr-cat-terakota); }
  .wz-box .wz-p3 { color: var(--upwr-cat-szalwia); }
  .wz-box .wz-mark { font-family: var(--upwr-sans); font-weight: 700; }
  /* B */
  .wz-b-list { list-style: none; counter-reset: wz; margin: .6em auto 0; padding: 0; max-width: 36em;
    font-size: calc(16px * var(--lc-font-scale)); color: var(--upwr-ink-soft); }
  .wz-b-list li { counter-increment: wz; position: relative; padding-left: 2em; margin: .3em 0; }
  .wz-b-list li::before { content: counter(wz); position: absolute; left: 0; top: .05em;
    width: 1.45em; height: 1.45em; border-radius: 50%; background: var(--wz-c); color: #fff;
    font: 700 .8em/1.45em var(--upwr-sans); text-align: center; }
  .wz-b-name { color: var(--wz-c); font-weight: 600; }
  .wz-b .lc-formula-legend { text-align: center; }
  /* C */
  .wz-c-head { display: flex; justify-content: space-between; align-items: baseline;
    font: 600 calc(13px * var(--lc-font-scale)) var(--upwr-sans); letter-spacing: .04em;
    text-transform: uppercase; color: var(--upwr-ink-subtle); margin-bottom: .4em; }
  .wz-c-head .lc-formula-num { text-transform: none; letter-spacing: 0; font-size: 1.15em; }
  .wz-c-row { display: grid; grid-template-columns: 9.5em minmax(11em, auto) 1fr; gap: .2em 1.2em;
    align-items: center; padding: .55em 0; border-top: 1px solid var(--upwr-rule); }
  .wz-c-name { font: 600 calc(15px * var(--lc-font-scale)) var(--upwr-sans); color: var(--wz-c); }
  .wz-c-tex { font-size: 1.25em; color: var(--wz-c); }
  .wz-c-text { color: var(--upwr-ink-soft); font-size: calc(16px * var(--lc-font-scale)); }
  .wz-c-sub { color: var(--upwr-ink-subtle); }
  @container (max-width: 560px) {
    .wz-c-row { grid-template-columns: 1fr; }
    .wz-c-name { font-size: calc(13px * var(--lc-font-scale)); text-transform: uppercase; letter-spacing: .04em; }
  }
  /* D */
  .wz-d-grid { display: grid; grid-template-columns: auto auto auto; justify-content: center; gap: 0 2.2em; }
  .wz-d-col { text-align: center; }
  .wz-d-tex { font-size: 1.3em; color: var(--wz-c); padding-bottom: .35em;
    border-bottom: 3px solid var(--wz-c); }
  .wz-d-text { margin-top: .45em; max-width: 12em; margin-inline: auto;
    font-size: calc(15px * var(--lc-font-scale)); line-height: 1.35; color: var(--upwr-ink-soft); }
  .wz-d-foot { text-align: right; color: var(--upwr-reference); margin-top: .2em; }
  @container (max-width: 560px) {
    .wz-d-grid { grid-template-columns: 1fr; gap: .8em; }
    .wz-d-text { max-width: 20em; }
  }
  /* E */
  .wz-e-tex { display: flex; flex-wrap: wrap; justify-content: center; gap: .4em 1.6em; }
  .wz-e-chunk { color: var(--wz-c); white-space: nowrap; }
  /* F */
  .wz-f-tex { display: inline-flex; flex-wrap: wrap; justify-content: center; gap: .3em 1.2em; }
  .wz-f-part { font: inherit; color: var(--wz-c); background: none; border: 0; cursor: pointer;
    padding: .1em .25em; border-radius: 6px; border-bottom: 2px dotted var(--wz-c); transition: opacity .15s, background .15s; }
  .wz-f-part:hover, .wz-f-part:focus-visible { background: color-mix(in srgb, var(--wz-c) 10%, transparent); outline: none; }
  .wz-f.has-pick .wz-f-part { opacity: .35; }
  .wz-f.has-pick .wz-f-part.is-on { opacity: 1; background: color-mix(in srgb, var(--wz-c) 12%, transparent); border-bottom-style: solid; }
  .wz-f-out { min-height: 3.2em; margin-top: .6em; text-align: center;
    font-size: calc(16px * var(--lc-font-scale)); color: var(--upwr-ink-soft); }
  .wz-f-msg { display: none; } .wz-f-msg.is-on { display: block; }
  .wz-f-msg[data-k='0'] { color: var(--upwr-ink-subtle); font-style: italic; }
  .wz-f-name { color: var(--wz-c); font-weight: 600; }
  .wz-f-all { text-align: center; }
  .wz-f-allbtn, .wz-g-nav button { font: 600 calc(13px * var(--lc-font-scale)) var(--upwr-sans);
    background: var(--upwr-surface); color: var(--upwr-ink-soft); border: 1px solid var(--upwr-rule);
    border-radius: 6px; padding: .35em .9em; cursor: pointer; }
  .wz-f-list { display: none; }
  .wz-f.show-all .wz-f-list { display: block; } .wz-f.show-all .wz-f-out { display: none; }
  /* G */
  .wz-g-part { color: var(--wz-c); display: inline-block; margin: 0 .6em; transition: opacity .25s; }
  .wz-g-part.is-off { opacity: 0; } .wz-g-part.is-past { opacity: .35; }
  .wz-g-out { min-height: 3.2em; margin-top: .4em; text-align: center;
    font-size: calc(16px * var(--lc-font-scale)); color: var(--upwr-ink-soft); }
  .wz-g-msg { display: none; } .wz-g-msg.is-on { display: block; }
  .wz-g-nav { display: flex; justify-content: center; align-items: center; gap: .8em; margin-top: .5em; }
  .wz-g-count { font: calc(13px * var(--lc-font-scale)) var(--upwr-mono); color: var(--upwr-ink-subtle); }
  .wz-g-nav button:disabled { opacity: .4; cursor: default; }
  @container (max-width: 560px) { .wz-g-part { display: block; margin: .2em 0; } .wz-g-part.is-off { display: none; } }
"))

wz_js <- tags$script(HTML("
(function () {
  function setStep(box, s) {
    var n = 3; s = Math.max(1, Math.min(n, s)); box.dataset.step = s;
    box.querySelectorAll('.wz-g-part').forEach(function (el) {
      var k = +el.dataset.k;
      el.classList.toggle('is-off', k > s);
      el.classList.toggle('is-past', k < s && s < n);
    });
    box.querySelectorAll('.wz-g-msg').forEach(function (el) { el.classList.toggle('is-on', +el.dataset.k === s); });
    box.querySelector('.wz-g-count').textContent = s + ' / ' + n;
    box.querySelector('[data-wz-go=\"-1\"]').disabled = s === 1;
    box.querySelector('[data-wz-go=\"1\"]').disabled = s === n;
  }
  function initSteps(root) {
    root.querySelectorAll('[data-wz=steps]:not([data-wz-ready])').forEach(function (b) {
      b.dataset.wzReady = 1; setStep(b, 1);
    });
  }
  document.addEventListener('click', function (e) {
    var part = e.target.closest('.wz-f-part');
    if (part) {
      var box = part.closest('.wz-f'), k = part.dataset.k, same = part.classList.contains('is-on');
      box.classList.remove('show-all');
      box.querySelectorAll('.wz-f-part').forEach(function (p) { p.classList.toggle('is-on', !same && p === part); });
      box.classList.toggle('has-pick', !same);
      box.querySelectorAll('.wz-f-msg').forEach(function (m) { m.classList.toggle('is-on', m.dataset.k === (same ? '0' : k)); });
      return;
    }
    var all = e.target.closest('.wz-f-allbtn');
    if (all) {
      var fb = all.closest('.wz-f'); var on = fb.classList.toggle('show-all');
      all.textContent = on ? 'Ukryj opisy' : 'Pokaż wszystkie opisy';
      return;
    }
    var go = e.target.closest('[data-wz-go]');
    if (go) { var gb = go.closest('.wz-g'); setStep(gb, +gb.dataset.step + (+go.dataset.wzGo)); }
  });
  new MutationObserver(function () { initSteps(document); }).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener('DOMContentLoaded', function () { initSteps(document); });
})();
"))

wz_protos <- tagList(
  wz_css, wz_js,
  lc_caption(tone = "info", tags$strong("Prototypy zapisu wzoru (1.7)."),
    " Ten sam wzór w siedmiu wariantach do porównania na rzutniku i na telefonie.
     Obecny zapis (wzór z akapitem „gdzie: …”) stoi powyżej. Wszystkie warianty
     używają tych samych krótkich odczytów (do ok. 8 słów); dłuższe objaśnienie
     pojawia się tylko w F i G."),
  wz_label("A", "kolorowe fragmenty i strzałki (obecny zapis z wykładu 05)",
    "opis leży tuż pod fragmentem, kolor wiąże jedno z drugim.",
    "strzałki zależą od szerokości ekranu i nachodzą na siebie; na telefonie znikają."),
  wz_a,
  wz_label("B", "numerowane znaczniki, opisy w liście pod wzorem",
    "nic się nie rozjeżdża, lista może mieć dowolnie długie zdania; działa w druku.",
    "oko skacze między numerkiem a listą; przy 5+ fragmentach robi się przypis."),
  wz_b,
  wz_label("C", "wzór rozpisany w tabeli: aksjomat na wiersz, nazwa, wzór, odczyt",
    "najczytelniejsze dla wzorów, które są listą warunków; na telefonie wiersz układa się w pionie.",
    "nie pasuje do jednego, nierozkładalnego wzoru (np. 5.1); zajmuje więcej miejsca w pionie."),
  wz_c,
  wz_label("D", "podpis pod fragmentem, kolumny zamiast strzałek",
    "położenie zastępuje strzałkę: opis stoi dokładnie pod swoim fragmentem; na telefonie kolumny stają w wierszach.",
    "wzór musi dać się pociąć na kawałki; operatory między kawałkami (=, +) wiszą w powietrzu."),
  wz_d,
  wz_label("E", "klamry TeX z jednym lub dwoma słowami, pełne objaśnienie w tekście",
    "zapis podręcznikowy, składa go sam MathJax, nic nie może się rozjechać.",
    "mieszczą się tylko hasła; dłuższy opis łamie układ i rozciąga wzór."),
  wz_e,
  wz_label("F", "dotknij fragmentu: jeden opis naraz, przycisk „Pokaż wszystkie”",
    "wzór zostaje czysty, opis może być długi; prowadzący klika po kolei na rzutniku.",
    "student czytający sam musi klikać; opis nie jest widoczny w druku bez przycisku."),
  wz_f,
  wz_label("G", "odsłanianie krokowe: wzór budowany aksjomat po aksjomacie",
    "jeden fragment, jedna myśl; dobre do opowiadania przy rzutniku.",
    "pełny wzór widać dopiero na końcu; dla wzorów, które trzeba zobaczyć w całości, za wolne."),
  wz_g,
  wzg_assets,
  wzg_set(
    "⟦1|P(A)\\ge 0⟧,\\qquad ⟦2|P(\\Omega)=1⟧,\\qquad ⟦3|P\\Big(\\bigcup_{i} A_i\\Big)=\\sum_{i} P(A_i)⟧",
    parts = lapply(wz_parts, function(p) c(p, list(brace = p$name))),
    num = "1.7", modes = c("H", "I"),
    title = "Warianty dynamiczne H (objaśnienia schowane) i I (dymek); te same warianty dla wzorów 4.5 i 4.7 są w wykładzie 04.")
)
