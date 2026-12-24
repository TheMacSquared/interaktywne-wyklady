# PROTOTYPY PUNKTÓW STOP (2026-12-02) — grupa rl: cztery sprawy na biurku -------
#
# Zamiast listy czterech spraw w rozdziale „Pytania o wentylator” (block.R): panel
# z czterema teczkami. Każda ma mały rysunek, opis sytuacji, pytanie, które z niej
# wynika, i odnośnik do rozdziału z odpowiedzią. Mapa siedmiu pytań stoi niżej
# i rozwija te cztery sprawy; panel jej nie powtarza.
#
#   c7p_29a_ui — Scena „Cztery sprawy na biurku” (P29A), przyjęta 2026-12-02 i zastąpiła
#                listę czterech spraw; wariant P29B (zamknięte teczki) odrzucony.
# Odnośniki przełączają rozdział strony statycznej przez lcGoToChapter()
# (shared/shared_toc.js), jak lc_chapter_next().
# Wymaga: stop_proto_common.R (c7p_panel).

c7pl_css <- tags$style(HTML("
  /* Zawsze 2 × 2 (auto-fit dawał 3 + 1 przy dużym tekście); jedna kolumna na telefonie. */
  .c7pl-desk { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: .9em; margin: .3em 0 .5em; }
  @media (max-width: 600px) { .c7pl-desk { grid-template-columns: minmax(0, 1fr); } }
  .c7pl-card { position: relative; background: var(--upwr-surface); border: 1px solid var(--upwr-rule);
    border-top: 5px solid var(--c7pl-tab, var(--upwr-ink-subtle)); border-radius: 4px; padding: .8em .9em .75em; }
  .c7pl-top { display: flex; gap: .8em; align-items: flex-start; }
  .c7pl-icon { flex: 0 0 64px; width: 64px; height: 52px; }
  .c7pl-from { font-family: var(--upwr-mono); font-size: .72em; letter-spacing: .06em; text-transform: uppercase; color: var(--upwr-ink-subtle); }
  .c7pl-name { font-weight: 700; font-size: 1.02em; line-height: 1.25; margin: .1em 0 0; }
  .c7pl-text { margin: .55em 0 0; font-size: .95em; }
  .c7pl-q { margin: .6em 0 0; padding-top: .5em; border-top: 1px dashed var(--upwr-rule); }
  .c7pl-q .c7pl-go { margin-top: .25em; }
  .c7pl-q-l { font-family: var(--upwr-mono); font-size: .75em; color: var(--upwr-accent); text-transform: uppercase; letter-spacing: .05em; }
  .c7pl-q-t { display: block; font-weight: 600; margin-top: .15em; }
  .c7pl-go { display: flex; flex-wrap: wrap; gap: .3em .8em; margin-top: .5em; font-size: .9em; }
  .c7pl-go a { color: var(--upwr-accent); text-decoration: none; border-bottom: 1px solid currentColor; }
  .c7pl-go a .c7pl-num { font-family: var(--upwr-mono); margin-right: .3em; }
  .c7pl-a { --c7pl-tab: var(--upwr-cat-niebo); }
  .c7pl-b { --c7pl-tab: var(--upwr-sage); }
  .c7pl-c { --c7pl-tab: var(--upwr-cat-bursztyn); }
  .c7pl-d { --c7pl-tab: var(--upwr-accent); }
  .c7pl-icon .s { fill: none; stroke: var(--upwr-ink-subtle); stroke-width: 1.4; }
  .c7pl-icon .p { fill: var(--upwr-surface); stroke: var(--upwr-ink-subtle); stroke-width: 1.2; }
  .c7pl-icon .t { font-family: var(--upwr-mono); font-size: 9px; fill: var(--upwr-ink); font-weight: 700; }
  .c7pl-icon .a { fill: var(--upwr-accent); stroke: var(--upwr-accent); }
  .c7pl-icon .ok { fill: var(--upwr-sage); }
  .c7pl-icon .ln { stroke: var(--upwr-secondary); stroke-width: 2; }
"))

# Małe rysunki teczek (viewBox 64 × 52).
c7pl_icons <- list(
  # Dwie karty katalogowe z tym samym MTTF.
  oferty = paste0(
    '<rect class="p" x="2" y="8" width="28" height="40" rx="2"/><rect x="2" y="8" width="28" height="5" style="fill:var(--upwr-cat-niebo)"/>',
    '<rect class="p" x="34" y="4" width="28" height="40" rx="2"/><rect x="34" y="4" width="28" height="5" style="fill:var(--upwr-cat-bursztyn)"/>',
    '<text class="t" x="16" y="32" text-anchor="middle">1500</text><text class="t" x="16" y="42" text-anchor="middle">h</text>',
    '<text class="t" x="48" y="28" text-anchor="middle">1500</text><text class="t" x="48" y="38" text-anchor="middle">h</text>'),
  # Protokół: osiem linii życia, koniec badania po 1200 h.
  protokol = paste0('<rect class="p" x="4" y="2" width="56" height="48" rx="2"/>',
    paste(sprintf('<line class="ln" x1="9" x2="%d" y1="%d" y2="%d"/>', c(18, 26, 33, 40, 47, 47, 47, 47), seq(8, 43, 5), seq(8, 43, 5)), collapse = ""),
    paste(sprintf('<line class="a" x1="%d" x2="%d" y1="%d" y2="%d" stroke-width="2"/>', c(18, 26, 33, 40), c(18, 26, 33, 40), seq(6, 21, 5), seq(10, 25, 5)), collapse = ""),
    '<line x1="48" x2="48" y1="4" y2="48" style="stroke:var(--upwr-ink);stroke-width:1.2;stroke-dasharray:3 2"/>',
    paste(sprintf('<path class="ok" d="M53,%dl-4,-3v6z"/>', seq(28, 43, 5)), collapse = "")),
  # Magazyn: regał z zapasowymi wentylatorami i znak zapytania.
  magazyn = '<line class="s" x1="4" x2="60" y1="22" y2="22"/><line class="s" x1="4" x2="60" y1="46" y2="46"/>
    <line class="s" x1="6" x2="6" y1="4" y2="48"/><line class="s" x1="58" x2="58" y1="4" y2="48"/>
    <rect class="p" x="10" y="8" width="13" height="13"/><rect class="p" x="25" y="8" width="13" height="13"/>
    <rect class="p" x="10" y="32" width="13" height="13"/>
    <circle class="s" cx="16.5" cy="14.5" r="4"/><circle class="s" cx="31.5" cy="14.5" r="4"/><circle class="s" cx="16.5" cy="38.5" r="4"/>
    <text class="t" x="34" y="43" style="font-size:16px;fill:var(--upwr-accent)">?</text>',
  # Plan przeglądów: kalendarz z zaznaczonym terminem.
  przeglad = paste0('<rect class="p" x="6" y="6" width="52" height="42" rx="2"/><rect x="6" y="6" width="52" height="8" style="fill:var(--upwr-accent)"/>',
    '<line class="s" x1="18" x2="18" y1="2" y2="9"/><line class="s" x1="46" x2="46" y1="2" y2="9"/>',
    paste(vapply(0:11, function(i) sprintf('<rect x="%d" y="%d" width="8" height="6" style="fill:var(--upwr-surface-sunken)"/>',
      10 + (i %% 4) * 12, 18 + (i %/% 4) * 9), ""), collapse = ""),
    '<circle cx="38" cy="30" r="6" style="fill:none;stroke:var(--upwr-accent);stroke-width:1.8"/>')
)

# Teczki: skąd sprawa, sytuacja (tekst z dawnej listy), pytanie i rozdziały z odpowiedzią.
# Teczki i pytania z mapy wykładu (zycie_map_table w block.R): numer pytania jak w mapie,
# odnośnik do rozdziału z odpowiedzią przy każdym pytaniu.
c7pl_cases <- list(
  list(key = "a", icon = "oferty", from = "Dział zakupów", name = "Dwie oferty, jedna średnia",
    text = "Dwie oferty wentylatorów. Obie karty katalogowe podają ten sam średni czas do awarii: 1500 godzin.",
    qs = list(
      list(n = 1, q = "Którą ofertę kupić, skoro średnie są równe?", go = c("ch-mttf", "02", "Funkcja niezawodności i MTTF")),
      list(n = 5, q = "Co, jeśli wentylator się zużywa?", go = c("ch-weibull", "06", "Rozkład Weibulla")))),
  list(key = "b", icon = "protokol", from = "Laboratorium", name = "Protokół z przerwanego badania",
    text = "Badanie ośmiu wentylatorów przerwano po 1200 godzinach, a połowa egzemplarzy wciąż działała.",
    qs = list(
      list(n = 2, q = "Co mówi badanie, w którym połowa wentylatorów jeszcze działa?", go = c("ch-cenzorowanie", "03", "Obserwacja cenzorowana")))),
  list(key = "c", icon = "magazyn", from = "Magazyn", name = "Zapas do następnej dostawy",
    text = "Magazynier pyta, ile wentylatorów trzymać w zapasie do następnej dostawy.",
    qs = list(
      list(n = 4, q = "Co, jeśli wentylator się nie starzeje? Ile sztuk trzymać w zapasie?", go = c("ch-wykladniczy", "05", "Rozkład wykładniczy i gamma")))),
  list(key = "d", icon = "przeglad", from = "Utrzymanie ruchu", name = "Plan przeglądów",
    text = "Do zatwierdzenia czeka plan: po ilu godzinach oglądać wentylator i czy wymieniać egzemplarz, który jeszcze działa.",
    qs = list(
      list(n = 3, q = "Jak ryzykowna jest najbliższa godzina dla wentylatora, który już pracuje?", go = c("ch-jezyk", "04", "Dystrybuanta, gęstość i hazard")),
      list(n = 6, q = "Dlaczego psuje się na początku i na końcu życia?", go = c("ch-wanna", "07", "Krzywa wannowa")),
      list(n = 7, q = "Kiedy zaplanować przegląd i czy wymieniać sprawny egzemplarz?", go = c("ch-przeglad", "08", "Czas życia Bq i wymiana profilaktyczna"))))
)

c7pl_go <- function(go) tags$div(class = "c7pl-go",
  lapply(go, function(g) tags$a(href = paste0("#", g[1]),
    onclick = paste0("event.preventDefault();lcGoToChapter('", g[1], "');window.scrollTo(0,0);"),
    tags$span(class = "c7pl-num", g[2]), g[3], " →")))

c7pl_card <- function(cs) {
  tags$article(class = paste0("c7pl-card c7pl-", cs$key),
    tags$div(class = "c7pl-top",
      HTML(sprintf('<svg class="c7pl-icon" viewBox="0 0 64 52" aria-hidden="true">%s</svg>', c7pl_icons[[cs$icon]])),
      tags$div(tags$div(class = "c7pl-from", cs$from), tags$p(class = "c7pl-name", cs$name))),
    tags$p(class = "c7pl-text", cs$text),
    lapply(cs$qs, function(q) tags$div(class = "c7pl-q",
      tags$span(class = "c7pl-q-l", paste("Pytanie", q$n)), tags$span(class = "c7pl-q-t", q$q),
      c7pl_go(list(q$go)))))
}

c7pl_desk <- function() tags$div(class = "c7pl-desk", lapply(c7pl_cases, c7pl_card))

c7pl_after <- lc_caption("Z czterech spraw wynika siedem pytań; numery są takie jak w mapie wykładu niżej. Każde pytanie to inna decyzja, ale wszystkie zależą od tego, jak ryzyko awarii zmienia się z wiekiem wentylatora.")

c7p_29a_ui <- tagList(c7pl_css,
  c7p_panel("P29A", "scena", "Cztery pytania o czas życia: mapa wykładu", c7pl_desk(), c7pl_after))
