# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa „sc”: sceny i piaskownice ------------
#
#   f9p_1_ui  — P1  scena (kadry SVG z R): dwa protokoły po pożarze, dziury w ochronie
#   f9p_2_ui  — P2  pojęcie (kadry HTML z R): cztery składniki zdarzenia szczytowego, na końcu przykład
#   f9p_4b_ui — P4B scena „lancuch” (proto_sc.js): łańcuch i zapas na instalacji gaśniczej Bananpolu
#   f9p_6a_ui — P6A piaskownica „stany”: klikane drzewo i tabela ośmiu kombinacji
#   f9p_9_ui  — P9  piaskownica „parametry”: suwaki, liczby na drzewie, siatka 10 000
#   f9p_14_ui — P14 piaskownica: drzewo ze wspólną przyczyną + rycina lcSF f9_wspolna
# Wymaga: stop_proto_common.R (f9p_*), R/lc_stat_figures.R, modules/proto_sc.js.

# ============================================================================
# P1 — SCENA „PROTOKÓŁ PO POŻARZE”
# ============================================================================

f9p1_card <- function(x, y, w, title, sub, cls = "f9p-paper", dim = FALSE) {
  paste0(sprintf('<g%s>', if (dim) ' opacity=".3"' else ""),
    sprintf('<rect class="%s" x="%g" y="%g" width="%g" height="62" rx="6"/>', cls, x, y, w),
    sprintf('<text x="%g" y="%g" font-size="16" font-weight="700" text-anchor="middle">%s</text>', x + w / 2, y + 26, title),
    sprintf('<text class="f9p-subtle" x="%g" y="%g" font-size="12.5" text-anchor="middle">%s</text>', x + w / 2, y + 46, sub), "</g>")
}
f9p1_css <- tags$style(HTML("
  .f9p1-top { fill: var(--upwr-accent-tint); stroke: var(--upwr-accent); stroke-width: 2; }
"))

f9p1_txt <- function(x, y, label, size = 13, cls = "f9p-bad", weight = 700, anchor = "middle")
  sprintf('<text class="%s" x="%g" y="%g" font-size="%g" font-weight="%g" text-anchor="%s">%s</text>', cls, x, y, size, weight, anchor, label)

# Scena: ogień po lewej, hala po prawej, między nimi ochrona z dwóch ogniw (wybrana
# 2026-12-14 z czterech wersji; drzewo z rozwidleniem sugerowało dwie rozłączne drogi).
f9p1_seg <- function(y, hole) if (hole)
  sprintf('<rect class="f9p1-wall is-hole" x="372" y="%g" width="26" height="124" rx="3"/>', y) else
  sprintf('<rect class="f9p1-wall" x="372" y="%g" width="26" height="124" rx="3"/>', y)
f9p1_svg <- function(step) {
  fire <- step != 4
  hole_a <- step %in% c(2, 4, 5); hole_b <- step %in% c(3, 4, 5)
  burn <- step %in% c(2, 3, 5)
  via <- function(y) sprintf('<path class="f9p-line-on" d="M200,161 C290,161 300,%g 372,%g H398 C470,%g 500,161 593,161"/><path class="f9p-line-on" d="M599,161 l-10,-6 M599,161 l-10,6"/>', y, y, y)
  aria <- c("Ogień zatrzymuje się na sprawnej ochronie, hala stoi.",
    "Protokół nr 1: dziura w czujce dymu, ogień dochodzi do hali.",
    "Protokół nr 2: dziura w zaworze instalacji, ogień dochodzi do hali.",
    "Obie bariery dziurawe, ale nie ma ognia: hala stoi.",
    "Ogień i dowolna dziura w ochronie wystarczą, żeby hala spłonęła.")[step]
  f9p_svg(800, 330, aria,
    f9p1_txt(385, 18, "Ochrona", 13, "f9p-subtle", 600),
    f9p1_seg(30, hole_a), f9p1_seg(168, hole_b),
    f9p1_txt(412, 60, "Czujka dymu", 14, "f9p-ink", 700, "start"),
    f9p1_txt(412, 78, if (hole_a) "milczy" else "sprawna", 12.5, if (hole_a) "f9p-bad" else "f9p-ok", 600, "start"),
    f9p1_txt(412, 262, "Zawór instalacji", 14, "f9p-ink", 700, "start"),
    f9p1_txt(412, 280, if (hole_b) "zamknięty" else "otwarty", 12.5, if (hole_b) "f9p-bad" else "f9p-ok", 600, "start"),
    f9p1_card(30, 130, 170, if (fire) "Zapłon" else "Brak zapłonu", if (fire) "przy ładowarce wózków" else "spokojna noc", if (fire) "f9p1-top" else "f9p-paper", dim = !fire),
    f9p1_card(600, 130, 180, if (burn) "Hala spłonęła" else "Hala stoi", c("ogień zatrzymany", "protokół nr 1", "protokół nr 2", "nie było czego zatrzymywać", "protokoły nr 1 i nr 2")[step], if (burn) "f9p1-top" else "f9p1-safe"),
    if (step == 1) '<path class="f9p-line-on" d="M200,161 H360"/><path class="f9p-line-on" d="M364,147 V175"/>',
    if (step %in% c(2, 5)) via(92), if (step %in% c(3, 5)) via(230),
    if (step == 5) paste0(f9p1_txt(285, 166, "albo"), f9p1_txt(115, 118, "ogień oraz dziura")))
}
f9p1_frames <- list(
  list(name = "Sprawna ochrona", text = "Między ogniem a halą stoi ochrona złożona z dwóch ogniw: czujki dymu i zaworu instalacji tryskaczowej. Zapłon przy ładowarce zdarza się, ale sprawna ochrona go zatrzymuje."),
  list(name = "Protokół nr 1", text = "Kierownik magazynu Bananpolu czyta protokół po pożarze cudzej hali. Tej nocy czujka dymu milczała, więc tryskacze nie dostały sygnału. Ogień przeszedł przez tę dziurę."),
  list(name = "Protokół nr 2", text = "Drugi protokół, rok wcześniej, inny magazyn. Czujka zadziałała, ale zawór został zamknięty po przeglądzie. Inna dziura, ten sam skutek."),
  list(name = "Bez ognia", text = "Dziurawa ochrona to jeszcze nie pożar. Dopóki nie ma zapłonu, przez dziury nic nie przechodzi: do spalonej hali potrzebne są ogień i dziura naraz."),
  list(name = "Razem", text = "Zapłon był w obu protokołach. Dziura za każdym razem była inna, i jedna wystarczyła.",
    read = "hala spłonęła ← zapłon oraz (czujka albo zawór)")
)

f9p1_wall_css <- tags$style(HTML("
  .f9p1-safe { fill: var(--upwr-sage-tint); stroke: var(--upwr-sage); stroke-width: 2; }
  .f9p1-wall { fill: var(--upwr-ink-soft); stroke: none; }
  .f9p1-wall.is-hole { fill: none; stroke: var(--upwr-accent); stroke-width: 1.6; stroke-dasharray: 5 4; }
"))
f9p_1_ui <- tagList(f9p1_css, f9p1_wall_css,
  f9p_frames_ui("P1", "scena", "Protokół po pożarze", f9p1_frames, f9p1_svg))

# Panel otwierający rozdział 1: sama kartka „Hala spłonęła” jako obraz statyczny,
# żeby wprowadzenie miało co pokazać. Ten sam kadr otwiera potem scenę.
f9p_1_open_ui <- figure_panel(label = "Sytuacja", title = "Protokół po pożarze, strona 1", width_mode = "wide",
  f9p_css, f9p1_css,
  f9p_svg(800, 90, "Protokół po pożarze: hala spłonęła.",
    f9p1_card(250, 14, 300, "Hala spłonęła", "protokół nr 1, godz. 03:40", "f9p1-top")),
  lc_caption("Na biurku kierownika magazynu Bananpolu leży protokół po pożarze cudzej hali. Co musiało się stać, żeby do tego doszło?"))

# ============================================================================
# P2 — CZTERY SKŁADNIKI ZDARZENIA SZCZYTOWEGO (przykład 9.1)
# ============================================================================

# Kadr 1 ma wszystkie składniki ukryte, kadry 2–5 odsłaniają po jednym z objaśnieniem, kadr 6 pokazuje naraz
# wszystkie cztery na przykładzie „Awarii chłodni” (uwaga prowadzącego 2026-12-14:
# najpierw pojęcia, sucho, przykład dopiero na końcu).
f9p2_parts <- list(
  list(key = "stan", label = "Stan", what = "Co się stało: niepożądany skutek, a nie nazwa usterki.",
    text = "Temperatura towaru przekracza próg"),
  list(key = "granice", label = "Granice systemu", what = "Gdzie: które elementy należą do analizy, a które leżą poza nią.",
    text = "Komora dojrzewalni nr 2 z zasilaniem i sterowaniem"),
  list(key = "kryterium", label = "Kryterium", what = "Po czym rozstrzygamy, że stan zaszedł: mierzalny próg.",
    text = "14.5 °C przez ponad 2 godziny według rejestratora"),
  list(key = "horyzont", label = "Horyzont", what = "Kiedy: okres i tryb pracy, dla których liczymy prawdopodobieństwo.",
    text = "Co najmniej raz w roku normalnej eksploatacji")
)
# Stan k (0–4): k pierwszych składników z objaśnieniem, reszta ukryta; k = 5: przykład.
f9p2_stage <- function(k) {
  example <- k > length(f9p2_parts)
  as.character(tags$div(class = "f9p2",
    if (example) tags$p(class = "f9p2-old", tags$s("„Awaria chłodni”")),
    tags$div(class = "f9p2-slots", lapply(seq_along(f9p2_parts), function(i) {
      part <- f9p2_parts[[i]]
      tags$div(class = paste0("f9p2-slot is-", part$key, if (i > k) " is-empty"),
        tags$span(class = "f9p2-label", part$label),
        if (example) tags$span(class = "f9p2-text", part$text)
        else if (i <= k) tags$span(class = "f9p2-what", part$what)
        else tags$span(class = "f9p2-text", "?"))
    }))))
}
f9p2_frames <- list(
  list(name = "Cztery składniki", text = "Zdarzenie szczytowe opisujemy czterema składnikami. Każdy odpowiada na inne pytanie i żadnego nie można pominąć."),
  list(name = "Stan", text = "Stan opisuje skutek, którego chcemy uniknąć. Nazwa usterki („awaria”, „problem”) nie wystarcza, bo każdy dopisze do niej inne zdarzenia."),
  list(name = "Granice systemu", text = "Granice mówią, które elementy wchodzą do analizy. Przyczyna spoza granic nie trafia do drzewa, więc granicę trzeba wskazać jawnie."),
  list(name = "Kryterium", text = "Kryterium rozstrzyga, czy stan zaszedł. Musi dać się sprawdzić tak samo przez każdego: próg, czas trwania, źródło odczytu."),
  list(name = "Horyzont", text = "Horyzont ustala okres i tryb pracy. Bez niego nie ma prawdopodobieństwa, bo to samo zdarzenie w roku i w pięciu latach ma inną szansę."),
  list(name = "Przykład", text = "Propozycja kierownika logistyki „Awaria chłodni” po uzupełnieniu wszystkich czterech składników.",
    read = "stan, granice, kryterium, horyzont")
)
f9p2_css <- tags$style(HTML("
  .f9p2 { margin: .4em 0 .6em; }
  .f9p2-old { font-size: 1.25em; font-weight: 600; margin: 0 0 .6em; color: var(--upwr-ink-soft); }
  /* Cztery gniazda: 4 w rzędzie, 2 × 2, gdy cztery po 11em się nie mieszczą, jedna kolumna w wąskim (auto-fit dawał 3 + 1). */
  .f9p2-slots { display: grid; grid-template-columns: repeat(4, minmax(0, 1fr)); gap: .6em; }
  @container lc-fig (max-width: 46em) { .f9p2-slots { grid-template-columns: repeat(2, minmax(0, 1fr)); } }
  @container lc-fig (max-width: 600px) { .f9p2-slots { grid-template-columns: minmax(0, 1fr); } }
  .f9p2-slot { border: 1.5px solid var(--f9p2-c); border-top-width: 5px; border-radius: 5px; padding: .5em .7em; background: var(--upwr-surface); min-height: 5.2em; }
  .f9p2-slot.is-empty { border-style: dashed; border-color: var(--upwr-rule); border-top-width: 1.5px; background: transparent; }
  .f9p2-label { display: block; font-family: var(--upwr-mono); font-size: .8em; text-transform: uppercase; letter-spacing: .05em; color: var(--f9p2-c); }
  .f9p2-slot.is-empty .f9p2-label, .f9p2-slot.is-empty .f9p2-text { color: var(--upwr-ink-subtle); }
  .f9p2-text { display: block; font-size: 1.08em; font-weight: 600; margin-top: .25em; }
  .f9p2-what { display: block; font-size: .95em; margin-top: .3em; line-height: 1.4; }
  .f9p2-slot.is-stan { --f9p2-c: var(--upwr-accent); }
  .f9p2-slot.is-granice { --f9p2-c: var(--upwr-cat-niebo); }
  .f9p2-slot.is-kryterium { --f9p2-c: var(--upwr-cat-bursztyn); }
  .f9p2-slot.is-horyzont { --f9p2-c: var(--upwr-cat-szalwia); }
"))
f9p_2_ui <- tagList(f9p2_css,
  f9p_frames_ui("P2", "pojęcie", "Cztery składniki zdarzenia szczytowego", f9p2_frames, function(i) f9p2_stage(i - 1)))

# ============================================================================
# P4B — SCENA „ŁAŃCUCH A ZAPAS”
# ============================================================================

f9p4_ui <- function(num, title, worlds, hint) {
  f9p_scene_ui(num, "scena", title, "lancuch", list(worlds = worlds),
    f9p_out("stage"), lc_caption(hint))
}
f9p_4b_ui <- f9p4_ui("P4B", "Te same usterki, dwie instalacje gaśnicze", hint = "Kliknij element, żeby go zepsuć albo naprawić. Cztery etykiety pod schematem to cztery układy usterek: bez usterek, zepsuty pierwszy element, zepsuty drugi, oba naraz; czerwone kończą się pożarem.", worlds = list(
  list(title = "Łańcuch: detekcja uruchamia tłumienie", type = "chain", start = "zapłon", end_ok = "ugaszony", end_bad = "pożar",
    parts = list(list(name = "Detekcja", ok = "wykrywa", bad = "milczy"), list(name = "Tłumienie", ok = "gasi", bad = "nie rusza")),
    ok = "Sygnał dociera, instalacja gasi ogień.", bad = "Łańcuch przerwany. Ogień wymyka się spod kontroli.", count = "Pożar"),
  list(title = "Dwie samodzielne instalacje", type = "par", start = "zapłon", end_ok = "ugaszony", end_bad = "pożar",
    parts = list(list(name = "Instalacja A", ok = "gasi", bad = "zawodzi"), list(name = "Instalacja B", ok = "gasi", bad = "zawodzi")),
    ok = "Co najmniej jedna instalacja gasi ogień.", bad = "Zawiodły obie. Ogień wymyka się spod kontroli.", count = "Pożar")
))

# ============================================================================
# P6A — DRZEWO BANANPOLU I TABELA STANÓW
# ============================================================================

f9p_6a_ui <- f9p_scene_ui("P6A", "piaskownica", "Zapal liście, sprawdź szczyt", "stany",
  list(tree = f9p_tree_bananpol),
  f9p_out("stage"), f9p_out("body"),
  tags$div(class = "f9p-nav", f9p_button("clear", "Zgaś wszystko"), f9p_button("reset", "Wyczyść tabelę")),
  lc_caption("Kliknij koło, żeby zdarzenie bazowe zaszło. Każda sprawdzona kombinacja zostaje w tabeli."))

# ============================================================================
# P9 — PARAMETRY MAŁEGO DRZEWA
# ============================================================================

f9p_9_ui <- f9p_scene_ui("P9", "piaskownica", "Parametry małego drzewa", "parametry",
  list(tree = f9p_tree_bananpol, base = list(i = f9p_pi, d = f9p_d, s = f9p_s)),
  lc_toolbar(
    f9p_slider("f9p9_i", "P(zapłonu)", 0, .03, f9p_pi, .001),
    f9p_slider("f9p9_d", "P(braku detekcji | I)", 0, .3, f9p_d, .01),
    f9p_slider("f9p9_s", "P(niepowodzenia tłumienia | I)", 0, .3, f9p_s, .01),
    f9p_button("base", "Stan bazowy")),
  f9p_out("stage"), f9p_out("body"),
  lc_caption("Siatka ma zawsze 10 000 kratek: jedna kratka to jeden magazyno-rok. Kratki z zapłonem są w kolorze kurkumy, z nieopanowanym pożarem w kolorze akcentu."))

# ============================================================================
# P14 — WSPÓLNA PRZYCZYNA (przykład 9.7)
# ============================================================================

f9p14_top <- function(...) f9p_gate("TOP", c("Nieopanowany pożar", "magazynu w roku"), "and", f9p_leaf("I", "Zapłon"), ...)
f9p14_c <- f9p_leaf("C", c("Wspólna", "przyczyna"))
f9p14_d0 <- f9p_leaf("D0", c("Detekcja", "lokalnie"), sym = "D₀")
f9p14_s0 <- f9p_leaf("S0", c("Tłumienie", "lokalnie"), sym = "S₀")
f9p14_trees <- list(
  chain = f9p14_top(f9p_gate("M", c("Zabezpieczenia", "zawiodły"), "or", f9p14_c, f9p14_d0, f9p14_s0)),
  par = f9p14_top(f9p_gate("M", c("Zabezpieczenia", "zawiodły"), "or", f9p14_c,
    f9p_gate("G", c("Obie bariery", "lokalnie"), "and", f9p14_d0, f9p14_s0))))
f9p14_p <- c(I = "0.005", C = "q", D0 = "0.05", S0 = "0.08")
# Liczby przykładu 9.7 przy q = 0.01.
f9p14_q <- 0.01
f9p14_chain <- f9p_pi * (f9p14_q + (1 - f9p14_q) * f9p_or)                  # 0.000674
f9p14_par <- f9p_pi * (f9p14_q + (1 - f9p14_q) * risk_gate_and(c(f9p_d, f9p_s)))  # 0.0000698

f9p_14_ui <- f9p_tree_ui("P14", "piaskownica", "Wspólna przyczyna jako most", nav = "seg", seg_label = "Architektura",
  trees = f9p14_trees, list(
    f9p_frame("Łańcuch", "Wspólna przyczyna C dostaje własny liść. Zapalona droga {I, C} nie przechodzi przez żadne urządzenie: nie usunie jej lepsza czujka ani lepszy zawór.",
      f9p_view(tree = "chain", lit = c("I", "C"), p = f9p14_p),
      read = sprintf("przekroje: {I, C};  {I, D₀};  {I, S₀}.  Przy q = 0.01: %.6f zamiast 0.00063 (+%.0f%%)", f9p14_chain, 100 * (f9p14_chain / f9p_top - 1))),
    f9p_frame("Dwie samodzielne bariery", "Przy redundancji droga przez urządzenia wymaga trzech liści, a droga przez C nadal dwóch. Wspólna przyczyna skraca najkrótszą drogę do szczytu.",
      f9p_view(tree = "par", lit = c("I", "C"), p = f9p14_p),
      read = sprintf("przekroje: {I, C};  {I, D₀, S₀}.  Przy q = 0.01: %.7f zamiast 0.00002 (×%.2f)", f9p14_par, f9p14_par / (f9p_pi * f9p_d * f9p_s)))),
  after = lc_sf_figure("f9_wspolna",
    control = list(lc_sf_slider("f9p14_q", "q = P(C | I)", 0, .2, f9p14_q, .005)),
    toolbar = lc_readouts(f9p_read("chain", "Łańcuch z C", upwr_secondary), f9p_read("par", "Dwie bariery z C", unname(upwr_cat["niebo"])),
      f9p_read("floor", "Sam przekrój {I, C}", upwr_accent)),
    ratio = "2.2/1", max_height = "360px", legend = TRUE,
    config = list(pi = f9p_pi, d = f9p_d, s = f9p_s),
    after = lc_caption("Stałe parametry: P(I) = 0.005, P(D₀ | I) = 0.05, P(S₀ | I) = 0.08. Przerywane linie to wyniki bez wspólnej przyczyny. Żadna poprawa urządzeń nie sprowadzi wyniku poniżej samego przekroju {I, C}, czyli P(I) · q.")))

# ============================================================================
# P14A — WSPÓLNA PRZYCZYNA: KRATKI POŻARÓW (prototyp; kadry, schemat + siatka)
# ============================================================================
# Każdy kadr: schemat blokowy zabezpieczeń (jak w wykładzie 08) i siatka 10 × 7,
# w której jedna kratka to jeden nieopanowany pożar na 100 000 magazyno-lat.
# Kolor kratki mówi, którędy przyszedł pożar: przez urządzenia czy przez C.

f9p14a_case <- function(arch, q, d0 = f9p_d, s0 = f9p_s) {
  loc <- if (arch == "chain") risk_gate_or(c(d0, s0)) else d0 * s0
  dev <- f9p_pi * (1 - q) * loc; cc <- f9p_pi * q
  list(dev = dev, c = cc, top = dev + cc, n_dev = round(1e5 * dev), n_c = round(1e5 * cc))
}

f9p14a_svg <- function(arch, q, d0 = f9p_d, s0 = f9p_s, verdict, tone, labels = c("Detekcja", "Tłumienie")) {
  k <- f9p14a_case(arch, q, d0, s0)
  blk <- function(x, y, w, lab, pfail, cls = "f9p14a-blk") paste0(
    sprintf('<rect class="%s" x="%g" y="%g" width="%g" height="46" rx="5"/>', cls, x, y, w),
    sprintf('<text x="%g" y="%g" font-size="15" font-weight="600" text-anchor="middle">%s</text>', x + w / 2, y + 20, lab),
    sprintf('<text class="f9p-mono" x="%g" y="%g" font-size="12.5" text-anchor="middle">zawodzi: %s</text>', x + w / 2, y + 38, pfail))
  wire <- function(...) sprintf('<path class="f9p14a-wire" d="%s"/>', paste(...))
  fmt <- function(v) if (v == 0) "0" else format(v, scientific = FALSE)
  has_c <- q > 0
  x0 <- if (has_c) 148 else 20
  sch <- character()
  cy <- 118
  sch <- c(sch, sprintf('<circle class="f9p14a-dot" cx="10" cy="%g" r="6"/>', cy))
  if (has_c) {
    sch <- c(sch, wire(sprintf("M16,%g H24", cy)), blk(24, cy - 23, 112, "Zasilanie", fmt(q), "f9p14a-blk is-c"),
      wire(sprintf("M136,%g H%g", cy, x0)))
  } else sch <- c(sch, wire(sprintf("M16,%g H%g", cy, x0)))
  if (arch == "chain") {
    w <- 114
    sch <- c(sch, blk(x0, cy - 23, w, labels[1], fmt(d0)), wire(sprintf("M%g,%g H%g", x0 + w, cy, x0 + w + 12)),
      blk(x0 + w + 12, cy - 23, w, labels[2], fmt(s0)))
    xe <- x0 + 2 * w + 12
  } else {
    w <- 120; xa <- x0 + 14
    sch <- c(sch, wire(sprintf("M%g,%g V%g H%g M%g,%g V%g H%g", x0, cy, cy - 42, xa, x0, cy, cy + 42, xa)),
      blk(xa, cy - 65, w, labels[1], fmt(d0)), blk(xa, cy + 19, w, labels[2], fmt(s0)),
      wire(sprintf("M%g,%g H%g V%g M%g,%g H%g V%g", xa + w, cy - 42, xa + w + 14, cy, xa + w, cy + 42, xa + w + 14, cy)))
    xe <- xa + w + 14
  }
  sch <- c(sch, wire(sprintf("M%g,%g H%g", xe, cy, xe + 10)), sprintf('<circle class="f9p14a-dot" cx="%g" cy="%g" r="6"/>', xe + 16, cy))
  # Siatka 10 × 7: najpierw kratki C (akcent), potem przez urządzenia (kurkuma).
  gx <- 490; gy <- 44; cs <- 22; n <- 70
  i <- seq_len(n) - 1L
  cls <- ifelse(i < k$n_c, "f9p14a-cell is-c", ifelse(i < k$n_c + k$n_dev, "f9p14a-cell is-dev", "f9p14a-cell"))
  grid <- paste(sprintf('<rect class="%s" x="%g" y="%g" width="%g" height="%g" rx="2"/>', cls,
    gx + (i %% 10) * cs, gy + (i %/% 10) * cs, cs - 3, cs - 3), collapse = "")
  head <- sprintf('<text x="%g" y="20" font-size="14" font-weight="600" text-anchor="middle">Pożary na 100 000 magazyno-lat</text>', gx + 5 * cs)
  big <- sprintf('<text class="f9p-mono" x="%g" y="%g" font-size="30" font-weight="700" text-anchor="end">%d</text>', gx - 14, gy + 40, k$n_c + k$n_dev)
  leg <- paste0(
    sprintf('<rect class="f9p14a-cell is-dev" x="%g" y="%g" width="14" height="14" rx="2"/><text class="f9p-mono" x="%g" y="%g" font-size="12.5">zawiodły urządzenia: %d</text>', gx, gy + 7 * cs + 10, gx + 20, gy + 7 * cs + 22, k$n_dev),
    sprintf('<rect class="f9p14a-cell is-c" x="%g" y="%g" width="14" height="14" rx="2"/><text class="f9p-mono" x="%g" y="%g" font-size="12.5">zawiodło zasilanie: %d</text>', gx, gy + 7 * cs + 32, gx + 20, gy + 7 * cs + 44, k$n_c))
  tag <- sprintf('<g class="f9p14a-tag is-%s"><rect x="0" y="232" width="420" height="34" rx="6"/><text x="210" y="255" font-size="15" font-weight="700" text-anchor="middle">%s</text></g>', tone, verdict)
  f9p_svg(712, 268, sprintf("Schemat zabezpieczeń i siatka pożarów: %d na 100 000 magazyno-lat, z tego %d przez zasilanie. %s", k$n_c + k$n_dev, k$n_c, verdict),
    sch, head, big, grid, leg, tag)
}

f9p14a_css <- tags$style(HTML("
  .f9p14a-blk { fill: var(--upwr-surface); stroke: var(--upwr-ink); stroke-width: 1.6; }
  .f9p14a-blk.is-c { fill: var(--upwr-accent-tint); stroke: var(--upwr-accent); stroke-width: 2.2; }
  .f9p14a-wire { fill: none; stroke: var(--upwr-ink); stroke-width: 1.6; }
  .f9p14a-dot { fill: var(--upwr-ink); }
  .f9p14a-cell { fill: none; stroke: var(--upwr-rule); stroke-width: 1; }
  .f9p14a-cell.is-dev { fill: var(--upwr-cat-kurkuma); stroke: none; }
  .f9p14a-cell.is-c { fill: var(--upwr-accent); stroke: none; }
  .f9p14a-tag rect { fill: var(--upwr-surface-sunken); }
  .f9p14a-tag.is-good rect { fill: var(--upwr-sage-tint); } .f9p14a-tag.is-good text { fill: var(--upwr-sage) !important; }
  .f9p14a-tag.is-bad rect { fill: var(--upwr-accent-tint); } .f9p14a-tag.is-bad text { fill: var(--upwr-accent) !important; }
"))

f9p14a_q <- 0.01
f9p14a_specs <- list(
  list(name = "Punkt wyjścia", arch = "chain", q = 0, tone = "neutral", verdict = "Punkt wyjścia: 63 pożary",
    text = "Drzewo Bananpolu jako schemat blokowy: pożar zostaje opanowany, gdy zadziała i detekcja, i tłumienie. Każda kratka to jeden nieopanowany pożar na 100 000 magazyno-lat.",
    read = "100 000 · 0.005 · 0.126 = 63"),
  list(name = "Redundancja", arch = "par", q = 0, tone = "good", verdict = "Dobrze: z 63 pożarów zostają 2", labels = c("Bariera 1", "Bariera 2"),
    text = "Wyobraźmy sobie dwie bariery, z których każda sama zatrzymuje pożar, z tymi samymi szansami zawodu. Pożar przechodzi tylko wtedy, gdy zawiodą obie. Z 63 kratek zostają 2.",
    read = "100 000 · 0.005 · 0.05 · 0.08 = 2"),
  list(name = "Wspólne zasilanie", arch = "par", q = f9p14a_q, tone = "bad", verdict = "Źle: 7 zamiast obiecanych 2", labels = c("Bariera 1", "Bariera 2"),
    text = "Obie bariery biorą prąd z jednej rozdzielnicy. Gdy ona zawiedzie (q = 0.01), nie działa żadna. Dochodzi 5 czerwonych kratek, czyli więcej, niż zostawiła cała redundancja.",
    read = "przez urządzenia: 2; przez zasilanie: 100 000 · 0.005 · 0.01 = 5; razem 7"),
  list(name = "Łańcuch z zasilaniem", arch = "chain", q = f9p14a_q, tone = "neutral", verdict = "Prawie bez zmian: 67 zamiast 63",
    text = "To samo zasilanie w łańcuchu Bananpolu dokłada te same 5 kratek, ale ginie w tłumie: urządzenia i tak zawodzą często. Wspólna przyczyna boli tam, gdzie zainwestowano w redundancję.",
    read = "przez urządzenia: 62; przez zasilanie: 5; razem 67 (+7%)"),
  list(name = "Podłoga", arch = "par", q = f9p14a_q, d0 = 0, s0 = 0, tone = "bad", verdict = "Podłoga: nie mniej niż 5 pożarów", labels = c("Bariera 1", "Bariera 2"),
    text = "Nawet niezawodne bariery nie usuną czerwonych kratek, bo ten pożar nie przechodzi przez żadną z nich. Poniżej P(I) · q nie da się zejść bez poprawy samego zasilania. To ten sam sufit co w wykładzie 08.",
    read = "P(I) · q = 0.005 · 0.01 = 0.00005, czyli 5 na 100 000")
)

f9p_14a_ui <- tagList(f9p14a_css, f9p_frames_ui("P14A", "scena", "Wspólna przyczyna: kratki pożarów",
  lapply(f9p14a_specs, function(f) list(name = f$name, text = f$text, read = f$read)),
  svg = function(i) {
    f <- f9p14a_specs[[i]]
    f9p14a_svg(f$arch, f$q, if (is.null(f$d0)) f9p_d else f$d0, if (is.null(f$s0)) f9p_s else f$s0,
      f$verdict, f$tone, if (is.null(f$labels)) c("Detekcja", "Tłumienie") else f$labels)
  }))

# ============================================================================
# P14B — WSPÓLNA PRZYCZYNA: ILE ZOSTAJE Z ZYSKU REDUNDANCJI (prototyp; suwak q)
# ============================================================================

f9p_14b_ui <- f9p_panel("P14B", "piaskownica", "Ile zostaje z zysku redundancji?",
  lc_sf_figure("f9_zysk",
    control = list(lc_sf_slider("f9p14b_q", "q = P(C | I)", 0, .1, 0.01, .0025)),
    toolbar = lc_readouts(f9p_read("chain", "Łańcuch: pożary na 100 000", upwr_secondary),
      f9p_read("par", "Dwie bariery: pożary na 100 000", unname(upwr_cat["niebo"])),
      f9p_read("gain", "Redundancja daje", upwr_accent)),
    ratio = "2.2/1", max_height = "340px",
    config = list(pi = f9p_pi, d = f9p_d, s = f9p_s),
    after = lc_caption("Oba układy mają to samo wspólne zasilanie (q). Przerywana linia to zysk obiecany przez redundancję bez wspólnej przyczyny: 63 / 2 = 31.5 razy mniej pożarów. Stałe parametry: P(I) = 0.005, P(D₀ | I) = 0.05, P(S₀ | I) = 0.08.")))

# Style scen tej grupy (dołączane raz, przy pierwszym panelu grupy).
f9p_sc_css <- tags$style(HTML("
  .f9p4-part { cursor: pointer; }
  .f9p4-part rect { fill: var(--upwr-sage-tint); stroke: var(--upwr-sage); stroke-width: 2; }
  .f9p4-part.is-bad rect { fill: var(--upwr-accent-tint); stroke: var(--upwr-accent); stroke-dasharray: 6 4; }
  .f9p4-part:hover rect { stroke-width: 3.2; }
  .f9p4-part .f9p4-state { fill: var(--upwr-sage) !important; font-weight: 600; }
  .f9p4-part.is-bad .f9p4-state { fill: var(--upwr-accent) !important; }
  .f9p4-wire { stroke: var(--upwr-ink-subtle); stroke-width: 2; stroke-dasharray: 4 5; fill: none; opacity: .6; }
  .f9p4-wire.is-live { stroke: var(--upwr-sage); stroke-width: 3.4; stroke-dasharray: none; opacity: 1; }
  .f9p4-start { fill: var(--upwr-sage); }
  .f9p4-end { fill: var(--upwr-sage); }
  .f9p4-end.is-bad { fill: var(--upwr-accent); }
  .f9p4-verdict { font-weight: 600; color: var(--upwr-sage); margin: .1em 0 .5em; min-height: 2.6em; }
  .f9p4-verdict.is-bad { color: var(--upwr-accent); }
  .f9p4-chips { display: flex; flex-wrap: wrap; gap: .35em; }
  .f9p4-chip { font-family: var(--upwr-mono); font-size: .82em; padding: .15em .55em; border-radius: 3px;
    border: 1.5px solid transparent; background: var(--upwr-sage-tint); color: var(--upwr-ink); }
  .f9p4-chip.is-bad { background: var(--upwr-accent-tint); }
  .f9p4-chip.is-now { border-color: var(--upwr-ink); font-weight: 700; }
  .f9p-cell.f9p6-side { flex: 0 1 13em; max-width: 14em; }
  .f9p6-tbl { width: 100%; }
  .f9p6-tbl td, .f9p6-tbl th { text-align: center; padding: .25em .6em; }
  .f9p6-tbl tr.is-hit td { background: var(--upwr-accent-tint); }
  .f9p6-tbl tr.is-hit .f9p6-top { color: var(--upwr-accent); font-weight: 700; }
  .f9p6-tbl tr.is-now td { box-shadow: inset 0 2px 0 var(--upwr-ink), inset 0 -2px 0 var(--upwr-ink); }
  .f9p-grid-bg { fill: var(--upwr-surface-sunken); stroke: var(--upwr-rule); stroke-width: 1; }
  .f9p-grid-line { stroke: var(--upwr-rule); stroke-width: .6; fill: none; }
  .f9p-grid-init { fill: var(--upwr-cat-kurkuma); }
  .f9p-grid-top { fill: var(--upwr-accent); }
"))
f9p_4b_ui <- tagList(f9p_sc_css, f9p_4b_ui)
