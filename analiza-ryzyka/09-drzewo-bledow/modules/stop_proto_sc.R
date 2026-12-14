# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa „sc”: sceny i piaskownice ------------
#
#   f9p_1_ui  — P1  scena (kadry SVG z R): protokół po pożarze czytany od końca
#   f9p_2_ui  — P2  pojęcie (kadry HTML z R): cztery składniki zdarzenia szczytowego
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
f9p1_link <- function(d, label = NULL, lx = 0, ly = 0, dim = FALSE) paste0(
  sprintf('<path class="f9p-line" d="%s"%s/>', d, if (dim) ' opacity=".3"' else ""),
  if (!is.null(label)) sprintf('<text class="f9p-bad" x="%g" y="%g" font-size="13" font-weight="700" text-anchor="middle">%s</text>', lx, ly, label) else "")

f9p1_svg <- function(step) {
  second <- step == 4
  top <- f9p1_card(250, 14, 300, "Hala spłonęła", if (second) "protokół nr 2 · rok wcześniej, inny magazyn" else if (step == 5) "protokoły nr 1 i nr 2" else "protokół nr 1 · godz. 03:40", "f9p1-top")
  mid <- paste0(
    f9p1_link("M400,76 V108 M210,108 H590 M210,108 V140 M590,108 V140", if (step == 5) "potrzebne oba naraz", 482, 100),
    f9p1_card(90, 140, 240, "Był ogień", "zapłon przy ładowarce wózków"),
    f9p1_card(470, 140, 240, "Nikt go nie zatrzymał", "ogień rozwijał się bez reakcji"))
  a <- function(dim = FALSE) paste0(f9p1_link("M590,202 V234 M470,234 V266 M470,234 H590", dim = dim),
    f9p1_card(365, 266, 210, "Czujka dymu milczała", "tryskacze nie dostały sygnału", dim = dim))
  b <- paste0(f9p1_link("M590,202 V234 M710,234 V266 M590,234 H710"),
    f9p1_card(605, 266, 190, "Zawór był zamknięty", "po przeglądzie instalacji"))
  aria <- c("Protokół po pożarze: hala spłonęła.",
    "Hala spłonęła, bo był ogień i nikt go nie zatrzymał.",
    "Nikt nie zatrzymał ognia, bo czujka dymu milczała.",
    "Drugi protokół: ten sam skutek, ale zawiódł zamknięty zawór.",
    "Dwa protokoły razem: zapłon w obu, czujka albo zawór.")[step]
  f9p_svg(800, 340, aria, top, if (step >= 2) mid,
    if (step == 3) a(), if (step == 4) paste0(a(dim = TRUE), b),
    if (step == 5) paste0(a(), b, '<text class="f9p-bad" x="664" y="226" font-size="13" font-weight="700" text-anchor="middle">wystarczyło jedno</text>'))
}

f9p1_frames <- list(
  list(name = "Skutek", text = "Kierownik magazynu Bananpolu czyta protokół po pożarze hali innej firmy z branży. Protokół zaczyna się od końca: hala spłonęła. Pytanie nie brzmi „co się zapaliło”, tylko „co musiało się stać, żeby do tego doszło”."),
  list(name = "Krok wstecz", text = "Był ogień i nikt go nie zatrzymał. Sam zapłon to jeszcze nie spalona hala: potrzebne było jedno i drugie."),
  list(name = "Jeszcze krok", text = "Dlaczego nikt nie zatrzymał ognia? Czujka dymu nie wysłała sygnału, więc tryskacze nie ruszyły."),
  list(name = "Inna noc", text = "Drugi protokół z tej samej teczki: rok wcześniej, inny magazyn. Czujka zadziałała, ale zawór instalacji został zamknięty po przeglądzie. Skutek ten sam."),
  list(name = "Dwa protokoły", text = "Zapłon był w obu protokołach. Bariera za każdym razem zawiodła inna, i jedna wystarczyła.",
    read = "hala spłonęła ← zapłon oraz (czujka albo zawór)")
)
f9p1_css <- tags$style(HTML("
  .f9p1-top { fill: var(--upwr-accent-tint); stroke: var(--upwr-accent); stroke-width: 2; }
"))
f9p_1_ui <- tagList(f9p1_css,
  f9p_frames_ui("P1", "scena", "Protokół po pożarze", f9p1_frames, f9p1_svg))

# ----------------------------------------------------------------------------
# P1A–P1D — ALTERNATYWY SCENY P1 (2026-12-14, do wyboru przez prowadzącego)
# ----------------------------------------------------------------------------
# Uwaga do P1: rozwidlenie pod „Hala spłonęła” czyta się jak dwie rozłączne drogi,
# a oznacza „potrzebne oba”. Cztery wersje tej samej historii:
#   P1A dwa tory zdarzeń, P1B bariery w poprzek, P1C drzewo z klamrą i podświetleniem,
#   P1D dwie kartki obok siebie. Po decyzji zostaje jedna, reszta do usunięcia.

f9p1_hit_card <- function(x, y, w, title, sub, hit = FALSE, dim = FALSE)
  f9p1_card(x, y, w, title, sub, if (hit) "f9p1-top" else "f9p-paper", dim)
f9p1_txt <- function(x, y, label, size = 13, cls = "f9p-bad", weight = 700, anchor = "middle")
  sprintf('<text class="%s" x="%g" y="%g" font-size="%g" font-weight="%g" text-anchor="%s">%s</text>', cls, x, y, size, weight, anchor, label)
# Strzałka pozioma od x1 do x2 na wysokości y.
f9p1_arrow <- function(x1, x2, y, cls = "f9p-line") paste0(
  sprintf('<path class="%s" d="M%g,%g H%g"/>', cls, x1, y, x2 - 7),
  sprintf('<path class="%s" d="M%g,%g l-9,-5 M%g,%g l-9,5"/>', cls, x2 - 1, y, x2 - 1, y))

# --- P1A: dwa tory zdarzeń -------------------------------------------------------
f9p1a_row <- function(y, nr, mid_title, mid_sub, only_end = FALSE, hit = FALSE, sub_end = NULL) paste0(
  f9p1_txt(20, y + 36, paste0("Protokół nr ", nr), 13, "f9p-subtle", 600, "start"),
  if (!only_end) paste0(
    f9p1_hit_card(130, y, 170, "Zapłon", "przy ładowarce wózków", hit),
    f9p1_arrow(300, 340, y + 31),
    f9p1_hit_card(340, y, 220, mid_title, mid_sub),
    f9p1_arrow(560, 600, y + 31)),
  f9p1_card(600, y, 180, "Hala spłonęła", if (is.null(sub_end)) "skutek" else sub_end, if (hit || only_end) "f9p1-top" else "f9p-paper"))
f9p1a_svg <- function(step) {
  r1 <- function(...) f9p1a_row(40, 1, "Czujka dymu milczała", "tryskacze bez sygnału", ...)
  r2 <- function(...) f9p1a_row(160, 2, "Zawór był zamknięty", "po przeglądzie instalacji", ...)
  merged <- paste0(
    f9p1_card(40, 100, 170, "Zapłon", "przy ładowarce wózków", "f9p1-top"),
    '<path class="f9p-line" d="M210,131 H260 M260,71 V191 M260,71 H300 M260,191 H300"/>',
    f9p1_card(300, 40, 220, "Czujka dymu milczała", "protokół nr 1"),
    f9p1_card(300, 160, 220, "Zawór był zamknięty", "protokół nr 2"),
    '<path class="f9p-line" d="M520,71 H560 M520,191 H560 M560,71 V191"/>',
    f9p1_arrow(560, 610, 131),
    f9p1_card(610, 100, 170, "Hala spłonęła", "oba protokoły", "f9p1-top"),
    f9p1_txt(235, 122, "oraz"), f9p1_txt(410, 136, "albo"))
  aria <- c("Protokół nr 1 kończy się spaloną halą.",
    "Tor protokołu nr 1: zapłon, czujka milczała, hala spłonęła.",
    "Dwa tory: w drugim protokole zamiast czujki zawiódł zamknięty zawór.",
    "W obu torach ten sam początek i ten sam koniec.",
    "Tory złożone: zapłon oraz czujka albo zawór prowadzą do spalonej hali.")[step]
  f9p_svg(800, 270, aria,
    if (step == 1) r1(only_end = TRUE),
    if (step == 2) r1(),
    if (step == 3) paste0(r1(), r2()),
    if (step == 4) paste0(r1(hit = TRUE), r2(hit = TRUE)),
    if (step == 5) merged)
}
f9p1a_frames <- list(
  list(name = "Skutek", text = "Kierownik magazynu Bananpolu czyta protokół po pożarze hali innej firmy z branży. Protokół zaczyna się od końca: hala spłonęła. Co musiało się stać, żeby do tego doszło?"),
  list(name = "Wstecz po torze", text = "Czytamy wstecz. Ognia nikt nie zatrzymał, bo czujka dymu milczała. Ogień wziął się z zapłonu przy ładowarce. Wszystko, co leży na tej linii, było konieczne: usuń dowolne ogniwo, a hala stoi."),
  list(name = "Inna noc", text = "Drugi protokół z tej samej teczki: rok wcześniej, inny magazyn. Czujka zadziałała, ale zawór instalacji został zamknięty po przeglądzie. To osobny tor do tego samego skutku."),
  list(name = "Co wspólne", text = "Początek i koniec obu torów są takie same. Różni je tylko środek: raz czujka, raz zawór."),
  list(name = "Jeden rysunek", text = "Składamy tory w jeden rysunek. To, co wspólne, zlewa się w jedno pudełko; to, co różne, zostaje rozdzielone. Na jednej linii leży „oraz”, na liniach obok siebie „albo”.",
    read = "hala spłonęła ← zapłon oraz (czujka albo zawór)")
)

# --- P1B: bariery w poprzek ------------------------------------------------------
f9p1b_seg <- function(y, hole) if (hole)
  sprintf('<rect class="f9p1-wall is-hole" x="372" y="%g" width="26" height="124" rx="3"/>', y) else
  sprintf('<rect class="f9p1-wall" x="372" y="%g" width="26" height="124" rx="3"/>', y)
f9p1b_svg <- function(step) {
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
    f9p1b_seg(30, hole_a), f9p1b_seg(168, hole_b),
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
f9p1b_frames <- list(
  list(name = "Sprawna ochrona", text = "Między ogniem a halą stoi ochrona złożona z dwóch ogniw: czujki dymu i zaworu instalacji tryskaczowej. Zapłon przy ładowarce zdarza się, ale sprawna ochrona go zatrzymuje."),
  list(name = "Protokół nr 1", text = "Kierownik magazynu Bananpolu czyta protokół po pożarze cudzej hali. Tej nocy czujka dymu milczała, więc tryskacze nie dostały sygnału. Ogień przeszedł przez tę dziurę."),
  list(name = "Protokół nr 2", text = "Drugi protokół, rok wcześniej, inny magazyn. Czujka zadziałała, ale zawór został zamknięty po przeglądzie. Inna dziura, ten sam skutek."),
  list(name = "Bez ognia", text = "Dziurawa ochrona to jeszcze nie pożar. Dopóki nie ma zapłonu, przez dziury nic nie przechodzi: do spalonej hali potrzebne są ogień i dziura naraz."),
  list(name = "Razem", text = "Zapłon był w obu protokołach. Dziura za każdym razem była inna, i jedna wystarczyła.",
    read = "hala spłonęła ← zapłon oraz (czujka albo zawór)")
)

# --- P1C: drzewo z klamrą i podświetleniem protokołów ------------------------------
f9p1c_svg <- function(step) {
  p1 <- step == 3; p2 <- step == 4; both <- step == 5
  on <- p1 || p2
  top <- f9p1_card(250, 14, 300, "Hala spłonęła", c("protokół nr 1 · godz. 03:40", "protokół nr 1 · godz. 03:40", "protokół nr 1", "protokół nr 2 · rok wcześniej, inny magazyn", "protokoły nr 1 i nr 2")[step], "f9p1-top")
  mid <- paste0(
    sprintf('<path class="%s" d="M400,76 V104"/>', if (on) "f9p-line-on" else "f9p-line"),
    '<rect class="f9p1-brace" x="70" y="104" width="660" height="98" rx="12"/>',
    f9p1_hit_card(90, 122, 240, "Był ogień", "zapłon przy ładowarce wózków", on),
    f9p1_txt(400, 163, "+", 30),
    f9p1_hit_card(470, 122, 240, "Nikt go nie zatrzymał", "ogień rozwijał się bez reakcji", on),
    f9p1_txt(412, 96, "potrzebne oba naraz", 13, "f9p-bad", 700, "start") )
  leaf_a <- function(hit, dim) paste0(
    sprintf('<path class="%s" d="M590,202 V234 H455 V266"%s/>', if (hit) "f9p-line-on" else "f9p-line", if (dim) ' opacity=".3"' else ""),
    f9p1_hit_card(350, 266, 210, "Czujka dymu milczała", "protokół nr 1", hit, dim))
  leaf_b <- function(hit, dim) paste0(
    sprintf('<path class="%s" d="M590,202 V234 H705 V266"%s/>', if (hit) "f9p-line-on" else "f9p-line", if (dim) ' opacity=".3"' else ""),
    f9p1_hit_card(612, 266, 186, "Zawór był zamknięty", "protokół nr 2", hit, dim))
  aria <- c("Protokół po pożarze: hala spłonęła.",
    "Hala spłonęła, bo był ogień i nikt go nie zatrzymał; oba warunki spięte klamrą.",
    "Protokół nr 1: ogień i milcząca czujka.",
    "Protokół nr 2: ogień i zamknięty zawór.",
    "Dwa protokoły razem: ogień w obu, czujka albo zawór.")[step]
  f9p_svg(800, 340, aria, top, if (step >= 2) mid,
    if (p1) leaf_a(TRUE, FALSE),
    if (p2) paste0(leaf_a(FALSE, TRUE), leaf_b(TRUE, FALSE)),
    if (both) paste0(leaf_a(FALSE, FALSE), leaf_b(FALSE, FALSE), f9p1_txt(586, 302, "albo"), f9p1_txt(600, 226, "wystarczyło jedno", 13, "f9p-bad", 700, "start")))
}
f9p1c_frames <- list(
  list(name = "Skutek", text = "Kierownik magazynu Bananpolu czyta protokół po pożarze hali innej firmy z branży. Protokół zaczyna się od końca: hala spłonęła. Co musiało się stać, żeby do tego doszło?"),
  list(name = "Krok wstecz", text = "Był ogień i nikt go nie zatrzymał. Sam zapłon to jeszcze nie spalona hala, więc oba warunki spina jedna klamra: potrzebne było jedno i drugie."),
  list(name = "Protokół nr 1", text = "Dlaczego nikt nie zatrzymał ognia? Czujka dymu nie wysłała sygnału, więc tryskacze nie ruszyły. Zapalone pudełka to cała historia tej nocy."),
  list(name = "Protokół nr 2", text = "Rok wcześniej, inny magazyn. Czujka zadziałała, ale zawór instalacji został zamknięty po przeglądzie. Ogień świeci znowu, zmienił się tylko powód braku reakcji."),
  list(name = "Dwa protokoły", text = "Klamra świeciła w obu protokołach w całości. Pod nią za każdym razem świeciło inne pudełko, i jedno wystarczyło.",
    read = "hala spłonęła ← zapłon oraz (czujka albo zawór)")
)

# --- P1D: dwie kartki obok siebie -------------------------------------------------
f9p1d_rows <- list(
  list("Zapłon przy ładowarce wózków", "tak", "tak", bad = c(TRUE, TRUE)),
  list("Czujka dymu wysłała sygnał", "nie", "tak", bad = c(TRUE, FALSE)),
  list("Zawór instalacji był otwarty", "tak", "nie", bad = c(FALSE, TRUE)),
  list("Hala spłonęła", "tak", "tak", bad = c(TRUE, TRUE)))
f9p1d_svg <- function(step) {
  hl <- if (step == 3) c(1, 4) else if (step == 4) c(2, 3) else integer(0)
  cols <- if (step == 1) 1 else 1:2
  row <- function(i) {
    r <- f9p1d_rows[[i]]; y <- 30 + i * 40
    paste0(
      if (i %in% hl) sprintf('<rect class="f9p1-rowhit" x="30" y="%g" width="740" height="36" rx="5"/>', y - 24),
      f9p1_txt(46, y, r[[1]], 15, "f9p-ink", if (i == 4) 700 else 500, "start"),
      paste(vapply(cols, function(k) f9p1_txt(c(500, 670)[k], y, r[[k + 1]], 15, if (r$bad[k]) "f9p-bad" else "f9p-ok", 700), ""), collapse = ""),
      sprintf('<path class="f9p-line" d="M30,%g H770" opacity=".35"/>', y + 13))
  }
  chips <- paste0(
    f9p1_card(40, 226, 190, "Zapłon", "w obu protokołach", "f9p1-top"),
    f9p1_txt(262, 262, "oraz", 14),
    '<rect class="f9p1-brace" x="296" y="214" width="474" height="86" rx="12"/>',
    f9p1_card(310, 226, 200, "Czujka milczała", "protokół nr 1"),
    f9p1_txt(533, 262, "albo", 14),
    f9p1_card(556, 226, 200, "Zawór zamknięty", "protokół nr 2"))
  aria <- c("Protokół nr 1 jako lista faktów.",
    "Dwa protokoły obok siebie jako listy faktów.",
    "Wspólne fakty: zapłon i spalona hala w obu protokołach.",
    "Różnice: w pierwszym zawiodła czujka, w drugim zawór.",
    "Wniosek: zapłon oraz czujka albo zawór.")[step]
  f9p_svg(800, 310, aria,
    f9p1_txt(500, 28, "Protokół nr 1", 13, "f9p-subtle", 700),
    if (step > 1) f9p1_txt(670, 28, "Protokół nr 2", 13, "f9p-subtle", 700),
    '<path class="f9p-line" d="M30,40 H770"/>',
    paste(vapply(1:4, row, ""), collapse = ""),
    if (step == 5) chips)
}
f9p1d_frames <- list(
  list(name = "Pierwsza kartka", text = "Kierownik magazynu Bananpolu czyta protokół po pożarze hali innej firmy z branży i wypisuje fakty. Był zapłon, czujka dymu nie wysłała sygnału, zawór instalacji był otwarty. Hala spłonęła."),
  list(name = "Druga kartka", text = "Drugi protokół z tej samej teczki: rok wcześniej, inny magazyn. Te same pytania, inne odpowiedzi w środku."),
  list(name = "Co wspólne", text = "Zapłon był za każdym razem. Bez niego żadna z tych historii by się nie zaczęła."),
  list(name = "Co różne", text = "W każdym protokole zawiodło co innego: raz czujka, raz zawór. Ani razu nie zawiodły obie rzeczy naraz, a hala i tak spłonęła."),
  list(name = "Wniosek", text = "Z dwóch kartek zostaje jedno zdanie: zapłon był konieczny zawsze, a z dwóch barier wystarczyło, że zawiodła jedna.",
    read = "hala spłonęła ← zapłon oraz (czujka albo zawór)")
)

f9p1_alt_css <- tags$style(HTML("
  .f9p1-safe { fill: var(--upwr-sage-tint); stroke: var(--upwr-sage); stroke-width: 2; }
  .f9p1-wall { fill: var(--upwr-ink-soft); stroke: none; }
  .f9p1-wall.is-hole { fill: none; stroke: var(--upwr-accent); stroke-width: 1.6; stroke-dasharray: 5 4; }
  .f9p1-brace { fill: none; stroke: var(--upwr-accent); stroke-width: 1.6; stroke-dasharray: 6 4; }
  .f9p1-rowhit { fill: var(--upwr-accent-tint); }
"))
f9p_1a_ui <- tagList(f9p1_css, f9p1_alt_css,
  f9p_variant("A, dwa tory zdarzeń. Każdy protokół to jedna linia; na końcu tory składają się w jeden rysunek."),
  f9p_frames_ui("P1A", "scena", "Protokół po pożarze: dwa tory", f9p1a_frames, f9p1a_svg))
f9p_1b_ui <- tagList(
  f9p_variant("B, bariery w poprzek. Ogień po lewej, hala po prawej, między nimi ochrona z dwóch ogniw."),
  f9p_frames_ui("P1B", "scena", "Protokół po pożarze: dziury w ochronie", f9p1b_frames, f9p1b_svg))
f9p_1c_ui <- tagList(
  f9p_variant("C, dotychczasowe drzewo z klamrą „potrzebne oba naraz” i podświetleniem każdego protokołu."),
  f9p_frames_ui("P1C", "scena", "Protokół po pożarze: klamra i rozwidlenie", f9p1c_frames, f9p1c_svg))
f9p_1d_ui <- tagList(
  f9p_variant("D, dwie kartki obok siebie. Najpierw fakty w tabeli, potem to, co wspólne, i to, co różne."),
  f9p_frames_ui("P1D", "scena", "Protokół po pożarze: dwie kartki", f9p1d_frames, f9p1d_svg))

# Panel otwierający rozdział 1: sama kartka „Hala spłonęła” jako obraz statyczny,
# żeby wprowadzenie miało co pokazać. Ten sam kadr otwiera potem scenę.
f9p_1_open_ui <- figure_panel(label = "Sytuacja", title = "Protokół po pożarze, strona 1", width_mode = "wide",
  f9p_css, f9p1_css,
  f9p_svg(800, 90, "Protokół po pożarze: hala spłonęła.",
    f9p1_card(250, 14, 300, "Hala spłonęła", "protokół nr 1 · godz. 03:40", "f9p1-top")),
  lc_caption("Na biurku kierownika magazynu Bananpolu leży protokół po pożarze cudzej hali. Co musiało się stać, żeby do tego doszło?"))

# ============================================================================
# P2 — CZTERY SKŁADNIKI ZDARZENIA SZCZYTOWEGO (przykład 9.1)
# ============================================================================

f9p2_parts <- list(
  list(key = "stan", label = "Stan", text = "Temperatura przekracza próg"),
  list(key = "granice", label = "Granice systemu", text = "w komorze dojrzewalni nr 2"),
  list(key = "kryterium", label = "Kryterium", text = "14.5 °C przez ponad 2 godziny"),
  list(key = "horyzont", label = "Horyzont", text = "co najmniej raz w roku eksploatacji")
)
# Kadr k: zdanie złożone z k pierwszych składników; pozostałe to puste pola.
f9p2_stage <- function(k) {
  as.character(tags$div(class = "f9p2",
    tags$p(class = "f9p2-old", if (k == 0) "„Awaria chłodni”" else tags$s("„Awaria chłodni”")),
    tags$div(class = "f9p2-slots", lapply(seq_along(f9p2_parts), function(i) {
      part <- f9p2_parts[[i]]
      tags$div(class = paste0("f9p2-slot is-", part$key, if (i > k) " is-empty"),
        tags$span(class = "f9p2-label", part$label),
        tags$span(class = "f9p2-text", if (i <= k) part$text else "?"))
    }))))
}
f9p2_frames <- list(
  list(name = "Propozycja", text = "Kierownik logistyki proponuje zdarzenie szczytowe: „Awaria chłodni”. Dwie osoby nie rozstrzygną zgodnie, czy dane zdarzenie się w nim mieści."),
  list(name = "Stan", text = "Co się stało? Nie „awaria”, tylko skutek dla towaru: temperatura przekracza dopuszczalny próg."),
  list(name = "Granice", text = "Gdzie? Jedna komora wraz z zasilaniem i sterowaniem, a nie „chłodnia”."),
  list(name = "Kryterium", text = "Po czym poznamy, że stan zaszedł? Próg i czas, odczytane z rejestratora komory."),
  list(name = "Horyzont", text = "Kiedy? Jeden rok eksploatacji w trybie normalnej pracy. Dopiero teraz można zapytać o prawdopodobieństwo.",
    read = "stan · granice · kryterium · horyzont")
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
  .f9p2-slot.is-stan { --f9p2-c: var(--upwr-accent); }
  .f9p2-slot.is-granice { --f9p2-c: var(--upwr-cat-niebo); }
  .f9p2-slot.is-kryterium { --f9p2-c: var(--upwr-cat-bursztyn); }
  .f9p2-slot.is-horyzont { --f9p2-c: var(--upwr-cat-szalwia); }
"))
f9p_2_ui <- tagList(f9p2_css,
  f9p_frames_ui("P2", "pojęcie", "Od „awarii chłodni” do zdarzenia szczytowego", f9p2_frames, function(i) f9p2_stage(i - 1)))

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
    f9p_slider("f9p9_i", "P(inicjacji)", 0, .03, f9p_pi, .001),
    f9p_slider("f9p9_d", "P(braku detekcji | I)", 0, .3, f9p_d, .01),
    f9p_slider("f9p9_s", "P(niepowodzenia tłumienia | I)", 0, .3, f9p_s, .01),
    f9p_button("base", "Stan bazowy")),
  f9p_out("stage"), f9p_out("body"),
  lc_caption("Siatka ma zawsze 10 000 kratek: jedna kratka to jeden magazyno-rok. Kratki z inicjacją są w kolorze kurkumy, z nieopanowanym pożarem w kolorze akcentu."))

# ============================================================================
# P14 — WSPÓLNA PRZYCZYNA (przykład 9.7)
# ============================================================================

f9p14_top <- function(...) f9p_gate("TOP", c("Nieopanowany pożar", "magazynu w roku"), "and", f9p_leaf("I", "Inicjacja"), ...)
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
      read = sprintf("przekroje: {I, C} · {I, D₀} · {I, S₀} · przy q = 0.01: %.6f zamiast 0.00063 (+%.0f%%)", f9p14_chain, 100 * (f9p14_chain / f9p_top - 1))),
    f9p_frame("Dwie samodzielne bariery", "Przy redundancji droga przez urządzenia wymaga trzech liści, a droga przez C nadal dwóch. Wspólna przyczyna skraca najkrótszą drogę do szczytu.",
      f9p_view(tree = "par", lit = c("I", "C"), p = f9p14_p),
      read = sprintf("przekroje: {I, C} · {I, D₀, S₀} · przy q = 0.01: %.7f zamiast 0.00002 (×%.2f)", f9p14_par, f9p14_par / (f9p_pi * f9p_d * f9p_s)))),
  after = lc_sf_figure("f9_wspolna",
    control = list(lc_sf_slider("f9p14_q", "q = P(C | I)", 0, .2, f9p14_q, .005)),
    toolbar = lc_readouts(f9p_read("chain", "Łańcuch z C", upwr_secondary), f9p_read("par", "Dwie bariery z C", unname(upwr_cat["niebo"])),
      f9p_read("floor", "Sam przekrój {I, C}", upwr_accent)),
    ratio = "3.4/1", max_height = "230px", legend = TRUE,
    config = list(pi = f9p_pi, d = f9p_d, s = f9p_s),
    after = lc_caption("Własne, stałe parametry: P(I) = 0.005, d₀ = 0.05, s₀ = 0.08. Przerywane linie to wyniki bez wspólnej przyczyny. Żadna poprawa urządzeń nie sprowadzi wyniku poniżej samego przekroju {I, C}, czyli P(I) · q.")))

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
