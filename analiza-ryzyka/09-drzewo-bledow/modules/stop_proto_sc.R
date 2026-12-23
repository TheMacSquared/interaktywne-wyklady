# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa „sc”: sceny i piaskownice ------------
#
#   f9p_1_ui  — P1  scena (kadry SVG z R): dwa protokoły po pożarze, dziury w ochronie
#   f9p_2_ui  — P2  pojęcie (kadry HTML z R): cztery składniki zdarzenia szczytowego, na końcu przykład
#   f9p_4b_ui — P4B scena „lancuch” (proto_sc.js): łańcuch i zapas na instalacji gaśniczej Bananpolu
#   f9p_6a_ui — P6A piaskownica „stany”: klikane drzewo i tabela ośmiu kombinacji
#   f9p_9_ui  — P9  piaskownica „parametry”: suwaki, liczby na drzewie, siatka 10 000
#   f9p_14_ui — P14 scena: wspólna przyczyna krok po kroku w drzewie Bananpolu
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
# Piktogramy korzystają z tych samych stanów co strzałki i podpisy.
f9p1_icons <- function(fire, hole_a, hole_b, burn) {
  flame <- '<path fill="#df4824" d="M-19 0Q-31-13-20-35L-15-23Q-4-31-7-51Q9-43 11-26L18-36Q32-11 15 0Z"/>
    <path fill="#ffb238" d="M-10 0Q-21-9-12-22L-7-14L2-34Q6-19 14-15Q18-6 8 0Z"/>
    <path fill="#fff2b0" d="M-5 0Q-10-7 0-17L6-5L4 0Z"/>'
  status <- function(failed) paste0(
    '<g transform="translate(22 11)" stroke="var(--upwr-surface)" stroke-width="2.5">',
    if (failed) '<circle r="11" fill="var(--upwr-accent)"/><path d="M-4-4L4 4M-4 4L4-4"/>'
    else '<circle r="11" fill="var(--upwr-sage)"/><path fill="none" d="M-5 0L-1 4L5-4"/>',
    '</g>')
  paste0('<g aria-hidden="true" stroke-linejoin="round" stroke-linecap="round">',
    '<g transform="translate(115 95)">',
    if (fire) flame else paste0('<g opacity=".28">', flame,
      '</g><path stroke="var(--upwr-ink)" stroke-width="4" d="M-23-2L23-47"/>'),
    '</g>
    <g transform="translate(690 111)" stroke="var(--upwr-ink)" stroke-width="2.5">
      <path fill="#eab478" d="M-37 0V-29L0-44L37-29V0Z"/>
      <path fill="none" stroke-width="5" d="M-41-28L0-45L41-28"/>
      <path fill="#365475" d="M-29 0V-21H-5V0ZM5 0V-21H29V0Z"/>
      <path stroke="#adcfd6" d="M-25-15H-9M9-15H25M-25-9H-9M9-9H25"/>',
      if (burn) paste0('<g transform="translate(3 -25) scale(.8)" stroke="none">', flame, '</g>'),
    '</g>
    <g transform="translate(443 60)" stroke="var(--upwr-ink)" stroke-width="2">
      <path fill="#98bfce" d="M-27-10H27L22 6Q0 21-22 6Z"/>
      <ellipse cy="-10" rx="27" ry="8" fill="#f3fbfd"/>
      <ellipse cy="-9" rx="10" ry="3" fill="#609aa9"/>
      <path d="M-17 0V5M-11 1V7M-5 2V8M1 2V8M7 2V8M13 1V6"/>',
      status(hole_a), '</g>
    <g transform="translate(443 268)" stroke="var(--upwr-ink)" stroke-width="2.5">
      <path fill="#98bfce" d="M-29-4H29V9H-29Z"/>
      <path fill="#f3fbfd" d="M-17-9L17 14V-9L-17 14Z"/>
      <path d="M0-17V1"/>
      <rect x="-16" y="-23" width="32" height="7" rx="3" fill="#ed8544"/>',
      status(hole_b), '</g></g>')
}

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
    f9p1_icons(fire, hole_a, hole_b, burn),
    f9p1_seg(30, hole_a), f9p1_seg(168, hole_b),
    f9p1_txt(487, 60, "Czujka dymu", 14, "f9p-ink", 700, "start"),
    f9p1_txt(487, 78, if (hole_a) "niesprawna" else "sprawna", 12.5, if (hole_a) "f9p-bad" else "f9p-ok", 600, "start"),
    f9p1_txt(487, 262, "Zawór instalacji", 14, "f9p-ink", 700, "start"),
    f9p1_txt(487, 280, if (hole_b) "niesprawny" else "sprawny", 12.5, if (hole_b) "f9p-bad" else "f9p-ok", 600, "start"),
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
  f9p_frames_ui("P1", "scena", "Warunki konieczne pożaru", f9p1_frames, f9p1_svg))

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

# Kadr 1 to zdarzenie szczytowe z protokołu, kadr 2 ma wszystkie składniki ukryte, kadry 3–6 odsłaniają po jednym z objaśnieniem, kadr 7 pokazuje naraz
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
f9p2_icon <- function(key) {
  shape <- switch(key,
    stan = '<path d="M16 3L30 28H2Z" fill="currentColor" fill-opacity=".12"/>
      <path d="M16 12V19"/><circle cx="16" cy="23" r="1.5" fill="currentColor" stroke="none"/>',
    granice = '<rect x="3" y="4" width="26" height="24" rx="4" stroke-dasharray="4 3"/>
      <path d="M10 16H22"/><g fill="currentColor"><circle cx="10" cy="16" r="3"/><circle cx="22" cy="16" r="3"/></g>',
    kryterium = '<path d="M3 24A14 14 0 1 1 29 24M5 13L8 15M16 6V10M27 13L24 15"/>
      <path d="M16 21L23 10" stroke-width="3"/><circle cx="16" cy="21" r="2.5" fill="currentColor"/>',
    horyzont = '<rect x="3" y="6" width="26" height="23" rx="4"/>
      <path d="M3 13H29M10 3V9M22 3V9M9 21H23M19 17L23 21L19 25"/>')
  HTML(paste0('<svg viewBox="0 0 32 32" width="26" height="26" aria-hidden="true"
    fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round">',
    shape, '</svg>'))
}

f9p2_stage <- function(k) {
  example <- k > length(f9p2_parts)
  as.character(tags$div(class = "f9p2",
    if (example) tags$p(class = "f9p2-old", tags$s("„Awaria chłodni”")),
    tags$div(class = "f9p2-slots", lapply(seq_along(f9p2_parts), function(i) {
      part <- f9p2_parts[[i]]
      tags$div(class = paste0("f9p2-slot is-", part$key, if (i > k) " is-empty"),
        tags$span(class = "f9p2-label", f9p2_icon(part$key), part$label),
        if (example) tags$span(class = "f9p2-text", part$text)
        else if (i <= k) tags$span(class = "f9p2-what", part$what)
        else tags$span(class = "f9p2-text", "?"))
    }))))
}
# Kadr otwierający (prośba prowadzącego 2026-12-16): kartka „Hala spłonęła” z panelu
# otwierającego rozdział, ze strzałką i podpisem „Zdarzenie szczytowe”.
f9p2_top_svg <- function() f9p_svg(800, 120, "Kartka „Hala spłonęła” ze strzałką i podpisem: zdarzenie szczytowe.",
  f9p1_card(330, 30, 300, "Hala spłonęła", "protokół nr 1, godz. 03:40", "f9p1-top"),
  f9p1_txt(125, 56, "Zdarzenie szczytowe", 17, "f9p-bad", 700),
  f9p1_txt(125, 78, "(TOP)", 13, "f9p-subtle", 600),
  '<path class="f9p-line-on" d="M236,61 H318"/><path class="f9p-line-on" d="M324,61 l-11,-6 M324,61 l-11,6"/>')
f9p2_frames <- list(
  list(name = "Zdarzenie szczytowe", text = ""),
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
  .f9p2-label svg { flex: none; }
  .f9p2-label { display: flex; align-items: center; gap: .55em; font-family: var(--upwr-mono); font-size: .8em; text-transform: uppercase; letter-spacing: .05em; color: var(--f9p2-c); }
  .f9p2-slot.is-empty .f9p2-label, .f9p2-slot.is-empty .f9p2-text { color: var(--upwr-ink-subtle); }
  .f9p2-text { display: block; font-size: 1.08em; font-weight: 600; margin-top: .25em; }
  .f9p2-what { display: block; font-size: .95em; margin-top: .3em; line-height: 1.4; }
  .f9p2-slot.is-stan { --f9p2-c: var(--upwr-accent); }
  .f9p2-slot.is-granice { --f9p2-c: var(--upwr-cat-niebo); }
  .f9p2-slot.is-kryterium { --f9p2-c: var(--upwr-cat-bursztyn); }
  .f9p2-slot.is-horyzont { --f9p2-c: var(--upwr-cat-szalwia); }
"))
f9p_2_ui <- tagList(f9p2_css,
  f9p_frames_ui("P2", "pojęcie", "Cztery składniki zdarzenia szczytowego", f9p2_frames,
    function(i) if (i == 1) f9p2_top_svg() else f9p2_stage(i - 2)))

# ============================================================================
# P4B — SCENA „ŁAŃCUCH A ZAPAS”
# ============================================================================

f9p4_ui <- function(num, title, worlds, hint) {
  f9p_scene_ui(num, "scena", title, "lancuch", list(worlds = worlds),
    f9p_out("stage"), lc_caption(hint))
}
f9p_4b_ui <- f9p4_ui("P4B", "Bramka OR i bramka AND w dwóch instalacjach", hint = "Kliknij element, żeby go zepsuć albo naprawić. Cztery etykiety pod schematem to cztery układy usterek: bez usterek, zepsuty pierwszy element, zepsuty drugi, oba naraz; czerwone kończą się pożarem.", worlds = list(
  list(title = "Łańcuch: detekcja uruchamia tłumienie", type = "chain", start = "zapłon", end_ok = "ugaszony", end_bad = "pożar",
    parts = list(list(name = "Detekcja", ok = "sprawna", bad = "niesprawna"), list(name = "Tłumienie", ok = "sprawne", bad = "niesprawne")),
    ok = "Sygnał dociera, instalacja gasi ogień.", bad = "Łańcuch przerwany. Ogień wymyka się spod kontroli.", count = "Pożar"),
  list(title = "Dwie samodzielne instalacje", type = "par", start = "zapłon", end_ok = "ugaszony", end_bad = "pożar",
    parts = list(list(name = "Instalacja A", ok = "sprawna", bad = "niesprawna"), list(name = "Instalacja B", ok = "sprawna", bad = "niesprawna")),
    ok = "Co najmniej jedna instalacja gasi ogień.", bad = "Zawiodły obie. Ogień wymyka się spod kontroli.", count = "Pożar")
))

# ============================================================================
# P6A — DRZEWO BANANPOLU I TABELA STANÓW
# ============================================================================

f9p_6a_ui <- f9p_scene_ui("P6A", "piaskownica", "Tabela stanów drzewa", "stany",
  list(tree = f9p_tree_bananpol),
  f9p_out("stage"), f9p_out("body"),
  tags$div(class = "f9p-nav", f9p_button("clear", "Zgaś wszystko"), f9p_button("reset", "Wyczyść tabelę")),
  lc_caption("Kliknij koło, żeby zdarzenie bazowe zaszło. Każda sprawdzona kombinacja zostaje w tabeli."))

# ============================================================================
# P25 — BUDOWA DRZEWA BŁĘDÓW (piaskownica „budowa”: nazwy elementów i klikanie)
# ============================================================================

f9p25_terms <- list(
  szczyt = list(name = "Zdarzenie szczytowe (korzeń, TOP)",
    def = "Niepożądany stan, którego prawdopodobieństwo liczymy. Drzewo ma dokładnie jedno zdarzenie szczytowe; stoi na górze (definicja 9.1).",
    ex = "nieopanowany pożar magazynu w ciągu roku"),
  bramka = list(name = "Bramka (AND albo OR)",
    def = "Łączy zdarzenia z piętra niżej w jedno zdarzenie nad nią. AND: zachodzą wszystkie wejścia; OR: zachodzi co najmniej jedno. Szczegóły w rozdziale 2.",
    ex = "OR pod „zabezpieczenia zawiodły”, AND pod szczytem"),
  posrednie = list(name = "Zdarzenie pośrednie",
    def = "Zdarzenie, które jest wynikiem bramki: ma przyczyny rozpisane niżej. Nie dostaje własnej liczby, tylko liczy się z liści (definicja 9.2).",
    ex = "zabezpieczenia zawiodły"),
  lisc = list(name = "Zdarzenie bazowe (liść)",
    def = "Zdarzenie na samym dole, którego w tej analizie nie rozkładamy dalej. To od liści zaczyna się rachunek (definicja 9.2).",
    ex = "zapłon I, czujka milczy D, instalacja nie gasi S"),
  p = list(name = "Prawdopodobieństwo liścia",
    def = "Liczba przypisana zdarzeniu bazowemu, z danych albo z oceny eksperta. Jedyne liczby, które wpisujemy do drzewa ręcznie.",
    ex = "P(D | I) = 0.05"),
  wartosc = list(name = "Wartość bramki",
    def = "Prawdopodobieństwo zdarzenia nad bramką, policzone z liczb piętro niżej. Liczymy je od liści do korzenia (rozdział 3).",
    ex = "0.126 przy OR, 0.00063 przy szczycie"),
  galaz = list(name = "Gałąź (krawędź)",
    def = "Linia łącząca zdarzenie z bramką piętro wyżej. Droga od liścia do szczytu przechodzi przez kolejne gałęzie i bramki.",
    ex = "linia od „Instalacja nie gasi” do bramki OR"))

f9p_25_ui <- f9p_scene_ui("P25", "piaskownica", "Budowa drzewa błędów: elementy i ich nazwy", "budowa",
  list(tree = f9p_tree_bananpol, p = as.list(f9p_p_bananpol), values = list(M = "0.126", TOP = "0.00063"),
    terms = f9p25_terms, badgeLeaf = "S", badgeEdge = "I"),
  tags$div(class = "f9p-nav", f9p_seg("mode", "Widok", c("Wszystkie nazwy" = "nazwy", "Klikaj i odkrywaj" = "klik"))),
  f9p_out("stage"),
  tags$style(HTML("
    .f9p25-hot { fill: transparent; stroke: transparent; cursor: pointer; }
    .f9p25-hot:hover { stroke: var(--upwr-ink-subtle); stroke-width: 1.5; stroke-dasharray: 4 3; }
    .f9p25-hot.is-sel { stroke: var(--upwr-accent); stroke-width: 2.4; stroke-dasharray: none; }
    .f9p25-badge { cursor: pointer; }
    .f9p25-badge circle { fill: var(--upwr-accent); }
    .f9p25-badge text { fill: #fff !important; font-size: 13px; font-weight: 700; text-anchor: middle; }
    .f9p-cell.f9p25-side { flex: 1 1 15em; max-width: 20em; align-self: center; }
    .f9p25-legend { padding-left: 1.6em; margin: 0 0 .6em; }
    .f9p25-legend li { margin: .15em 0; }
    .f9p25-legend li::marker { color: var(--upwr-accent); font-weight: 700; }
    .f9p25-legend button { background: none; border: 0; padding: 0; font: inherit; color: var(--upwr-ink); cursor: pointer; text-align: left; }
    .f9p25-legend li.is-sel button { color: var(--upwr-accent); font-weight: 700; }
    .f9p25-card { border-left: 3px solid var(--upwr-accent); background: var(--upwr-surface); padding: .4em .7em; }
    .f9p25-card p { margin: .2em 0; }
    .f9p25-name { font-weight: 700; }
    .f9p25-ex { font-size: .92em; color: var(--upwr-ink-soft); }
  ")),
  lc_caption("Numery w widoku „Wszystkie nazwy” odpowiadają liście obok drzewa. W widoku „Klikaj i odkrywaj” numerów nie ma: kliknij element, żeby zobaczyć jego nazwę i znaczenie."))

# ============================================================================
# P9 — PARAMETRY MAŁEGO DRZEWA
# ============================================================================

f9p_9_ui <- f9p_scene_ui("P9", "piaskownica", "Wpływ parametrów liści na P(TOP)", "parametry",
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

# Liczby przykładu 9.7 przy q = 0.01 (sprawdzane w testach).
f9p14_q <- 0.01
f9p14_chain <- f9p_pi * (f9p14_q + (1 - f9p14_q) * f9p_or)                  # 0.000674
f9p14_par <- f9p_pi * (f9p14_q + (1 - f9p14_q) * risk_gate_and(c(f9p_d, f9p_s)))  # 0.0000698

# ============================================================================
# P14 — WSPÓLNA PRZYCZYNA KROK PO KROKU (jedno drzewo Bananpolu)
# ============================================================================
# Bez architektur i wykresu: znane drzewo → jeden liść C (bez kopii, por. P13)
# → droga {I, C} → liczby → podłoga.

# Ten sam warunek zapisany od urządzeń: C pod czujką i pod instalacją (jedno zdarzenie, dwa liście).
f9p14c_tree_split <- f9p_gate("TOP", c("Nieopanowany pożar", "magazynu w roku"), "and",
  f9p_leaf("I", "Zapłon"),
  f9p_gate("M", c("Zabezpieczenia", "zawiodły"), "or",
    f9p_gate("D", c("Czujka", "milczy"), "or",
      f9p_leaf("C1", c("Brak", "zasilania"), sym = "C", ev = "C"),
      f9p_leaf("D0", c("Czujka", "uszkodzona"), sym = "D₀")),
    f9p_gate("S", c("Instalacja", "nie gasi"), "or",
      f9p_leaf("C2", c("Brak", "zasilania"), sym = "C", ev = "C"),
      f9p_leaf("S0", c("Instalacja", "uszkodzona"), sym = "S₀")), short = "D ∪ S"))
f9p14c_calc_css <- tags$style(HTML("
  [data-proto=P14] .f9p-note .f9p14-calc { font-family: var(--upwr-mono); font-size: .95em; margin: .3em 0 0; }
  [data-proto=P14] .f9p-note .f9p14-calc.is-bad s { color: var(--upwr-accent); text-decoration-thickness: 2px; }
  [data-proto=P14] .f9p-note .f9p14-verdict { font-weight: 700; margin: .2em 0 0; font-family: var(--upwr-sans); }
  [data-proto=P14] .f9p-note .f9p14-verdict.is-bad { color: var(--upwr-accent); }
  [data-proto=P14] .f9p-note .f9p14-verdict.is-good { color: var(--upwr-sage); }
"))

f9p14c_tree_c <- f9p_gate("TOP", c("Nieopanowany pożar", "magazynu w roku"), "and",
  f9p_leaf("I", "Zapłon"),
  f9p_gate("M", c("Zabezpieczenia", "zawiodły"), "or",
    f9p_leaf("C", c("Brak", "zasilania")),
    f9p_leaf("D0", c("Czujka", "uszkodzona"), sym = "D₀"),
    f9p_leaf("S0", c("Instalacja", "uszkodzona"), sym = "S₀"), short = "C ∪ D₀ ∪ S₀"))
f9p14c_p <- c(I = "0.005", C = "0.01", D0 = "0.05", S0 = "0.08")
# Wtrącenie: dwie instalacje gaśnicze A i B, każda sama gasi pożar (redundancja).
f9p14c_g <- f9p_gate("G", c("Obie instalacje", "zawiodły"), "and",
  f9p_leaf("A0", c("Instalacja A", "uszkodzona"), sym = "A₀"),
  f9p_leaf("B0", c("Instalacja B", "uszkodzona"), sym = "B₀"), short = "A₀ ∩ B₀")
f9p14c_tree_ab <- f9p_gate("TOP", c("Nieopanowany pożar", "magazynu w roku"), "and", f9p_leaf("I", "Zapłon"), f9p14c_g)
f9p14c_tree_abc <- f9p_gate("TOP", c("Nieopanowany pożar", "magazynu w roku"), "and", f9p_leaf("I", "Zapłon"),
  f9p_gate("M", c("Gaszenie", "zawiodło"), "or", f9p_leaf("C", c("Brak", "zasilania")), f9p14c_g, short = "C ∪ (A₀ ∩ B₀)"))
f9p14c_pab <- c(I = "0.005", C = "0.01", A0 = "0.05", B0 = "0.08")

f9p_14_ui <- tagList(f9p14c_calc_css, f9p_tree_ui("P14", "scena", "Wspólna przyczyna w drzewie",
  trees = list(main = f9p_tree_bananpol, split = f9p14c_tree_split, c = f9p14c_tree_c, ab = f9p14c_tree_ab, abc = f9p14c_tree_abc), list(
    f9p_frame("Znane drzewo", "Punkt wyjścia: pożar wymyka się spod kontroli, gdy dojdzie do zapłonu i zawiedzie czujka albo instalacja.",
      f9p_view(p = f9p_p_bananpol, mark = "TOP", values = c(TOP = "0.00063")), read = "P(TOP) = 0.005 · 0.126 = 0.00063"),
    f9p_frame("Dwa zapisy jednego drzewa", "Brak zasilania można wpisać pod każde urządzenie albo raz, jako osobny liść. Oba rysunki są poprawne: opisują to samo zdarzenie szczytowe. Różnica pojawia się dopiero w rachunku. Lewego drzewa nie wolno liczyć bramka po bramce, bo C wchodzi do dwóch bramek i zostałby policzony jak dwa niezależne zdarzenia.",
      f9p_view(tree = "split", title = "Zapis 1: C pod każdym urządzeniem", mark = c("C1", "C2"), p = c(I = "0.005", C = "0.01", D0 = "0.05", S0 = "0.08"), grow = 1.35,
        note_html = paste0('<p class="f9p14-calc is-bad"><s>P(TOP) = 0.005 · 0.1434 = 0.000717</s></p>',
          '<p class="f9p14-verdict is-bad">Rachunek bramka po bramce: błędny</p>')),
      f9p_view(tree = "c", title = "Zapis 2: jeden liść C", mark = "C", p = f9p14c_p,
        note_html = paste0('<p class="f9p14-calc">P(TOP) = 0.005 · 0.13474 = 0.000674</p>',
          '<p class="f9p14-verdict is-good">Rachunek bramka po bramce: poprawny</p>'))),
    f9p_frame("Drzewo z jednym liściem C", "Dalej pracujemy z drugim zapisem: zabezpieczenia zawodzą, gdy brakuje prądu, czujka jest uszkodzona albo instalacja jest uszkodzona. Każde zdarzenie bazowe ma jeden liść, więc drzewo można liczyć od dołu.",
      f9p_view(tree = "c", mark = "C"), read = "TOP = I ∩ (C ∪ D₀ ∪ S₀)"),
    f9p_frame("Przekrój {I, C}", "Zapłon i brak prądu wystarczą do pożaru, choć czujka i instalacja są sprawne. Ta droga do szczytu nie przechodzi przez żadne urządzenie.",
      f9p_view(tree = "c", lit = c("I", "C")), read = "przekroje: {I, C}; {I, D₀}; {I, S₀}"),
    f9p_frame("P(TOP) ze wspólną przyczyną", "Brak zasilania przy zapłonie zdarza się raz na sto razy. Wynik rośnie o około 7%.",
      f9p_view(tree = "c", p = f9p14c_p, mark = c("M", "TOP"), values = c(M = "0.13474", TOP = "0.000674")),
      read = "P(C ∪ D₀ ∪ S₀) = 1 − 0.99 · 0.95 · 0.92 = 0.13474; P(TOP) = 0.005 · 0.13474 ≈ 0.000674 (było 0.00063)"),
    f9p_frame("Dolne ograniczenie P(I) · q", "Nawet gdyby czujka i instalacja nigdy się nie psuły, przekrój {I, C} zostaje. Lepsze urządzenia go nie usuną; pomoże tylko pewniejsze albo osobne zasilanie.",
      f9p_view(tree = "c", p = c(I = "0.005", C = "0.01", D0 = "0", S0 = "0"), no = c("D0", "S0"), mark = c("C", "TOP"), values = c(M = "0.01", TOP = "0.00005")),
      read = "P(TOP) ≥ P(I) · P(C | I) = 0.005 · 0.01 = 0.00005"),
    f9p_frame("Redundancja: dwie instalacje gaśnicze", "Inny magazyn ma dwie instalacje gaśnicze A i B, a każda sama gasi pożar. Pożar wymyka się spod kontroli dopiero wtedy, gdy zawiodą obie, więc pod zapłonem stoi bramka AND.",
      f9p_view(tree = "ab", p = f9p14c_pab, mark = c("G", "TOP"), values = c(G = "0.004", TOP = "0.00002")),
      read = "P(TOP) = 0.005 · 0.05 · 0.08 = 0.00002 (31.5 razy mniej niż 0.00063)"),
    f9p_frame("Redundancja ze wspólnym zasilaniem", "Obie instalacje biorą prąd z jednej rozdzielnicy. Droga przez instalacje wymaga trzech zdarzeń, a droga przez brak zasilania tylko dwóch. Najsłabszym ogniwem staje się zasilanie, nie instalacje.",
      f9p_view(tree = "abc", p = f9p14c_pab, lit = c("I", "C"), values = c(G = "0.004", M = "0.01396", TOP = "0.0000698")),
      read = "P(TOP) = 0.005 · (0.01 + 0.99 · 0.004) ≈ 0.0000698 (3.5 razy więcej); z tego przekrój {I, C}: 0.00005 (72%)"))))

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
