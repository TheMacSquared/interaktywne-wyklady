# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa rb: P2, P3, P4 ----------------------
#
#   i10p_2_ui — „Cztery okresy pracy na diagramie zdarzeń” (P2), scena JS „diagram”
#               (modules/proto_rb.js): student wskazuje miejsce okresu na diagramie
#               z kołami I, D, S; pole TOP = I ∩ (D ∪ S) jest wyróżnione.
#   i10p_3_ui — „Co model liczy, a co pomija” (P3), scena JS „granica”
#               (modules/proto_rb.js): klikalne elementy dojrzewalni (i10p3_items),
#               ramka granicy modelu; rysunek z rs_*() (shared/lc_story.R).
#   i10p_4_ui — Scena „Osiem pytań, osiem modeli” (P4), 2 kadry policzone w R:
#               mapa kursu i drzewo Bananpolu z trzema wynikami; liczby z i10p_mission().
# Wymaga: stop_proto_common.R (i10p_cfg, i10p_mission, i10p_frames_ui, i10p_scene_ui),
# sceny.js (window.lcI10) i proto_rb.js (sceny „diagram” i „granica”).

# ============================================================================
# P2 — CZTERY OKRESY PRACY NA DIAGRAMIE ZDARZEŃ
# ============================================================================

# Zdarzenia: I przegrzanie; D przegrzania nie wykryto; S chłodzenie nie wytrzymało
# (stoi sterownik albo oba wentylatory). TOP = I ∩ (D ∪ S).
# Chwile zatrzymania to ułamki wymaganego czasu pracy (scenariusz, nie parametr modelu).
i10p2_h <- function(frac) paste(i10p_num(frac * i10p_cfg$time, 0), i10p_cfg$unit)
i10p2_cases <- list(
  list(k = "a", I = TRUE, D = FALSE, S = TRUE, at = c(300, 128), zapis = "I ∩ Dᶜ ∩ S",
    text = sprintf("Komora się przegrzała, detektor dał alarm. Po %s zatrzymał się sterownik.", i10p2_h(0.4)),
    why = "Sterownik jest jeden. Gdy stanie, sprawne wentylatory nie pomogą."),
  list(k = "b", I = FALSE, D = FALSE, S = FALSE, at = c(48, 62), zapis = "Iᶜ ∩ Dᶜ ∩ Sᶜ",
    text = "Temperatura była w normie, ale detektor dał alarm. Wentylatory pracowały przez cały okres.",
    why = "To był fałszywy alarm. Zbędne uruchomienie kosztuje, ale ochrony nie utracono."),
  list(k = "c", I = TRUE, D = FALSE, S = FALSE, at = c(222, 62), zapis = "I ∩ Dᶜ ∩ Sᶜ",
    text = sprintf("Komora się przegrzała, detektor dał alarm. Po %s zatrzymał się wentylator A, B pracował do końca.", i10p2_h(0.2)),
    why = "Zepsuł się element, ale nie układ: jeden wentylator wystarcza."),
  list(k = "d", I = TRUE, D = TRUE, S = FALSE, at = c(160, 172), zapis = "I ∩ D ∩ Sᶜ",
    text = "Komora się przegrzała, ale detektor milczał. Sterownik i wentylatory były sprawne.",
    why = "Sprawny układ nie pomoże, jeśli nie dostanie sygnału.")
)
# Koła diagramu: środek i promień. D leży w całości w I, S wystaje poza I, D i S się przecinają.
i10p2_circles <- list(I = c(235, 150, 128), D = c(186, 160, 62), S = c(312, 150, 82))
# Kontrola: miejsce każdego okresu na diagramie zgadza się z jego zdarzeniami.
stopifnot(all(vapply(i10p2_cases, function(x) all(vapply(c("I", "D", "S"), function(e) {
  z <- i10p2_circles[[e]]
  (sqrt(sum((x$at - z[1:2])^2)) < z[3]) == x[[e]]
}, NA)), NA)))

i10p2_css <- tags$style(HTML("
  .i10p2-grid { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1.35fr); gap: 1em; align-items: center; }
  .i10p2-list { display: grid; gap: .45em; }
  .i10p2-list button { font: inherit; font-size: .9em; line-height: 1.35; text-align: left; color: var(--upwr-ink); cursor: pointer;
    background: var(--upwr-surface); border: 1px solid var(--upwr-rule); border-radius: 6px; padding: .5em .7em; }
  .i10p2-list button[aria-pressed='true'] { border-color: var(--upwr-ink); box-shadow: inset 0 0 0 1px var(--upwr-ink); }
  .i10p2-list button.is-placed { background: color-mix(in srgb, var(--upwr-sage) 18%, var(--upwr-surface)); border-color: var(--upwr-sage); }
  .i10p2-list button:focus-visible { outline: 3px solid var(--upwr-accent); outline-offset: 2px; }
  .i10p2-venn { cursor: crosshair; }
  .i10p2-venn .zone { fill: color-mix(in srgb, var(--upwr-accent) 20%, var(--upwr-surface)); }
  .i10p2-venn .ring { fill: none; stroke: var(--upwr-ink); stroke-width: 2; }
  .i10p2-venn .key { fill: transparent; }
  .i10p2-venn .key:focus { outline: none; }
  .i10p2-venn .key:focus-visible { stroke: var(--upwr-accent); stroke-width: 3; }
  .i10p2-venn .miss { stroke: var(--upwr-accent); stroke-width: 4; stroke-linecap: round; }
  .i10p2-venn .pin { fill: var(--upwr-ink); }
  .i10p2-list .i10p2-zapis { display: block; margin-top: .25em; }
  .i10p2-tools { align-items: center; gap: 1em; }
  .i10p-scene .i10p2-zapis[hidden] { display: none; }
  .i10p2-say { min-height: 3.2em; margin: .6em 0 0; }
  @media (max-width: 700px) { .i10p2-grid { grid-template-columns: minmax(0, 1fr); } }
"))

i10p_2_ui <- i10p_scene_ui("P2", "przykłady", "Cztery okresy pracy na diagramie zdarzeń", "diagram", proto = FALSE,
  list(cases = i10p2_cases, circles = i10p2_circles),
  i10p2_css,
  tags$div(class = "i10p2-grid",
    tags$div(class = "i10p2-list", role = "group", `aria-label` = "Okresy pracy", lapply(i10p2_cases, function(x)
      tags$button(type = "button", `data-i10p` = "pick", `data-case` = x$k, `aria-pressed` = "false", tags$strong(x$k), " ", x$text,
        tags$span(class = "i10p2-zapis", hidden = NA, lc_im(x$zapis))))),
    i10p_out("stage")),
  tags$div(`aria-live` = "polite", class = "i10p2-say", i10p_out("say")),
  tags$div(class = "i10p-nav i10p2-tools",
    tags$button(type = "button", class = "lc-action is-solid", `data-i10p` = "zapis", `aria-pressed` = "false", "Pokaż zapis"),
    tags$span(class = "i10p2-zapis", hidden = NA, lc_im("TOP = I ∩ (D ∪ S)")),
    tags$span(class = "i10p2-zapis", hidden = NA, i10p_out("pole"))),
  lc_caption("I: komora się przegrzała. D: przegrzania nie wykryto. S: chłodzenie nie wytrzymało do końca okresu."))

# ============================================================================
# P3 — GRANICA MODELU
# ============================================================================

# Elementy sceny. inside: czy model je liczy; box: pole klikalne (x, y, szerokość,
# wysokość) razem z podpisem. Wszystkie elementy z modelu leżą w ramce i10p3_frame.
i10p3_frame <- c(152, 46, 634, 160)
i10p3_items <- list(
  list(id = "temp", name = "Temperatura", inside = TRUE, box = c(162, 62, 96, 134),
    text = sprintf("To zdarzenie I: na początku okresu pracy temperatura przekroczyła 14.5 °C. Model zna tylko jego prawdopodobieństwo, P(I) = %s.", i10p_num(i10p_cfg$init))),
  list(id = "detektor", name = "Detektor", inside = TRUE, box = c(266, 62, 84, 134),
    text = sprintf("To zdarzenie D: detektor nie wykrył przegrzania. Model korzysta z jego czułości, %s.", i10p_num(i10p_cfg$sens))),
  list(id = "wentylatory", name = "Wentylatory A i B", inside = TRUE, box = c(362, 62, 210, 134),
    text = "Wentylatory należą do układu chłodzenia, czyli do zdarzenia S. Wystarczy jeden sprawny. Ich niezawodność R(t) znamy z wykładu 07."),
  list(id = "sterownik", name = "Sterownik", inside = TRUE, box = c(604, 62, 84, 134),
    text = sprintf("Bez sterownika chłodzenie nie działa, więc jego awaria prowadzi do S. Niezawodność na 1000 h wynosi %s.", i10p_num(i10p_cfg$controller_r))),
  list(id = "zasilanie", name = "Zasilanie", inside = TRUE, box = c(694, 62, 84, 134),
    text = sprintf("Bez zasilania stają oba wentylatory, więc jego awaria prowadzi do S. Niezawodność na 1000 h wynosi %s.", i10p_num(i10p_cfg$power_r))),
  list(id = "upal", name = "Upał", inside = FALSE, box = c(8, 30, 118, 150),
    text = "To przyczyna przegrzania. Model wie, jak często komora się przegrzewa, ale nie pyta dlaczego.",
    need = "Żeby ją uwzględnić, trzeba osobno policzyć, jak P(I) zależy od pogody, ładunku i źródeł ciepła w hali."),
  list(id = "banany", name = "Partia bananów", inside = FALSE, box = c(166, 222, 196, 146),
    text = "Banany leżą w komorze, ale model kończy się na utracie ochrony. Nie mówi, czy partia się zepsuje ani ile to kosztuje.",
    need = "Żeby to policzyć, trzeba wiedzieć, jak długo partia znosi zbyt wysoką temperaturę, i znać jej wartość."),
  list(id = "pracownik", name = "Pracownik", inside = FALSE, box = c(424, 216, 110, 152),
    text = "Uraz pracownika to możliwy dalszy skutek. Utrata ochrony termicznej jeszcze go nie oznacza.",
    need = "Żeby go uwzględnić, potrzebny jest osobny model: kto i jak często przebywa w komorze."),
  list(id = "serwis", name = "Serwis", inside = FALSE, box = c(604, 216, 88, 152),
    text = "Model zakłada, że w trakcie okresu pracy niczego się nie naprawia. Element, który się zepsuł, pozostaje niesprawny do końca.",
    need = "Gdy serwis przyjeżdża w trakcie okresu, potrzebny jest średni czas naprawy i gotowość z wykładu 07."),
  list(id = "pozniej", name = "Dalsze dni", inside = FALSE, box = c(694, 222, 102, 146),
    text = "Komora może się przegrzać także w dalszych dniach okresu pracy. Model sprawdza tylko jego początek, gdy wszystkie elementy są nowe.",
    need = "Żeby to uwzględnić, trzeba znać rozkład chwili przegrzania i użyć prawdopodobieństw warunkowych z wykładu 07.")
)
# Kontrola: w ramce leżą dokładnie elementy z modelu.
stopifnot(all(vapply(i10p3_items, function(x) {
  f <- i10p3_frame; b <- x$box
  (b[1] >= f[1] && b[2] >= f[2] && b[1] + b[3] <= f[1] + f[3] && b[2] + b[4] <= f[2] + f[4]) == x$inside
}, NA)))

i10p3_fan <- function(x, y, name) paste0(
  rs_box(x - 45, y - 43, 90, 86, rs_col$steel, 7), rs_dots(x, y, 37, rs_col$night), rs_dots(x, y, 33, rs_col$deep),
  rs_series(0:3, function(i) rs_at(x, y, rs_p("M0-5Q5-31 20-26Q24-14 5-1Z", rs_col$ice), rotate = i * 90)),
  rs_dots(x, y, 7, rs_col$white), rs_text(x - 36, y - 30, name, 13, rs_col$cream, 700))
i10p3_crate <- function(x, y) paste0(
  # Kiść wystaje znad przedniej ściany skrzynki.
  rs_series(0:2, function(i) rs_at(x + 14 + i * 25, y + 3, rs_p("M0-14Q-7 6 8 14H20Q6 2 6-14Z", "#f2bd3d"), rs_p("M6-14Q6 2 20 14H25Q12 0 10-13Z", "#ffdc78"), rs_box(1, -18, 8, 6, "#6b5a2b", 1))),
  rs_box(x, y + 10, 88, 34, rs_col$earth, 2), rs_box(x, y + 10, 88, 5, "#e2c094"), rs_box(x, y + 25, 88, 3, "#a87f57"), rs_box(x + c(5, 77), y + 10, 6, 34, "#a87f57"))

i10p3_art <- list(
  temp = paste0(rs_box(190, 74, 40, 84, rs_col$white, 8), rs_box(204, 84, 12, 46, "#d8e4e8", 6), rs_box(207, 98, 6, 40, rs_col$rust), rs_dots(210, 140, 11, rs_col$rust),
    rs_box(220, c(90, 100, 110, 120), 6, 2, rs_col$navy), rs_box(199, 97, 22, 2.5, rs_col$night)),
  detektor = paste0(rs_box(284, 84, 48, 64, rs_col$cream, 8), rs_box(326, 84, 6, 64, "#dbd6bf", 3), rs_dots(306, 108, 14, rs_col$navy), rs_dots(306, 108, 8, rs_col$sea), rs_dots(303, 105, 2.5, "#fff"),
    rs_box(292, 130, 28, 3, rs_col$steel), rs_box(292, 137, 28, 3, rs_col$steel)),
  wentylatory = paste0(i10p3_fan(414, 116, "A"), i10p3_fan(520, 116, "B")),
  sterownik = paste0(rs_box(616, 74, 60, 86, rs_col$navy, 5), rs_box(670, 74, 6, 86, rs_col$night, 2), rs_box(624, 83, 38, 22, "#b7dfd0", 2), rs_l("M628 98L636 92L644 96L656 88", rs_col$deep, 2),
    rs_dots(c(631, 643, 655), 118, 4, c(rs_col$green, rs_col$sun, rs_col$ice)), rs_box(624, c(132, 140, 148), 38, 3, rs_col$steel)),
  zasilanie = paste0(rs_box(708, 74, 56, 86, rs_col$sand, 5), rs_box(758, 74, 6, 86, "#d9bf8a", 2), rs_p("M738 84L720 120H733L727 148L749 110H735Z", rs_col$rust)),
  upal = paste0(rs_dots(66, 92, 50, "#ffe3b0", .55), rs_dots(66, 92, 34, rs_col$sun),
    rs_series(0:7, function(i) rs_at(66, 92, rs_box(-2.5, -56, 5, 13, rs_col$sun, 2), rotate = i * 45))),
  banany = paste0(i10p3_crate(174, 291), i10p3_crate(266, 291), i10p3_crate(220, 244)),
  pracownik = rs_at(479, 338, rs_person(top = rs_col$rust, shade = rs_col$brick, hair = "#472733", extra = paste0(
    rs_p("M-15-149Q-14-166 0-166Q14-166 15-149Z", rs_col$sun), rs_box(-17, -151, 34, 4, "#e0a94f", 2))), sx = .72),
  serwis = paste0(rs_at(645, 338, rs_person(top = rs_col$teal, shade = rs_col$deep, hair = rs_col$night, extra = paste0(
    rs_p("M-14-150Q-13-163 0-163Q13-163 14-150H22V-147H-14Z", rs_col$night))), sx = .72),
    rs_box(664, 318, 26, 20, rs_col$brick, 3), rs_l("M671 318V312H683V318", rs_col$night, 3), rs_box(664, 326, 26, 2.5, rs_col$sand)),
  pozniej = paste0(rs_box(714, 246, 62, 68, rs_col$white, 4), rs_box(714, 246, 62, 15, rs_col$brick, 4), rs_box(c(726, 760), 241, 4, 10, rs_col$night, 2),
    rs_box(rep(721 + 0:3 * 13, 3), rep(c(268, 282, 296), each = 4), 9, 9, "#d5e2e6", 1), rs_box(745, 280, 13, 13, rs_col$rust, 2), rs_dots(751.5, 286.5, 3, "#fff"))
)

i10p3_hotspot <- function(x) {
  b <- x$box; w <- 7.6 * nchar(x$name) + 12
  cx <- min(b[1] + b[3] / 2, 798 - w / 2); y <- b[2] + b[4] - 25
  paste0(sprintf('<g class="i10p3-item" data-item="%s" tabindex="0" role="button" aria-label="%s">', x$id, x$name),
    sprintf('<rect class="hit" x="%g" y="%g" width="%g" height="%g" rx="9"/>', b[1], b[2], b[3], b[4]), i10p3_art[[x$id]],
    sprintf('<rect class="pill" x="%g" y="%g" width="%g" height="22" rx="6"/>', cx - w / 2, y, w),
    sprintf('<text class="name" x="%g" y="%g" text-anchor="middle">%s</text></g>', cx, y + 16, x$name))
}

i10p3_svg <- local({
  f <- i10p3_frame
  frame <- sprintf("M%g %gh%gv%gh%gz", f[1], f[2], f[3], f[4], -f[3])
  i10p_svg(800, 380, "Przekrój dojrzewalni: na zewnątrz upał; w komorze termometr, detektor, dwa wentylatory, skrzynki bananów i pracownik; obok sterownik, zasilanie, serwisant i kalendarz.",
    '<defs><clipPath id="i10p3-clip"><rect width="800" height="380" rx="18"/></clipPath></defs><g clip-path="url(#i10p3-clip)">',
    rs_box(0, 0, 800, 380, rs_col$sky), rs_cloud(70, 196, .7), rs_p("M0 250Q60 216 150 240V340H0Z", rs_col$green), rs_p("M0 290Q70 262 150 284V340H0Z", "#6f9b8a"),
    rs_box(0, 338, 800, 42, rs_col$navy), rs_box(0, 338, 800, 5, rs_col$steel),
    # Komora i pomieszczenie techniczne w przekroju.
    rs_p("M128 30L150 12H800V338H128Z", rs_col$deep), rs_box(146, 30, 440, 308, "#cfe3e6"), rs_box(146 + 0:8 * 49, 30, 2, 308, "#bcd4d9"),
    rs_box(146, 30, 440, 8, "#a9c6cd"), rs_box(598, 30, 202, 308, "#e9e1cb"), rs_box(598, 300, 202, 38, "#d8cdb0"), rs_box(598, 30, 202, 8, "#cfc4a6"),
    # Przewody: zasilanie i sterownik do wentylatorów.
    rs_l("M708 54H414V76M520 54V76M646 54V76M736 76V54H700", rs_col$navy, 4),
    vapply(i10p3_items, i10p3_hotspot, ""),
    '<g class="i10p3-border">', sprintf('<path class="veil" fill-rule="evenodd" d="M0 0H800V380H0Z%s"/>', frame),
    sprintf('<path class="line" d="%s"/>', frame), rs_box(f[1], f[2] - 26, 148, 26, rs_col$cream, 5), rs_text(f[1] + 74, f[2] - 8, "Granica modelu", 16, rs_col$night, 700), "</g></g>")
})

i10p3_css <- tags$style(HTML("
  .i10p3-item { cursor: pointer; }
  .i10p3-item:focus { outline: none; }
  .i10p3-item .hit { fill: #fff; fill-opacity: 0; stroke: transparent; stroke-width: 3; }
  .i10p3-item:hover .hit { fill-opacity: .4; }
  .i10p3-item:focus-visible .hit { stroke: #142842; }
  .i10p3-item .pill { fill: #fffdf3; }
  .i10p3-item .name { font-size: 15px; font-weight: 600; fill: #142842 !important; }
  .i10p3-item.is-in .hit { fill-opacity: .45; stroke: #24704a; }
  .i10p3-item.is-in .pill { fill: #24704a; }
  .i10p3-item.is-out .hit { fill-opacity: .25; stroke: #931a34; stroke-dasharray: 7 5; }
  .i10p3-item.is-out .pill { fill: #931a34; }
  .i10p3-item.is-in .name, .i10p3-item.is-out .name { fill: #fff !important; }
  .i10p3-item.is-now .hit { stroke-width: 5; }
  .i10p3-border { pointer-events: none; visibility: hidden; }
  .i10p3-border .veil { fill: #142842; fill-opacity: .4; }
  .is-bordered .i10p3-item.is-out:not(.is-now) .hit { stroke: transparent; }
  .i10p3-border .line { fill: none; stroke: #fffdf3; stroke-width: 4; stroke-dasharray: 12 7; }
  .is-bordered .i10p3-border { visibility: visible; }
  .i10p3-say { min-height: 5.2em; margin: .5em 0; }
  .i10p3-yes { color: var(--upwr-sage); }
  .i10p3-no { color: var(--upwr-accent); }
  .i10p3-say p { margin: 0 0 .35em; }
"))

i10p_3_ui <- i10p_scene_ui("P3", "scena", "Co model liczy, a co pomija", "granica", proto = FALSE,
  list(items = lapply(i10p3_items, function(x) x[c("id", "name", "inside", "text", "need")])),
  i10p3_css, i10p3_svg,
  tags$div(`aria-live` = "polite", class = "i10p3-say", i10p_out("say")),
  tags$div(class = "i10p-nav",
    tags$button(type = "button", class = "lc-action is-solid", `data-i10p` = "granica", `aria-pressed` = "false", "Pokaż granicę"),
    i10p_out("count")))

# ============================================================================
# P4 — OSIEM PYTAŃ, OSIEM MODELI
# ============================================================================

i10p4_m <- i10p_mission()

i10p4_tiles <- list(
  list(wyklad = "wykład 02", q = "Warunek zmienia ocenę", model = "Warunkowe i całkowite"),
  list(wyklad = "wykład 03", q = "Co oznacza alarm", model = "Bayes"),
  list(wyklad = "wykład 04", q = "Ile zdarzeń w n próbach", model = "Dwumianowy"),
  list(wyklad = "wykład 05", q = "Ile prób do pierwszego zdarzenia", model = "Geometryczny"),
  list(wyklad = "wykład 05", q = "Ile prób do r zdarzeń", model = "Ujemny dwumianowy"),
  list(wyklad = "wykład 06", q = "Jak często przekraczamy próg", model = "Rozkład ciągły i ogon"),
  list(wyklad = "wykład 07", q = "Czy element dotrwa do czasu t", model = "Funkcje czasu życia"),
  list(wyklad = "wykłady 08–09", q = "Czy system spełni funkcję", model = "Funkcja struktury i FTA")
)
i10p4_selected <- c(2, 7, 8)

# Kafel 1–8: układ 4 × 2, kafel 180 × 120; wiersz 1 y = 10, wiersz 2 y = 190.
i10p4_tile_xy <- function(k) c(x = 10 + ((k - 1) %% 4) * 200, y = 10 + ((k - 1) %/% 4) * 180)

i10p4_tile <- function(k, state) {
  t <- i10p4_tiles[[k]]; xy <- i10p4_tile_xy(k); x <- xy[["x"]]; y <- xy[["y"]]
  cls <- if (state == "hit") "i10p-box-ok" else "i10p-paper"
  opening <- if (state == "dim") '<g opacity=".45">' else ""
  paste0(opening,
    sprintf('<rect class="%s" x="%g" y="%g" width="180" height="120" rx="6"/>', cls, x, y),
    sprintf('<text class="i10p-mono i10p-subtle" x="%g" y="%g" font-size="12">%s</text>', x + 10, y + 20, t$wyklad),
    paste(sprintf('<text x="%g" y="%g" font-size="13" text-anchor="middle">%s</text>', x + 90, y + 44 + 16 * (seq_along(strwrap(t$q, 24)) - 1), strwrap(t$q, 24)), collapse = ""),
    paste(sprintf('<text x="%g" y="%g" font-size="14" font-weight="700" text-anchor="middle">%s</text>', x + 90, y + 92 + 16 * (seq_along(strwrap(t$model, 18)) - 1), strwrap(t$model, 18)), collapse = ""),
    if (state == "dim") "</g>" else "")
}

# Kadr 1: wszystkie kafle zwykłe.
i10p4_svg_1 <- function() {
  tiles <- vapply(seq_along(i10p4_tiles), i10p4_tile, character(1), state = "plain")
  i10p_svg(800, 320, "Osiem kafli: osiem pytań kursu i osiem modeli.", paste(tiles, collapse = ""))
}

# Kadr 2: kafle 2, 7, 8 wyróżnione; linie do drzewa z trzema wynikami.
i10p4_svg_2 <- function() {
  sel <- i10p4_selected
  tiles <- vapply(seq_along(i10p4_tiles), function(k)
    i10p4_tile(k, if (k %in% sel) "hit" else "dim"), character(1))
  vals <- c(miss = i10p_num(i10p4_m$miss, 3), fan = i10p_p(i10p4_m$fan_r),
            sys = i10p_p(i10p4_m$system_r), top = i10p_p(i10p4_m$top))
  links <- paste0(
    # kafel 2 (wiersz 1): w dół przez szczelinę między wierszami, potem w szczelinę kolumny 2/3
    '<path class="i10p-link" d="M300,130 V160 H400 V350"/>',
    '<path class="i10p-link" d="M500,310 V350"/>',
    '<path class="i10p-link" d="M700,310 V350"/>',
    sprintf('<text class="i10p-mono i10p-subtle" x="392" y="176" font-size="12" text-anchor="end">1 − czułość = %s</text>', vals[["miss"]]),
    sprintf('<text class="i10p-mono i10p-subtle" x="492" y="334" font-size="12" text-anchor="end">R(t) = %s</text>', vals[["fan"]]),
    sprintf('<text class="i10p-mono i10p-subtle" x="692" y="334" font-size="12" text-anchor="end">R<tspan baseline-shift="sub" font-size="75%%">sys</tspan> = %s</text>', vals[["sys"]]))
  box <- paste0(
    sprintf('<rect class="i10p-box-hit" x="10" y="350" width="780" height="70" rx="8"/>'),
    '<text x="400" y="378" font-size="15" font-weight="700" text-anchor="middle">Drzewo ochrony termicznej Bananpolu</text>',
    sprintf('<text class="i10p-mono" x="400" y="406" font-size="14" text-anchor="middle">P(TOP) = %s</text>', vals[["top"]]))
  i10p_svg(800, 430, "Trzy wyniki trafiają do drzewa ochrony termicznej: przeoczenia detektora, czas życia wentylatora i struktura układu.",
    paste(tiles, collapse = ""), links, box)
}

i10p_4_ui <- i10p_frames_ui("P4", "domknięcie (mapa kursu)", "Mapa kursu: osiem pytań, osiem modeli",
  list(
    list(name = "Osiem pytań",
      text = "Każde pytanie kursu ma swój model. Wybór zaczyna się od pytania, nie od danych.",
      read = NULL),
    list(name = "Trzy do drzewa",
      text = "Do drzewa trafiają wyniki trzech modeli: przeoczenia detektora, czas życia wentylatora i struktura układu.",
      read = NULL)
  ),
  function(i) if (i == 1) i10p4_svg_1() else i10p4_svg_2())
