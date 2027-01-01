# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa rb: P2, P3, P4 ----------------------
#
#   i10p_2_ui — „Cztery okresy pracy na diagramie zdarzeń” (P2), scena JS „diagram”
#               (modules/proto_rb.js): student wskazuje miejsce okresu na diagramie
#               z kołami I, D, S; pole TOP = I ∩ (D ∪ S) jest wyróżnione.
#   i10p_3_ui — Scena „Awaria to nie brak gotowości” (P3), scena JS „rok”
#               (modules/proto_rb.js): suwak dnia przegrzania na osi roku,
#               okna niesprawności z i10p3_cfg (dane scenariusza, nie model).
#   i10p_4_ui — Scena „Osiem pytań, osiem modeli” (P4), 2 kadry policzone w R:
#               mapa kursu i drzewo Bananpolu z trzema wynikami; liczby z i10p_mission().
# Wymaga: stop_proto_common.R (i10p_cfg, i10p_mission, i10p_frames_ui, i10p_scene_ui),
# sceny.js (window.lcI10) i proto_rb.js (scena „rok”).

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
# P3 — AWARIA TO NIE NIEDOSTĘPNOŚĆ
# ============================================================================

# Okna niesprawności (dni od–do) wentylatorów A i B; oś roku 0–days.
# Dane scenariusza do sceny „rok” (modules/proto_rb.js), nie model Bananpolu.
i10p3_cfg <- list(days = 365, day = 68, a = list(c(60, 75), c(200, 230)), b = list(c(215, 222)))

i10p_3_ui <- i10p_scene_ui("P3", "przypadek brzegowy", "Awaria a brak gotowości: definicja zdarzenia", "rok", i10p3_cfg,
  tags$div(class = "i10p-nav",
    i10p_slider("i10p3_day", "Chwila przegrzania: dzień", 1, i10p3_cfg$days, i10p3_cfg$day, 1)),
  i10p_out("stage"), i10p_out("status"),
  lc_caption("Oś roku jest ilustracją, nie danymi Bananpolu."))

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
