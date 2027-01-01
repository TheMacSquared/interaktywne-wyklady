# PROTOTYPY PUNKTÓW STOP (2026-11-14) — drzewo, interwencje, scenariusze, kryterium ----
#
#   i10p_13b_ui — Scena „Miejsce każdego działania w drzewie błędów” (P13B): scena JS „drzewo”.
#   i10p_15_ui  — Przypadek brzegowy „Ranking się odwraca” (P15): rycina lcSF i10_odwrocenie.
#   i10p_16_ui  — Piaskownica „Ranking to nie kryterium” (P16): rycina lcSF i10_kryterium.
# Wszystkie liczby liczy JS (lcI10.util.mission) z parametrów i10p_cfg w data-config.
# Wymaga: stop_proto_common.R, R/lc_stat_figures.R, modules/proto_rd.js.

i10pd_model_seg <- function(id, selected = "exp") lc_segmented(id, "Model wentylatora",
  c("Wykładniczy" = "exp", "Weibull" = "weibull"), selected = selected, toggle = "vertical")

# ============================================================================
# P13B — KTÓRE MIEJSCE DRZEWA ZMIENIA DZIAŁANIE (scena „drzewo”)
# ============================================================================

i10p13b_notes <- c(
  detector = "Lepszy czujnik zmniejsza o połowę liczbę przy kole D. Częściej zawodzi jednak chłodzenie (koło S), więc ryzyko prawie się nie zmienia.",
  prevention = "Ograniczenie źródła ciepła zmniejsza o połowę liczbę przy kole I. Przez P(I) mnożymy całą resztę drzewa, więc ryzyko też spada o połowę.",
  power = "Drugie, niezależne zasilanie wzmacnia element, który i tak rzadko zawodzi. Liczba przy kole S maleje niewiele.",
  fan = "Dodatkowy wentylator wzmacnia najsłabsze miejsce układu chłodzenia, więc liczba przy kole S wyraźnie maleje.")
stopifnot(setequal(names(i10p13b_notes), vapply(i10p_cfg$interventions, function(x) x$id, "")))

i10p13b_variants <- c(
  list(list(label = "Bez działania", intervention = "none",
    note = "Wybierz działanie i sprawdź, które miejsce drzewa się zmieni.")),
  lapply(i10p_cfg$interventions, function(x) list(label = x$label, intervention = x$id, note = i10p13b_notes[[x$id]])))

i10p_13b_ui <- i10p_scene_ui("P13B", "scena", "Miejsce każdego działania w drzewie błędów", "drzewo",
  c(i10p_cfg, list(variants = i10p13b_variants)),
  tags$style(HTML("
    .i10re-event.is-hit { fill: #ffce88; stroke: #d7633c; stroke-width: 2.6; }
    .i10rd-block { fill: #fffdf8; stroke: #142842; stroke-width: 1.4; }
    .i10rd-block.is-added { fill: #ffce88; stroke: #d7633c; stroke-width: 2.6; }
  ")),
  tags$div(class = "i10p-nav", i10p_seg("variant", "Działanie",
    setNames(as.character(seq_along(i10p13b_variants) - 1L), vapply(i10p13b_variants, function(v) v$label, "")))),
  i10p_out("stage"), i10p_out("read"), proto = FALSE)

# ============================================================================
# P15 — RANKING SIĘ ODWRACA
# ============================================================================

i10p_15_ui <- i10p_panel("P15", "scena", "Odwrócenie rankingu dwóch najlepszych działań",
  lc_sf_figure("i10_odwrocenie",
    control = list(i10pd_model_seg("i10p15_model", "weibull"),
      lc_sf_slider("i10p15_u", "O ile dane są gorsze (u)", 0, i10p_cfg$u_max, i10p_cfg$u, 0.01)),
    toolbar = lc_readouts(i10p_read("prev", "Ograniczenie źródła ciepła", "#d7633c"), i10p_read("fan", "Dodatkowy wentylator", "#3f8ea0"),
      i10p_read("eff", "Skuteczność ograniczenia"), i10p_read("win", "Mniejsze ryzyko daje")),
    ratio = "2.2/1", max_height = "380px", legend = TRUE,
    config = c(i10p_cfg, list(axis = i10p_cfg$top_axis * 0.75, pair = c("prevention", "fan"))),
    after = lc_caption("Bazowo zakładamy, że ograniczenie źródła ciepła usuwa połowę przegrzań. Im gorsze dane, tym mniejsza jest ta skuteczność.")),
  proto = FALSE)

# ============================================================================
# P16 — RANKING TO NIE KRYTERIUM
# ============================================================================

i10p_16_ui <- i10p_panel("P16", "piaskownica", "Ranking opcji a kryterium decyzji",
  lc_sf_figure("i10_kryterium",
    control = list(lc_sf_slider("i10p16_limit", "Demonstracyjny limit P(TOP) na okres pracy", 0.0005, 0.003, i10p_cfg$limit, 0.0001)),
    toolbar = lc_readouts(i10p_read("best", "Najlepsza w budżecie"), i10p_read("worst", "Jej najgorszy scenariusz"),
      i10p_read("verdict", "Kryterium", upwr_accent)),
    ratio = "2.4/1", max_height = "340px", legend = TRUE,
    config = i10p_cfg,
    after = lc_caption(sprintf("Model wykładniczy, okres pracy %s %s, budżet %s, zakres u = %s. Z limitem porównujemy najgorszy z rozpatrzonych scenariuszy, czyli prawy koniec odcinka.",
      i10p_cfg$time, i10p_cfg$unit, i10p_cfg$budget, i10p_cfg$u)))
)
