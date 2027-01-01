# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa rg: dodatek (kontrola partii) i odnowa ----
#
#   i10p_6a_ui — Piaskownica „Zero wad w n kontrolach” (P6A): krzywa (1 − p)ⁿ, poziom
#                1 − conf i górna granica p przy zerze wad (wzór 4.8).
#   i10p_6b_ui — Pojęcie „Dziesięć razy niżej, dziesięć razy więcej” (P6B): granica
#                jako funkcja n na osiach logarytmicznych; prosta reguły trzech.
#   i10p_8_ui  — Scena „Wymiana wentylatorów w ciągu 3000 h pracy” (P8): oś czasu trzech
#                polityk (rysunek z R) i krzywe, model Weibulla i wykładniczy.
# Ryciny lcSF (ECharts) rejestrowane w modules/proto_rg.js: i10_zero, i10_zero_n, i10_odnowa.
# Wymaga: stop_proto_common.R (i10p_cfg, i10p_panel, i10p_read), R/lc_stat_figures.R,
# stop_proto_rb.R (i10p3_fan), shared/lc_story.R (rs_*).

# Poziom ufności granicy (wzór 4.8). Brak go w i10p_cfg, więc trzymany tu,
# a przekazywany do JS w config (nie wpisujemy go w kodzie rysunku w JS).
i10p6_conf <- 0.95
# Zakres osi p w P6A (stała oś; górna granica osi p).
i10p6a_pmax <- 0.3
# Zakres osi p w P6B: od 0.001 do 1 (granice osi logarytmicznej).
i10p6b_p_axis <- c(0.001, 1)

# ============================================================================
# P6A — PIASKOWNICA „ZERO WAD W n KONTROLACH”
# ============================================================================

i10p_6a_ui <- i10p_panel("P6A", "piaskownica", "Górna granica p przy zerze wad w n kontrolach",
  lc_sf_figure("i10_zero",
    control = list(lc_sf_slider("i10p6a_n", "Liczba kontroli bez wady n", 10, 1000, 100, 10)),
    toolbar = lc_readouts(
      i10p_read("up", "Górna granica 95% dla p", upwr_accent),
      i10p_read("r3", "Reguła trzech 3/n")),
    ratio = "2.2/1", max_height = "360px", legend = TRUE,
    config = list(conf = i10p6_conf, p_max = i10p6a_pmax),
    after = lc_caption("Im więcej kontroli bez wady, tym węższy pas wartości p, których wynik nie wyklucza. Zero wad nigdy nie daje granicy równej zero.")))

# ============================================================================
# P6B — POJĘCIE „DZIESIĘĆ RAZY NIŻEJ, DZIESIĘĆ RAZY WIĘCEJ”
# ============================================================================

i10p_6b_ui <- i10p_panel("P6B", "pojęcie", "Reguła trzech: granica p a liczba kontroli n",
  lc_sf_figure("i10_zero_n",
    control = list(lc_sf_slider("i10p6b_n", "Liczba kontroli bez wady n", 10, 1000, 100, 10)),
    toolbar = lc_readouts(
      i10p_read("up", "Górna granica 95% dla p", upwr_accent),
      i10p_read("r3", "Reguła trzech 3/n")),
    ratio = "2.2/1", max_height = "360px", legend = TRUE,
    config = list(conf = i10p6_conf, marks = c(10, 100, 1000), p_axis = i10p6b_p_axis),
    after = lc_caption("Obie osie są logarytmiczne. Dziesięć razy niższa granica wymaga dziesięć razy większej próby.")))

# ============================================================================
# P8 — SCENA „WYMIANA WENTYLATORÓW W CIĄGU 3000 h”
# ============================================================================

# Kolory trzech polityk; te same w proto_rg.js (bez wymiany: atrament motywu).
i10p8_cols <- c(rs_col$night, rs_col$rust, rs_col$teal)
i10p8_names <- c("bez wymiany", paste("wymiana co", c(i10p_cfg$time, i10p_cfg$time / 2), i10p_cfg$unit))

# Oś czasu: jeden pasek to jeden wentylator, ciemnieje z wiekiem.
i10p8_timeline <- local({
  total <- i10p_cfg$time_max; x0 <- 196; w <- 440
  counts <- as.integer(total / c(total, i10p_cfg$time, i10p_cfg$time / 2))
  words <- c("1 wentylator", "3 wentylatory", "6 wentylatorów")
  stopifnot(identical(counts, c(1L, 3L, 6L)))
  rows <- vapply(1:3, function(k) {
    y <- 22 + (k - 1) * 58; n <- counts[k]; len <- w / n
    paste0(
      sprintf('<defs><linearGradient id="i10p8-g%d"><stop offset="0" stop-color="%s" stop-opacity=".22"/><stop offset="1" stop-color="%s"/></linearGradient></defs>',
        k, i10p8_cols[k], i10p8_cols[k]),
      rs_text(20, y + 25, i10p8_names[k], 15, rs_col$night, 600, "start"),
      rs_series(seq_len(n) - 1, function(j) paste0(
        sprintf('<rect x="%g" y="%g" width="%g" height="38" rx="5" fill="url(#i10p8-g%d)" stroke="%s" stroke-width="1.5"/>', x0 + j * len + 2, y, len - 4, k, i10p8_cols[k]),
        rs_at(x0 + j * len + 21, y + 19, i10p3_fan(0, 0, ""), sx = .33))),
      rs_text(x0 + w + 16, y + 25, words[k], 15, rs_col$night, 700, "start"))
  }, "")
  ticks <- seq(0, total, by = i10p_cfg$time)
  i10p_svg(800, 224, "Trzy polityki na osi 3000 h: jeden wentylator bez wymiany, trzy przy wymianie co 1000 h, sześć przy wymianie co 500 h.",
    rs_box(0, 0, 800, 224, "#fbf1da", 8), rows,
    rs_text(x0 + w * ticks / total, 212, paste(ticks, "h"), 13, rs_col$night, 400))
})

i10p_8_ui <- i10p_panel("P8", "scena", "Wymiana wentylatorów w ciągu 3000 h pracy",
  i10p8_timeline,
  lc_caption("Jeden pasek to jeden wentylator. Im ciemniejszy, tym wentylator jest starszy."),
  lc_sf_figure("i10_odnowa",
    control = lc_segmented("i10p8_model", "Jak psuje się wentylator",
      c("Zużywa się (Weibull)" = "weibull", "Psuje się przypadkowo (wykładniczy)" = "exp")),
    toolbar = lc_readouts(
      i10p_read("a", "Bez wymiany", "var(--upwr-ink)"),
      i10p_read("b", paste0("Wymiana co ", i10p_cfg$time, " ", i10p_cfg$unit), i10p8_cols[2]),
      i10p_read("c", paste0("Wymiana co ", i10p_num(i10p_cfg$time / 2, 0), " ", i10p_cfg$unit), i10p8_cols[3])),
    ratio = "2.4/1", max_height = "320px", legend = TRUE, selected = "weibull",
    notes = list(
      weibull = lc_caption("Nowy wentylator psuje się rzadko, więc każda wymiana wyraźnie spowalnia spadek. Im częstsza wymiana, tym większa szansa na 3000 h bez awarii."),
      exp = lc_caption("Trzy krzywe się pokrywają. Gdy wiek nie ma znaczenia, nowy wentylator nie jest lepszy od używanego i wymiana nic nie daje.")),
    config = c(i10p_cfg, list(periods = c(i10p_cfg$time, i10p_cfg$time / 2)))))
