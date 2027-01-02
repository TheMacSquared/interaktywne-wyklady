# PUNKTY STOP — odnowa (rozdział 2) ------------------------------------------------------
#
#   i10p_8_ui  — Scena „Wymiana wentylatorów w ciągu 3000 h pracy” (P8): oś czasu trzech
#                polityk (rysunek z R) i krzywe, model Weibulla i wykładniczy.
# Ryciny lcSF (ECharts) rejestrowane w modules/proto_rg.js: i10_odnowa.
# Wymaga: stop_proto_common.R (i10p_cfg, i10p_panel, i10p_read), R/lc_stat_figures.R,
# stop_proto_rb.R (i10p3_fan), shared/lc_story.R (rs_*).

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

i10p_8_ui <- i10p_panel("P8", "Scena", "Wymiana wentylatorów w ciągu 3000 h pracy", proto = FALSE,
  i10p8_timeline,
  lc_caption("Jeden pasek to jeden wentylator. Im ciemniejszy, tym wentylator jest starszy."),
  lc_sf_figure("i10_odnowa",
    control = lc_segmented("i10p8_model", "Model wentylatora",
      c("Weibull" = "weibull", "Wykładniczy" = "exp")),
    toolbar = lc_readouts(
      i10p_read("a", "Bez wymiany", "var(--upwr-ink)"),
      i10p_read("b", paste0("Wymiana co ", i10p_cfg$time, " ", i10p_cfg$unit), i10p8_cols[2]),
      i10p_read("c", paste0("Wymiana co ", i10p_num(i10p_cfg$time / 2, 0), " ", i10p_cfg$unit), i10p8_cols[3])),
    ratio = "2.4/1", max_height = "320px", legend = TRUE, selected = "weibull",
    notes = list(
      weibull = lc_caption("Nowy wentylator psuje się rzadko, więc każda wymiana wyraźnie spowalnia spadek. Im częstsza wymiana, tym większa szansa na 3000 h bez awarii."),
      exp = lc_caption("Trzy krzywe się pokrywają. Gdy wiek nie ma znaczenia, nowy wentylator nie jest lepszy od używanego i wymiana nic nie daje.")),
    config = c(i10p_cfg, list(periods = c(i10p_cfg$time, i10p_cfg$time / 2)))))
