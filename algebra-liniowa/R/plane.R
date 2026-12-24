# Kontrolki i miejsca na wzory wspólne dla wykładów algebry (rysunek: plane.js).

.al_sub <- c("₁", "₂", "₃")

# Suwaki wpisów macierzy w układzie macierzy; id: <prefix>_11, <prefix>_12, …
al_matrix_sliders <- function(prefix, init, min = -2, max = 2, step = 0.1,
                              symbol = "a", title = NULL) {
  tags$div(class = "al-entries", role = "group",
    `aria-label` = if (is.null(title)) "Wpisy macierzy" else title,
    style = paste0("--al-cols:", ncol(init)),
    if (!is.null(title)) tags$div(class = "al-entries-title", title),
    lapply(seq_len(nrow(init)), function(i) lapply(seq_len(ncol(init)), function(j)
      lc_sf_slider(sprintf("%s_%d%d", prefix, i, j), paste0(symbol, .al_sub[i], .al_sub[j]),
                   min, max, init[i, j], step))))
}

# Wzór wypełniany przez rycinę (plane.js, formula()).
al_live_formula <- function(key = "wzor") {
  tags$div(class = "lc-formula-box al-live", `data-al` = key)
}
