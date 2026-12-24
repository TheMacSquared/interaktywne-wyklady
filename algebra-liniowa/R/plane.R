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

# Macierz do wpisania: pola w nawiasach, te same id co suwaki (<prefix>_11, …).
# Dla wielu wpisów i dokładnych wartości; suwaki zostają tam, gdzie liczy się
# płynna zmiana. Obsługa pól: plane.js (fields()).
al_matrix_input <- function(prefix, init, min = -9, max = 9, step = 1, name = "A") {
  tags$div(class = "al-input lc-sf-ctl", id = prefix, role = "group", `aria-label` = paste("Macierz", name),
    tags$span(class = "al-input-name", name, " ="),
    tags$span(class = "al-mat", style = paste0("--al-cols:", ncol(init)),
      lapply(seq_len(nrow(init)), function(i) lapply(seq_len(ncol(init)), function(j)
        tags$input(id = sprintf("%s_%d%d", prefix, i, j), type = "text", class = "al-field",
          value = sub("-", "−", format(init[i, j]), fixed = TRUE), autocomplete = "off",
          `data-min` = min, `data-max` = max, `data-step` = step,
          title = sprintf("Liczba od −%s do %s; strzałki ↑ ↓ zmieniają o %s", abs(min), max, sub(".", ",", step, fixed = TRUE)),
          `aria-label` = paste0(name, ", wiersz ", i, ", kolumna ", j))))))
}

# Wzór wypełniany przez rycinę (plane.js, formula()).
al_live_formula <- function(key = "wzor") {
  tags$div(class = "lc-formula-box al-live", `data-al` = key)
}
