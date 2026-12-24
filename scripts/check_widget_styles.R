#!/usr/bin/env Rscript
# Sprawdza też CSS osadzony w R i kontrolki składane przez JS po zmianie stanu.
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
root <- dirname(dirname(normalizePath(script)))
courses <- file.path(root, c("statystyka", "analiza-ryzyka", "algebra-liniowa", "analiza-matematyczna"))
lectures <- unlist(lapply(courses, list.dirs, recursive = FALSE))
lectures <- lectures[file.exists(file.path(lectures, "app.R"))]
files <- list.files(c(file.path(root, "shared"), file.path(courses, "R"), lectures),
                    pattern = "[.](R|css|js)$", recursive = TRUE, full.names = TRUE)
rules <- c(
  "Stare klasy kontrolek" = "\\b(lc-btn-[a-z-]+|step-buttons|lc-fs-btxt|s8b-btn|lc-zoom-plot-wrap|lc-plot-fullscreen-wrap)\\b",
  "Klasy Bootstrapa na klawiszu" = "class\\s*=\\s*['\"]btn(?:\\s|['\"])",
  "Stara tabela" = "\\blc-table(?:-(?:striped|bordered|sm))?(?![\\w-])",
  "Podwójna linia pod nagłówkiem" = "border-bottom\\s*:[^;{}]*\\bdouble\\b",
  "Lokalny styl aktywnego klawisza" = "[.]lc-(?:action(?![.]is-icon)|seg)\\b[^{}]*aria-pressed[^{}]*\\{[^}]*background\\s*:",
  "Obramowanie wykresu" = "[.]lc-sf-chart\\s*\\{[^{}]*border-block\\s*:"
)
issues <- character()
for (path in files) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  # Łączymy nagłówek reguły z pierwszą deklaracją, także po złamaniu wiersza.
  start <- grep("[{] *$", lines)
  start <- start[start < length(lines)]
  lines[start] <- paste(lines[start], lines[start + 1L])
  for (name in names(rules)) {
    idx <- grep(rules[[name]], lines, perl = TRUE)
    if (length(idx)) issues <- c(issues, sprintf("%s:%d  %s", substring(path, nchar(root) + 2), idx, name))
  }
}
cat(sprintf("Wykłady: %d, pliki: %d, naruszenia: %d\n", length(lectures), length(files), length(issues)))
if (length(issues)) {
  writeLines(issues)
  quit(status = 1L)
}
