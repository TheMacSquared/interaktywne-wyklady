risk_root <- Sys.getenv("ANALIZA_RYZYKA_ROOT", unset = "")
if (!nzchar(risk_root)) {
  risk_root <- normalizePath(file.path(testthat::test_path(), "..", ".."),
    mustWork = TRUE
  )
}

app_dir <- file.path(risk_root, "01-jezyk-ryzyka")

expected_apps <- c(
  "01-jezyk-ryzyka" = 6L,
  "02-warunki" = 7L,
  "03-alarm-i-prawda" = 6L,
  "04-wiele-prob" = 6L,
  "05-do-zdarzenia" = 6L,
  "06-zmiennosc-i-prog" = 9L,
  "07-czas-zycia" = 9L,
  "08-niezawodnosc-systemu" = 9L,
  "09-drzewo-bledow" = 10L,
  "10-model-do-decyzji" = 5L
)

load_lecture_helpers <- function() {
  env <- new.env(parent = globalenv())
  env$app_dir <- app_dir
  sys.source(file.path(dirname(risk_root), "shared", "palette.R"), envir = env)
  sys.source(file.path(app_dir, "modules", "helpers.R"), envir = env)
  env
}
