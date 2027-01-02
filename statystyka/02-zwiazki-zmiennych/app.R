# Związki dwóch zmiennych
# Opis związku według typów zmiennych: tabela krzyżowa, grupy, korelacja

library(shiny)
library(ggplot2)
library(dplyr)
library(jsonlite)

# ============================================================================
# BOOTSTRAP PROJEKTU
# ============================================================================

# Ustal katalog aplikacji niezaleznie od sposobu uruchomienia
.find_app_dir <- function() {
  # Katalog aplikacji rozpoznajemy po tym, że jego rodzic zawiera R/course.R.
  has_project_root <- function(dir) {
    file.exists(file.path(dirname(dir), "R", "course.R"))
  }

  candidates <- character(0)
  # 1) ofile w stosie wywołań (source())
  for (i in seq_len(sys.nframe())) {
    ofile <- sys.frame(i)$ofile
    if (!is.null(ofile)) candidates <- c(candidates, dirname(normalizePath(ofile)))
  }
  # 2) Rscript --file=...
  file_arg <- grep("--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) > 0) {
    candidates <- c(candidates, dirname(normalizePath(sub("--file=", "", file_arg[[1]]))))
  }
  # 3) Katalog roboczy — scripts/build_static.R ustawia go na katalog wykładu.
  candidates <- c(candidates, getwd())

  # Pierwszy kandydat leżący w projekcie; gdy żaden nie pasuje, zachowaj stare zachowanie.
  # Bez tego uruchomienie przez wrapper (np. rozszerzenie Shiny dla VS Code) trafia do
  # katalogu wrappera, bo --file= wskazuje jego skrypt, a nie app.R.
  valid <- Filter(has_project_root, candidates)
  if (length(valid) > 0) valid[[1]] else candidates[[1]]
}
app_dir <- .find_app_dir()
project_root <- dirname(app_dir)
shared_root <- file.path(dirname(project_root), "shared")

source(file.path(project_root, "R", "course.R"), local = TRUE)

source(file.path(shared_root, "palette.R"),        local = TRUE)
source(file.path(shared_root, "theme_upwr.R"),     local = TRUE)
source(file.path(shared_root, "shared.R"),         local = TRUE)
source(file.path(shared_root, "lecture_layout.R"), local = TRUE)
source(file.path(shared_root, "lc_story.R"), local = TRUE)
source(file.path(project_root, "R", "ankieta.R"),        local = TRUE)
source(file.path(shared_root, "lc_stat_figures.R"), local = TRUE)
# Ankieta w przeglądarce (window.lc01Survey): ten sam eksport co w wykładzie 01.
source(file.path(project_root, "01-typy-danych", "modules", "survey_data.R"), local = TRUE)

lc_apply_ggplot_defaults()

addResourcePath("assets", file.path(app_dir, "assets"))

# ============================================================================
# MODUŁY
# ============================================================================

source(file.path(project_root, "los-stat", "poradniki.R"), local = TRUE)
source(file.path(app_dir, "modules", "helpers.R"),             local = TRUE)
source(file.path(app_dir, "modules", "historia.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch0_wprowadzenie.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch1_mapa.R"),            local = TRUE)
source(file.path(app_dir, "modules", "ch2_dwie_jakosciowe.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch3_grupy.R"),           local = TRUE)
source(file.path(app_dir, "modules", "ch4_korelacja.R"),       local = TRUE)
source(file.path(app_dir, "modules", "ch5_pulapki.R"),         local = TRUE)
source(file.path(app_dir, "modules", "pojecia.R"), local = TRUE)

.chapters <- list(ch0_ui, ch1_ui, ch2_ui, ch3_ui, ch4_ui, ch5_ui)

source(file.path(shared_root, "prototypy", "panels.R"), local = TRUE)

ui <- lecture_page(
  lecture_id    = "zwiazki-zmiennych",
  lecture_num   = "02",
  lecture_title = "Związki dwóch zmiennych",
  module_label  = "Statystyka",
  chapters      = .chapters,
  # Szuflada pojęć i wzorów (modules/pojecia.R, shared/lc_drawer.js).
  drawer = zwiazki_drawer,
  # Sceny SVG (kontrola drogowa, pensje w branżach, staż a pensja): rozdz. 2–4.
  # ECharts do wykresów rozrzutu („Siła korelacji”, „r nie zależy od nachylenia”, „Wpływ wartości odstającej na r”, „Paradoks Simpsona”): scatter_charts.js;
  # tabela krzyżowa i pudełka w grupach („Tabela krzyżowa”, „Zmienna ilościowa w grupach”): survey_charts.js.
  header_extras = tagList(
    prototype_assets("02", shared_root),
    tags$style(HTML(paste(readLines(file.path(app_dir, "modules", "scenes.css"), warn = FALSE), collapse = "\n"))),
    includeScript(file.path(project_root, "R", "story_art.js")),
    includeScript(file.path(app_dir, "modules", "scenes.js")),
    tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/echarts/6.1.0/echarts.min.js"),
    includeScript(file.path(shared_root, "lc_charts.js")),
    includeScript(file.path(app_dir, "modules", "scatter_charts.js")),
    # Ryciny na danych ankiety liczone w przeglądarce („Tabela krzyżowa”, „Zmienna ilościowa w grupach”):
    # dane i rachunki jak w wykładzie 01 (survey_data.R, chart_utils.js),
    # rysunek: wspólny silnik lc_stat_figures.js.
    lc01_survey_script(),
    includeScript(file.path(project_root, "01-typy-danych", "modules", "chart_utils.js")),
    includeScript(file.path(shared_root, "lc_stat_figures.js")),
    includeScript(file.path(app_dir, "modules", "survey_charts.js")),
    lc_sf_styles(),
    tags$style(HTML("
      .lc-scat-canvas { position: relative; aspect-ratio: 1.8 / 1; touch-action: none; }
      .lc-scat-canvas > .lc-ec { position: absolute; inset: 0; }
      .lc-outlier .lc-scat-canvas, .lc-simpson .lc-scat-canvas { aspect-ratio: 1.7 / 1; }
      @media (max-width: 640px) { .lc-scat-canvas, .lc-outlier .lc-scat-canvas, .lc-simpson .lc-scat-canvas { aspect-ratio: 1.15 / 1; } }
      .lc-scat [hidden] { display: none !important; }
    "))
  )
)
