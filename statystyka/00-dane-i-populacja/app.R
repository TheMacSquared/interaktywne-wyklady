# Dane i populacja
# Wykład wprowadzający: obserwacja, zmienna, populacja, próba, parametr i statystyka

library(shiny)
library(ggplot2)
library(dplyr)

# ============================================================================
# BOOTSTRAP PROJEKTU
# ============================================================================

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

lc_apply_ggplot_defaults()

# ============================================================================
# MODUŁY
# ============================================================================

source(file.path(project_root, "los-stat", "poradniki.R"), local = TRUE)
source(file.path(app_dir, "modules", "helpers.R"),            local = TRUE)
source(file.path(app_dir, "modules", "historia.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch0_wprowadzenie.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch1_obserwacje.R"),     local = TRUE)
source(file.path(app_dir, "modules", "ch2_populacja.R"),      local = TRUE)
source(file.path(app_dir, "modules", "ch3_parametr.R"),       local = TRUE)
source(file.path(app_dir, "modules", "ch4_przypadek.R"),          local = TRUE)
source(file.path(app_dir, "modules", "ch5_opis_wnioskowanie.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch6_formuly.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch7_warunki.R"), local = TRUE)
source(file.path(app_dir, "modules", "pojecia.R"), local = TRUE)

.chapters <- list(ch0_ui, ch1_ui, ch2_ui, ch3_ui, ch4_ui, ch5_ui, ch6_ui, ch7_ui)

source(file.path(shared_root, "prototypy", "panels.R"), local = TRUE)

ui <- lecture_page(
  lecture_id    = "dane-i-populacja",
  lecture_num   = "00",
  lecture_title = "Dane i populacja",
  module_label  = "Statystyka",
  chapters      = .chapters,
  # Szuflada pojęć i wzorów (modules/pojecia.R, shared/lc_drawer.js).
  drawer = dane_drawer,
  # Sceny SVG (worek, herbata, latarka): rozdz. 3 i 4
  header_extras = tagList(
    prototype_assets("00", shared_root),
    tags$style(HTML(paste(readLines(file.path(app_dir, "modules", "scenes.css"), warn = FALSE), collapse = "\n"))),
    includeScript(file.path(project_root, "R", "story_art.js")),
    includeScript(file.path(app_dir, "modules", "scenes.js")),
    includeScript(file.path(app_dir, "modules", "warunki.js"))
  )
)
