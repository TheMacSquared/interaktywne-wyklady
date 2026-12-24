# Projekt grupowy I: temat, dane, hipotezy i plan analizy
# Mini-wykład przygotowujący do pierwszego etapu projektu grupowego.

library(shiny)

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

# ============================================================================
# MODUŁY
# ============================================================================

source(file.path(shared_root, "lc_story.R"), local = TRUE)
source(file.path(app_dir, "modules", "helpers.R"), local = TRUE)
source(file.path(app_dir, "modules", "panels.R"), local = TRUE)
source(file.path(app_dir, "modules", "pingwiny.R"), local = TRUE)
source(file.path(app_dir, "modules", "schronisko.R"), local = TRUE)
source(file.path(app_dir, "modules", "telefon.R"), local = TRUE)
source(file.path(app_dir, "modules", "visuals.R"), local = TRUE)
source(file.path(app_dir, "modules", "prototypes.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch1_etapy.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch2_zrodla.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch3_hipotezy.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch4_plan.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch5_klopoty.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch6_model_jezykowy.R"), local = TRUE)

.chapters <- list(ch1_ui, ch2_ui, ch3_ui, ch4_ui, ch5_ui, ch6_ui)

ui <- lecture_page(
  lecture_id    = "projekt-grupowy-1",
  lecture_num   = "08",
  lecture_title = "Projekt grupowy I. Temat, dane i hipotezy",
  module_label  = "Statystyka",
  chapters      = .chapters,
  header_extras = tagList(
    pg_styles,
    tags$script(HTML(paste(readLines(file.path(app_dir, "modules", "folds.js")), collapse = "\n"))),
    tags$style(HTML(paste(readLines(file.path(app_dir, "modules", "visuals.css")), collapse = "\n"))),
    tags$style(HTML(paste(readLines(file.path(app_dir, "modules", "prototypes.css")), collapse = "\n"))),
    # Style paneli narracyjnych (modules/panels.R).
    tags$style(HTML(paste(readLines(file.path(app_dir, "modules", "panels.css"), warn = FALSE),
                          collapse = "\n")))
  )
)
