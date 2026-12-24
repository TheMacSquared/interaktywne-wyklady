# Macierz jako przekształcenie
# Plan rozdziałów: narracja, widgety i formalizm (modules/szkic.R).

library(shiny)
library(ggplot2)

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

source(file.path(shared_root, "palette.R"),         local = TRUE)
source(file.path(shared_root, "theme_upwr.R"),      local = TRUE)
source(file.path(shared_root, "shared.R"),          local = TRUE)
source(file.path(shared_root, "lecture_layout.R"),  local = TRUE)
source(file.path(shared_root, "lc_stat_figures.R"), local = TRUE)
source(file.path(shared_root, "lc_draft.R"),        local = TRUE)
source(file.path(shared_root, "lc_sketch.R"),       local = TRUE)
source(file.path(project_root, "R", "plane.R"),     local = TRUE)

# ============================================================================
# MODUŁY
# ============================================================================

source(file.path(app_dir, "modules", "szkice.R"), local = TRUE)
source(file.path(app_dir, "modules", "szkic.R"),  local = TRUE)

ui <- lecture_page(
  lecture_id    = "macierz-jako-przeksztalcenie",
  lecture_num   = "06",
  lecture_title = "Macierz jako przekształcenie",
  module_label  = "Algebra liniowa",
  chapters      = .chapters,
  header_extras = tagList(
    lc_proto_assets(shared_root, app_dir),
    tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/echarts/6.1.0/echarts.min.js"),
    includeScript(file.path(shared_root, "lc_charts.js")),
    includeScript(file.path(shared_root, "lc_stat_figures.js")),
    includeScript(file.path(project_root, "R", "plane.js")),
    includeScript(file.path(app_dir, "modules", "figures.js")),
    lc_sf_styles()
  )
)
