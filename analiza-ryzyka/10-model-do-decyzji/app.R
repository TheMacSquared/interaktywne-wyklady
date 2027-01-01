# 10-model-do-decyzji — pełny szkic wykładu

library(shiny)
library(ggplot2)
library(dplyr)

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

source(file.path(shared_root, "palette.R"), local = TRUE)
source(file.path(shared_root, "theme_upwr.R"), local = TRUE)
source(file.path(shared_root, "shared.R"), local = TRUE)
source(file.path(shared_root, "lecture_layout.R"), local = TRUE)
source(file.path(project_root, "R", "bananpol.R"), local = TRUE)
source(file.path(project_root, "R", "risk_math.R"), local = TRUE)
source(file.path(project_root, "R", "risk_block.R"), local = TRUE)
source(file.path(shared_root, "lc_story.R"), local = TRUE)
source(file.path(shared_root, "lc_stat_figures.R"), local = TRUE)
# Prototypy punktów stop (PUNKTY-STOP-PROPOZYCJA.md): wspólne narzędzia, potem
# pliki rozdziałów; block.R wpina obiekty przez i10p_get().
source(file.path(app_dir, "modules", "stop_proto_common.R"), local = TRUE)
.proto_groups <- c("ra", "rb", "rc", "rd", "re", "rf", "rg", "rh", "ri")
for (.f in .proto_groups) {
  source(file.path(app_dir, "modules", paste0("stop_proto_", .f, ".R")), local = TRUE)
}
source(file.path(app_dir, "modules", "wykresy.R"), local = TRUE)
source(file.path(app_dir, "modules", "historia.R"), local = TRUE)
source(file.path(app_dir, "modules", "block.R"), local = TRUE)
source(file.path(app_dir, "modules", "pojecia.R"), local = TRUE)

lc_apply_ggplot_defaults()

.chapters <- integracja_chapters

source(file.path(shared_root, "prototypy", "panels.R"), local = TRUE)

ui <- lecture_page(
  lecture_id = "model-do-decyzji",
  lecture_num = "10",
  lecture_title = "Od modelu do decyzji",
  module_label = "Analiza ryzyka · Bananpol",
  chapters = .chapters,
  # Szuflada pojęć i wzorów (modules/pojecia.R, shared/lc_drawer.js).
  drawer = integracja_drawer,
  # Prototypy punktów stop działają w przeglądarce, bez serwera R: sceny
  # (modules/sceny.js, window.lcI10) i ryciny lcSF na ECharts; pliki
  # modules/proto_*.js rejestrują sceny i ryciny poszczególnych rozdziałów.
  header_extras = tagList(
    prototype_assets("R10", shared_root),
    includeScript(file.path(app_dir, "modules", "sceny.js")),
    tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/echarts/6.1.0/echarts.min.js"),
    includeScript(file.path(shared_root, "lc_charts.js")),
    includeScript(file.path(shared_root, "lc_dist.js")),
    includeScript(file.path(shared_root, "lc_stat_figures.js")),
    lc_sf_styles(),
    includeScript(file.path(project_root, "R", "risk_figures.js")),
    includeScript(file.path(app_dir, "modules", "wykresy.js")),
    # Grupa rf to same karty i kadry z R, bez własnego pliku JS.
    lapply(c("ra", "rb", "rc", "rd", "rg", "rh", "ri"), function(f)
      includeScript(file.path(app_dir, "modules", paste0("proto_", f, ".js"))))
  )
)
