# 08-niezawodnosc-systemu — pełny szkic wykładu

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
source(file.path(project_root, "los-stat", "poradniki.R"), local = TRUE)
# Prototypy punktów stop (PUNKTY-STOP-PROPOZYCJA.md): wspólne narzędzia, potem
# pliki grup; block.R wpina obiekty przez s8p_get().
#   hi — historia na otwarcie (rozdział 00).
source(file.path(app_dir, "modules", "stop_proto_common.R"), local = TRUE)
source(file.path(app_dir, "modules", "historia.R"), local = TRUE)
.s8p_groups <- c("ra", "rb", "rc", "rd", "re", "rf", "rg", "rh", "hi")
for (.f in .s8p_groups) {
  source(file.path(app_dir, "modules", paste0("stop_proto_", .f, ".R")), local = TRUE)
}
source(file.path(app_dir, "modules", "wykresy.R"), local = TRUE)
source(file.path(app_dir, "modules", "block.R"), local = TRUE)
source(file.path(app_dir, "modules", "pojecia.R"), local = TRUE)

lc_apply_ggplot_defaults()

.chapters <- system_chapters

source(file.path(shared_root, "prototypy", "panels.R"), local = TRUE)

ui <- lecture_page(
  lecture_id = "niezawodnosc-systemu",
  lecture_num = "08",
  lecture_title = "Niezawodność systemu",
  module_label = "Analiza ryzyka · Bananpol",
  chapters = .chapters,
  # Szuflada pojęć i wzorów (modules/pojecia.R, shared/lc_drawer.js).
  drawer = system_drawer,
  # Prototypy punktów stop działają w przeglądarce, bez serwera R: sceny
  # (modules/sceny.js, window.lcS8) i ryciny lcSF na ECharts; pliki
  # modules/proto_*.js rejestrują sceny i ryciny poszczególnych grup.
  header_extras = tagList(
    prototype_assets("R08", shared_root),
    includeScript(file.path(app_dir, "modules", "sceny.js")),
    tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/echarts/6.1.0/echarts.min.js"),
    includeScript(file.path(shared_root, "lc_charts.js")),
    includeScript(file.path(shared_root, "lc_dist.js")),
    includeScript(file.path(shared_root, "lc_stat_figures.js")),
    lc_sf_styles(),
    includeScript(file.path(project_root, "R", "risk_figures.js")),
    includeScript(file.path(app_dir, "modules", "wykresy.js")),
    # rb, rc i rd nie mają własnego JS: ich obrazy liczy R, przełącza sceny.js.
    lapply(c("ra", "re", "rf", "rg"), function(f)
      includeScript(file.path(app_dir, "modules", paste0("proto_", f, ".js")))),
    # Piaskownica schematów blokowych (P27, kontener w stop_proto_rh.R).
    includeScript(file.path(app_dir, "modules", "budowniczy.js"))
  )
)
