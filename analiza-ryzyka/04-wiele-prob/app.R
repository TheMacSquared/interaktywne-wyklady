# 04-wiele-prob — pełny szkic wykładu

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
source(file.path(app_dir, "modules", "stop_proto_wykresy.R"), local = TRUE)
source(file.path(app_dir, "modules", "stop_proto_sceny.R"), local = TRUE)
source(file.path(app_dir, "modules", "stop_proto_tabliczka.R"), local = TRUE)
source(file.path(app_dir, "modules", "historia.R"), local = TRUE)
source(file.path(app_dir, "modules", "block.R"), local = TRUE)
source(file.path(app_dir, "modules", "pojecia.R"), local = TRUE)

lc_apply_ggplot_defaults()

.chapters <- proby_chapters

source(file.path(shared_root, "prototypy", "panels.R"), local = TRUE)

ui <- lecture_page(
  lecture_id = "wiele-prob",
  lecture_num = "04",
  lecture_title = "Wiele prób",
  module_label = "Analiza ryzyka · Bananpol",
  chapters = .chapters,
  # Szuflada pojęć i wzorów (modules/pojecia.R, shared/lc_drawer.js).
  drawer = proby_drawer,
  # Zapisy matematyczne w zwykłym tekście (\\( … \\) w akapicie albo punkcie listy)
  # dostają jasne tło z ramką, żeby było je widać na rzutniku. Wzory numerowane
  # i opisy pod nimi stoją w <div>, więc reguła ich nie dotyczy.
  # Sceny (modules/sceny.js) i wykresy (modules/wykresy.js, ECharts przez lcSF)
  # rysuje przeglądarka, bez obliczeń w R, więc działają też offline.
  header_extras = tagList(
    prototype_assets("R04", shared_root),
    includeScript(file.path(app_dir, "modules", "sceny.js")),
    tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/echarts/6.1.0/echarts.min.js"),
    includeScript(file.path(shared_root, "lc_charts.js")),
    includeScript(file.path(shared_root, "lc_dist.js")),
    includeScript(file.path(shared_root, "lc_stat_figures.js")),
    includeScript(file.path(app_dir, "modules", "wykresy.js")),
    includeScript(file.path(app_dir, "modules", "seria.js")),
    lc_sf_styles(),
    tags$style(HTML("
    :is(p, li) > .MathJax {
      background: var(--upwr-surface);
      border: 1px solid var(--upwr-rule);
      border-radius: 4px;
      padding: .05em .35em;
      margin: 0 .1em;
    }
    /* Ramki rozpychają wyjustowany tekst, więc akapity z matematyką wyrównujemy do lewej. */
    :is(p, li):has(> .MathJax) { text-align: left; }
  ")))
)
