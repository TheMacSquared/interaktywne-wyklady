# Projekt grupowy II: analiza i wnioski na przykładzie ocen zajęć

library(shiny)
library(ggplot2)
library(dplyr)
library(broom)
library(tidyr)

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
addResourcePath("projekt_badawczy_assets", app_dir)

source(file.path(shared_root, "palette.R"),        local = TRUE)
source(file.path(shared_root, "theme_upwr.R"),     local = TRUE)
source(file.path(shared_root, "shared.R"),         local = TRUE)
source(file.path(shared_root, "lecture_layout.R"), local = TRUE)
source(file.path(shared_root, "lc_stat_figures.R"), local = TRUE)
source(file.path(project_root, "los-stat", "poradniki.R"), local = TRUE)
lc_apply_ggplot_defaults()

source(file.path(app_dir, "modules", "helpers.R"), local = TRUE)
source(file.path(app_dir, "modules", "figures.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch1_ciekawosc.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch2_hipotezy.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch3_pomiar.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch4_karta.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch5_sprawdzenia.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch6_iteracja.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch7_model_kontrolny.R"), local = TRUE)
source(file.path(app_dir, "modules", "ch8_wniosek.R"), local = TRUE)
source(file.path(app_dir, "modules", "pojecia.R"), local = TRUE)

header_extras <- tagList(
  # Ryciny liczone w przeglądarce: silnik lcSF na ECharts, rozkłady, testy i ryciny wykładu.
  tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/echarts/6.1.0/echarts.min.js"),
  includeScript(file.path(shared_root, "lc_charts.js")),
  includeScript(file.path(shared_root, "lc_dist.js")),
  includeScript(file.path(shared_root, "lc_stats.js")),
  includeScript(file.path(shared_root, "lc_stat_figures.js")),
  includeScript(file.path(app_dir, "modules", "figures.js")),
  lc_sf_styles(),
  tags$style(HTML("

    .construct-map {
      display: grid;
      grid-template-columns: repeat(4, minmax(0, 1fr));
      gap: 10px;
      margin: 16px 0;
    }
    .construct-cell {
      background: var(--upwr-surface);
      border: 1px solid var(--upwr-rule);
      border-radius: 8px;
      padding: 12px;
      min-height: 118px;
    }
    .construct-cell h4 {
      margin-top: 0;
      margin-bottom: 8px;
      font-size: calc(14px * var(--lc-font-scale));
      color: var(--upwr-ink);
    }
    .construct-cell p {
      margin: 0;
      font-size: calc(13px * var(--lc-font-scale));
      line-height: 1.45;
      color: var(--upwr-ink-soft);
    }

    /* --- Zestawienie wyników: narastający widok zbiorczy wszystkich pytań --- */
    .tropy-row-off { opacity: 0.6; }
    .tropy-row-on  { opacity: 1; transition: opacity .25s; }
    .tropy-muted   { color: var(--upwr-ink-subtle); font-style: italic; }

    /* Etapy projektu (i paski na początku rozdziałów) */
    .proj-map { margin: 8px 0 16px; }
    .pm-phases { display: grid; grid-template-columns: 1fr 1fr; gap: 14px; margin-bottom: 6px; }
    .pm-phase {
      font: 600 12px/1 var(--upwr-mono); letter-spacing: .08em; text-transform: uppercase;
      color: var(--upwr-ink-subtle); border-bottom: 1px solid var(--upwr-rule); padding-bottom: 6px;
    }
    .pm-steps {
      list-style: none; margin: 0; padding: 0; display: grid;
      grid-template-columns: repeat(8, minmax(0, 1fr)); gap: 10px;
    }
    .pm-step { display: flex; flex-direction: column; gap: 3px;
      border-top: 4px solid var(--pm-c); padding-top: 7px; }
    .pm-num  { font: 600 13px/1 var(--upwr-mono); color: var(--pm-c); }
    .pm-name { font-weight: 600; font-size: 14.5px; line-height: 1.2; color: var(--upwr-ink); }
    .pm-sub  { font-size: 12.5px; line-height: 1.3; color: var(--upwr-ink-soft); }
    .proj-map.is-mini .pm-steps { gap: 4px; }
    .proj-map.is-mini .pm-step { border-top-width: 3px; padding-top: 5px;
      border-top-color: color-mix(in srgb, var(--pm-c) 45%, transparent); }
    .proj-map.is-mini .pm-step:not(.is-current) :is(.pm-num, .pm-name) { color: var(--upwr-ink-subtle); }
    .proj-map.is-mini .pm-step.is-done { border-top-color: var(--pm-c); }
    .proj-map.is-mini .pm-step.is-current { border-top-width: 6px; border-top-color: var(--pm-c); }
    .proj-map.is-mini .pm-name { font-size: 12px; font-weight: 500; }
    .proj-map.is-mini .is-current .pm-name { font-weight: 700; }
    .proj-map.is-mini .is-current .pm-num { color: var(--upwr-ink); }
    @media (max-width: 700px) {
      .proj-map:not(.is-mini) .pm-phases { display: none; }
      .proj-map:not(.is-mini) .pm-steps { grid-template-columns: 1fr 1fr; }
      .proj-map.is-mini .pm-name { display: none; }
    }

    /* Schemat zmiennej zakłócającej („Płeć jako kandydat na zmienną zakłócającą”) */
    .case-confounder { display: block; width: 100%; max-width: 600px; height: auto; margin: 4px auto; }
    .cf-node rect { fill: color-mix(in srgb, var(--cf-c) 16%, var(--upwr-surface));
      stroke: var(--cf-c); stroke-width: 2; }
    .cf-node text { fill: var(--upwr-ink); font: 600 17px var(--upwr-sans); }
    .cf-edge { stroke: var(--upwr-ink-soft); }
    .cf-edge.is-open { stroke-dasharray: 7 6; stroke: var(--upwr-ink-subtle); }
    .cf-head { fill: var(--upwr-ink-soft); }
    .cf-val { fill: var(--upwr-ink); font: 500 15px var(--upwr-mono);
      paint-order: stroke; stroke: var(--upwr-surface); stroke-width: 5px; stroke-linejoin: round; }

    @media (max-width: 992px) {
      .construct-map { grid-template-columns: 1fr; }

    }
  "))
)

# Kolejność: po celu i pytaniach (ch1) hipotezy (ch2), potem pomiar (ch3)
# i karta projektu (ch4). Finał (ch8) składa wniosek po wynikach.
.chapters <- list(ch1_ui, ch2_ui, ch3_ui, ch4_ui, ch5_ui,
                  ch6_ui, ch7_ui, ch8_ui)

source(file.path(shared_root, "prototypy", "panels.R"), local = TRUE)

ui <- lecture_page(
  lecture_id    = "projekt-grupowy-2",
  lecture_num   = "10",
  lecture_title = "Projekt grupowy II. Analiza i wnioski",
  module_label  = "Statystyka",
  chapters      = .chapters,
  # Szuflada pojęć (modules/pojecia.R, shared/lc_drawer.js).
  drawer        = projekt_drawer,
  header_extras = tagList(header_extras, prototype_assets("10", shared_root))
)
