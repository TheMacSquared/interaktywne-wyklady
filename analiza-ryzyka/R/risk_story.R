# ==========================================================================
# WPROWADZENIE DO WYKŁADU: HISTORIA I MAPA
# Każdy wykład otwierają: historia w kadrach (risk_story), pytanie z Bananpolu,
# mapa wykładu (risk_map_table) i „Co już umiemy”. Rysunki danego wykładu są
# w <wykład>/modules/historia.R. Wzór i zasady: R/DESIGN_CONTRACT.md.
# ==========================================================================

risk_story_css <- "
  .risk-story-svg { display: block; width: 100%; max-width: 800px; height: auto; margin: .2em auto .4em; }
  .risk-story-svg text { font-family: var(--upwr-sans); }
  .risk-story-head { display: flex; justify-content: space-between; align-items: baseline; gap: 1em; margin-bottom: .3em; }
  .risk-story-name { font-weight: 700; font-size: 1.05em; }
  .risk-story-step { font-family: var(--upwr-mono); font-size: .9em; color: var(--upwr-ink-subtle); white-space: nowrap; }
  .risk-story-frame > p { min-height: 4.6em; margin: .4em 0; }
  .risk-story-nav { display: flex; gap: .6em 1.2em; flex-wrap: wrap; }
  @media print { .risk-story-frame[hidden] { display: block !important; } .risk-story-nav { display: none; } }
"

risk_story_button <- function(step, label, icon, variant, disabled = FALSE) {
  b <- lc_action(paste0("story", step), label, icon = icon, variant = variant)
  b$attribs$id <- NULL
  b$attribs$class <- sub("action-button ", "", b$attribs$class, fixed = TRUE)
  b$attribs[["data-story-step"]] <- step
  if (disabled) b$attribs$disabled <- NA
  b
}

# frames: lista list(name, text, svg); svg z risk_story_svg().
risk_story <- function(title, frames) {
  n <- length(frames)
  figure_panel(label = "Przypadek", title = title, width_mode = "wide",
    tags$style(HTML(risk_story_css)),
    tags$div(class = "risk-story",
      tags$div(`aria-live` = "polite", lapply(seq_len(n), function(i) tags$div(
        class = "risk-story-frame", hidden = if (i > 1) NA,
        tags$div(class = "risk-story-head",
          tags$span(class = "risk-story-name", frames[[i]]$name),
          tags$span(class = "risk-story-step", sprintf("Kadr %d z %d", i, n))),
        frames[[i]]$svg,
        tags$p(frames[[i]]$text)))),
      tags$div(class = "risk-story-nav",
        risk_story_button("-1", "Wstecz", "prev", "outline", disabled = TRUE),
        risk_story_button("1", "Dalej", "next", "solid")),
      htmltools::htmlDependency(
        name = "risk-story", version = "1.0.0",
        src = c(file = file.path(.LC_PROJ_ROOT, "R", "assets")),
        script = "risk_story.js"
      )))
}

# Mapa wykładu: pytanie → rozdział → narzędzie. Nazwy rozdziałów jak w `title`.
risk_map_table <- function(questions, chapters, tools, caption) {
  lc_table(
    data.frame(question = paste0(seq_along(questions), ". ", questions),
      chapter = chapters, tool = tools),
    cols = list(
      lc_col("question", "Pytanie", "row"),
      lc_col("chapter", "Rozdział", "text"),
      lc_col("tool", "Narzędzie", "text")
    ),
    caption = caption, narrow = "cards", prose = TRUE
  )
}

# --------------------------------------------------------------------------
# RYSUNEK KADRU: pole 800 × 300, wspólny kontur i kolory
# --------------------------------------------------------------------------

rs_ink <- "#1d3042"
rs_cream <- "#fdf9ec"
rs_red <- "#b53530"
rs_green <- "#24745f"
rs_gold <- "#ffcf73"

risk_story_svg <- function(aria, ...) {
  HTML(paste0(
    '<svg class="risk-story-svg" viewBox="0 0 800 300" role="img" aria-label="', aria,
    '" stroke="', rs_ink, '" stroke-width="2.2" stroke-linejoin="round" stroke-linecap="round" fill="none">',
    paste(unlist(list(...)), collapse = ""), "</svg>"))
}

rs_path <- function(d, fill = "none", ...) {
  extra <- c(...)
  sprintf('<path d="%s" fill="%s"%s/>', d, fill,
    if (length(extra)) paste0(" ", paste0(names(extra), '="', extra, '"', collapse = " ")) else "")
}
# Płaska plama bez konturu.
rs_flat <- function(d, fill, opacity = 1) rs_path(d, fill, stroke = "none", opacity = opacity)
rs_rect <- function(x, y, w, h, fill = "none", rx = 0, stroke = rs_ink, sw = 2.2) paste(sprintf(
  '<rect x="%g" y="%g" width="%g" height="%g" rx="%g" fill="%s" stroke="%s" stroke-width="%g"/>',
  x, y, w, h, rx, fill, stroke, sw), collapse = "")
rs_circle <- function(x, y, r, fill = "none", stroke = rs_ink, sw = 2.2) paste(sprintf(
  '<circle cx="%g" cy="%g" r="%g" fill="%s" stroke="%s" stroke-width="%g"/>', x, y, r, fill, stroke, sw), collapse = "")
rs_line <- function(x1, y1, x2, y2, stroke = rs_ink, sw = 2.2, dash = NULL) paste(sprintf(
  '<line x1="%g" y1="%g" x2="%g" y2="%g" stroke="%s" stroke-width="%g"%s/>', x1, y1, x2, y2, stroke, sw,
  if (is.null(dash)) "" else sprintf(' stroke-dasharray="%s"', dash)), collapse = "")
rs_text <- function(x, y, label, size = 15, fill = rs_ink, weight = 600, anchor = "middle") paste(sprintf(
  '<text x="%g" y="%g" font-size="%g" font-weight="%g" text-anchor="%s" fill="%s" stroke="none">%s</text>',
  x, y, size, weight, anchor, fill, label), collapse = "")
rs_group <- function(x, y, ..., scale = 1, rotate = 0) sprintf(
  '<g transform="translate(%g %g) rotate(%g) scale(%g)">%s</g>', x, y, rotate, scale, paste(unlist(list(...)), collapse = ""))

# Tło na całe pole.
rs_bg <- function(fill) rs_rect(0, 0, 800, 300, fill, rx = 6, stroke = "none")
# Podpis kadru: jedna krótka tabliczka na dole.
rs_label <- function(text, w = 9.2 * nchar(text) + 34, y = 263) paste0(
  rs_rect(400 - w / 2, y, w, 28, rs_cream, rx = 6, sw = 1.6), rs_text(400, y + 19, text, 15, weight = 700))
rs_stars <- function(n = 26, h = 130) {
  i <- seq_len(n)
  rs_circle((i * .7548777) %% 1 * 780 + 10, (i * .5698403) %% 1 * h + 8, 1 + (i %% 3) * .35, "#fff7df", "none", 0)
}
