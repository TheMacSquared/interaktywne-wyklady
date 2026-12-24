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
# RYSUNEK KADRU: pole 800 × 318, jak scena Apollo 1 (shared/prototypy/risk.js)
#
# rs_scene()   — krajobraz w kilku planach: płaskie plamy bez konturu, strona
#                oświetlona i zacieniona, pierwszy plan, podpis miejsca.
# rs_diagram() — kadr z danymi: przezroczyste tło, karty i kolory motywu.
# Długie rysunki zapisujemy jako surowy SVG w napisach r"(...)".
# --------------------------------------------------------------------------

# Paleta scen.
rs_col <- list(night = "#142842", navy = "#365475", steel = "#537595", ice = "#adcbd8",
  sea = "#609aa9", teal = "#347789", deep = "#214d5f", green = "#94b8a6", sand = "#f8e6bf",
  earth = "#cfa77e", sky = "#d6edf0", white = "#f7fcfc", cream = "#fffdf3", sun = "#ffce88",
  rust = "#d7633c", brick = "#ad4935")

rs_svg <- function(aria, body) HTML(paste0(
  '<svg class="risk-story-svg" viewBox="0 0 800 318" role="img" aria-label="', aria, '">', body, "</svg>"))

# Scena w ramce z zaokrąglonymi rogami; id musi być różne w każdym kadrze strony.
rs_scene <- function(id, aria, ..., tag = NULL, tag_fill = rs_col$night) rs_svg(aria, paste0(
  '<defs><clipPath id="', id, '"><rect width="800" height="318" rx="18"/></clipPath></defs>',
  '<g clip-path="url(#', id, ')">', paste(unlist(list(...)), collapse = ""),
  if (!is.null(tag)) rs_tag(tag, tag_fill), "</g>"))
rs_diagram <- function(aria, ...) rs_svg(aria, paste(unlist(list(...)), collapse = ""))

rs_text <- function(x, y, label, size = 15, fill = "var(--upwr-ink)", weight = 600, anchor = "middle") paste(sprintf(
  '<text x="%g" y="%g" style="font-size:%gpx;font-weight:%g;fill:%s" text-anchor="%s">%s</text>',
  x, y, size, weight, fill, anchor, label), collapse = "")
rs_at <- function(x, y, ..., sx = 1, sy = abs(sx), rotate = 0) sprintf(
  '<g transform="translate(%g %g) rotate(%g) scale(%g %g)">%s</g>', x, y, rotate, sx, sy, paste(unlist(list(...)), collapse = ""))
rs_p <- function(d, fill, ...) {
  extra <- c(...)
  sprintf('<path d="%s" fill="%s"%s/>', d, fill,
    if (length(extra)) paste0(" ", paste0(names(extra), '="', extra, '"', collapse = " ")) else "")
}
rs_l <- function(d, stroke, width = 2, ...) rs_p(d, "none", stroke = stroke, `stroke-width` = width, ...)
rs_dots <- function(x, y, r, fill, opacity = 1) paste(sprintf(
  '<circle cx="%g" cy="%g" r="%g" fill="%s" opacity="%g"/>', x, y, r, fill, opacity), collapse = "")
rs_box <- function(x, y, w, h, fill, rx = 0, opacity = 1) paste(sprintf(
  '<rect x="%g" y="%g" width="%g" height="%g" rx="%g" fill="%s" opacity="%g"/>', x, y, w, h, rx, fill, opacity), collapse = "")
rs_oval <- function(x, y, rx, ry, fill, opacity = 1) paste(sprintf(
  '<ellipse cx="%g" cy="%g" rx="%g" ry="%g" fill="%s" opacity="%g"/>', x, y, rx, ry, fill, opacity), collapse = "")

# Podpis miejsca i czasu w lewym dolnym rogu.
rs_tag <- function(text, fill = rs_col$night) {
  w <- 8.3 * nchar(text) + 34
  paste0(rs_p(sprintf("M0 285H%gL%g 318H0Z", w, w + 17), fill), rs_text(17, 307, text, 15, rs_col$cream, 600, "start"))
}
# Karta: najważniejszy fakt kadru. type: "bad" (zdarzenie), "ok", "plain".
rs_card <- function(x, y, w, title, sub = NULL, type = "bad", h = if (is.null(sub)) 44 else 64) {
  col <- switch(type, bad = c("var(--upwr-accent-tint)", "var(--upwr-accent)"), ok = c("#d7eadd", "#24704a"), c("#fbfdfe", "#365475"))
  paste0(sprintf('<rect x="%g" y="%g" width="%g" height="%g" rx="6" style="fill:%s;stroke:%s;stroke-width:2"/>', x, y, w, h, col[1], col[2]),
    rs_text(x + w / 2, y + 27, title, 16, weight = 700),
    if (!is.null(sub)) rs_text(x + w / 2, y + 48, sub, 13, "var(--upwr-ink-subtle)", 400))
}
# Zbliżenie w kole z przerywaną linią od miejsca na scenie (from: ścieżka).
rs_lens <- function(id, x, y, r, from, ..., bg = rs_col$white, line = rs_col$navy) paste0(
  if (!is.null(from)) rs_l(from, line, 1.8, `stroke-dasharray` = "5 5"),
  sprintf('<clipPath id="%s"><circle cx="%g" cy="%g" r="%g"/></clipPath><circle cx="%g" cy="%g" r="%g" fill="%s"/>', id, x, y, r, x, y, r, bg),
  sprintf('<g clip-path="url(#%s)">', id), rs_at(x, y, ...), "</g>",
  sprintf('<circle cx="%g" cy="%g" r="%g" fill="none" stroke="%s" stroke-width="2.4"/>', x, y, r, line))
# Znak stanu: sprawny / niesprawny.
rs_badge <- function(x, y, ok, r = 10) paste0(rs_dots(x, y, r + 2, "#fff"), rs_dots(x, y, r, if (ok) "#24704a" else "#931a34"),
  rs_at(x, y, rs_l(if (ok) "M-5 0L-1.5 4L5-4" else "M-4-4L4 4M-4 4L4-4", "#fff", 2.4, `stroke-linecap` = "round"), sx = r / 10))

rs_stars <- function(n = 40, h = 150) {
  i <- seq_len(n)
  rs_dots((i * .7548777) %% 1 * 780 + 10, (i * .5698403) %% 1 * h + 6, .8 + (i %% 3) * .4, "#e9f1ee", .85)
}
# Obłok o płaskiej podstawie; (0, 0) w środku podstawy, szerokość około 150.
rs_cloud <- function(x, y, s = 1, fill = "#f3fbfd", opacity = 1) rs_at(x, y, sx = s,
  rs_p("M-78 0Q-56-19-32-12Q-8-46 24-15Q52-22 76 0Z", fill, opacity = opacity))
# Kępa traw na pierwszym planie (z kadru Apollo 1).
rs_grass <- function(x, y, s = 1, fill = rs_col$deep) rs_at(x, y, sx = s,
  rs_p("M0 0Q-6-19-24-27L-7-21L-15-39L-2-26L2-49L6-26L19-38L13-20L29-26L11-9L7 0Z", fill))

# Popiersie z profilu, spogląda w prawo (sx < 0: w lewo); (0, 0) w środku głowy,
# ramiona kończą się na y = 74.
rs_man <- function(x, y, s = 1, coat = "#347789", dark = "#214d5f", skin = "#e8b58c", shade = "#cf9669", hair = "#3b2a2a",
                   extra = "", flip = FALSE) rs_at(x, y, sx = if (flip) -s else s, sy = s, paste0(
  rs_p("M-34 74Q-36 34-15 25L4 23Q27 31 28 74Z", coat), rs_p("M4 23Q27 31 28 74H9Q13 45 4 23Z", dark),
  rs_p("M-9 8H5V25Q-1 31-10 26Z", shade),
  rs_p("M-12-3Q-12-16 1-16Q12-15 12-5L16 3L12 5Q13 14 4 14Q-12 13-12-3Z", skin),
  rs_p("M-13 6Q-19-20 2-20Q14-19 13-9Q4-7-1-11Q0-2-6 0Q-6 6-13 6Z", hair), extra))

# Stojąca postać z profilu, spogląda w prawo; (0, 0) między stopami, wzrost około 118.
rs_stand <- function(x, y, s = 1, coat = "#347789", dark = "#214d5f", legs = "#142842", skin = "#e8b58c", hair = "#3b2a2a",
                     arm = "M2-78Q12-66 14-46", extra = "", flip = FALSE) rs_at(x, y, sx = if (flip) -s else s, sy = s, paste0(
  rs_p("M-13-46L-12-3H-3L0-34L4-3H13L12-46Z", legs), rs_p("M-13-4H-1V0H-13ZM4-4H17V0H4Z", "#0f1e30"),
  rs_p("M-15-38Q-19-88-4-90H4Q17-88 15-38Z", coat), rs_p("M4-90Q17-88 15-38H6Q9-66 4-90Z", dark),
  rs_l(arm, dark, 8, `stroke-linecap` = "round"), rs_p("M-4-96H4V-88H-4Z", "#cf9669"),
  rs_p("M-9-105Q-9-116 1-116Q10-115 10-107L13-103L10-101Q10-94 3-94Q-9-95-9-105Z", skin),
  rs_p("M-10-99Q-15-120 2-120Q12-119 11-111Q3-110-1-112Q0-105-5-104Q-5-99-10-99Z", hair), extra))
