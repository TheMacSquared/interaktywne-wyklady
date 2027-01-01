# ==========================================================================
# WPROWADZENIE DO WYKŁADU: HISTORIA I MAPA (wspólne dla obu kursów)
# lc_story() — historia w kadrach, lc_map_table() — mapa wykładu, rs_*() —
# rysunek kadru. Rysunki danego wykładu są w <wykład>/modules/historia.R.
# Zasady: shared/DESIGN_CONTRACT.md, „Wprowadzenie do wykładu”.
# Ładować po lecture_layout.R (figure_panel, lc_action, lc_table).
# ==========================================================================

lc_story_css <- "
  .lc-story-svg { display: block; width: 100%; max-width: 800px; height: auto; margin: .2em auto .4em; }
  .lc-story-svg text { font-family: var(--upwr-sans); }
  .lc-story-head { display: flex; justify-content: space-between; align-items: baseline; gap: 1em; margin-bottom: .3em; }
  .lc-story-name { font-weight: 700; font-size: 1.05em; }
  .lc-story-step { font-family: var(--upwr-mono); font-size: .9em; color: var(--upwr-ink-subtle); white-space: nowrap; }
  .lc-story-frame > p { min-height: 4.6em; margin: .4em 0; }
  .lc-story-nav { display: flex; gap: .6em 1.2em; flex-wrap: wrap; }
  @media print { .lc-story-frame[hidden] { display: block !important; } .lc-story-nav { display: none; } }
"

lc_story_button <- function(step, label, icon, variant, disabled = FALSE) {
  b <- lc_action(paste0("story", step), label, icon = icon, variant = variant)
  b$attribs$id <- NULL
  b$attribs$class <- sub("action-button ", "", b$attribs$class, fixed = TRUE)
  b$attribs[["data-story-step"]] <- step
  if (disabled) b$attribs$disabled <- NA
  b
}

# frames: lista list(name, text, svg); svg z rs_scene() albo rs_diagram().
lc_story <- function(title, frames) {
  n <- length(frames)
  figure_panel(label = "Przypadek", title = title, width_mode = "wide",
    tags$style(HTML(lc_story_css)),
    tags$div(class = "lc-story",
      tags$div(`aria-live` = "polite", lapply(seq_len(n), function(i) tags$div(
        class = "lc-story-frame", hidden = if (i > 1) NA,
        tags$div(class = "lc-story-head",
          tags$span(class = "lc-story-name", frames[[i]]$name),
          tags$span(class = "lc-story-step", sprintf("Kadr %d z %d", i, n))),
        frames[[i]]$svg,
        tags$p(frames[[i]]$text)))),
      tags$div(class = "lc-story-nav",
        lc_story_button("-1", "Wstecz", "prev", "outline", disabled = TRUE),
        lc_story_button("1", "Dalej", "next", "solid")),
      htmltools::htmlDependency(
        name = "lc-story", version = "1.0.0",
        src = c(file = .LC_SHARED_ROOT),
        script = "lc_story.js"
      )))
}

# Mapa wykładu: pytanie → rozdział → narzędzie. Nazwy rozdziałów jak w `title`.
# case_questions: te same pytania zadane w przykładzie przewodnim. Dochodzi wtedy
# czwarta kolumna, a `chapters` to same numery rozdziałów w pierwszej kolumnie.
lc_map_table <- function(questions, chapters, tools, caption, tool_label = "Narzędzie",
                         case_questions = NULL, case_label = "W przykładzie") {
  with_case <- !is.null(case_questions)
  rows <- data.frame(
    question = if (with_case) questions else paste0(seq_along(questions), ". ", questions),
    chapter = chapters, tool = tools)
  if (with_case) rows$case <- case_questions
  cols <- if (with_case) list(
    lc_col("chapter", "Rozdział", "text"),
    lc_col("question", "Pytanie ogólne", "row"),
    lc_col("case", case_label, "text"),
    lc_col("tool", tool_label, "text")
  ) else list(
    lc_col("question", "Pytanie", "row"),
    lc_col("chapter", "Rozdział", "text"),
    lc_col("tool", tool_label, "text")
  )
  lc_table(rows, cols = cols, caption = caption, narrow = "cards", prose = TRUE)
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
  '<svg class="lc-story-svg" viewBox="0 0 800 318" role="img" aria-label="', aria, '">', body, "</svg>"))

# Scena w ramce z zaokrąglonymi rogami; id musi być różne w każdym kadrze strony.
rs_asset <- function(name, ...) paste0('<g data-art-slot="', name, '"><g>', paste0(...), '</g></g>')

rs_scene <- function(id, aria, ..., tag = NULL, tag_fill = rs_col$night,
                     data_layer = NULL, foreground = NULL) rs_svg(aria, paste0(
  '<defs><clipPath id="', id, '"><rect width="800" height="318" rx="18"/></clipPath></defs>',
  '<g data-landscape="', id, '" clip-path="url(#', id, ')">', paste(unlist(list(...)), collapse = ""),
  if (!is.null(tag)) rs_tag(tag, tag_fill), "</g>",
  if (!is.null(data_layer)) paste0('<g data-figure-data="" clip-path="url(#', id, ')">',
    paste(unlist(data_layer), collapse = ""), '</g>'),
  if (!is.null(foreground)) paste0('<g data-original-front="" clip-path="url(#', id, ')">',
    paste(unlist(foreground), collapse = ""), '</g>')))
rs_diagram <- function(aria, ...) rs_svg(aria, paste0('<g data-figure-data="">',
  paste(unlist(list(...)), collapse = ""), '</g>'))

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
    # Karty o stałym jasnym tle mają stały ciemny tekst, czytelny też w trybie ciemnym.
    rs_text(x + w / 2, y + 27, title, 16, if (type == "bad") "var(--upwr-ink)" else "#1f2a36", 700),
    if (!is.null(sub)) rs_text(x + w / 2, y + 48, sub, 13, if (type == "bad") "var(--upwr-ink-soft)" else "#44505c", 400))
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

# Krótkie odbicia na wodzie, w perspektywie coraz szersze ku dołowi.
rs_ripples <- function(x, y, width, height, color, n = 30) {
  i <- seq_len(n)
  depth <- (i * .618034) %% 1
  rs_box(x + ((i * .367879) %% 1) * width, y + depth * height,
         (4 + i %% 7 * 4) * (.5 + depth), 1 + depth * 2, color, 1, .24 + i %% 4 * .12)
}

rs_gulls <- function(x, y, s = 1) rs_at(x, y, sx = s,
  rs_l("M0 0q12-3 20 6 6-12 22-13m-4 35q9-2 16 6 8-11 20-10", "#37596e", 3))

rs_series <- function(indices, draw) paste(vapply(indices, draw, ""), collapse = "")

rs_expression <- function(mood) {
  # W panelach interaktywnych zmieniają się tylko oczy, brwi i usta.
  if (length(mood) > 1L) return(rs_series(unique(mood), function(key)
    sprintf('<g data-expression="%s" display="none">%s</g>', key, rs_expression(key))))
  brow <- switch(mood,
    alert = "M19-40Q26-45 34-40M30-31V-25",
    doubtful = "M18-37Q25-43 34-40M26-27L33-28",
    focused = "M20-38L34-37M30-28V-26",
    reading = "M19-38Q27-40 34-36M28-25L33-23",
    speaking = "M20-37Q27-39 34-42M30-29V-26",
    distressed = "M20-35L34-42M30-30V-25",
    tired = "M19-35L33-39M24-28Q30-24 34-27",
    listening = "M20-38Q25-43 34-40M31-29V-26",
    calm = "M20-38Q27-40 34-38M30-29V-27",
    curious = "M20-40Q27-48 34-41M30-31V-26",
    worried = "M20-35Q26-36 34-43M30-29V-27",
    pleased = "M20-39Q28-43 34-38M25-27Q29-32 34-27",
    smile = "M33-38Q26-42 21-37M30-29V-27",
    stop("Nieznany wyraz twarzy: ", mood))
  mouth <- switch(mood,
    smile = rs_p("M36-11L17-15Q23-2 35-6Z", "#fffdf3"),
    speaking = rs_p("M36-13Q25-16 21-10Q28-4 36-6Z", "#612f33"),
    alert = rs_oval(32,-9,4.6,2.7,"#773942"),
    doubtful = rs_l("M21-8Q27-11 36-8","#773942",2.8),
    distressed = rs_p("M22-5Q24-18 36-12V-5Z","#612f33"),
    tired = rs_l("M22-8L35-10","#773942",3),
    curious = rs_oval(32,-9,4,4.5,"#773942"),
    worried = rs_l("M22-6Q29-13 36-9","#773942",2.7),
    pleased = rs_l("M19-15Q25-5 36-10","#773942",3),
    rs_l("M35-9L25-8","#773942",2.5))
  paste0(rs_l(brow, "#142842", 3.4, `stroke-linecap` = "round"), mouth)
}

# Profil z planszy magazynu (shared/prototypy/risk.js), odbity w prawo.
# Punkt (0, 0) na wysokości kołnierza. Dłoń i rękaw rysuje konkretna scena.
rs_profile <- function(coat, shadow, hair = "#142842", skin = "#f7b77f",
                       glasses = FALSE, mood = "calm") paste0(
  sprintf('<g data-art-slot="profile" data-mood="%s" data-coat="%s" data-person="%d"><g>',
          mood[1], coat, if (glasses) 1L else if (hair == "#142842") 2L else 0L),
  rs_p("M-70 123L-62 48Q-60 12-24 2L17 4Q45 13 47 49L53 123Z", coat),
  rs_p("M-70 123L-62 48Q-60 16-33 9L-43 52Q-27 79-32 123ZM15 6L23 45L44 83L52 123H30L-2 48Z", shadow),
  rs_p("M-16-24H15V2L-1 18L-16 2Z", "#ce7853"),
  rs_p("M33-55Q41-39 38-31L48-18L37-15L36 0Q12 6-8-8L-20-32L-19-55Z", skin),
  rs_p("M-14-12Q-39-29-28-60Q-21-85 12-77Q42-77 43-55Q31-46 6-54L-6-31L-8-14Z", hair),
  rs_p("M-22-61Q-8-82 24-67Q-4-70-22-50Z", "#fff", opacity = .16),
  rs_dots(-7,-26,7,skin), rs_l("M-10-25q2-6 6-1", "#ce7853", 2),
  rs_expression(mood),
  if (glasses) paste0(rs_l("M-4-30L22-28M39-29H42", "#142842", 2.5),
    '<circle cx="30" cy="-27" r="10" stroke="#142842" stroke-width="2.6" fill="none"/>'),
  rs_p("M-18 0L-1 18L16 2L25 12L13 34L-1 20L-12 35L-30 9Z", "#fffdf3"), "</g></g>")

rs_night <- paste0(rs_box(0,0,800,318,"#142842"),
  rs_p("M0 114Q210 30 462 83T800 32V318H0Z", "#203d5d"),
  rs_p("M0 176Q287 115 528 145T800 90V318H0Z", "#345978"), rs_stars(56,135))

rs_coast <- paste0(rs_box(0,0,800,318,"#d6edf0"), rs_dots(690,74,53,"#ffce88"),
  rs_cloud(685,111,1.35), rs_cloud(108,69,1.5), rs_cloud(355,42,.84),
  rs_gulls(443,61,.81))

rs_sea <- function(y, night = FALSE) rs_at(0,y,
  rs_box(0,0,800,318,if (night) "#204861" else "#609aa9"),
  rs_p("M0 48Q143 26 316 52T800 35V318H0Z",if (night) "#163249" else "#347789"),
  rs_p("M0 96Q210 53 390 88T800 68V318H0Z",if (night) "#0e243b" else "#214d5f"),
  rs_ripples(0,4,796,84,if (night) "#527995" else "#bce2e6",44))

# Cała postać od przodu; (0, 0) między stopami, wysokość około 158.
# arms: "down", "hold" (ręce z przodu, np. z notesem), "up" (prawa ręka w górze).
# skirt: spódnica zamiast spodni; extra: dodatki rysowane na wierzchu.
rs_person <- function(top = "#537595", shade = "#365475", bottom = "#203653", hair = "#472733",
                      skin = "#f7b77f", arms = "down", skirt = FALSE, long = FALSE,
                      mood = c("calm", "pleased", "worried"), extra = "") {
  mood <- match.arg(mood)
  sleeve <- function(d) rs_l(d, top, 11, `stroke-linecap` = "round", `stroke-linejoin` = "round")
  paste0(
    sprintf('<g data-art-slot="body" data-person="%d" data-mood="%s" data-coat="%s"><g>',
            if (long || skirt) 0L else if (arms == "hold") 1L else 2L, mood, top),
    if (long) rs_p("M-15-150Q-20-124-15-112H15Q20-124 15-150Z", hair),
    if (skirt) paste0(rs_p("M-10-30H-3V-4H-10ZM3-30H10V-4H3Z", skin), rs_p("M-18-76H18L27-24H-27Z", bottom))
    else rs_p("M-17-76H17L16-4H4L0-62L-4-4H-16Z", bottom),
    rs_p("M-18 0V-4L-10-8H-2V0ZM18 0V-4L10-8H2V0Z", "#142842"),
    switch(arms,
      down = paste0(sleeve("M-21-113Q-28-94-25-74M21-113Q28-94 25-74"), rs_dots(c(-25, 25), -66, 5.5, skin)),
      hold = paste0(sleeve("M-21-113Q-31-92-23-84L-8-86M21-113Q31-92 23-84L8-86")),
      up = paste0(sleeve("M-21-113Q-28-94-25-74M21-113L33-128L31-146"), rs_dots(c(-25, 31), c(-66, -153), 5.5, skin))),
    rs_p("M-24-112Q-22-124-9-126H9Q22-124 24-112L19-70H-19Z", top),
    rs_p("M4-126H9Q22-124 24-112L19-70H7Z", shade),
    if (arms == "hold") rs_dots(c(-6, 6), -86, 5.5, skin),
    rs_p("M-6-134H6V-125L0-118L-6-125Z", "#ce7853"),
    rs_oval(0, -143, 12, 14, skin),
    rs_p("M-13-142Q-16-160 0-160Q16-160 13-142L10-149Q0-147-9-151Z", hair),
    rs_dots(c(-4.5, 4.5), -142, 1.4, "#142842"),
    rs_l(switch(mood, calm = "M-3-135H3", pleased = "M-4-136Q0-132 4-136", worried = "M-3-134Q0-137 3-134"), "#773942", 1.6),
    "</g></g>", extra)
}

# Sylwetka do zliczania; (0, 0) między stopami, wysokość 30.
rs_icon <- function(x, y, fill, s = 1) rs_series(seq_along(x), function(i) rs_at(x[i], y[(i - 1) %% length(y) + 1],
  rs_p("M-6-20Q-6-23-3-23H3Q6-23 6-20V-10H3.4V0H-3.4V-10H-6Z", fill[(i - 1) %% length(fill) + 1]),
  rs_dots(0, -27.4, 3.6, fill[(i - 1) %% length(fill) + 1]), sx = s))
