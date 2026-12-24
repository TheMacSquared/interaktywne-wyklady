# Szkic rozdziału: strona, po której można przejść, zanim powstanie treść.
# Kursy: algebra-liniowa, analiza-matematyczna (modules/szkic.R).
#
# lc_draft_chapters("Tytuł wykładu", list(list(title, start, formal, image), …))
#   start   sytuacja albo pytanie, od którego zaczyna się rozdział
#   formal  definicje i twierdzenia, do których prowadzi
#   image   planowany obraz („Rodzaj: opis”, rodzaje w PUNKTY-STOP.md)
# Rozdział rozplanowany ma zamiast tych pól `flow`: krótką narrację (napisy)
# przeplataną widgetami i formalizmem, w kolejności opowieści:
#   list(title = …, flow = list("narracja", lc_draft_widget(…), lc_draft_formal(…), …))
# Zwraca listę rozdziałów dla lecture_page(); gotowy rozdział podmienia się
# w tej liście: .chapters[[3]] <- ch3_ui.
lc_draft_chapters <- function(lecture_title, drafts, sketches = list()) {
  n <- length(drafts)
  num <- sprintf("%02d", seq_len(n))
  lapply(seq_len(n), function(i) {
    d <- drafts[[i]]
    id <- lc_draft_id(i)
    body <- if (!is.null(d$flow)) lc_draft_flow(i, d$flow, sketches) else tagList(
      lc_h2(paste0(id, "-intuicja"), "Intuicja"),
      lc_p(d$start),
      figure_panel(sprintf("Ryc. %d.1", i), title = "Planowany obraz", lc_empty(d$image)),
      lc_h2(paste0(id, "-formalizm"), "Formalizm"),
      lc_p(paste0(toupper(substr(d$formal, 1, 1)), substring(d$formal, 2)))
    )
    lecture_chapter(id, num[i], d$title, tagList(
      lc_chapter_hero(kicker = paste("Rozdział", num[i], "·", lecture_title,
                                     if (is.null(d$flow)) "· szkic" else "· plan"),
                      num = num[i], title = d$title),
      body,
      if (i < n) lc_chapter_next(num[i + 1], drafts[[i + 1]]$title, target_id = lc_draft_id(i + 1))
    ))
  })
}

# Identyfikator rozdziału o numerze i; ten sam dla szkicu i gotowej wersji,
# więc przejścia „Dalej” działają po podmianie.
lc_draft_id <- function(i) sprintf("ch-%02d", i)

# Widget w planie rozdziału.
#   kind   rodzaj punktu stop (PUNKTY-STOP.md)
#   see    co widać; action: co student zmienia; point: puenta w jednym zdaniu
#   figure gotowa rycina (lc_sf_figure()); zastępuje szkic, see i action
#   weight "A" (bez tego punktu opowieść ma lukę) albo "B" (można pominąć)
#   moment moment opowieści: wprowadzenie, przypadek brzegowy, domknięcie
#   similar inne miejsce planu z podobną puentą
lc_draft_widget <- function(kind, title, see = NULL, action = NULL, point, figure = NULL,
                            weight = NULL, moment = NULL, similar = NULL) {
  structure(list(kind = kind, title = title, see = see, action = action, point = point, figure = figure,
                 weight = weight, moment = moment, similar = similar), class = "lc_draft_widget")
}

# Formalizm, do którego doprowadziły widgety powyżej.
lc_draft_formal <- function(...) lc_note("Formalizm", ...)

# Napis → akapit, widget → panel z numerem „Ryc. i.k”, reszta bez zmian.
# Szkic poglądowy (sk(), lc_sketch.R) wybiera tytuł widgetu; w przeglądarce
# zastępuje go prototyp o tym samym tytule (lc_proto.js, modules/prototypy.js).
lc_draft_flow <- function(i, flow, sketches = list()) {
  k <- 0
  row <- function(label, text) if (!is.null(text)) lc_status(tags$strong(paste0(label, ":")), " ", text)
  tagList(lapply(flow, function(x) {
    if (is.character(x)) return(lc_p(x))
    if (!inherits(x, "lc_draft_widget")) return(x)
    k <<- k + 1
    proto <- is.null(x$figure)
    figure_panel(sprintf("Ryc. %d.%d", i, k),
      title = tagList(paste0(x$kind, ": ", x$title), if (proto) tags$span(class = "lc-proto-tag", "Prototyp")),
      x$figure,
      if (proto) tagList(
        tags$div(class = "lc-proto", `data-lc-proto` = x$title,
                 sketches[[x$title]] %||% lc_empty("Szkic do narysowania")),
        row("Widać", x$see), row("Student", x$action)),
      row("Puenta", x$point),
      row("Nowy punkt stop", if (!is.null(x$weight)) paste(c(paste("waga", x$weight), x$moment), collapse = " · ")),
      row("Podobna puenta", x$similar))
  }))
}

# Skrypty i style prototypów wykładu, do header_extras w lecture_page().
lc_proto_assets <- function(shared_root, app_dir) {
  tagList(
    includeCSS(file.path(shared_root, "lc_proto.css")),
    includeScript(file.path(shared_root, "lc_proto.js")),
    includeScript(file.path(app_dir, "modules", "prototypy.js"))
  )
}
