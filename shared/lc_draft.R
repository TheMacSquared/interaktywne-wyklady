# Szkic rozdziału: strona, po której można przejść, zanim powstanie treść.
# Kursy: algebra-liniowa, analiza-matematyczna (modules/szkic.R).
#
# lc_draft_chapters("Tytuł wykładu", list(list(title, start, formal, image), …))
#   start   sytuacja albo pytanie, od którego zaczyna się rozdział
#   formal  definicje i twierdzenia, do których prowadzi
#   image   planowany obraz („Rodzaj: opis”, rodzaje w PUNKTY-STOP.md)
# Zwraca listę rozdziałów dla lecture_page(); gotowy rozdział podmienia się
# w tej liście: .chapters[[3]] <- ch3_ui.
lc_draft_chapters <- function(lecture_title, drafts) {
  n <- length(drafts)
  num <- sprintf("%02d", seq_len(n))
  lapply(seq_len(n), function(i) {
    d <- drafts[[i]]
    id <- lc_draft_id(i)
    lecture_chapter(id, num[i], d$title, tagList(
      lc_chapter_hero(kicker = paste("Rozdział", num[i], "·", lecture_title, "· szkic"),
                      num = num[i], title = d$title),
      lc_h2(paste0(id, "-intuicja"), "Intuicja"),
      lc_p(d$start),
      figure_panel(sprintf("Ryc. %d.1", i), title = "Planowany obraz", lc_empty(d$image)),
      lc_h2(paste0(id, "-formalizm"), "Formalizm"),
      lc_p(paste0(toupper(substr(d$formal, 1, 1)), substring(d$formal, 2))),
      if (i < n) lc_chapter_next(num[i + 1], drafts[[i + 1]]$title, target_id = lc_draft_id(i + 1))
    ))
  })
}

# Identyfikator rozdziału o numerze i; ten sam dla szkicu i gotowej wersji,
# więc przejścia „Dalej” działają po podmianie.
lc_draft_id <- function(i) sprintf("ch-%02d", i)
