# Plakietki paneli i numeracja przy budowaniu (shared/lecture_layout.R).
panel_env <- function() {
  env <- new.env(parent = asNamespace("shiny"))
  shared <- file.path(dirname(stat_root), "shared")
  sys.source(file.path(shared, "palette.R"), env)
  sys.source(file.path(shared, "lecture_layout.R"), env)
  env
}
panel_html <- function(...) htmltools::renderTags(htmltools::tagList(...))$html
panel_badges <- function(html) {
  hits <- regmatches(html, gregexpr("badge\"[^>]*>[^<]*<", html))[[1]]
  sub("<$", "", sub("^[^>]*>", "", hits))
}

testthat::test_that("każdy rodzaj ma własną numerację z numerem wykładu", {
  env <- panel_env()
  html <- panel_html(
    env$figure_panel("Scena"), env$figure_panel("Rycina"), env$figure_panel("Ściąga"),
    env$figure_panel("Rycina"), env$figure_panel("LOS-stat"), env$figure_panel("Ćwiczenie"),
    env$figure_panel("Piaskownica"), env$figure_panel("Scena"))
  testthat::expect_equal(panel_badges(env$lc_number_panels(html, "05")),
    c("Scena 5.1", "Rycina 5.1", "Ściąga", "Rycina 5.2", "LOS-stat 5.1", "Ćwiczenie 5.1",
      "Piaskownica 5.1", "Scena 5.2"))
  testthat::expect_equal(panel_badges(env$lc_number_panels(html, "00"))[[8]], "Scena 0.2")
})

testthat::test_that("odsyłacz zmienia się w numer: odnośnik w tekście, sam numer w atrybucie i skrypcie", {
  env <- panel_env()
  html <- panel_html(
    htmltools::p("Na rycinie {@reszty} widać reszty."),
    htmltools::tags$div(title = "rycina {@reszty}"),
    htmltools::tags$script(htmltools::HTML("var a = 1 < 2 ? '<b>{@reszty}</b>' : '';")),
    env$figure_panel("Rycina"), env$figure_panel("Rycina", ref = "reszty"))
  out <- env$lc_number_panels(html, "07")
  testthat::expect_match(out, 'Na rycinie <a class="lc-panel-ref" href="#panel-reszty">7.2</a> widać', fixed = TRUE)
  testthat::expect_match(out, 'title="rycina 7.2"', fixed = TRUE)
  testthat::expect_match(out, "'<b>7.2</b>'", fixed = TRUE)
  testthat::expect_match(out, 'id="panel-reszty"', fixed = TRUE)
})

testthat::test_that("błędne plakietki i odsyłacze zatrzymują budowanie", {
  env <- panel_env()
  number <- function(..., strict = TRUE) env$lc_number_panels(panel_html(...), "05", strict = strict)
  testthat::expect_error(number(env$figure_panel("Ryc. 1.1")), "Nieznana plakietka")
  testthat::expect_equal(panel_badges(number(env$figure_panel("Ryc. 1.1"), strict = FALSE)), "Ryc. 1.1")
  testthat::expect_error(number(htmltools::p("{@brak}"), env$figure_panel("Rycina")), "nieistniejącego panelu: brak")
  testthat::expect_error(number(env$figure_panel("Rycina", ref = "a"), env$figure_panel("Scena", ref = "a")), "Powtórzony")
  testthat::expect_error(env$figure_panel("Ściąga", ref = "a"), "wymaga panelu z numerem")
  testthat::expect_error(env$figure_panel("Rycina", ref = "Ćma"), "małych liter")
})

testthat::test_that("rodzaj wyznacza kolor, a prototyp dostaje znacznik przy tytule", {
  env <- panel_env()
  testthat::expect_false(grepl("style=", panel_html(env$figure_panel("Scena", color = "#123456"))))
  testthat::expect_match(panel_html(env$figure_panel("Ryc. 1.1", color = "#123456")), "background:#123456")
  testthat::expect_match(panel_html(env$figure_panel("Scena", title = "T", proto = TRUE)), "lc-proto-tag")
})
