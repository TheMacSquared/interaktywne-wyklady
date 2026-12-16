testthat::test_that("bloki 01–10 realizują stały rytm dydaktyczny", {
  apps <- names(expected_apps)
  module_text <- vapply(apps, function(app) {
    paste(readLines(file.path(risk_root, app, "modules", "block.R"),
      warn = FALSE, encoding = "UTF-8"
    ), collapse = "\n")
  }, character(1))

  # 01 i 02 celowo nie mają panelu głosowania: rozdział 1 prowadzi do pytań prozą
  # (w 01 pytanie na start stoi na marginesie).
  no_vote <- c("01-jezyk-ryzyka", "02-warunki")
  # 01 kończy rozdział o macierzy ryzyka „Dobrą praktyką” zamiast pola decision.
  no_decision <- c("01-jezyk-ryzyka")
  for (app in apps) {
    text <- module_text[[app]]
    if (!app %in% no_vote) testthat::expect_true(grepl("risk_vote_panel", text, fixed = TRUE))
    # Kontrolki Shiny albo przyciski widgetów działających w przeglądarce (klasa lc-action).
    # Liczone we wszystkich plikach modules/*.R: przyjęte punkty stop mają kontrolki
    # we własnych plikach (stop_proto_*.R), nie w block.R.
    controls <- paste(unlist(lapply(Sys.glob(file.path(risk_root, app, "modules", "*.R")),
      readLines, warn = FALSE, encoding = "UTF-8")), collapse = "\n")
    testthat::expect_gte(lengths(regmatches(controls, gregexpr("sliderInput|selectInput|checkboxGroupInput|actionButton|lc_slider|lc_sf_slider|lc_segmented|lc_action|lc-action|lc_sf_action|_seg\\(|_button\\(", controls, perl = TRUE))), 2, label = app)
    if (!app %in% no_decision) testthat::expect_true(grepl("decision", text, fixed = TRUE))
    testthat::expect_true(grepl("Ściąga", text, fixed = TRUE))
    # Quiz i lista zadań nie są częścią wykładu: rozdział podsumowujący odsyła
    # do strony „Quizy i listy zadań” kursu.
    testthat::expect_true(grepl("lc_practice_link", text, fixed = TRUE))
  }
})

