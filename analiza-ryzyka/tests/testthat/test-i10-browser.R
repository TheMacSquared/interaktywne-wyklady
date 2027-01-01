testthat::test_that("wykład 10: prototypy punktów stop są wpięte i działają w przeglądarce", {
  testthat::skip_if_not_installed("callr")
  testthat::skip_if_not_installed("xml2")

  res <- callr::r(function(path) {
    setwd(path)
    env <- new.env(parent = globalenv())
    sys.source("app.R", envir = env)
    html <- paste(vapply(env$.chapters, function(ch) htmltools::renderTags(ch$content)$html, ""), collapse = "\n")
    doc <- xml2::read_html(html)
    scenes <- xml2::xml_find_all(doc, "//div[@class='i10p-scene']")
    t <- htmltools::renderTags(env$ui)
    list(
      protos = xml2::xml_attr(xml2::xml_find_all(doc, "//div[@data-proto]"), "data-proto"),
      pending = grepl("w budowie", html, fixed = TRUE),
      scenes = xml2::xml_attr(scenes, "data-scene"),
      configs = lapply(xml2::xml_attr(scenes, "data-config"), function(x) if (is.na(x)) list() else jsonlite::fromJSON(x, simplifyVector = FALSE)),
      figs = xml2::xml_attr(xml2::xml_find_all(doc, "//div[contains(@class, 'lc-sf') and @data-fig]"), "data-fig"),
      ids = xml2::xml_attr(xml2::xml_find_all(doc, "//*[@id]"), "id"),
      # Kontrolki rycin bez klasy lc-sf-ctl: silnik lcSF nie odświeża po nich ryciny.
      deaf = xml2::xml_attr(xml2::xml_find_all(doc,
        "//div[contains(concat(' ', @class, ' '), ' lc-sf ')]//*[self::input or self::select][not(ancestor-or-self::*[contains(concat(' ', @class, ' '), ' lc-sf-ctl ')])]"), "name"),
      head = paste(t$head, t$html),
      cfg = env$i10p_cfg,
      base = env$i10p_mission(),
      notes = vapply(env$i10p1_notes, function(n) n$num, "")
    )
  }, args = list(path = file.path(risk_root, "10-model-do-decyzji")), show = FALSE)

  # P1 obejmuje głosowanie, P5B przejmuje kontrolki detektora.
  expected <- c("P1", "P2", "P3", "P4", "P5A", "P5B", "P7", "P8", "P9",
    "P11B", "P12", "P13B", "P15", "P16", "P17", "P18B", "P19", "P20")
  testthat::expect_equal(sort(res$protos), sort(expected))
  testthat::expect_false(res$pending)
  testthat::expect_length(res$deaf, 0L)

  # Sceny: kadry (P5A, P11B, P12) i interaktywne.
  testthat::expect_equal(sort(res$scenes),
    sort(c(rep("kadry", 3), "desk", "diagram", "granica", "wybor", "zywotnosc", "detektor", "szczegoly", "drzewo", "lancuch", "prosba")))
  for (cfg in res$configs[res$scenes == "kadry"]) {
    testthat::expect_gte(length(cfg$frames), 2L)
    for (fr in cfg$frames) testthat::expect_true(grepl("^<svg", fr$svg))
  }
  # Sceny liczące okres pracy dostają parametry z R (nic nie jest wpisane w JS).
  for (cfg in res$configs[res$scenes %in% "drzewo"]) {
    for (k in c("time", "base_time", "mttf", "beta", "eta", "power_r", "controller_r", "init", "sens", "efficacy")) {
      testthat::expect_equal(cfg[[k]], res$cfg[[k]], info = k)
    }
  }
  testthat::expect_setequal(res$figs, c("i10_odnowa",
    "i10_odwrocenie", "i10_kryterium",
    # Sześć głównych rycin wykładu (dawniej wykresy i odczyty z serwera): modules/wykresy.js.
    "i10m_life", "i10m_system", "i10m_fta", "i10m_interventions",
    "i10m_scenarios", "i10m_memo"))
  testthat::expect_true(all(c("i10p5_prev","i10_sens","i10_fpr") %in% res$ids))
  # P(I) z piaskownicy P5B (od 0.05) nie może sterować rycinami dalszych rozdziałów.
  testthat::expect_false("i10_init" %in% res$ids)
  testthat::expect_equal(anyDuplicated(res$ids), 0L)

  # Liczby sceny P1 i stan bazowy zgadzają się z tekstem wykładu.
  testthat::expect_equal(res$notes, c("91%", "29%", "64%", "16"))
  testthat::expect_equal(round(res$base$top, 5), 0.00162)
  testthat::expect_equal(round(res$base$system_r, 3), 0.711)

  # Łańcuch (P19): liczby ruszają się tylko tam, dokąd prowadzą strzałki od miejsca zmiany.
  for (case in res$configs[[which(res$scenes == "lancuch")]]$cases) {
    moved <- names(case$old)[unlist(case$old) != unlist(case$new)]
    testthat::expect_true(all(moved %in% c(unlist(case$need), case$source)), info = case$label)
  }
  # P20: błędna liczba w każdym zestawie zawyża ryzyko.
  for (set in res$configs[[which(res$scenes == "prosba")]]$sets) testthat::expect_gt(as.numeric(set$ratio), 1)

  for (s in c("lcI10", "window.lcSF", "echarts/6.1.0/echarts.min.js", "i10m_life", "i10_kryterium", "drzewo")) {
    testthat::expect_true(grepl(s, res$head, fixed = TRUE), info = s)
  }
})
