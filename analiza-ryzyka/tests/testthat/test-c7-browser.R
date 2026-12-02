testthat::test_that("wykład 07: prototypy punktów stop są wpięte i działają w przeglądarce", {
  testthat::skip_if_not_installed("callr")
  testthat::skip_if_not_installed("xml2")

  res <- callr::r(function(path) {
    setwd(path)
    env <- new.env(parent = globalenv())
    sys.source("app.R", envir = env)
    html <- paste(vapply(env$.chapters, function(ch) htmltools::renderTags(ch$content)$html, ""), collapse = "\n")
    doc <- xml2::read_html(html)
    scenes <- xml2::xml_find_all(doc, "//div[@class='c7p-scene']")
    t <- htmltools::renderTags(env$ui)
    list(
      protos = xml2::xml_attr(xml2::xml_find_all(doc, "//div[@data-proto]"), "data-proto"),
      pending = grepl("w budowie", html, fixed = TRUE),
      scenes = xml2::xml_attr(scenes, "data-scene"),
      configs = lapply(xml2::xml_attr(scenes, "data-config"), jsonlite::fromJSON, simplifyVector = FALSE),
      figs = xml2::xml_attr(xml2::xml_find_all(doc, "//div[contains(@class, 'lc-sf') and @data-fig]"), "data-fig"),
      ids = xml2::xml_attr(xml2::xml_find_all(doc, "//*[@id]"), "id"),
      head = paste(t$head, t$html),
      p1_1000 = env$c7p1_alive(1000), p1_3000 = env$c7p1_alive(3000),
      naive = env$c7pc_naive, est = env$c7pc_est, truth = env$c7pc_true,
      p11 = env$c7p11_cnt, p18 = tabulate(env$c7p18_who, 3), p13 = env$c7p13_config$p,
      p26 = env$c7p26_gap, p32 = env$c7p32_gap,
      p22 = list(used = env$c7p_R(1500, 2, 1693) / env$c7p_R(1000, 2, 1693), fresh = env$c7p_R(500, 2, 1693), exp = env$c7p_R(500, 1, 1500)), p33 = env$c7po_nwin, p33s = env$c7po_step,
      p27 = c(env$c7p27_frac(30000), env$c7p27_frac(30000, 0.5)),
      p29 = unlist(lapply(env$c7pl_cases, function(cs) vapply(cs$qs, function(q) q$go[1], ""))),
      p29n = unlist(lapply(env$c7pl_cases, function(cs) vapply(cs$qs, function(q) q$n, 0))),
      chapters = vapply(env$.chapters, function(ch) ch$id, "")
    )
  }, args = list(path = file.path(risk_root, "07-czas-zycia")), show = FALSE)

  # Część A po decyzjach z 2026-11-24: P1 raz (po głosowaniu), z pary P2 został P2B, P6 usunięty.
  expected <- c("P1", "P2B", "P24", paste0("P", c(3:5, 7:15)), "P16A", "P17",
    "P18", "P19", "P20", "P21A", "P22",
    # Hazard przez styczną: P25A i scena P26 (przyjęte 2026-12-02; P25B odrzucony).
    "P25A", "P26",
    # Gotowość (scena P27), przyjęta 2026-12-02.
    "P27",
    # Cztery sprawy na biurku (rozdział 1), przyjęte 2026-12-02.
    "P29A",
    # Trzy rachunki w skrócie (rozdział 3), propozycja z 2026-12-02.
    "P30",
    # Cztery funkcje jako podróż (zamiast tabeli), propozycja z 2026-12-02.
    "P31",
    # Styczna coraz bliżej (rozkład Weibulla), propozycja z 2026-12-02.
    "P32",
    # Kroki i czas: proces Poissona przy wejściu w gammę, propozycja z 2026-12-02.
    "P33")
  testthat::expect_equal(sort(res$protos), sort(expected))
  testthat::expect_false(res$pending)

  # Sceny: kadry (P1, P3, P5, P9, P11, P15, P18, P26, P27, P30, P31, P32, P33) i dwie sceny w JS (okno, magazyn ×2).
  testthat::expect_equal(sort(res$scenes), sort(c(rep("kadry", 13), "okno", "magazyn", "magazyn")))
  for (cfg in res$configs[res$scenes == "kadry"]) {
    testthat::expect_gte(length(cfg$frames), 3L)
    for (fr in cfg$frames) testthat::expect_true(grepl("^<svg", fr$svg))
  }
  testthat::expect_setequal(res$figs, c("c7_staly", "c7_gestosci_b", "c7_cztery",
    "c7_pole_hazardu", "c7_koniec", "c7_gamma", "c7_weibull",
    "c7_ranking", "c7_wanna", "c7_jeden_weibull", "c7_termin", "c7_stary_nowy",
    "c7_styczna"))
  # Dawne wykresy c7m_* (modules/wykresy.js) zastąpiły prototypy; żaden nie stoi już na stronie.
  testthat::expect_equal(anyDuplicated(res$ids), 0L)

  # Liczby scen zgadzają się z tekstem wykładu (przykłady 7.1, 7.2, 7.5, 7.6, 7.11).
  testthat::expect_equal(unname(res$p1_1000), c(51L, 71L))
  testthat::expect_equal(unname(res$p1_3000), c(14L, 4L))
  testthat::expect_equal(c(res$naive, res$est, res$truth), c(612.5, 1812.5, 1368.75))
  testthat::expect_equal(round(res$p11$a[["later"]] / res$p11$a[["alive"]], 2), 0.72)
  testthat::expect_equal(round(res$p11$b[["later"]] / res$p11$b[["alive"]], 2), 0.65)
  testthat::expect_equal(res$p18, c(4L, 3L, 5L))
  testthat::expect_equal(round(res$p13, 3), 0.677)
  # P26: styczna do F(t) dochodzi do jedynki po 1/h(t) = 1500 h (oferta A); P32: oferta B coraz bliżej.
  testthat::expect_equal(res$p26$a, rep(1500, 3))
  testthat::expect_equal(round(res$p32), c(2866, 1433, 717))
  # P22 startuje od przykładu 7.11: s = 1000 h, kolejne 500 h.
  testthat::expect_equal(round(c(res$p22$used, res$p22$fresh, res$p22$exp), 3), c(0.647, 0.916, 0.717))
  # P33: kontrole to te same awarie zaokrąglone do kroku 50 h: okienko 1000–2000 h ma tyle samo
  # zdarzeń w obu światach, a żadne dwie awarie nie wpadają do jednej kontroli.
  testthat::expect_equal(unname(res$p33[["steps"]]), unname(res$p33[["time"]]))
  testthat::expect_equal(anyDuplicated(res$p33s), 0L)
  # P27: udział czasu działania po 30 000 h blisko A = 1500/1524 (0.984) i 1500/1512 (0.992).
  testthat::expect_equal(round(res$p27, 4), c(0.9845, 0.9922))
  # P29: odnośniki teczek prowadzą do istniejących rozdziałów.
  testthat::expect_true(all(res$p29 %in% res$chapters))
  # Teczki zawierają wszystkie siedem pytań mapy wykładu, każde raz.
  testthat::expect_equal(sort(res$p29n), 1:7)

  for (s in c("lcC7", "window.lcSF", "echarts/6.1.0/echarts.min.js", "c7_staly", "magazyn", "okno", "c7_ranking", "c7_styczna")) {
    testthat::expect_true(grepl(s, res$head, fixed = TRUE), info = s)
  }
})
