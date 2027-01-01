inline_math_env <- local({
  env <- new.env(parent = asNamespace("htmltools"))
  sys.source(file.path(dirname(risk_root), "shared", "lc_inline_math.R"), envir = env)
  env
})

# Wykryte miejsca w zdaniu, bez znaczników.
inline_math_found <- function(x) {
  html <- as.character(inline_math_env$lc_inline_math(x))
  html <- gsub("\u200b", "", html)
  hits <- regmatches(html, gregexpr('(?s)<span class="lc-im(?: [^"]*)?">(?:<span class="lc-im-[a-z]+">.*?</span>|(?!</span>).)*</span>', html, perl = TRUE))[[1]]
  gsub("<[^>]+>", "", hits)
}

testthat::test_that("zapis matematyczny w zdaniu jest wykrywany, a zwykły tekst zostaje", {
  testthat::expect_identical(
    inline_math_found("Definiujemy TOP jako I ∩ (D ∪ S). Obie funkcje są wymagane."), "I∩(D∪S)")
  testthat::expect_identical(inline_math_found("Przywróć FPR = 0.05 i zmień czułość."), "FPR=0.05")
  testthat::expect_identical(inline_math_found("Mnożnik m=1±u skaluje; wynosi 0.5(2-m): mniej."), c("m=1±u", "0.5(2−m)"))
  for (plain in c("Wentylator A pracuje 1000 h (Weibull), patrz c).", "Skuteczność działań (50%) to hipoteza.",
                  "Wynosi 0.0049, czyli 16 na 10 000.", "TOP zaszło w (a) i (d).")) {
    testthat::expect_identical(inline_math_env$lc_inline_math(plain), plain)
  }
  sub <- as.character(inline_math_env$lc_im("R_sys(t)"))
  testthat::expect_match(sub, "<sub>sys</sub>", fixed = TRUE)
})

testthat::test_that("widgety, etykiety i TeX zostają bez zmian, akapity i zadania nie", {
  tags <- htmltools::tags
  out <- as.character(inline_math_env$lc_inline_math_tags(tags$div(
    tags$div(class = "lc-figure-panel", tags$p("P(A) = 0.1")),
    tags$p("\\(P(A)\\)"),
    tags$div(class = "lc-note lc-note-try", tags$div(class = "lc-note-l", "P(B)"), tags$p("Ustaw n = 100.")))))
  testthat::expect_match(out, "<p>P(A) = 0.1</p>", fixed = TRUE)
  testthat::expect_match(out, "\\(P(A)\\)", fixed = TRUE)
  testthat::expect_match(out, ">P(B)</div>", fixed = TRUE)
  testthat::expect_match(out, 'class="lc-im lc-im-p"', fixed = TRUE)
})
