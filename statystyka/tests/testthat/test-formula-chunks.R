load_layout <- function() {
  env <- new.env(parent = asNamespace("shiny"))
  sys.source(file.path(dirname(stat_root), "shared", "palette.R"), env)
  sys.source(file.path(dirname(stat_root), "shared", "lecture_layout.R"), env)
  env
}

chunk_tex <- function(env, tex) vapply(env$.lc_tex_chunks(tex), `[[`, "", "tex")
chunk_gap <- function(env, tex) vapply(env$.lc_tex_chunks(tex), `[[`, NA, "gap")

testthat::test_that(".lc_tex_chunks dzieli przy „=” z najwyższego poziomu", {
  env <- load_layout()
  testthat::expect_equal(chunk_tex(env, "R(t) = e^{-\\lambda t}"), c("R(t) ", "{}= e^{-\\lambda t}"))
  testthat::expect_equal(chunk_tex(env, "P(X = x) = p"), c("P(X = x) ", "{}= p"))
  testthat::expect_equal(chunk_tex(env, "a = \\sum_{i=1}^n x_i"), c("a ", "{}= \\sum_{i=1}^n x_i"))
  testthat::expect_equal(chunk_tex(env, "⟦1|R_s⟧ = ⟦2|a = b⟧"), c("⟦1|R_s⟧ ", "{}= ⟦2|a = b⟧"))
  testthat::expect_equal(chunk_tex(env, "\\text{gdy } x = 1"), c("\\text{gdy } x ", "{}= 1"))
})

testthat::test_that(".lc_tex_chunks nie dzieli wewnątrz nawiasów i ograniczników", {
  env <- load_layout()
  testthat::expect_equal(chunk_tex(env, "\\left| x = 1 \\right| = 2"), c("\\left| x = 1 \\right| ", "{}= 2"))
  testthat::expect_equal(chunk_tex(env, "\\left\\{ x = 1 \\right\\} = 2"), c("\\left\\{ x = 1 \\right\\} ", "{}= 2"))
  testthat::expect_equal(chunk_tex(env, "P\\{X = 1\\} = p"), c("P\\{X = 1\\} ", "{}= p"))
  testthat::expect_equal(chunk_tex(env, "[0, t) = a"), c("[0, t) ", "{}= a"))
  testthat::expect_equal(chunk_tex(env, "\\left[0, t\\right) = b"), c("\\left[0, t\\right) ", "{}= b"))
  testthat::expect_equal(chunk_tex(env, "\\text{(a = b} = c"), "\\text{(a = b} = c")
})

testthat::test_that(".lc_tex_chunks zostawia „:=”, „x_=” i wzory wielowierszowe", {
  env <- load_layout()
  testthat::expect_equal(chunk_tex(env, "a := b"), "a := b")
  testthat::expect_equal(chunk_tex(env, "x_=1"), "x_=1")
  testthat::expect_equal(chunk_tex(env, "a \\le b"), "a \\le b")
  testthat::expect_equal(chunk_tex(env, "a = b \\\\ c = d"), "a = b \\\\ c = d")
  testthat::expect_equal(chunk_tex(env, "\\begin{aligned} a &= b \\end{aligned}"),
                         "\\begin{aligned} a &= b \\end{aligned}")
  testthat::expect_equal(chunk_tex(env, "x \\in ]0,1[ = y"), "x \\in ]0,1[ = y")
})

testthat::test_that(".lc_tex_chunks zaczyna nową grupę po \\qquad", {
  env <- load_layout()
  testthat::expect_equal(chunk_tex(env, "a = b, \\qquad c = d"), c("a ", "{}= b, ", " c ", "{}= d"))
  testthat::expect_equal(chunk_gap(env, "a = b, \\qquad c = d"), c(FALSE, FALSE, TRUE, FALSE))
  testthat::expect_equal(chunk_gap(env, "a = b \\qquad = d"), c(FALSE, FALSE, TRUE))
  testthat::expect_equal(chunk_tex(env, "a = b \\qquad = d")[[3]], "{}= d")
  testthat::expect_equal(chunk_tex(env, "a \\qquadx b"), "a \\qquadx b")
})

testthat::test_that("lc_formula_annotated(break_eq) składa wzór w kawałkach tylko na życzenie", {
  env <- load_layout()
  html <- function(x) htmltools::renderTags(x)$html
  tex <- "⟦1|R_s⟧ = ⟦2|R_1 R_2⟧, \\qquad ⟦3|h⟧ = 1"
  plain <- html(env$lc_formula_annotated(tex, c("a", "b", "c")))
  testthat::expect_match(plain, "$$", fixed = TRUE)
  testthat::expect_false(grepl("lc-fa-chunk", plain))
  broken <- html(env$lc_formula_annotated(tex, c("a", "b", "c"), break_eq = TRUE))
  testthat::expect_match(broken, "lc-fa-tex lc-fa-breakable", fixed = TRUE)
  testthat::expect_equal(lengths(regmatches(broken, gregexpr("class=\"lc-fa-chunk\"", broken))), 4L)
  testthat::expect_equal(lengths(regmatches(broken, gregexpr("class=\"lc-fa-group\"", broken))), 2L)
  testthat::expect_match(broken, "\\(\\displaystyle {}= \\class{lc-fa-p2}{R_1 R_2}, \\)", fixed = TRUE)
  testthat::expect_false(grepl("$$", broken, fixed = TRUE))
  right <- html(env$lc_formula_annotated(tex, c("a", "b", "c"), side = "right", break_eq = TRUE))
  testthat::expect_false(grepl("lc-fa-chunk", right))
  no_eq <- html(env$lc_formula_annotated("⟦1|a⟧ + b", "a", break_eq = TRUE))
  testthat::expect_match(no_eq, "$$", fixed = TRUE)
})

testthat::test_that("lc_formula_steps przyjmuje część wewnątrz innej części", {
  env <- load_layout()
  html <- htmltools::renderTags(env$lc_formula_steps("⟦1|R⟧=1-⟦2|(1-⟦3|r⟧)^{n}⟧", c("a", "b", "c")))$html
  testthat::expect_match(html, "\\class{lc-fs-p2}{(1-\\class{lc-fs-p3}{r})^{n}}", fixed = TRUE)
  testthat::expect_match(html, "\\((1-r)^{n}\\)", fixed = TRUE)
  testthat::expect_false(grepl("⟦|⟧", html))
})
