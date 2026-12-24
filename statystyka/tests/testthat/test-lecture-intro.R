# Wprowadzenia do wykładów (rozdział 00): historia w czterech kadrach i plan,
# w którym nazwy rozdziałów są takie same jak w samych rozdziałach.

intro_apps <- c(expected_apps[1:8], "09-dobre-dane")

find_calls <- function(expr, name) {
  if (is.call(expr) && identical(expr[[1]], as.name(name))) return(list(expr))
  if (!is.recursive(expr)) return(list())
  unlist(lapply(as.list(expr), function(e) if (missing(e)) list() else find_calls(e, name)),
         recursive = FALSE)
}

for (app in intro_apps) {
  testthat::test_that(sprintf("wprowadzenie %s: cztery kadry i zgodny plan wykładu", app), {
    modules <- list.files(file.path(stat_root, app, "modules"), "[.]R$", full.names = TRUE)
    code <- lapply(modules, parse, encoding = "UTF-8")

    stories <- unlist(lapply(code, find_calls, "lc_story"), recursive = FALSE)
    testthat::expect_length(stories, 1)
    testthat::expect_length(as.list(stories[[1]][[3]])[-1], 4)

    maps <- unlist(lapply(code, find_calls, "lc_map_table"), recursive = FALSE)
    testthat::expect_length(maps, 1)
    chapters <- eval(maps[[1]]$chapters, baseenv())
    titles <- unlist(lapply(code, function(x) {
      heroes <- find_calls(x, "lc_chapter_hero")
      lapply(heroes, function(h) if (is.character(h$title)) h$title)
    }))
    # Długi wykład łączy rozdziały w grupy („04–05: jedna zmienna”); grupy pomijamy.
    single <- sub("^[0-9]+: ", "", chapters[!grepl("^[0-9]+–[0-9]+:", chapters)])
    testthat::expect_identical(setdiff(single, titles), character())
    testthat::expect_length(eval(maps[[1]]$questions, baseenv()), length(chapters))
    testthat::expect_length(eval(maps[[1]]$tools, baseenv()), length(chapters))
  })
}
