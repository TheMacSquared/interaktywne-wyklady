# Dane do nowych wykresów SVG w wykładzie 02. Te same ziarna i definicje
# co w scripts/regen_correlation_assets.R i scripts/regen_anscombe_assets.R.
prototype_scatter <- function() {
  xy <- function(x, y) list(x = x, y = y, r = unname(cor(x, y)),
                            fit = unname(stats::coef(stats::lm(y ~ x))))
  direction <- lapply(1:3, function(i) {
    set.seed(20+i)
    x <- as.numeric(scale(rnorm(90)))
    noise <- rnorm(90)
    noise <- as.numeric(scale(residuals(stats::lm(noise ~ x))))
    r <- c(-.6, 0, .6)[i]
    series <- xy(x, as.numeric(scale(r*x + sqrt(1-r^2)*noise)))
    # Ten sam kontur 95% co stat_ellipse w oryginale.
    points <- data.frame(x = x, y = series$y)
    plot <- ggplot2::ggplot(points, ggplot2::aes(x, y)) +
      ggplot2::stat_ellipse(level = .95)
    series$ellipse <- as.matrix(ggplot2::ggplot_build(plot)$data[[1]][, c("x", "y")])
    series
  })
  set.seed(42)
  x <- seq(-3, 3, length.out = 100)
  list(direction = direction, anscombe = lapply(1:4, function(i)
    xy(datasets::anscombe[[i]], datasets::anscombe[[i+4]])),
    parabola = list(xy(x, x^2 + rnorm(100, 0, .5))))
}

prototype_assets <- function(number, root) {
  read <- function(name) paste(readLines(file.path(root, "prototypy", name),
                                        encoding = "UTF-8", warn = FALSE), collapse = "\n")
  data <- if (number == "02") prototype_scatter() else NULL
  htmltools::tagList(
    if (startsWith(number, "R")) htmltools::tags$script(htmltools::HTML(read("factory.js"))),
    htmltools::tags$style(id = "st-prototype-theme", htmltools::HTML(read("panels.css"))),
    htmltools::tags$script(id = "st-prototypes", `data-course-number` = number,
      htmltools::HTML(paste0("(() => {\n'use strict';\nconst scatterData = ",
        jsonlite::toJSON(data, auto_unbox = TRUE, digits = 8, null = "null"), ";\n",
        paste(vapply(c("art.js", if (startsWith(number, "R")) c("risk.js", if (number != "R09") "risk-scenes.js") else c("statistics.js", "panoramas.js"), "design.js", "panels.js"), read, ""), collapse = "\n"),
        "\n})();"))))
}
