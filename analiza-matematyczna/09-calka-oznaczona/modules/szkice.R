# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Droga z prędkości" = sk(ax(c(0, 60, 0, 100), bars(seq(0, 50, 10), c(40, 60, 90, 80, 50, 30), 9.8, "n"), fn(\(x) 88 * exp(-((x - 28) / 24)^2) + 8, col = "a", dash = TRUE, w = 2), at = c(40, 10, 400, 215), xl = "minuty", yl = "km/h"), tx(540, 70, "10 min · 90 km/h", "n", 17), tx(540, 96, "= 15 km", "n", 19, b = TRUE), tx(540, 150, "razem około", "m", 16), tx(540, 184, "58 km", "a", 28, b = TRUE)),

"Co znaczy prostokąt" = sk(mapp(1:3, \(i) { x <- 30 + 210 * (i - 1); list(rc(x, 40, 150, 110, c("n", "g", "s")[i], c("n", "g", "s")[i], .35), tx(x + 75, 172, c("2 h", "3 h", "5 min")[i], "i", 17), tx(x + 75, 30, c("80 km/h", "2 kW", "12 l/min")[i], "i", 17), tx(x + 75, 103, c("160 km", "6 kWh", "60 l")[i], c("n", "g", "s")[i], 24, b = TRUE), tx(x + 75, 215, c("droga", "energia", "woda")[i], "i", 19, b = TRUE)) })),

"Coraz węższe prostokąty" = sk(mapp(1:3, \(i) { n <- c(4, 8, 24)[i]; f <- \(x) .3 * x^2 + .6; l <- (0:(n - 1)) * 3 / n; ax(c(0, 3, 0, 3.5), bars(l, f(l + 3 / n), 3 / n, "a", .2), bars(l, f(l), 3 / n, "n", .35), fn(f, col = "i"), at = pn(i, 3, 190), ti = paste(n, "przedziałów")) }), tx(110 + 210 * 0:2, 215, c("3.6 i 5.6", "4.0 i 5.0", "4.3 i 4.7"), "i", 18, b = TRUE), tx(320, 245, "suma dolna i górna ściskają tę samą liczbę 4.5", "m", 15)),

"Losowe punkty" = sk({ set.seed(5); u <- runif(260); v <- runif(260); hit <- v < sin(pi * u); list(ax(c(0, 1, 0, 1), pt(u, v, ifelse(hit, "a", "r"), 4), fn(\(x) sin(pi * x), col = "i", w = 3.5), at = c(20, 10, 390, 230)), tx(525, 80, paste(sum(hit), "z 260"), "a", 26, b = TRUE), tx(525, 110, "pod wykresem", "m", 16), tx(525, 155, sprintf("pole ≈ %.3f", mean(hit)), "i", 22, b = TRUE), tx(525, 185, "dokładnie 2/π = 0.637", "m", 15)) }, btn(470, 205, "losuj 100", TRUE)),

"Sumy, które się nie spotkają" = sk(ax(c(0, 1, -.15, 1.25), rc(0, 0, 1, 1, "g", NA, .2), pt(seq(.01, .99, .02), 1, "a", 3), pt(seq(.02, .98, .02), 0, "n", 3), at = c(20, 10, 390, 220)), tx(525, 60, "suma górna = 1", "a", 20, b = TRUE), tx(525, 130, "suma dolna = 0", "n", 20, b = TRUE), tx(525, 180, "w każdym przedziale są", "m", 15), tx(525, 200, "liczby obu rodzajów", "m", 15)),

"Bilans doby" = sk({ f <- \(x) 5 * exp(-((x - 13) / 3.6)^2) - 1; z <- uniroot(f, c(4, 12))$root; y <- uniroot(f, c(14, 23))$root; ax(c(0, 24, -1.5, 4.4), area(f, z, y, "s"), area(f, 0, z, "a"), area(f, y, 24, "a"), fn(f, col = "i", w = 3), tx(13, .8, "+20 kWh", "s", 20, b = TRUE), tx(3.6, -.62, "−7", "a", 18, b = TRUE), tx(20.8, -.62, "−5", "a", 18, b = TRUE), at = c(30, 10, 590, 205), xl = "godzina", yl = "kW") }, tx(320, 246, "bilans: +8 kWh oddane do sieci", "i", 17, b = TRUE)),

"Wyrównaj poziom" = sk({ f <- \(x) 1.6 + sin(x) + .25 * x; m <- integrate(f, 0, 6)$value / 6; r <- uniroot(\(x) f(x) - m, c(2, 4.2))$root; list(ax(c(0, 6, 0, 4), fn(f, w = 3.5), rc(0, 0, 6, m, "g", "g", .2, 2), at = c(20, 10, 600, 175)), tx(60, 120, "f(c)", "g", 18, b = TRUE)) }, tx(320, 222, "tyle samo pola nad linią, co ubytków pod nią", "i", 16, b = TRUE), sl(200, 246, 240, .6, "", "")),

"Między krzywymi" = sk(ax(c(-.6, 3.2, -.5, 5), { x <- seq(0, 2.5, .05); poly(c(x, rev(x)), c(.6 + 2.5 * x - .5 * x^2 - .6, rev(.5 * x^2)), "g", op = .3, w = 1) }, fn(\(x) 2.5 * x - .5 * x^2), fn(\(x) .5 * x^2, col = "n"), ln(1.3, .845, 1.3, 2.405, "i", 9), pt(c(0, 2.5), c(0, 3.125), "g", 8), at = c(20, 8, 390, 235)), tx(530, 90, "górna minus dolna", "i", 18, b = TRUE), tx(530, 120, "(f − g) · dx", "a", 21, b = TRUE), tx(530, 170, "punkty przecięcia", "g", 16), tx(530, 191, "to granice całki", "g", 16)),

"Pole w ruchu" = sk({ f <- \(x) 1 + sin(x); F <- \(x) x + 1 - cos(x); list(ax(c(0, 7, 0, 2.3), area(f, 0, 3.6, "n"), fn(f), ln(3.6, 0, 3.6, f(3.6), "g", 3), at = c(30, 8, 580, 108)), ax(c(0, 7, 0, 8), fn(F, 0, 3.6, "n", 4), fn(F, 3.6, 7, "r", dash = TRUE), pt(3.6, F(3.6), "n", 8), at = c(30, 134, 580, 100)), ln(30 + 580 * 3.6 / 7, 20, 30 + 580 * 3.6 / 7, 240, "g", 1.5, TRUE)) }, tx(45, 28, "f", "a", 19, "start", TRUE), tx(45, 155, "pole od 0 do x", "n", 17, "start", TRUE)),

"Cienki pasek" = sk({ f <- \(x) .22 * x^2 + 1; ax(c(0, 5, 0, 5.6), area(f, 0, 3, "n"), rc(3, 0, .5, f(3), "g", "g", .5), poly(c(3, 3.5, 3.5), c(f(3), f(3), f(3.5)), "a", op = .6), fn(f, col = "i", w = 3), at = c(20, 8, 380, 220)) }, tx(248, 248, "x", "i", 17), tx(290, 248, "x + h", "i", 17), tx(525, 80, "przyrost pola", "m", 17), tx(525, 112, "≈ f(x) · h", "g", 25, b = TRUE), tx(525, 165, "przyrost / h", "m", 17), tx(525, 197, "dąży do f(x)", "a", 21, b = TRUE)),

"Dwie wartości zamiast tysiąca prostokątów" = sk(tb(12, 24, list(c("całka", "1000 prostokątów", "wzór F(b) − F(a)"), c("x² od 0 do 3", "8.9865", "9 − 0 = 9"), c("sin x od 0 do π", "1.999998", "1 − (−1) = 2"), c("1/x od 1 do e", "1.0005", "1 − 0 = 1")), c(180, 200, 236), 46, size = 18), rc(393, 72, 234, 136, "g", "g", .2), tx(320, 240, "wystarczą dwie wartości funkcji pierwotnej", "a", 17, b = TRUE)),

"Licznik i prędkościomierz" = sk(mapp(1:3, \(i) { y <- 48 + 78 * (i - 1); list(card(30, y - 30, 190, 58, NULL, c("droga", "zużycie energii", "ilość wody")[i], size = 19), card(420, y - 30, 190, 58, NULL, c("prędkość", "moc", "przepływ")[i], size = 19, on = TRUE), ar(235, y - 10, 405, y - 10, "a"), ar(405, y + 12, 235, y + 12, "n"), if (i == 1) list(tx(320, y - 18, "pochodna", "a", 16, b = TRUE), tx(320, y + 30, "całka", "n", 16, b = TRUE))) }))
)
