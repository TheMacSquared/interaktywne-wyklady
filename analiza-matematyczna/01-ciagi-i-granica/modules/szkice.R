# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Dawka po dawce" = sk({ a <- 200 * (1 - .5^(1:10)); list(ax(c(0, 11, 0, 230), bars(1:10, a, .7, "n"), ln(0, 200, 11, 200, "a", 2, TRUE), tx(.3, 210, "200 mg", "a", 16, "start", TRUE), xl = "dawka", yl = "", at = c(40, 14, 560, 180))) }, sl(60, 240, 200, .5, "dawka", "100 mg"), sl(340, 240, 200, .5, "ile zostaje", "50%")),

"Krok po kroku albo od razu" = sk(
  card(12, 14, 616, 100, "Krok po kroku", on = FALSE), tx(80 + 120 * 0:4, 80, c("100", "150", "175", "187.5", "…"), "n", 20, b = TRUE), ar(95 + 120 * 0:3, 88, 175 + 120 * 0:3, 88, "m", 2), tx(545, 107, "aₙ₊₁ = aₙ / 2 + 100", "m", 14),
  card(12, 140, 616, 100, "Od razu", on = TRUE), tx(320, 205, "aₙ = 200 · (1 − 0.5ⁿ)", "a", 24, b = TRUE)),

"Charaktery ciągów" = sk(mapp(1:4, \(i) { n <- 1:10; y <- list(5 - 4 / n, 1 + 4 / n, 3 + 1.5 * (-1)^n, .06 * n^2)[[i]]; ax(c(0, 11, 0, 6), pt(n, y, c("s", "n", "g", "a")[i], 5), ln(head(n, -1), head(y, -1), n[-1], y[-1], "r", 1.5), at = pn(i, 4, 200), ti = c("rosnący, ograniczony", "malejący", "skacze", "rośnie bez końca")[i]) })),

"Pas wokół granicy" = sk({ n <- 1:24; y <- 2 + 1.8 * cos(n * 1.9) / n^.75; list(ax(c(0, 25, 0, 4), rc(0, 1.65, 25, .7, "g", "g", .2, 1.5), ln(0, 2, 25, 2, "g", 2, TRUE), pt(n, y, ifelse(n > 8, "s", "a"), 5), ln(8.5, 0, 8.5, 4, "m", 2, TRUE), tx(8.8, 3.6, "N = 8", "i", 18, "start", TRUE), tx(24.5, 2.5, "g + ε", "g", 15, "end"), at = c(40, 10, 560, 190), xl = "n")) }, sl(200, 240, 240, .35, "ε", "0.35")),

"Gra w ε i N" = sk(who(70, 105, "a", 1.8), who(570, 105, "n", 1.8), card(120, 20, 190, 50, NULL, "ε = 0.1", size = 20), card(330, 60, 190, 50, NULL, "N = 10", size = 20, on = TRUE), card(120, 100, 190, 50, NULL, "ε = 0.01", size = 20), card(330, 140, 190, 50, NULL, "N = 100", size = 20, on = TRUE), card(120, 180, 190, 50, NULL, "ε = 0.001", size = 20), tx(425, 215, "?", "a", 28, b = TRUE), tx(70, 145, "podaje pas", "a", 15), tx(570, 145, "podaje numer", "n", 15)),

"Prawie, ale nie" = sk(mapp(1:3, \(i) { n <- 1:30; y <- list((-1)^n, .08 * n - .8, ifelse(n %% 10 == 0, 1.2, .15 * cos(n)))[[i]]; bad <- list(y < 0, y > .3, n %% 10 == 0)[[i]]; e <- c(1, 0, 0)[i]; ax(c(0, 31, -1.7, 1.7), rc(0, e - .3, 31, .6, "g", "g", .2, 1), pt(n, y, ifelse(bad, "a", "s"), 4), at = pn(i, 3, 210), ti = c("skacze", "ucieka", "co dziesiąty wyskakuje")[i]) })),

"Ten sam symbol, różne wyniki" = sk(mapp(1:3, \(i) list(ax(c(0, 12, 0, 5), fn(list(\(x) 4 / (x + .6), \(x) 2 * x / (x + 1), \(x) .035 * x^2)[[i]], .1, 12), if (i == 2) ln(0, 2, 12, 2, "g", 2, TRUE), at = pn(i, 3, 175, 14)), tx(110 + 210 * (i - 1), 208, c("n / n²", "(2n + 1) / n", "n² / n")[i], "i", 19, b = TRUE), tx(110 + 210 * (i - 1), 240, c("do 0", "do 2", "do ∞")[i], c("n", "g", "a")[i], 20, b = TRUE)))),

"Jeden do nieskończoności" = sk(ax(c(0, 20, 0, 6), fn(\(x) (1 + 1 / x^2)^x, 1, 20, "n"), fn(\(x) (1 + 1 / x)^x, .3, 20, "g"), fn(\(x) (1 + 1 / sqrt(x))^x, .2, 9, "a"), ln(0, exp(1), 20, exp(1), "g", 1.5, TRUE), at = c(40, 12, 350, 215), xl = "n"), tx(420, c(60, 135, 200), c("(1 + 1/√n)ⁿ: do ∞", "(1 + 1/n)ⁿ: do e", "(1 + 1/n²)ⁿ: do 1"), c("a", "g", "n"), 18, "start", TRUE)),

"Wyścig ciągów" = sk(
  ax(c(1, 8, 0, 80), fn(log, col = "n"), fn(\(x) x, col = "s"), fn(\(x) x^2, col = "g"), fn(\(x) 2^x, col = "v"), fn(gamma, 1, 7, "a"), at = pn(1, 2, 235), ti = "skala zwykła"), ax(c(1, 12, 0, 8.5), fn(\(x) log10(1 + log(x)), col = "n"), fn(\(x) log10(x), col = "s"), fn(\(x) 2 * log10(x), col = "g"), fn(\(x) x * log10(2), col = "v"), fn(\(x) lgamma(x + 1) / log(10), col = "a"), at = pn(2, 2, 235) - c(0, 0, 40, 0), ti = "skala logarytmiczna"), tx(596, c(30, 150, 184, 206, 230), c("n!", "2ⁿ", "n²", "n", "ln n"), c("a", "v", "g", "s", "n"), 16, "start", TRUE)),

"Wyłącz najsilniejszy wyraz" = sk(flow(c("3n² + 5n", "n² − 7"), c("n²(3 + 5/n)", "n²(1 − 7/n²)"), c("3 + 5/n", "1 − 7/n²"), "3", y = 60, h = 84, on = 4, size = 18), ln(c(35, 192, 350), 102, c(125, 290, 440), 102, "i", 1.2), tx(320, 190, "5/n i 7/n² gasną, zostaje 3", "a", 18, b = TRUE), btn(265, 215, "następny krok", TRUE)),

"Ciąg w kleszczach" = sk(ax(c(0, 30, -1, 1), fn(\(x) 1 / x, .8, 30, "g"), fn(\(x) -1 / x, .8, 30, "g"), par(\(s) c(s), \(s) 1 / s, 1, 30, "g"), pt(1:29, sin(1:29) / 1:29, "a", 5), tx(5, .45, "1/n", "g", 18, b = TRUE), tx(5, -.55, "−1/n", "g", 18, b = TRUE), tx(20, .35, "sin n / n", "a", 18, b = TRUE), xl = "n")),

"Ładowanie telefonu" = sk(rc(50, 40, 100, 180, "w", "i", 1, 4, 14), rc(80, 28, 40, 12, "i", "i", 1), rc(58, 66, 84, 146, "s", NA, .5, 0, 8), tx(100, 150, "82%", "i", 26, b = TRUE), ax(c(0, 21, 0, 110), pt(1:20, 100 * (1 - .84^(1:20)), "s", 5), ln(0, 100, 21, 100, "a", 2.5, TRUE), tx(.6, 104, "100%", "a", 15, "start", TRUE), at = c(230, 12, 380, 215), xl = "minuta")),

"Przepis na √2" = sk(
  card(12, 12, 300, 44, NULL, "x → (x + 2/x) / 2", size = 18, on = TRUE), tb(40, 66, list(c("krok", "wynik"), c("0", "2"), c("1", "1.5"), c("2", "1.41667"), c("3", "1.41422")), c(80, 160), 34, size = 18, hl = 5), card(328, 12, 300, 44, NULL, "x → 2x", size = 18), ax(c(-.4, 6.5, 0, 34), bars(0:5, 2^(0:5), .7, "a"), at = c(360, 70, 240, 160)), tx(480, 252, "brak granicy", "a", 16, b = TRUE)),

"Coraz częstsze odsetki" = sk(ax(c(0, 6, 1.6, 2.85), bars(1:5, c(2, 2.25, 2.613, 2.7146, 2.71828), .6, c("n", "n", "n", "n", "s")), ln(0, exp(1), 6, exp(1), "a", 2, TRUE), tx(.1, 2.76, "e = 2.71828…", "a", 17, "start", TRUE), at = c(30, 10, 580, 195)), tx(30 + 580 / 6 * (1:5 + .3), 228, c("rok", "pół roku", "miesiąc", "dzień", "sekunda"), "i", 15), tx(30 + 580 / 6 * (1:5 + .3), 248, c("2.00", "2.25", "2.61", "2.7146", "2.71828"), "m", 14)),

"Ten sam przepis, inna stopa" = sk(ax(c(0, 25, 0, 8.5), mapp(1:3, \(i) { x <- c(2, 1, -1)[i]; k <- c("a", "g", "n")[i]; list(pt(1:24, (1 + x / 1:24)^(1:24), k, 4), ln(0, exp(x), 25, exp(x), k, 1.5, TRUE)) }), at = c(40, 10, 420, 190), xl = "n"), tx(480, c(52, 146, 200), c("e²", "e", "e⁻¹"), c("a", "g", "n"), 22, "start", TRUE), sl(120, 240, 260, .75, "x", "2")),

"Jak szukać granicy" = sk(flow(c("najsilniejszy", "wyraz?"), c("kleszcze?", "sin n, (−1)ⁿ"), c("monotoniczny", "i ograniczony?"), c("wzorzec e?", "(1 + 1/n)ⁿ"), y = 60, h = 90, size = 15), ar(75 + 164 * 0:3, 155, 75 + 164 * 0:3, 190, "s"), tx(75 + 164 * 0:3, 214, c("skróć", "porównaj", "granica istnieje", "podstaw"), "s", 16, b = TRUE))
)
