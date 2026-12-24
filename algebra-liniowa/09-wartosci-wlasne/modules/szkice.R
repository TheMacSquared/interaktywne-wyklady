# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Dwaj operatorzy" = sk(
  { X <- numeric(8); X[1] <- .9; for (k in 2:8) X[k] <- .8 * X[k - 1] + .3 * (1 - X[k - 1]); list(ax(c(0, 1.05, 0, 1.05), ln(0, 1, 1, 0, "r", 2), mapp(1:8, \(k) ar(0, 0, X[k], 1 - X[k], if (k == 8) "a" else "n", if (k == 8) 5 else 1.5)), at = c(20, 14, 250, 215), xl = "operator A", yl = "operator B"), ax(c(.4, 8.8, 0, 1), bars(1:8, X, .7, "a"), at = c(330, 30, 290, 150), xl = "miesiąc", yl = "udział A")) }, sl(340, 238, 250, .9, "start", "90 : 10"), tx(560, 60, "60%", "a", 20, b = TRUE)),

"Tysiąc klientów" = sk(
  { set.seed(3); X <- numeric(24); n <- 900; for (k in 1:24) { X[k] <- n; n <- rbinom(1, n, .8) + rbinom(1, 1000 - n, .3) }; g <- expand.grid(x = 0:19, y = 0:9); list(pt(24 + 13 * g$x, 40 + 17 * g$y, ifelse(runif(200) < .6, "a", "n"), 4.5), ax(c(1, 24, 400, 950), ln(1:23, X[-24], 2:24, X[-1], "a", 2.5), ln(1, 600, 24, 600, "g", 2, TRUE), at = c(330, 30, 290, 180), xl = "miesiąc", yl = "klienci A")) }, tx(148, 235, "klienci wciąż zmieniają", "m", 15), tx(475, 245, "a podział stoi", "g", 17, b = TRUE)),

"Znajdź strzałkę, która nie skręca" = sk(
  mapp(1:3, \(i) { s <- c(1.35, .2, pi / 4)[i]; x <- c(cos(s), sin(s)); y <- c(2 * x[1] + x[2], x[1] + 2 * x[2]); ax(c(-.6, 2.6, -.4, 2.6), circ(0, 0, 1, "r"), ar(0, 0, y[1], y[2], "a", 4), ar(0, 0, x[1], x[2], "n", 4), if (i == 3) ln(-.6, -.6, 2.6, 2.6, "g", 1.5, TRUE), at = pn(i, 3, 195), ti = c("skręca", "skręca", "ten sam kierunek")[i], eq = TRUE) }), tx(200, 235, "x", "n", 20, b = TRUE), tx(240, 235, "Ax", "a", 20, b = TRUE), tx(500, 235, "Ax = 3x", "g", 21, b = TRUE)),

"Co mówi λ" = sk(mapp(1:4, \(i) { x <- 88 + 156 * (i - 1); l <- c(1.9, .5, 0, -.8)[i]; list(ln(x - 60, 185, x + 60, 45, "r", 1.5), ar(x - 10, 127, x + 28, 82, "n", 5), if (l) ar(x + 4, 134, x + 4 + 38 * l, 134 - 45 * l, "a", 4) else pt(x + 4, 134, "a", 7), tx(x, 215, c("λ > 1", "0 < λ < 1", "λ = 0", "λ < 0")[i], "i", 19, b = TRUE), tx(x, 242, c("wydłuża", "skraca", "zgniata", "odwraca")[i], "a", 16)) })),

"Dla jakiego λ figura się zapada" = sk(
  mapp(1:3, \(i) { l <- c(.2, 1, 2)[i]; ax(c(-1.2, 3, -1, 3), sq(c(2 - l, 1, 1, 2 - l), "a", F = FALSE), at = c(12 + 105 * (i - 1), 40, 100, 130), eq = TRUE) }), tx(62 + 105 * 0:2, 195, c("λ = 0.2", "λ = 1", "λ = 2"), c("m", "g", "m"), 16, b = TRUE), ax(c(-.3, 4.3, -1.5, 3.5), fn(\(x) (2 - x)^2 - 1), pt(c(1, 3), 0, "g", 8), at = c(350, 20, 270, 180), xl = "λ", yl = "det(A − λI)"), sl(180, 238, 280, .3, "λ", "1.0")),

"Trzy macierze, trzy wykresy" = sk(mapp(1:3, \(i) list(ax(c(-1.2, 2.4, -.3, 1.8), sq(list(c(2, 0, 0, 1.2), c(1, 1, 0, 1), c(0, -1, 1, 0))[[i]], "n"), at = pn(i, 3, 120, 14), eq = TRUE), ax(c(-1.5, 3.5, -.8, 3), fn(list(\(x) (x - 2) * (x - 1.2) * 1.5, \(x) (x - 1)^2, \(x) x^2 + 1)[[i]]), if (i == 1) pt(c(1.2, 2), 0, "g", 6), if (i == 2) pt(1, 0, "g", 6), at = pn(i, 3, 225, 135)), tx(110 + 210 * (i - 1), 250, c("dwa miejsca zerowe", "jedno podwójne", "żadnego")[i], c("s", "g", "a")[i], 16, b = TRUE)))),

"Podwójna λ, dwa obrazy" = sk(
  mapp(1:2, \(i) ax(c(-2.6, 2.6, -1.4, 1.4), mapp(if (i == 1) (0:7) * pi / 4 else c(0, pi), \(s) ar(0, 0, 1.25 * cos(s), 1.25 * sin(s), "g", 3)), sq(list(c(1, 0, 0, 1), c(1, .8, 0, 1))[[i]], "a"), at = pn(i, 2, 175), eq = TRUE)), mx(130, 190, list(c(2, 0), c(0, 2))), mx(440, 190, list(c(2, 1), c(0, 2))), tx(215, 222, "każdy kierunek", "s", 16, "start", TRUE), tx(525, 222, "jeden", "a", 16, "start", TRUE)),

"Oś i równik" = sk(
  circ(230, 130, 95, "n", "n", .12), par(\(s) 230 + 95 * cos(s), \(s) 130 + 27 * sin(s), 0, 2 * pi, "s", 3, "s"), ln(230, 10, 230, 250, "a", 4), par(\(s) 230 + 34 * cos(s), \(s) 24 + 9 * sin(s), -.8, 4, "g", 3), ar(206, 30, 200, 20, "g"), ar(230, 130, 310, 145, "s", 4), ar(230, 130, 175, 152, "s", 2, TRUE), tx(480, 80, "oś: λ = 1", "a", 20, b = TRUE), tx(480, 106, "strzałka stoi", "m", 16), tx(480, 155, "równik: płaszczyzna", "s", 18, b = TRUE), tx(480, 181, "obraca się w sobie", "m", 16)),

"Ta sama macierz w lepszych osiach" = sk(
  mapp(1:2, \(i) ax(c(-3, 3, -2.3, 2.3), if (i == 1) grid(c(1, 0, 0, 1)) else grid(c(1, 1, 1, -1) * .75), if (i == 1) sq(c(2, 1, 1, 2) * .7, "a", F = FALSE) else poly(c(0, 2.1, 2.8, .7), c(0, 2.1, 1.4, -.7), "a"), at = pn(i, 2, 175), eq = TRUE)), mx(130, 195, list(c(2, 1), c(1, 2)), name = "A"), mx(430, 195, list(c(3, 0), c(0, 1)), "a", name = "D"), btn(278, 205, "zmień siatkę", TRUE)),

"Setna potęga" = sk(
  ax(c(-1, 10, -.5, 6), ln(-1, -.5, 10, 5, "g", 2, TRUE), ln(-.4, .4, 2, -2, "s", 1.5, TRUE), { V <- cbind(c(.4, 1.6), c(0, 0), c(0, 0), c(0, 0), c(0, 0)); A <- \(k) c(1.7^k * c(1, .5) * 0.75 + .3^k * c(-.35, 1.2)); mapp(0:4, \(k) ar(0, 0, A(k)[1], A(k)[2], if (k == 4) "a" else "n", if (k == 4) 5 else 2.5)) }, at = c(20, 8, 400, 240)), tx(525, 85, "A¹⁰⁰x", "a", 24, b = TRUE), tx(525, 120, "wygrywa kierunek", "i", 16), tx(525, 143, "o największym λ", "g", 17, b = TRUE), sl(440, 210, 170, .35, "powtórzenia", "4")),

"Cztery kroki diagonalizacji" = sk(
  flow(c("wielomian", "det(A − λI)"), c("wartości", "3 i 1"), c("wektory", "(1, 1), (1, −1)"), c("macierze", "P i D"), y = 24, h = 72, on = 4, size = 15), mx(70, 145, list(c(2, 1), c(1, 2)), name = "A"), tx(190, 178, "=", "i", 22), mx(215, 145, list(c(1, 1), c(1, -1)), "n", name = "P"), mx(330, 145, list(c(3, 0), c(0, 1)), "a", name = "D"), mx(445, 145, list(c("½", "½"), c("½", "−½")), "n", name = "P⁻¹", cw = 40), tx(320, 235, "kolumny P to osie, przekątna D to skale", "m", 15)),

"Cień cienia" = sk(
  ar(c(235, 275, 315), 8, c(235, 275, 315), c(58, 48, 58), "g", 2), ln(30, 215, 610, 215, "m", 3), poly(c(230, 275, 320), c(130, 60, 130), "n"), ln(c(230, 320), 130, c(230, 320), 212, "m", 1.5, TRUE), ln(230, 215, 320, 215, "a", 8), tx(275, 242, "cień", "a", 17, b = TRUE), ar(345, 170, 415, 170, "m"), tx(380, 158, "jeszcze raz", "m", 14), ln(440, 215, 530, 215, "a", 8), tx(485, 242, "ten sam cień", "a", 17, b = TRUE), tx(540, 90, "P · P = P", "i", 24, b = TRUE)),

"Najbliższy punkt" = sk(
  ax(c(-1, 6, -.5, 4), fn(\(x) .5 * x, col = "n"), pt(2.2, 3.6, "g", 9), ln(2.2, 3.6, c(.6, 1.8, 4.8), c(.3, .9, 2.4), "m", 1.5, TRUE), ln(2.2, 3.6, 3.2, 1.6, "a", 4), pt(3.2, 1.6, "a", 8), tx(2, 3.7, "x", "g", 20, "end", TRUE), tx(3.4, 1.3, "Px", "a", 20, "start", TRUE), at = c(20, 8, 380, 240), eq = TRUE), tx(520, 100, "x − Px", "a", 21, b = TRUE), tx(520, 128, "prostopadłe do prostej", "m", 16), sl(440, 200, 160, .6, "miejsce na prostej")),

"Rodzaje macierzy" = sk(mapp(1:4, \(i) list(ax(c(-1.7, 1.7, -1.7, 1.7), { M <- list(c(1.4, 0, 0, .7), c(1, .5, .5, 1), c(.8, -.6, .6, .8), c(.5, .5, .5, .5))[[i]]; list(if (i < 4) grid(M) else ln(-1.6, -1.6, 1.6, 1.6, "r", 6), if (i < 4) sq(M, "a", F = FALSE)) }, if (i == 1) list(ln(-1.7, 0, 1.7, 0, "g", 4), ln(0, -1.7, 0, 1.7, "g", 4)), if (i %in% c(2, 4)) list(ln(-1.6, -1.6, 1.6, 1.6, "g", 4), ln(-1.6, 1.6, 1.6, -1.6, "g", 4)), at = pn(i, 4, 180), eq = TRUE, axes = FALSE), tx(88 + 156 * (i - 1), 212, c("diagonalna", "symetryczna", "ortogonalna", "rzut")[i], "i", 17, b = TRUE), tx(88 + 156 * (i - 1), 238, c("osie na miejscu", "osie prostopadłe", "sam obrót", "λ = 1 i λ = 0")[i], "g", 14)))),

"Obrócona elipsa" = sk(
  ax(c(-2.6, 2.6, -1.7, 1.7), par(\(s) .6 * (3 * cos(s) * 2 - 2 * sin(s)) / sqrt(5), \(s) .6 * (3 * cos(s) + 4 * sin(s)) / sqrt(5), 0, 2 * pi, "a", 3.5, "a"), ln(-2.4, -1.2, 2.4, 1.2, "g", 2.5, TRUE), ln(.82, -1.64, -.82, 1.64, "g", 2.5, TRUE), at = c(12, 8, 370, 240), eq = TRUE), tx(515, 60, "5x² − 4xy + 8y² = 36", "i", 18), mx(465, 85, list(c(5, -2), c(-2, 8))), ar(500, 150, 500, 178, "m"), tx(515, 208, "4u² + 9v² = 36", "g", 20, b = TRUE), tx(515, 235, "w osiach własnych", "m", 15)),

"Trzecia strzałka z dwóch" = sk(
  ax(c(-2, 6, -1, 5), ar(0, 0, .8, -.1, "n", 4), ar(0, 0, 1.5, .6, "s", 4), ar(0, 0, 3.6, 2.7, "a", 4), ln(0, 0, 6, 2.4, "s", 1.5, TRUE), ar(6, 2.4, 3.6, 2.7, "n", 2, TRUE), at = c(12, 8, 370, 240), eq = TRUE, tx(.9, -.4, "x", "n", 19, "start", TRUE), tx(1.5, .2, "Ax", "s", 19, "start", TRUE), tx(3.4, 3, "A²x", "a", 19, "end", TRUE)), tx(510, 90, "A²x = 4 · Ax − 3 · x", "i", 20, b = TRUE), tx(510, 125, "dla każdego x te same", "m", 16), tx(510, 147, "współczynniki 4 i −3", "g", 17, b = TRUE)),

"Potęgi i odwrotność z jednego wzoru" = sk(mapp(1:4, \(i) list(card(60, 8 + 62 * (i - 1), 330, 52, NULL, c("A² − 4A + 3I = 0", "A² = 4A − 3I", "A³ = 13A − 12I", "A⁻¹ = (4I − A) / 3")[i], size = 20, on = i > 1), tx(410, 40 + 62 * (i - 1), c("wzór wyjściowy", "przenieś", "pomnóż przez A", "pomnóż przez A⁻¹")[i], "m", 16, "start"), if (i < 4) ar(40, 34 + 62 * (i - 1), 40, 92 + 62 * (i - 1), "a")))),

"Wielomian z macierzy" = sk(
  mx(10, 70, list(c("λ² + 2λ", "3"), c("λ", "λ² − 1")), cw = 78), tx(196, 103, "=", "i", 20), tx(222, 103, "λ²", "a", 20, b = TRUE), mx(240, 70, list(c(1, 0), c(0, 1)), "a"), tx(342, 103, "+ λ", "n", 20, b = TRUE), mx(368, 70, list(c(2, 0), c(1, 0)), "n"), tx(460, 103, "+", "s", 20, b = TRUE), mx(480, 70, list(c(0, 3), c(0, -1)), "s"), tx(320, 180, "wielomian, którego współczynniki są macierzami", "i", 18, b = TRUE), btn(270, 210, "rozłóż", TRUE), btn(345, 210, "złóż"))
)
