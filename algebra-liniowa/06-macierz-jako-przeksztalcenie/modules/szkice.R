# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Rozciągnij zdjęcie" = sk(
  ax(c(-.4, 3.4, -.4, 2), grid(c(1, 0, 0, 1)), sq(c(1, 0, 0, 1), "m"), pt(.7, .8, "g", 7), at = c(12, 14, 270, 200), eq = TRUE), ar(292, 115, 340, 115, "m"),
  ax(c(-.4, 3.4, -.4, 2), grid(c(1, 0, 0, 1)), sq(c(2, 0, 0, 1.5), "a"), pt(1.4, 1.2, "g", 7), pt(2, 1.5, "a", 9, TRUE), ar(2.1, 1.55, 2.7, 1.9, "a"), at = c(350, 14, 270, 200), eq = TRUE), tx(147, 240, "(0.7, 0.8)", "g", 17, b = TRUE), tx(485, 240, "(1.4, 1.2)", "g", 17, b = TRUE)),

"Trzy wejścia, dwa wyjścia" = sk(
  rc(170, 60, 150, 130, "g", "g", .25, 2, 8), mx(192, 98, list(c(1, 0, 1), c(0, 1, 1)), cw = 34), ar(95, c(85, 125, 165), 165, c(85, 125, 165), "n"), tx(80, c(91, 131, 171), c("x", "y", "z"), "n", 20, b = TRUE), ar(325, c(100, 150), 390, c(100, 150), "a"), tx(405, c(106, 156), c("u", "v"), "a", 20, b = TRUE), tx(245, 215, "2 × 3", "m", 16),
  pl3(c(0, 0, 1), c(1, 0, 1), c(1, 1, 1), c(0, 1, 1), o = c(520, 90), s = 42), pl3(c(1, 0, 0), c(1, 1, 0), c(1, 1, 1), c(1, 0, 1), o = c(520, 90), s = 42), pl3(c(0, 1, 0), c(1, 1, 0), c(1, 1, 1), c(0, 1, 1), o = c(520, 90), s = 42), ar(520, 140, 520, 172, "a"), poly(c(480, 560, 580, 500), c(225, 225, 185, 185), "a")),

"Co zrobi ta macierz?" = sk(mapp(1:6, \(i) { M <- list(c(1.8, 0, 0, 1), c(-1, 0, 0, 1), c(1, .9, 0, 1), c(.6, -.8, .8, .6), c(1, 0, 0, 0), c(0, 0, 0, 0))[[i]]; x <- (i - 1) %% 3; y <- (i - 1) %/% 3
  list(mx(14 + 210 * x, 38 + 130 * y, list(M[1:2], M[3:4]), cw = 34), ax(c(-1.3, 2, -.5, 1.6), if (i < 5) sq(M, "a") else if (i == 5) ln(0, 0, 1, 0, "a", 6) else pt(0, 0, "a", 7), at = c(100 + 210 * x, 10 + 130 * y, 112, 90), eq = TRUE), tx(156 + 210 * x, 120 + 130 * y, c("rozciągnięcie", "odbicie", "ścinanie", "obrót", "rzut", "zero")[i], "m", 14)) })),

"Cztery filtry" = sk(
  mapp(1:4, \(i) { u <- seq(-1, 1, .5); f <- list(\(x, y) list(.8 * x - .6 * y, .6 * x + .8 * y), \(x, y) list(x + .5 * y, y), \(x, y) list(x + .5, y + .4), \(x, y) { r <- 1.35 / (1 + .35 * (x^2 + y^2)); list(x * r, y * r) })[[i]]
    ax(c(-1.7, 1.7, -1.7, 1.7), mapp(u, \(k) list(par(\(s) f(s, k)[[1]], \(s) f(s, k)[[2]], -1, 1, "a", 2), par(\(s) f(k, s)[[1]], \(s) f(k, s)[[2]], -1, 1, "n", 2))), pt(f(0, 0)[[1]], f(0, 0)[[2]], "g", 6), at = pn(i, 4, 185), ti = c("obrót", "ścinanie", "przesunięcie", "rybie oko")[i], eq = TRUE) }),
  tx(88 + 156 * 0:3, 215, c("macierz", "macierz", "zero ucieka", "proste się gną"), c("s", "s", "a", "a"), 17, b = TRUE)),

"Dwie drogi do tego samego punktu" = sk(
  mapp(1:2, \(i) ax(c(-1.5, 5, -.5, 4.5), if (i == 1) list(ar(0, 0, 2, .3, "n", 2), ar(2, .3, 2.6, 1.8, "s", 2), ar(0, 0, 2.6, 1.8, "m", 3), ar(0, 0, 3.8, 3.6, "a", 4)) else list(ar(0, 0, 2.3, 1.2, "n", 3), ar(2.3, 1.2, 3.8, 3.6, "s", 3), ar(0, 0, 3.8, 3.6, "a", 2, TRUE)), pt(3.8, 3.6, "g", 9), at = pn(i, 2, 215), ti = c("najpierw dodaj, potem przekształć", "najpierw przekształć, potem dodaj")[i], eq = TRUE)), tx(320, 246, "A(u + v) = Au + Av", "i", 20, b = TRUE)),

"Sztuczka z jedynką" = sk(
  mx(20, 80, list(c(1, 0, 3), c(0, 1, 2), c(0, 0, 1)), cw = 34, hl = c(1, 3, 2, 1)), mx(145, 80, list("x", "y", "1"), cw = 34), tx(200, 125, "=", "i", 22), mx(220, 80, list("x + 3", "y + 2", "1"), "a", cw = 62), tx(150, 200, "dopisana jedynka włącza przesunięcie", "g", 15),
  ax(c(-.5, 5, -.5, 4), sq(c(1.2, 0, 0, 1.2), "m"), poly(c(3, 4.2, 4.2, 3), c(2, 2, 3.2, 3.2), "a"), ar(.6, .6, 3.6, 2.6, "g"), at = c(330, 14, 295, 230), eq = TRUE)),

"Kolumna po kolumnie" = sk(
  mapp(1:3, \(i) ax(c(-1.6, 2.6, -.5, 2.6), ar(0, 0, c(1, 1, .5)[i], c(0, 1, 2)[i], c("n", "g", "a")[i], 4), if (i > 1) ar(0, 0, c(1, 1)[i - 1], c(0, 1)[i - 1], "r", 2), at = pn(i, 3, 165), ti = c("e₁", "kolumna B", "kolumna AB")[i], eq = TRUE)), ar(205, 100, 235, 100, "g"), tx(220, 88, "B", "g", 18, b = TRUE), ar(412, 100, 442, 100, "a"), tx(427, 88, "A", "a", 18, b = TRUE),
  mx(180, 190, list(c(-.5, 1), c(1, 1)), name = "A", cw = 42), mx(305, 190, list(c(1, 0), c(1, 2)), name = "B", hl = c(1, 1, 2, 1)), mx(430, 190, list(c(".5", "2"), c("2", "2")), "a", name = "AB", hl = c(1, 1, 2, 1))),

"Kiedy kolejność nie gra roli" = sk(
  mapp(1:3, \(i) { R <- \(a) matrix(c(cos(a), -sin(a), sin(a), cos(a)), 2, byrow = TRUE); A <- list(R(.4), diag(c(1.5, 1)), R(.8))[[i]]; B <- list(R(.6), diag(c(1, 1.4)), matrix(c(1, 1, 0, 1), 2, byrow = TRUE))[[i]]
    ax(c(-1.4, 2.2, -.3, 2.2), sq(c(t(A %*% B)), "a"), sq(c(t(B %*% A)), "n"), at = pn(i, 3, 180), ti = c("obrót i obrót", "rozciąganie i rozciąganie", "obrót i ścinanie")[i], eq = TRUE) }), tx(110 + 210 * 0:2, 215, c("AB = BA", "AB = BA", "AB ≠ BA"), c("s", "s", "a"), 19, b = TRUE)),

"Dwie strzałki na okręgu" = sk(
  ax(c(-1.35, 1.35, -1.2, 1.3), circ(0, 0, 1, "r"), ar(0, 0, cos(.6), sin(.6), "a", 4), ar(0, 0, -sin(.6), cos(.6), "n", 4), ln(cos(.6), 0, cos(.6), sin(.6), "a", 1.5, TRUE), ln(-sin(.6), 0, -sin(.6), cos(.6), "n", 1.5, TRUE), par(\(s) .3 * cos(s), \(s) .3 * sin(s), 0, .6, "g", 3), tx(.42, .1, "θ", "g", 17, b = TRUE), at = c(12, 6, 350, 248), eq = TRUE),
  mx(405, 85, list(c("cos θ", "−sin θ"), c("sin θ", "cos θ")), cw = 74, hl = c(1, 1, 2, 1)), tx(443, 165, "gdzie e₁", "a", 15), tx(520, 165, "gdzie e₂", "n", 15), sl(410, 215, 160, .3, "θ", "34°")),

"Dwa obroty" = sk(
  ax(c(-1.2, 1.2, -.3, 1.2), circ(0, 0, 1, "r"), ar(0, 0, 1, 0, "m"), ar(0, 0, cos(.6), sin(.6), "n"), ar(0, 0, cos(1.5), sin(1.5), "a", 4), par(\(s) .4 * cos(s), \(s) .4 * sin(s), 0, .6, "n", 4), par(\(s) .5 * cos(s), \(s) .5 * sin(s), .6, 1.5, "g", 4), tx(.5, .12, "α", "n", 19, b = TRUE), tx(.36, .52, "β", "g", 19, b = TRUE), at = c(12, 10, 340, 230), eq = TRUE),
  tx(495, 65, "R(β) · R(α) = R(α + β)", "i", 18, b = TRUE), tx(495, 110, "z(β) · z(α) = z(α + β)", "i", 18), sl(400, 165, 180, .3, "α", "34°"), sl(400, 220, 180, .45, "β", "52°")),

"Mapa przekształceń" = sk(tb(12, 12, list(c("", "długości", "kąty", "pola"), c("obrót", "tak", "tak", "tak"), c("odbicie", "tak", "tak", "tak"), c("ścinanie", "nie", "nie", "tak"), c("rozciąganie", "nie", "nie", "nie"), c("rzut", "nie", "nie", "zero")), cw = c(150, 100, 90, 90), rh = 40, hl = 2:3, size = 17),
  mapp(1:5, \(i) ax(c(-1.2, 2, -.3, 1.5), sq(list(c(.8, -.6, .6, .8), c(-1, 0, 0, 1), c(1, .7, 0, 1), c(1.8, 0, 0, 1), c(1, 0, 0, .03))[[i]], "a", F = FALSE), at = c(490, 16 + 40 * i, 120, 34), eq = TRUE, axes = FALSE)))
)
