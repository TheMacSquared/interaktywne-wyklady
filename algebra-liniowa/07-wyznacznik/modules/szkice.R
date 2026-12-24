# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Skąd ad − bc" = sk(
  ax(c(-.3, 5.3, -.3, 4.3), poly(c(0, 5, 5, 0), c(0, 0, 4, 4), NA, "m"), poly(c(0, 4, 5, 1), c(0, 1, 4, 3), "a"), poly(c(0, 4, 4), c(0, 0, 1), "n"), poly(c(1, 5, 1), c(3, 4, 4), "n"), poly(c(0, 1, 0), c(0, 3, 3), "s"), poly(c(4, 5, 5), c(1, 4, 1), "s"), poly(c(4, 5, 5, 4), c(0, 0, 1, 1), "g"), poly(c(0, 1, 1, 0), c(3, 3, 4, 4), "g"), tx(2.5, 1.9, "pole", "a", 19, b = TRUE), at = c(12, 8, 340, 240), eq = TRUE),
  tx(495, 70, "(a + b)(c + d) − kawałki", "m", 17), ar(495, 85, 495, 115, "m"), tx(495, 150, "ad − bc", "a", 28, b = TRUE), tx(495, 190, "4 · 3 − 1 · 1 = 11", "i", 18)),

"Pochylone pudełko" = sk(
  mapp(1:2, \(i) { o <- c(c(130, 460)[i], 130); w <- list(c(.3, .2, 1.5), c(.45, -.35, .22))[[i]]; a <- c(1.5, 0, 0); b <- c(0, 1.4, 0); z <- c(0, 0, 0); list(pl3(z, a, a + b, b, o = o), pl3(w, w + a, w + a + b, w + b, col = "a", o = o), pl3(a, a + b, a + b + w, a + w, col = "g", o = o), pl3(b, a + b, a + b + w, b + w, col = "g", o = o), ar3(z, w, "a", o, w = 4)) }),
  tx(c(130, 460), 245, c("objętość = |det|", "objętość bliska 0"), c("i", "a"), 17, b = TRUE), ar(260, 120, 330, 120, "m")),

"Rozwinięcie wzdłuż wiersza" = sk(
  mx(20, 60, list(c(2, 1, 5, 3), c(0, 3, 0, 0), c(4, 2, 1, 1), c(1, 0, 2, 6)), cw = 40, hl = c(2, 1, 1, 4)), tx(100, 200, "wiersz z zerami", "g", 16, b = TRUE), ar(200, 112, 260, 112, "m"), tx(290, 119, "3 ·", "a", 22, b = TRUE), mx(320, 73, list(c(2, 5, 3), c(4, 1, 1), c(1, 2, 6)), cw = 40), tx(540, 95, "trzy składniki", "m", 16), tx(540, 118, "znikają od razu", "m", 16), tx(400, 200, "znaki:  − + − +", "i", 17), ln(100, 61, 100, 163, "a", 1, TRUE)),

"Pochylona talia" = sk(
  mapp(1:2, \(j) mapp(0:9, \(i) rc(c(50, 340)[j] + if (j == 2) 11 * i else 0, 200 - 16 * i, 170, 13, "a", "a", .25, 1.5, 2))), ar(232, 130, 294, 130, "m"), ln(320, 214, 320, 56, "g", 2, TRUE), tx(306, 100, "h", "g", 19, b = TRUE), tx(135, 240, "podstawa · h", "i", 17), tx(425, 240, "podstawa · h, to samo pole", "s", 17, b = TRUE)),

"Trzy operacje na wierszach" = sk(
  mapp(1:3, \(i) list(ax(c(-.5, 4, -.5, 3.4), poly(c(0, 2, 2.7, .7), c(0, .5, 2, 1.5), "r", op = .5), if (i == 1) poly(c(0, 2, 2.7, .7), c(0, .5, 2, 1.5), "n") else if (i == 2) poly(c(0, 2, 3.4, 1.4), c(0, .5, 3.5, 3), "g") else poly(c(0, 2, 3.7, 1.7), c(0, .5, 2.25, 1.75), "s"), at = pn(i, 3, 175), ti = c("zamiana wierszy", "wiersz · 2", "dodanie wielokrotności")[i], eq = TRUE))), tx(110 + 210 * 0:2, 218, c("znak się zmienia", "det · 2", "det bez zmian"), c("n", "g", "s"), 18, b = TRUE)),

"Wyścig rachunków" = sk(
  tx(130, c(60, 105, 150, 195), c("3 × 3", "5 × 5", "10 × 10", "20 × 20"), "i", 18, "end", TRUE), rc(150, 43 + 45 * 0:3, c(12, 40, 170, 440), 11, "a", "a", .5), rc(150, 56 + 45 * 0:3, c(10, 18, 30, 42), 11, "n", "n", .5), tx(600, 168, "2.4 · 10¹⁸ iloczynów", "a", 17, "end", TRUE), tx(205, 224, "około 2700 mnożeń", "n", 17, "start", TRUE), tx(330, 30, "pełne rozwinięcie", "a", 15), tx(490, 30, "eliminacja", "n", 15), tx(320, 252, "skala logarytmiczna", "m", 13)),

"Dwa kroki, dwie skale" = sk(
  mapp(1:3, \(i) ax(c(-.3, 3.6, -.3, 3.2), sq(list(c(1, 0, 0, 1), c(2, 0, 0, 1), c(2, 1, 0, 3))[[i]], c("m", "n", "a")[i]), at = pn(i, 3, 185), eq = TRUE)), tx(110 + 210 * 0:2, 215, c("pole 1", "pole 2", "pole 6"), c("m", "n", "a"), 20, b = TRUE), tx(c(215, 425), 60, c("× 2", "× 3"), "g", 19, b = TRUE), tx(320, 248, "det(BA) = det B · det A", "i", 18, b = TRUE)),

"Dwa lustra" = sk(
  ax(c(-2.6, 2.6, -1.5, 1.5), sq(c(1.3, 0, 0, 1.3), "m"), sq(c(-1.3, 0, 0, 1.3), "a"), sq(c(-1.3, 0, 0, -1.3), "s"), ln(0, -1.5, 0, 1.5, "g", 4), ln(-2.6, 0, 2.6, 0, "g", 4), at = c(12, 8, 390, 240), eq = TRUE), tx(520, 80, "jedno lustro: det = −1", "a", 17, b = TRUE), tx(520, 130, "dwa lustra: det = +1", "s", 17, b = TRUE), tx(520, 165, "to już zwykły obrót", "m", 16)),

"Wnioski z jednego wzoru" = sk(
  mapp(1:4, \(i) { x <- 88 + 156 * (i - 1); a <- c(78, 28, 78, 0)[i]; list(rc(x - 60, 170 - 55, 55, 55, "m", "m", .2), if (a) rc(x + 5, 170 - a, a, a, "a", "a", .3) else tx(x + 35, 152, "?", "a", 38, b = TRUE), tx(x, 40, c("det(A²)", "det(A⁻¹)", "det(2A)", "det(A + B)")[i], "i", 19, b = TRUE), tx(x, 212, c("(det A)²", "1 / det A", "4 det A", "brak reguły")[i], c("a", "a", "a", "g")[i], 18, b = TRUE)) })),

"Czego nie da się cofnąć" = sk(
  mapp(1:3, \(i) ax(c(-1.2, 2.3, -.4, 1.8), if (i < 3) sq(list(c(.8, -.6, .6, .8), c(1, .9, 0, 1))[[i]], "a") else list(ln(-1.2, -.6, 2.3, 1.15, "r", 2), ln(0, 0, 1.4, .7, "a", 6), pt(.8, .4, "g", 7), ln(.8, .4, c(.5, .2, 1.1), c(1, 1.6, -.2), "g", 1.5, TRUE)), at = pn(i, 3, 175), ti = c("obrót", "ścinanie", "rzut na prostą")[i], eq = TRUE)), tx(110 + 210 * 0:2, 220, c("obróć z powrotem", "zetnij w drugą stronę", "skąd przyszedł punkt?"), c("s", "s", "a"), 17, b = TRUE)),

"Sześć zdań o jednej macierzy" = sk(
  mapp(1:6, \(i) { x <- c(20, 330)[(i - 1) %% 2 + 1]; y <- 12 + 66 * ((i - 1) %/% 2); list(card(x, y, 290, 54, NULL, c("det A ≠ 0", "A ma odwrotność", "rząd jest pełny", "kolumny są niezależne", "zawsze jedno rozwiązanie", "nic się nie zgniata")[i], size = 16), circ(x + 22, y + 27, 8, "s", "s", .7)) }), btn(200, 218, "zepsuj macierz", TRUE), tx(350, 237, "wszystkie lampki gasną razem", "m", 15, "start")),

"Z której strony mnożyć" = sk(
  mapp(1:3, \(i) list(card(20, 12 + 82 * (i - 1), 170, 66, NULL, c("AX = B", "XA = B", "AXB = C")[i], size = 21), ar(200, 45 + 82 * (i - 1), 262, 45 + 82 * (i - 1), "m"), card(275, 12 + 82 * (i - 1), 200, 66, NULL, c("X = A⁻¹B", "X = BA⁻¹", "X = A⁻¹CB⁻¹")[i], size = 21, on = TRUE), tx(490, 50 + 82 * (i - 1), c("z lewej", "z prawej", "z obu stron")[i], "a", 18, "start", TRUE)))),

"Dwa równoległoboki" = sk(
  mapp(1:2, \(i) ax(c(-.3, 5.5, -.3, 4), if (i == 1) list(poly(c(0, 3, 4, 1), c(0, .6, 2.6, 2), "n"), ar(0, 0, 3, .6, "n", 4)) else list(poly(c(0, 4.5, 5.5, 1), c(0, 2, 4, 2), "a"), ar(0, 0, 4.5, 2, "g", 4)), ar(0, 0, 1, 2, "s", 4), at = pn(i, 2, 195), ti = c("kolumny A", "pierwsza kolumna zastąpiona przez b")[i], eq = TRUE)), tx(320, 235, "x₁ = pole drugiego / pole pierwszego", "i", 19, b = TRUE)),

"Mały mianownik" = sk(
  ax(c(0, 10, 0, 5), fn(\(x) .5 * x + .3), fn(\(x) .42 * x + .7, col = "n"), fn(\(x) .455 * x + .7, col = "n", dash = TRUE), pt(5, 2.8, "g", 9), pt(8.9, 4.75, "g", 9, TRUE), ar(5.4, 2.6, 8.6, 4.2, "g"), at = c(20, 8, 600, 180)), tx(320, 225, "drobna zmiana prostej, duży skok rozwiązania", "a", 18, b = TRUE), tx(320, 250, "wyznacznik bliski zera", "m", 15)),

"Gdy wyznacznik jest zerem" = sk(
  mapp(1:2, \(i) ax(c(-3, 3, -2, 2), fn(\(x) .6 * x + .4), if (i == 1) fn(\(x) .6 * x - .9, col = "n") else fn(\(x) .6 * x + .4, col = "n", w = 9, dash = TRUE), at = pn(i, 2, 170))), tx(c(165, 475), 205, c("sprzeczny", "nieskończenie wiele"), c("a", "g"), 20, b = TRUE), tx(320, 240, "wzory Cramera milczą, trzeba wrócić do schodków", "i", 16))
)
