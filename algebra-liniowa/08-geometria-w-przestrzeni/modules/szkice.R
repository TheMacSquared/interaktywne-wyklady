# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Walizka" = sk(
  ln(20, 210, 620, 210, "m", 3), who(130, 195, "i", 2.2), rc(330, 130, 110, 68, "a", "a", .3, 2, 8), circ(c(350, 420), 204, 6, "i", "i", 1), ln(330, 135, 175, 90, "i", 4), ar(330, 135, 220, 50, "a", 5), ln(220, 50, 220, 210, "m", 1.5, TRUE), ar(330, 210, 222, 210, "g", 6), tx(265, 60, "F", "a", 22, "start", TRUE), tx(275, 235, "część, która ciągnie", "g", 15, b = TRUE), sl(470, 60, 145, .4, "kąt rączki", "38°"), sl(470, 120, 145, .6, "siła", "50 N")),

"Zgodne, prostopadłe, przeciwne" = sk(
  mapp(1:3, \(i) { s <- c(.7, pi / 2, 2.5)[i]; ax(c(-1.3, 1.5, -.5, 1.4), ar(0, 0, 1.3, 0, "n", 4), ar(0, 0, cos(s), sin(s), "a", 4), ln(cos(s), sin(s), cos(s), 0, "m", 1.5, TRUE), ln(0, 0, cos(s), 0, "g", 7), at = pn(i, 3, 175), eq = TRUE, axes = FALSE) }), tx(110 + 210 * 0:2, 205, c("dodatni", "zero", "ujemny"), c("s", "g", "a"), 20, b = TRUE), tx(110 + 210 * 0:2, 232, c("kąt ostry", "kąt prosty", "kąt rozwarty"), "m", 15)),

"Podobny gust" = sk(
  tb(12, 20, list(c("", "Ola", "Kuba"), c("Komedia", "5", "4"), c("Dramat", "1", "2"), c("Horror", "2", "1")), c(100, 70, 70), 38, size = 16), ax(c(0, 5.5, 0, 4), ar(0, 0, 5, 1, "a", 4), ar(0, 0, 4, 2, "n", 4), par(\(s) 2 * cos(s), \(s) 2 * sin(s), .197, .464, "g", 5), tx(5, 1.4, "Ola", "a", 17, b = TRUE), tx(4, 2.4, "Kuba", "n", 17, b = TRUE), at = c(300, 14, 320, 200), xl = "komedia", yl = "dramat"), tx(120, 215, "cos θ ≈ 0.96", "g", 20, b = TRUE), tx(120, 242, "mały kąt, podobny gust", "m", 15)),

"Klucz i śruba" = sk(
  poly(200 + 32 * cos(pi / 3 * 0:5), 150 + 18 * sin(pi / 3 * 0:5), "m", "i", .4), ln(225, 152, 440, 185, "m", 14), ar(440, 185, 500, 95, "a", 5), ar(200, 145, 200, 25, "g", 6), par(\(s) 200 + 62 * cos(s), \(s) 150 - 26 * sin(s), .2, 2.8, "n", 3), tx(510, 100, "F", "a", 22, "start", TRUE), tx(335, 200, "r", "i", 22, b = TRUE), tx(215, 40, "M = r × F", "g", 20, "start", TRUE), sl(30, 230, 160, .7, "długość", "30 cm"), sl(230, 230, 160, .5, "siła", "60 N"), sl(430, 230, 160, .9, "kąt", "85°")),

"Pchanie wzdłuż klucza" = sk(
  mapp(1:2, \(i) { x <- c(60, 375)[i]; list(poly(x + 26 * cos(pi / 3 * 0:5), 140 + 26 * sin(pi / 3 * 0:5), "m", "i", .4), ln(x + 26, 140, x + 170, 140, "m", 13), if (i == 1) ar(x + 165, 135, x + 165, 65, "a", 5) else ar(x + 235, 140, x + 178, 140, "a", 5), if (i == 1) par(\(s) x + 50 * cos(s), \(s) 140 - 50 * sin(s), .5, 2.4, "g", 4)) }), tx(c(145, 480), 215, c("śruba się kręci", "nic: r × F = 0"), c("s", "a"), 19, b = TRUE), tx(480, 240, "strzałki równoległe", "m", 15)),

"Pole i strzałka" = sk({ o <- c(220, 150); a <- c(1.7, .2, 0); b <- c(.2, 1.6, 0); z <- c(0, 0, 0); list(pl3(z, a, a + b, b, o = o, s = 58), ar3(z, a, "n", o, 58, 4), ar3(z, b, "s", o, 58, 4), ar3(z, c(0, 0, 2), "a", o, 58, 5), ar3(z, c(0, 0, -.9), "a", o, 58, 2, TRUE), tx3(a, "a", "n", o, 58), tx3(b, "b", "s", o, 58, dx = -12), tx3(c(0, 0, 1.9), "a × b", "a", o, 58, 20, dx = 36, dy = 8)) },
  tx(490, 90, "długość = pole", "i", 18, b = TRUE), tx(490, 118, "równoległoboku", "i", 18, b = TRUE), tx(490, 165, "b × a pokazuje", "m", 16), tx(490, 187, "w drugą stronę", "m", 16)),

"Podstawa razy wysokość" = sk({ o <- c(210, 145); a <- c(1.6, 0, 0); b <- c(0, 1.5, 0); w <- c(.5, .4, 1.3); z <- c(0, 0, 0); list(pl3(z, a, a + b, b, col = "g", o = o, s = 72, op = .4), pl3(w, w + a, w + a + b, w + b, o = o, s = 72), ln3(a, a + w, "n", o, 72), ln3(b, b + w, "n", o, 72), ln3(a + b, a + b + w, "n", o, 72), ar3(z, w, "a", o, 72, 4), ar3(z, c(0, 0, 1.3), "s", o, 72, 4), ln3(w, c(0, 0, 1.3), "m", o, 72, 1.5, TRUE), tx3(c(0, 0, 1.2), "h", "s", o, 72, 20, dx = -14)) },
  tx(490, 100, "V = |(a × b) · c|", "i", 21, b = TRUE), tx(490, 140, "pole podstawy · h", "g", 18), tx(490, 175, "liczy się tylko wysokość c", "m", 15)),

"Płaszczyzna i jej strzałka" = sk({ o <- c(210, 150); list(pl3(c(-1.4, -1.2, .3), c(1.4, -1.2, -.2), c(1.4, 1.2, -.3), c(-1.4, 1.2, .2), o = o, s = 62), ar3(c(0, 0, 0), c(.25, .1, 1.5), "a", o, 62, 5), pt(210, 150, "g", 8), tx3(c(.25, .1, 1.4), "n = (A, B, C)", "a", o, 62, dx = 72), tx(222, 170, "P₀", "g", 18, "start", TRUE)) }, tx(505, 110, "Ax + By + Cz + D = 0", "i", 18, b = TRUE), tx(505, 145, "strzałka to współczynniki", "a", 15), tx(505, 175, "punkt ustala D", "g", 15)),

"Trzy przepisy na płaszczyznę" = sk(
  mapp(1:3, \(i) { o <- c(110 + 210 * (i - 1), 120); list(pl3(c(-1.2, -1.2, 0), c(1.2, -1.2, 0), c(1.2, 1.2, 0), c(-1.2, 1.2, 0), o = o, s = 45), pt(o[1], o[2], "g", 7), if (i == 1) ar3(c(0, 0, 0), c(0, 0, 1.7), "a", o, 45, 4) else if (i == 2) pt(o[1] + c(-45, 40), o[2] + c(4, -14), "g", 7) else list(ar3(c(0, 0, 0), c(1, 0, 0), "a", o, 45, 4), ar3(c(0, 0, 0), c(0, 1, 0), "n", o, 45, 4)), tx(o[1], 212, c("punkt i normalna", "trzy punkty", "punkt i dwa kierunki")[i], "i", 17, b = TRUE)) }), tx(320, 245, "zawsze ta sama płaszczyzna", "m", 15)),

"Dwa drony" = sk(
  ln(60, 210, 560, 50, "a", 2, TRUE), ln(80, 60, 540, 215, "n", 2, TRUE), ar(60, 210, 250, 149, "a", 4), ar(80, 60, 390, 164, "n", 4), mapp(1:2, \(i) { x <- c(250, 390)[i]; y <- c(149, 164)[i]; k <- c("a", "n")[i]; list(ln(x - 20, y - 8, x + 20, y - 8, k, 4), circ(x + c(-20, 20), y - 14, 8, k), rc(x - 8, y - 12, 16, 12, k, k, .8)) }), circ(319, 131, 18, "g", w = 3, dash = TRUE), tx(320, 42, "tory się przecinają", "g", 16, b = TRUE), tx(320, 64, "ale o różnym czasie", "m", 15), sl(220, 238, 220, .45, "czas", "4.2 s")),

"Szkielet domu" = sk({ o <- c(230, 130); A <- c(0, 0, 0); B <- c(2, 0, 0); C <- c(2, 1.6, 0); D <- c(0, 1.6, 0); u <- c(0, 0, 1); R1 <- c(0, .8, 1.7); R2 <- c(2, .8, 1.7); list(pl3(D, C, C + u, D + u, o = o, s = 68), pl3(B, C, C + u, R2, B + u, o = o, s = 68), pl3(D + u, C + u, R2, R1, col = "a", o = o, s = 68), ln3(R1, R2, "g", o, 68, 5), ln3(C + u, R2, "s", o, 68, 5)) },
  card(430, 30, 195, 56, NULL, c("kalenica i ściana"), size = 16), tx(527, 108, "równoległe", "s", 18, b = TRUE), card(430, 135, 195, 56, NULL, "krokiew i podłoga", size = 16), tx(527, 213, "przecinają się", "a", 18, b = TRUE)),

"Dwie proste w przestrzeni" = sk(
  mapp(1:4, \(i) { o <- c(88 + 156 * (i - 1), 130); list(pl3(c(-1, -1, 0), c(1, -1, 0), c(1, 1, 0), c(-1, 1, 0), col = "r", o = o, s = 40, op = .2, w = 1), ln3(c(-1.1, if (i == 1) -.4 else 0, 0), c(1.1, if (i == 1) -.4 else 0, 0), "a", o, 40, 4), switch(i, ln3(c(-1.1, .5, 0), c(1.1, .5, 0), "n", o, 40, 4), ln3(c(-1.1, 0, 0), c(1.1, 0, 0), "n", o, 40, 4, TRUE), ln3(c(0, -1.1, 0), c(0, 1.1, 0), "n", o, 40, 4), list(ln3(c(.3, -1.1, 1.2), c(.3, 1.1, 1.2), "n", o, 40, 4), ln3(c(.3, 0, 0), c(.3, 0, 1.2), "g", o, 40, 2, TRUE))), tx(o[1], 215, c("równoległe", "pokrywają się", "przecinają się", "skośne")[i], if (i == 4) "a" else "i", 17, b = TRUE)) }), btn(270, 226, "obróć widok", TRUE)),

"Najkrótsza droga" = sk({ o <- c(260, 160); P <- c(0, 0, 1.8); list(pl3(c(-1.7, -1.3, 0), c(1.7, -1.3, 0), c(1.7, 1.3, 0), c(-1.7, 1.3, 0), o = o, s = 62), mapp(list(c(1.1, -.3, 0), c(-.5, .9, 0), c(1, .9, 0)), \(q) ln3(P, q, "m", o, 62, 2, TRUE)), ln3(P, c(0, 0, 0), "a", o, 62, 5), pt(260, 160 - 1.8 * 62, "g", 8), pt(260, 160, "a", 7), tx3(P, "P", "g", o, 62, 20, dx = 16)) }, tx(530, 80, "najkrótsza", "a", 18, b = TRUE), tx(530, 105, "jest prostopadła", "a", 18, b = TRUE), tx(530, 145, "d = 1.80", "i", 20)),

"Mostek między prostymi" = sk(
  ln(40, 60, 420, 130, "a", 4), ln(60, 230, 420, 165, "n", 4), ln(120, 75, 330, 181, "m", 2, TRUE), ln(330, 113, 150, 214, "m", 2, TRUE), ln(262, 101, 279, 190, "g", 6), pt(c(262, 279), c(101, 190), "g", 7), tx(300, 145, "d", "g", 22, "start", TRUE), tx(530, 90, "najkrótszy mostek", "g", 17, b = TRUE), tx(530, 116, "prostopadły do obu", "g", 17, b = TRUE), sl(450, 175, 160, .55, "koniec na pierwszej"), sl(450, 230, 160, .5, "koniec na drugiej")),

"Położenia trzech płaszczyzn" = sk(
  mapp(1:4, \(i) { o <- c(88 + 156 * (i - 1), 125); s <- 38; h <- \(z, k) pl3(c(-1, -1, z), c(1, -1, z), c(1, 1, z), c(-1, 1, z), col = k, o = o, s = s); if (i == 1) list(h(0, "n"), pl3(c(0, -1, -1), c(0, 1, -1), c(0, 1, 1), c(0, -1, 1), col = "a", o = o, s = s), pl3(c(-1, 0, -1), c(1, 0, -1), c(1, 0, 1), c(-1, 0, 1), col = "s", o = o, s = s), pt(o[1], o[2], "g", 7)) else if (i == 2) list(h(0, "n"), pl3(c(0, -1, -1), c(0, 1, -1), c(0, 1, 1), c(0, -1, 1), col = "a", o = o, s = s), pl3(c(-.8, -1, -.8), c(-.8, 1, -.8), c(.8, 1, .8), c(.8, -1, .8), col = "s", o = o, s = s), ln3(c(0, -1, 0), c(0, 1, 0), "g", o, s, 5)) else if (i == 3) list(h(-.6, "n"), pl3(c(-1, -1, -.6), c(-1, 1, -.6), c(0, 1, .9), c(0, -1, .9), col = "a", o = o, s = s), pl3(c(1, -1, -.6), c(1, 1, -.6), c(0, 1, .9), c(0, -1, .9), col = "s", o = o, s = s)) else list(h(-.9, "n"), h(0, "a"), h(.9, "s")) }),
  tx(88 + 156 * 0:3, 225, c("punkt", "prosta", "„namiot”: brak", "równoległe: brak"), c("s", "g", "a", "a"), 16, b = TRUE)),

"Ostatnia płaszczyzna" = sk({ o <- c(200, 140); s <- 75; list(pl3(c(-1.2, -1, 0), c(1.2, -1, 0), c(1.2, 1, 0), c(-1.2, 1, 0), o = o, s = s), pl3(c(0, -1, -1), c(0, 1, -1), c(0, 1, 1), c(0, -1, 1), col = "s", o = o, s = s), ln3(c(0, -1.3, 0), c(0, 1.3, 0), "g", o, s, 5), pl3(c(-1, -.3, -.8), c(1, -.3, -.8), c(1, .5, .9), c(-1, .5, .9), col = "a", o = o, s = s, w = 3)) }, sl(430, 60, 180, .4, "obrót"), sl(430, 115, 180, .6, "przesunięcie"), tx(520, 170, "rz A = 3,  rz [A|b] = 3", "i", 17, b = TRUE), tx(520, 205, "jedno rozwiązanie", "s", 18, b = TRUE)),

"Który iloczyn?" = sk(
  mapp(1:5, \(i) card(12, 8 + 49 * (i - 1), 270, 42, NULL, c("Jaki jest kąt?", "Jakie pole ma trójkąt?", "Jaką objętość ma bryła?", "Jak daleko do płaszczyzny?", "Czy leżą w jednej płaszczyźnie?")[i], size = 16)), mapp(1:3, \(i) card(420, 18 + 82 * (i - 1), 208, 60, NULL, c("skalarny  a · b", "wektorowy  a × b", "mieszany  (a × b) · c")[i], size = 17, on = TRUE)), ln(284, 29 + 49 * 0:4, 418, c(48, 130, 212, 48, 212), c("a"), 2))
)
