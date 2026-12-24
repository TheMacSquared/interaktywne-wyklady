# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Dwa rachunki" = sk(
  mapp(1:2, \(i) { x <- c(20, 175)[i]; list(rc(x, 20, 140, 170, "w", "m", 1, 1.5, 3), tx(x + 70, 46, "RACHUNEK", "m", 13), tx(x + 14, 80, c("2 × kawa", "1 × kawa")[i], "i", 16, "start"), tx(x + 14, 106, c("1 × ciastko", "3 × ciastko")[i], "i", 16, "start"), ln(x + 14, 125, x + 126, 125, "m", 1, TRUE), tx(x + 126, 155, c("31 zł", "38 zł")[i], c("a", "n")[i], 21, "end", TRUE)) }),
  ax(c(0, 20, 0, 20), ln(5.5, 20, 15.5, 0, "a", 3), ln(0, 12.67, 20, 6, "n", 3), pt(11, 9, "g", 9), at = c(360, 14, 260, 210), xl = "kawa", yl = "ciastko"), tx(90, 230, "kawa: ?", "i", 17), tx(245, 230, "ciastko: ?", "i", 17)),

"Dwie proste" = sk(mapp(1:3, \(i) ax(c(-3, 3, -3, 3), fn(\(x) x + .5, col = "a"), if (i < 3) fn(list(\(x) -.7 * x + 1, \(x) x - 1.3)[[i]], col = "n") else fn(\(x) x + .5, col = "n", w = 8, dash = TRUE), if (i == 1) pt(.294, .794, "g", 8), at = pn(i, 3, 175), ti = c("jeden punkt", "równoległe", "ta sama prosta")[i])), tx(110 + 210 * 0:2, 235, c("jedno rozwiązanie", "brak", "nieskończenie wiele"), c("s", "a", "g"), 17, b = TRUE)),

"Proste się obracają, punkt stoi" = sk(
  mapp(1:3, \(i) list(ax(c(-1, 5, -1, 4), fn(list(\(x) 5 - x, \(x) 5 - x, \(x) 0 * x + 2)[[i]], col = "a"), if (i == 1) fn(\(x) 2 * x - 4, col = "n") else if (i == 2) ln(-1, 2, 5, 2, "n", 2.5) else ln(3, -1, 3, 4, "n", 2.5), pt(3, 2, "g", 8), at = pn(i, 3, 130, 14)),
    mx(55 + 210 * (i - 1), 172, list(list(c(1, 1, 5), c(2, -1, 4)), list(c(1, 1, 5), c(0, 1, 2)), list(c(1, 0, 3), c(0, 1, 2)))[[i]]))), ar(182, 198, 238, 198, "m"), ar(392, 198, 448, 198, "m"), tx(320, 250, "punkt przecięcia nie drgnął", "g", 15, b = TRUE)),

"Dozwolone i zakazane ruchy" = sk(
  mapp(1:4, \(i) list(card(12 + 156 * (i - 1), 14, 148, 60, NULL, c("zamień wiersze", "wiersz · 3", "dodaj 2 · wiersz", "wiersz · 0")[i], size = 16, on = i == 4),
    ax(c(-2, 4, -2, 4), fn(\(x) 3 - x, col = "a"), if (i < 4) fn(\(x) x - 1, col = "n"), if (i < 4) pt(2, 1, "g", 7) else fn(\(x) 3 - x, col = "g", w = 9, dash = TRUE), at = pn(i, 4, 218, 88)), tx(88 + 156 * (i - 1), 246, if (i < 4) "te same rozwiązania" else "przybyło rozwiązań", if (i < 4) "s" else "a", 14, b = TRUE)))),

"Trzy zakończenia" = sk(mapp(1:3, \(i) { x <- 30 + 208 * (i - 1); list(mx(x, 50, list(c(1, 2, 1, 4), c(0, 1, 3, 2), list(c(0, 0, 1, 1), c(0, 0, 0, 5), c(0, 0, 0, 0))[[i]]), cw = 38, hl = c(3, 1, 1, 4)), tx(x + 78, 165, c("0 0 1 | 1", "0 = 5", "0 = 0")[i], "i", 19, b = TRUE), tx(x + 78, 198, c("jedno rozwiązanie", "sprzeczny", "jest swoboda")[i], c("s", "a", "g")[i], 17, b = TRUE)) })),

"Trzecia mieszanka" = sk(
  mapp(1:3, \(i) { x <- c(70, 230, 470)[i]; f <- c(.7, .3, .5)[i]; list(rc(x - 45, 60, 90, 130, "w", "i", 1, 2, 8), rc(x - 43, 188 - 126 * f, 86, 126 * f, "a", NA, .5), rc(x - 43, 62, 86, 126 * (1 - f), "n", NA, .35), tx(x, 45, c("mieszanka A", "mieszanka B", "zamówienie")[i], "i", 16, b = TRUE)) }),
  tx(150, 132, "+", "i", 30), ar(290, 128, 405, 128, "m"), tx(70, 220, "2 porcje", "a", 16), tx(230, 220, "2 porcje", "a", 16), tx(470, 220, "50% orzechów", "a", 16), rc(550, 100, 16, 16, "a", NA, .5), rc(550, 130, 16, 16, "n", NA, .35), tx(572, 113, "orzechy", "m", 14, "start"), tx(572, 143, "rodzynki", "m", 14, "start")),

"Złóż wektor z dwóch innych" = sk(
  ax(c(-1, 8, -1, 5), grid(c(1, 0, 0, 1)), ar(0, 0, 2, .5, "n", 4), ar(0, 0, .5, 1.5, "s", 4), ar(2, .5, 6, 1.5, "n", 2, TRUE), ar(6, 1.5, 7, 4.5, "s", 2, TRUE), circ(7, 4.5, .3, "a", w = 3), pt(7, 4.5, "a", 4), tx(6.4, 4.7, "cel", "a", 18, b = TRUE), at = c(20, 8, 390, 240), eq = TRUE),
  tx(525, 65, "3 · u + 2 · v", "i", 21, b = TRUE), sl(450, 130, 160, .75, "ile u", "3"), sl(450, 195, 160, .5, "ile v", "2")),

"Trzecia strzałka" = sk(
  ax(c(-1, 6, -1, 4), poly(c(0, 3.6, 5, 1.4), c(0, .9, 3.3, 2.4), "g", op = .2), ar(0, 0, 3.6, .9, "n", 3), ar(0, 0, 1.4, 2.4, "s", 3), ar(0, 0, 5, 3.3, "a", 4), ln(3.6, .9, 5, 3.3, "s", 2, TRUE), ln(1.4, 2.4, 5, 3.3, "n", 2, TRUE), at = c(20, 8, 370, 240), eq = TRUE),
  tx(515, 100, "na płaszczyźnie", "i", 17), tx(515, 128, "trzecia zawsze", "a", 18, b = TRUE), tx(515, 154, "da się złożyć", "a", 18, b = TRUE), tx(515, 180, "z dwóch pierwszych", "i", 17)),

"Trzech świadków" = sk(
  mapp(1:3, \(i) list(who(70, 72 + 80 * (i - 1), c("n", "s", "a")[i], 1), card(110, 24 + 80 * (i - 1), 180, 46, NULL, c("x + y = 4", "x − y = 0", "2x + 2y = 8")[i], size = 18, on = i == 3), tx(200, 88 + 80 * (i - 1), c("", "nowa wiadomość", "powtarza pierwszego")[i], "m", 13))),
  ax(c(-1, 5, -1, 5), fn(\(x) 4 - x, col = "a", w = 8), fn(\(x) 4 - x, col = "n"), fn(\(x) x, col = "s"), pt(2, 2, "g", 9), at = c(360, 14, 260, 230))),

"Schodki" = sk(mapp(1:3, \(i) { x <- 28 + 208 * (i - 1); r <- c(3, 2, 1)[i]; w <- 38; list(mx(x, 50, list(list(c(1, 2, 0, 3), c(0, 1, 4, 1), c(0, 0, 2, 5)), list(c(1, 2, 0, 3), c(0, 0, 1, 4), rep(0, 4)), list(c(1, 2, 3, 1), rep(0, 4), rep(0, 4)))[[i]], cw = w),
  mapp(1:r, \(k) { st <- list(1:3, c(1, 3), 1)[[i]]; nx <- c(st, 5); list(ln(x + 2 + (st[k] - 1) * w, 50 + 26 * k, x + 2 + ((if (k < r) nx[k + 1] else 5) - 1) * w, 50 + 26 * k, "a", 3), ln(x + 2 + (st[k] - 1) * w, 50 + 26 * (k - 1), x + 2 + (st[k] - 1) * w, 50 + 26 * k, "a", 3)) }), tx(x + 80, 175, paste("rząd", r), "a", 21, b = TRUE)) })),

"Okno na minor" = sk(
  mx(60, 60, list(c(1, 2, 0, 3), c(2, 4, 1, 1), c(3, 6, 1, 4)), cw = 52, hl = c(1, 2, 2, 2)), ar(300, 100, 380, 100, "m"), mx(400, 74, list(c(2, 0), c(4, 1)), cw = 44, name = "det"), tx(578, 106, "= 2 ≠ 0", "a", 20, b = TRUE), tx(170, 170, "okno 2 × 2 daje niezerowy wyznacznik", "g", 15), tx(320, 215, "każde okno 3 × 3 daje zero, więc rząd = 2", "i", 18, b = TRUE)),

"Czy cel jest w zasięgu?" = sk(
  mapp(1:2, \(i) { o <- c(170, 400)[1]; o <- c(c(160, 480)[i], 130); list(pl3(c(-1.4, -1.4, 0), c(1.4, -1.4, 0), c(1.4, 1.4, 0), c(-1.4, 1.4, 0), o = o, col = "n"), ar3(c(0, 0, 0), c(1.1, -.4, 0), "n", o), ar3(c(0, 0, 0), c(-.3, 1.1, 0), "s", o), ar3(c(0, 0, 0), if (i == 1) c(.9, .8, 0) else c(.5, -.5, 1.6), "a", o, w = 4), if (i == 2) ln3(c(.5, -.5, 1.6), c(.5, -.5, 0), "m", o, dash = TRUE), tx(o[1], 235, c("b w płaszczyźnie: jest rozwiązanie", "b wystaje: brak rozwiązań")[i], c("s", "a")[i], 16, b = TRUE)) })),

"Trzy przypadki w języku rzędu" = sk(mapp(1:3, \(i) ax(c(-3, 3, -3, 3), fn(\(x) x * .8, col = "a"), if (i == 1) fn(\(x) -x, col = "n") else if (i == 2) fn(\(x) x * .8 - 1.5, col = "n") else fn(\(x) x * .8, col = "n", w = 8, dash = TRUE), at = pn(i, 3, 140, 12))), tx(110 + 210 * 0:2, 190, c("rz A = 2, rz [A|b] = 2", "rz A = 1, rz [A|b] = 2", "rz A = 1, rz [A|b] = 1"), "i", 16, b = TRUE), tx(110 + 210 * 0:2, 220, c("jedno", "brak", "parametr"), c("s", "a", "g"), 17, b = TRUE)),

"Trzy pomiary" = sk(
  ax(c(-3, 3, -2.2, 2.2), fn(\(x) .5 * x + .25, col = "a"), fn(\(x) -.9 * x + .1, col = "n"), fn(\(x) 3 * x - .9, col = "s"), poly(c(-.107, .325, .256), c(.196, .41, -.13), "g", op = .7), circ(.17, .15, .6, "g", w = 3, dash = TRUE), at = c(20, 8, 370, 240), eq = TRUE),
  tx(515, 85, "trzy równania", "i", 17), tx(515, 112, "brak wspólnego punktu", "a", 17, b = TRUE), tx(515, 160, "najlepsze przybliżenie", "g", 17, b = TRUE), tx(515, 186, "jest gdzieś w środku", "i", 16)),

"Auta w kółko" = sk(
  mapp(1:4, \(i) { P <- list(c(220, 70), c(420, 70), c(420, 200), c(220, 200)); a <- P[[i]]; b <- P[[i %% 4 + 1]]; u <- (b - a) / sqrt(sum((b - a)^2)) * 22; ar(a[1] + u[1], a[2] + u[2], b[1] - u[1], b[2] - u[2], "n", 5) }), circ(c(220, 420, 420, 220), c(70, 70, 200, 200), 17, "i", "w", 1), ar(110, 70, 200, 70, "s", 4), ar(440, 200, 530, 200, "s", 4), tx(150, 58, "100", "s", 17, b = TRUE), tx(485, 188, "100", "s", 17, b = TRUE),
  tx(320, 58, "x₁", "n", 18), tx(440, 140, "x₂", "n", 18, "start"), tx(320, 225, "x₃", "n", 18), tx(200, 140, "x₄", "n", 18, "end"), par(\(s) 320 + 45 * cos(s), \(s) 135 + 32 * sin(s), .3, 6, "a", 4), tx(320, 140, "+ t", "a", 19, b = TRUE), sl(20, 235, 150, .5, "krążące auta t", "30")),

"Prosta rozwiązań i jej przesunięcie" = sk(
  ax(c(-4, 6, -2.5, 3.5), fn(\(x) .5 * x, col = "n"), fn(\(x) .5 * x + 1.8, col = "a"), ar(-1, -.5, -1.6, 1, "g", 4), ar(2, 1, 1.4, 2.5, "g", 2, TRUE), pt(0, 0, "n", 7), pt(1.4, 2.5, "a", 7), tx(3.9, 1.2, "Ax = 0", "n", 18, "start", TRUE), tx(2.6, 3.05, "Ax = b", "a", 18, "end", TRUE), tx(-1.8, .2, "x₀", "g", 19, "end", TRUE), eq = TRUE)),

"Od schodków do bazy" = sk(
  mx(20, 40, list(c(1, 2, 0, 3), c(0, 0, 1, 4), rep(0, 4)), cw = 42, hl = c(1, 2, 3, 1)), rc(150, 41, 42, 76, "g", "g", .25), tx(c(43, 85, 127, 169), 30, c("x₁", "x₂", "x₃", "x₄"), c("m", "g", "m", "g"), 16, b = TRUE), tx(105, 150, "swobodne: x₂, x₄", "g", 16, b = TRUE), ar(225, 80, 300, 80, "m"),
  mapp(1:2, \(i) list(tx(380 + 150 * (i - 1), 32, c("x₂ = 1, x₄ = 0", "x₂ = 0, x₄ = 1")[i], "m", 15), mx(355 + 150 * (i - 1), 48, list(list(-2, 1, 0, 0), list(-3, 0, -4, 1))[[i]], c("a", "n")[i], cw = 46))), tx(320, 205, "dwie zmienne swobodne, więc dwa wektory bazy", "i", 18, b = TRUE)),

"Od układu do odpowiedzi" = sk(flow(c("macierz", "[A | b]"), c("schodki", "eliminacja"), c("dwa rzędy", "równe?"), c("parametry", "n − r"), c("rozwiązanie", "x₀ + t·v"), y = 70, h = 90, on = 5, size = 15), ar(320, 162, 320, 205, "a"), tx(320, 230, "różne: brak rozwiązań", "a", 17, b = TRUE))
)
