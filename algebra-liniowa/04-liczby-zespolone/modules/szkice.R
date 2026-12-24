# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Równania bez rozwiązań" = sk(
  mapp(4:1, \(i) circ(c(130, 180, 215, 235)[i], 130, c(38, 72, 98, 120)[i], c("n", "s", "g", "a")[i], c("n", "s", "g", "a")[i], 0.1)),
  tx(c(130, 213, 283, 334), 137, c("ℕ", "ℤ, ℚ", "ℝ", "ℂ"), c("n", "s", "g", "a"), 24, b = TRUE),
  tx(460, 62 + 42 * 0:3, c("x + 3 = 1", "2x = 1", "x² = 2", "x² = −1"), "i", 19, "start"), tx(600, 62 + 42 * 0:3, c("ℤ", "ℚ", "ℝ", "?"), c("s", "s", "g", "a"), 20, b = TRUE)),

"Bombelli nie rezygnuje" = sk(
  tx(320, 28, "x³ = 15x + 4", "i", 20, b = TRUE), flow(c("wzór", "Cardana"), c("√(−121)", "rezygnować?"), c("2 + 11i", "2 − 11i"), c("części z i", "się znoszą"), c("x = 4", "naprawdę"), y = 70, h = 76, on = c(2, 5), size = 15),
  tx(320, 195, "4³ = 64 = 15 · 4 + 4", "s", 18, b = TRUE), tx(320, 228, "droga przez „nieistniejące” liczby kończy się na zwykłej", "m", 15)),

"Rachunki na a + bi" = sk(
  mapp(1:3, \(i) { x <- 12 + 208 * (i - 1); list(card(x, 14, 200, 232, c("suma", "iloczyn", "iloraz")[i], on = i == 3), tx(x + 100, 80 + 40 * 0:2, list(c("(2 + 3i) + (1 − i)", "2 + 1,  3i − i", "3 + 2i"), c("(2 + 3i)(1 − i)", "2 − 2i + 3i − 3i²", "5 + i"), c("(2 + 3i)/(1 − i)", "razy (1 + i)/(1 + i)", "(−1 + 5i)/2"))[[i]], c("i", "m", "a"), 17)) }), tx(320, 205, "i² = −1", "g", 18, b = TRUE)),

"Dodawanie to przesunięcie" = sk(
  ax(c(-1, 7, -1, 5), grid(c(1, 0, 0, 1)), poly(c(0, 4, 5, 1), c(0, 1, 4, 3), "g", op = 0.2), ar(0, 0, 4, 1, "n"), ar(0, 0, 1, 3, "s"), ar(4, 1, 5, 4, "s", 2, TRUE), ar(0, 0, 5, 4, "a"), tx(4.2, .7, "z", "n", 20, "start", TRUE), tx(.6, 3.1, "w", "s", 20, b = TRUE), tx(5.2, 4, "z + w", "a", 20, "start", TRUE), eq = TRUE)),

"Dwa adresy jednego punktu" = sk(
  mapp(1:2, \(i) ax(c(-.7, 4.5, -.7, 3.6), if (i == 1) list(ln(0, 2.4, 3.2, 2.4, "n", 2, TRUE), ln(3.2, 0, 3.2, 2.4, "n", 2, TRUE), tx(3.2, -.4, "a", "n", 19, b = TRUE), tx(-.3, 2.3, "b", "n", 19, b = TRUE))
    else list(ar(0, 0, 3.2, 2.4), par(\(s) .9 * cos(s), \(s) .9 * sin(s), 0, .6435, "a", 3), tx(1.4, 1.5, "r", "a", 20, b = TRUE), tx(1.2, .3, "φ", "a", 20, b = TRUE)), pt(3.2, 2.4, "i", 8), at = pn(i, 2, 226), ti = c("a + bi", "r(cos φ + i sin φ)")[i])), btn(262, 230, "a, b"), btn(322, 230, "r, φ", TRUE)),

"Lustro" = sk(
  ax(c(-1, 6.5, -2.6, 2.6), ln(-1, 0, 6.5, 0, "g", 5), ar(0, 0, 3, 2, "a"), ar(0, 0, 3, -2, "n"), ln(3, 2, 3, -2, "m", 1.5, TRUE), pt(6, 0, "s", 7), tx(3.2, 2.1, "z", "a", 20, "start", TRUE), tx(3.2, -2.2, "z̄", "n", 20, "start", TRUE), tx(5.9, .4, "z + z̄", "s", 17, b = TRUE), at = c(20, 8, 370, 244), eq = TRUE),
  tx(520, 95, "z + z̄ = 2a", "s", 20, b = TRUE), tx(520, 140, "z · z̄ = |z|²", "a", 20, b = TRUE), tx(520, 180, "obie rzeczywiste", "m", 16)),

"Pół drogi do −1" = sk(
  ax(c(-2.4, 2.4, -1.45, 1.45), circ(0, 0, 1, "r"), mapp(0:3, \(k) list(par(cos, sin, k * pi / 2 + .12, (k + 1) * pi / 2 - .12, if (k < 2) "a" else "n", 4), pt(cos(k * pi / 2), sin(k * pi / 2), if (k == 0) "i" else if (k < 3) "a" else "n", 8))), tx(c(1.2, .15, -1.2, .15), c(.12, 1.18, .12, -1.3), c("1", "i", "−1", "−i"), "i", 20, c("start", "start", "end", "start"), TRUE), tx(1.05, .85, "· i", "a", 18, b = TRUE), tx(-1.05, .85, "· i", "a", 18, b = TRUE), at = c(20, 6, 400, 248), eq = TRUE),
  tx(520, 100, "dwa razy „· i”", "a", 18, b = TRUE), tx(520, 130, "to raz „· (−1)”", "a", 18, b = TRUE), btn(480, 165, "pomnóż przez i", TRUE)),

"Iloczyn obraca i skaluje" = sk(
  ax(c(-3.5, 4.5, -.5, 3.6), ar(0, 0, 2 * cos(.5), 2 * sin(.5), "n"), ar(0, 0, 1.6 * cos(1.1), 1.6 * sin(1.1), "s"), ar(0, 0, 3.2 * cos(1.6), 3.2 * sin(1.6), "a", 4), par(\(s) .8 * cos(s), \(s) .8 * sin(s), 0, .5, "n", 4), par(\(s) 1.05 * cos(s), \(s) 1.05 * sin(s), 0, 1.1, "s", 4), par(\(s) 1.3 * cos(s), \(s) 1.3 * sin(s), 0, 1.6, "a", 4), tx(1.95, .9, "z", "n", 20, "start", TRUE), tx(.85, 1.5, "w", "s", 20, "start", TRUE), tx(-.2, 3.1, "zw", "a", 20, "end", TRUE), at = c(10, 8, 440, 240), eq = TRUE),
  tx(540, 100, "długości się mnożą", "i", 16), tx(540, 125, "2 · 1.6 = 3.2", "a", 17, b = TRUE), tx(540, 170, "kąty się dodają", "i", 16), tx(540, 195, "29° + 63° = 92°", "a", 17, b = TRUE)),

"Spirala potęg" = sk(
  mapp(1:3, \(i) { r <- c(.85, 1, 1.12)[i]; k <- 0:13; X <- r^k * cos(k * .6); Y <- r^k * sin(k * .6); ax(c(-1, 1, -1, 1) * c(1.5, 1.5, 3.6)[i], circ(0, 0, 1, "r"), ln(head(X, -1), head(Y, -1), X[-1], Y[-1], "m", 1.5), pt(X, Y, c("n", "s", "a")[i], 5), at = pn(i, 3), eq = TRUE, ti = c("|z| < 1: do zera", "|z| = 1: po okręgu", "|z| > 1: ucieka")[i]) })),

"Jeden punkt, wiele kątów" = sk(
  mapp(1:2, \(j) ax(c(-1.5, 1.5, -1.25, 1.25), circ(0, 0, 1, "r"), if (j == 1) list(par(\(s) (.45 + s * .025) * cos(s), \(s) (.45 + s * .025) * sin(s), 0, 4 * pi + 1, "n", 2.5), ar(0, 0, cos(1), sin(1), "a"), pt(cos(1), sin(1), "a", 9)) else mapp(0:2, \(k) list(ar(0, 0, cos((1 + 2 * pi * k) / 3), sin((1 + 2 * pi * k) / 3), c("a", "n", "s")[k + 1]), pt(cos((1 + 2 * pi * k) / 3), sin((1 + 2 * pi * k) / 3), c("a", "n", "s")[k + 1], 8))), at = c(20 + 380 * (j - 1), 30, 220, 200), eq = TRUE)),
  tx(130, 22, "jeden punkt", "i", 16, b = TRUE), tx(510, 22, "trzy pierwiastki", "i", 16, b = TRUE), tx(320, 85 + 28 * 0:2, c("φ", "φ + 360°", "φ + 720°"), c("a", "n", "s"), 18, b = TRUE), ar(275, 170, 365, 170, "m"), tx(320, 195, "podziel przez 3", "m", 15)),

"Wierzchołki wielokąta" = sk(mapp(1:4, \(i) { n <- c(3, 4, 5, 8)[i]; s <- 2 * pi * (1:n) / n; ax(c(-1.25, 1.25, -1.25, 1.25), circ(0, 0, 1, "r"), poly(cos(s), sin(s), "g", "g", .2), pt(cos(s), sin(s), "a", 6), at = pn(i, 4), eq = TRUE) }), tx(88 + 156 * 0:3, 240, c("z³ = 1", "z⁴ = 1", "z⁵ = 1", "z⁸ = 1"), "i", 18, b = TRUE)),

"Pętla wokół zera" = sk(
  mapp(1:3, \(i) { r <- c(.6, 1.03, 1.6)[i]; w <- \(s) r^3 * exp(3i * s) + .6 * r * exp(1i * s) + 1.7; ax(c(-1, 1, -1, 1) * c(4, 4, 7.2)[i], par(\(s) Re(w(s)), \(s) Im(w(s)), 0, 2 * pi, "a", 3), pt(0, 0, "g", 8), at = pn(i, 3), ti = c("małe r: zero na zewnątrz", "pętla trafia w zero", "duże r: zero w środku")[i], eq = TRUE) })),

"Rozkład na czynniki" = sk(
  mapp(1:3, \(i) ax(c(-2.2, 2.2, -2, 2), list(pt(c(-1.4, .4, 1.6), 0, "s", 8), list(pt(-1.2, 0, "s", 8), pt(.8, c(1.2, -1.2), "a", 8), ln(.8, 1.2, .8, -1.2, "a", 1.5, TRUE)), list(pt(c(-1, -1, 1.1, 1.1), c(.9, -.9, 1.3, -1.3), "a", 8), ln(c(-1, 1.1), c(.9, 1.3), c(-1, 1.1), c(-.9, -1.3), "a", 1.5, TRUE)))[[i]], at = pn(i, 3, 170))),
  tx(110 + 210 * 0:2, 225, c("trzy rzeczywiste", "jeden i para", "dwie pary"), "i", 16, b = TRUE), tx(320, 250, "nierzeczywiste pierwiastki chodzą parami", "m", 14)),

"Dwa kołki i sznurek" = sk(
  par(\(s) 250 + 190 * cos(s), \(s) 130 + 105 * sin(s), 0, 2 * pi, "r", 3), par(\(s) 250 + 190 * cos(s), \(s) 130 - 105 * sin(s), .9, 3, "a", 4), ln(92, 130, 368, 46, "g", 3), ln(408, 130, 368, 46, "g", 3), circ(c(92, 408), 130, 7, "i", "i", 1), pt(368, 46, "a", 8), poly(c(368, 396, 404, 376), c(46, 6, 12, 50), "g"),
  sl(470, 90, 150, .6, "odległość kołków"), sl(470, 160, 150, .7, "sznurek"), tx(250, 135, "suma odległości stała", "m", 15)),

"Warunek i kształt" = sk(
  mapp(1:5, \(i) { x <- 66 + 127 * (i - 1); list(switch(i, list(circ(x, 95, 42, "a", w = 3), pt(x, 95)), list(pt(x + c(-30, 30), 95), ln(x, 45, x, 145, "a", 3)), list(par(\(s) x + 52 * cos(s), \(s) 95 + 34 * sin(s), 0, 2 * pi, "a", 3), pt(x + c(-39, 39), 95)),
    list(par(\(s) x + 18 * cosh(s), \(s) 95 + 28 * sinh(s), -1.3, 1.3, "a", 3), par(\(s) x - 18 * cosh(s), \(s) 95 + 28 * sinh(s), -1.3, 1.3, "a", 3), pt(x + c(-33, 33), 95)), list(par(\(s) x + s, \(s) 110 - s^2 / 45, -48, 48, "a", 3), pt(x, 98), ln(x - 52, 122, x + 52, 122, "n", 2))),
    tx(x, 178, c("okrąg", "symetralna", "elipsa", "hiperbola", "parabola")[i], "i", 16, b = TRUE), tx(x, 205, c("|z − a| = r", "równe odległości", "stała suma", "stała różnica", "punkt i prosta")[i], "m", 14)) })),

"Od krzywej do obszaru" = sk(
  mapp(1:3, \(i) { x <- 110 + 210 * (i - 1); list(if (i == 1) circ(x, 110, 70, "a", w = 3), if (i == 2) circ(x, 110, 70, "a", "a", .3, 3), if (i == 3) list(par(\(s) x + 70 * cos(s), \(s) 110 - 70 * sin(s), 0, pi, "a", 3, "a"), par(\(s) x + 70 * cos(s), \(s) 110 + 70 * sin(s), 0, pi, "a", 2, dash = TRUE), ln(x - 95, 110, x + 95, 110, "n", 3)), tx(x, 218, c("|z| = 2", "|z| ≤ 2", "|z| ≤ 2  i  Im z ≥ 0")[i], "i", 18, b = TRUE)) })),

"Działanie to ruch" = sk(
  mapp(1:4, \(i) { x <- 12 + 156 * (i - 1); list(rc(x, 14, 148, 232, "w", "r", 1, 1.5, 6), switch(i, ar(x + 35, 130, x + 112, 75, "a", 4), list(ar(x + 30, 135, x + 90, 130, "n"), ar(x + 30, 135, x + 70, 50, "a"), par(\(s) x + 30 + 45 * cos(s), \(s) 135 - 45 * sin(s), .15, 1, "g", 3)), list(ln(x + 20, 100, x + 128, 100, "g", 3), ar(x + 40, 100, x + 105, 58, "a"), ar(x + 40, 100, x + 105, 142, "n")), list(pt(x + c(35, 112), c(130, 65), "a", 7), ln(x + 35, 130, x + 112, 65, "g", 3, TRUE))),
    tx(x + 74, 185, c("dodawanie", "mnożenie", "sprzężenie", "|z − w|")[i], "i", 17, b = TRUE), tx(x + 74, 212, c("przesunięcie", "obrót i skala", "odbicie", "odległość")[i], "a", 15)) }))
)
