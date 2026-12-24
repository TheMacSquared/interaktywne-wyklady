# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Powiększ zbiornik" = sk(
  mapp(1:2, \(i) { s <- c(50, 100)[i]; x <- c(50, 170)[i]; list(rc(x, 210 - s, s, s, "n", "n", 0.35), poly(x + c(0, s * .35, s * 1.35, s), 210 - s - c(0, s * .35, s * .35, 0), "n", op = 0.2), poly(x + s + c(0, s * .35, s * .35, 0), 210 - c(s, s * 1.35, s * .35, 0), "n", op = 0.5)) }),
  tx(c(75, 220), 236, c("bok 1", "bok 2"), "m", 15), tx(400, 62, "farba", "a", 17, "start", TRUE), rc(400, 74, 25, 26, "a", "a", 0.5), rc(400, 74, 100, 26, "a", "a", 0.2), tx(515, 94, "4 razy więcej", "a", 16, "start"),
  tx(400, 142, "woda", "n", 17, "start", TRUE), rc(400, 154, 200, 26, "n", "n", 0.2), rc(400, 154, 25, 26, "n", "n", 0.5), tx(500, 204, "8 razy więcej", "n", 16), sl(400, 238, 200, 0.5, "", "")),

"Rodzina potęg" = sk(mapp(1:6, \(i) { p <- c(3, 2, 1/2, 1/3, -1, -2)[i]; f <- if (i == 4) \(x) sign(x) * abs(x)^p else \(x) x^p
  ax(c(-2, 2, -2, 2), if (i != 3) fn(f, -2, -0.01, "a"), fn(f, if (i > 4) 0.01 else 0, 2, "a"), at = pn((i - 1) %% 3 + 1, 3, 130, 20) + c(0, if (i > 3) 130 else 0, 0, 0), ti = c("x³", "x²", "x^(1/2)", "x^(1/3)", "x⁻¹", "x⁻²")[i]) })),

"Kiedy da się wrócić" = sk(
  ax(c(-2.5, 2.5, -0.5, 5), fn(\(x) x^2), ln(-2.5, 2.5, 2.5, 2.5, "n", 2, TRUE), pt(c(-1, 1) * sqrt(2.5), 2.5, "n", 6), tx(0, 2.5, "dwa powroty", "n", 15, dy = -8), at = pn(1, 2)),
  ax(c(-2.5, 2.5, -0.5, 5), fn(\(x) x^2, 0, 2.5), fn(\(x) x^2, -2.5, 0, "r", dash = TRUE), ln(-2.5, 2.5, 2.5, 2.5, "s", 2, TRUE), pt(sqrt(2.5), 2.5, "s", 6), ar(sqrt(2.5), 2.5, sqrt(2.5), 0, "s"), tx(-1, 2.5, "jeden powrót", "s", 15, dy = -8), at = pn(2, 2))),

"Dwie oferty" = sk(
  ax(c(0, 21, 0, 11), bars(1:20 - 0.4, 4 + 0.22 * 1:20, 0.4, "n"), bars(1:20, 4 * 1.05^(1:20), 0.4, "a"), pt(16.2, 8.9, "g", 9, TRUE), xl = "lata"),
  tx(60, 34, "+ stała kwota", "n", 17, "start", TRUE), tx(60, 58, "+ stały procent", "a", 17, "start", TRUE), tx(430, 28, "tu procent wyprzedza", "i", 15)),

"Stygnąca herbata" = sk(
  poly(c(40, 150, 138, 52), c(110, 110, 200, 200), "g", "i", 0.5), par(\(s) 152 + 20 * cos(s), \(s) 145 + 20 * sin(s), -pi / 2, pi / 2, "i", 3), par(\(s) 75 + 6 * sin(s * 3), \(s) 98 - 20 * s, 0, 2.5, "m", 2), par(\(s) 110 + 6 * sin(s * 3), \(s) 98 - 20 * s, 0, 2.5, "m", 2),
  ax(c(0, 10, 0, 100), fn(\(x) 20 + 70 * exp(-0.35 * x)), ln(0, 20, 10, 20, "n", 2, TRUE), pt(0:8, 20 + 70 * exp(-0.35 * 0:8)), tx(6.5, 8, "temperatura pokoju", "n", 15), at = c(240, 14, 380, 225), xl = "minuty", yl = "°C")),

"Wyścig z potęgą" = sk(
  mapp(1:3, \(i) { X <- c(4, 9, 12)[i]; ax(c(0, X, 0, c(20, 520, 3500)[i]), fn(\(x) x^3, col = "n"), fn(\(x) 2^x), at = pn(i, 3), ti = c("z bliska", "dalej", "z daleka")[i]) }), tx(590, 60, "2ˣ", "a", 19, b = TRUE), tx(610, 185, "x³", "n", 19, b = TRUE)),

"Lata do podwojenia" = sk(
  ax(c(0, 21, 0, 3.9), bars(1:20 - 0.4, 1.06^(1:20), 0.75, c(rep("n", 11), rep("s", 9)), 0.4), ln(0, 2, 21, 2, "a", 2.5, TRUE), ar(12, 3, 12, 2.1, "a"), xl = "lata", at = c(40, 12, 560, 180)), tx(120, 40, "po 12 latach: dwa razy tyle", "a", 16, "start", TRUE), sl(60, 242, 250, 0.5, "oprocentowanie", "6%")),

"Trzy pytania o 2³ = 8" = sk(mapp(1:3, \(i) { x <- 110 + 210 * (i - 1); list(rc(x - 96, 14, 192, 230, "w", "r", 1, 1.5, 8), tx(x, 95, c("2³ = ?", "?³ = 8", "2^? = 8")[i], "i", 30, b = TRUE), tx(x, 140, c("potęga", "pierwiastek", "logarytm")[i], c("n", "s", "a")[i], 19, b = TRUE), tx(x, 175, c("2 · 2 · 2", "∛8", "log₂ 8")[i], "m", 18), tx(x, 215, c("8", "2", "3")[i], c("n", "s", "a")[i], 24, b = TRUE)) })),

"Ten sam wykres, zamienione osie" = sk(
  ax(c(-3, 4, -2.6, 4), fn(\(x) 2^x), fn(\(x) log2(x), 0.01, 7, "n"), fn(\(x) x, col = "m", w = 1.5, dash = TRUE), pt(1.5, 2^1.5, "a", 6), pt(2^1.5, 1.5, "n", 6), ln(1.5, 2^1.5, 2^1.5, 1.5, "g", 2, TRUE), tx(1.5, 2^1.5, "(x, y)", "a", 16, "end", dx = -10), tx(2^1.5, 1.5, "(y, x)", "n", 16, "start", dx = 10, dy = 10), eq = TRUE)),

"Od mrówki do góry" = sk(
  tx(20, 28, "skala zwykła", "i", 16, "start", TRUE), ln(30, 70, 610, 70, "m", 2), pt(c(30, 31, 32, 34), 70, "a", 6), pt(610, 70, "n", 7), tx(36, 98, "mrówka, człowiek, dom, wieża", "a", 14, "start"), tx(610, 98, "ośmiotysięcznik", "n", 14, "end"),
  tx(20, 150, "skala logarytmiczna", "i", 16, "start", TRUE), ln(30, 195, 610, 195, "m", 2), ln(30 + 83 * 0:7, 188, 30 + 83 * 0:7, 202, "m", 1.5), pt(c(70, 295, 372, 458, 605), 195, c("a"), 7), tx(c(70, 295, 372, 458, 590), 178, c("mrówka", "człowiek", "dom", "wieża", "góra"), "i", 14), tx(30 + 83 * 0:7, 224, c("1 mm", "1 cm", "10 cm", "1 m", "10 m", "100 m", "1 km", "10 km"), "m", 13), tx(320, 250, "każdy krok to 10 razy więcej", "m", 14)),

"Nawiń promień na okrąg" = sk(
  circ(180, 130, 95, "r", w = 3), mapp(0:5, \(k) par(\(s) 180 + 95 * cos(s), \(s) 130 - 95 * sin(s), k + 0.04, k + 0.96, c("a", "n", "s", "g", "v", "i")[k + 1], 7)), par(\(s) 180 + 95 * cos(s), \(s) 130 - 95 * sin(s), 6, 2 * pi, "m", 4),
  ln(180, 130, 275, 130, "a", 4), ln(180, 130, 180 + 95 * cos(1), 130 - 95 * sin(1), "a", 2), tx(225, 150, "r", "a", 18, b = TRUE), tx(212, 118, "1 rad", "a", 15), tx(450, 85, "6 promieni i kawałek", "i", 19, b = TRUE), tx(450, 120, "pełny obrót = 2π ≈ 6.28 rad", "m", 17), ln(400, 170, 495, 170, "a", 7), tx(448, 195, "odcinek do nawijania", "m", 14)),

"Punkt na kole" = sk(
  circ(115, 130, 85, "i"), ln(115, 130, 175, 70, "n", 3), pt(175, 70, "a", 8), ln(175, 70, 175, 130, "a", 3), ln(30, 130, 625, 130, "m", 1.2), ln(175, 70, 285, 70, "a", 1.5, TRUE),
  par(\(s) 240 + 57 * s, \(s) 130 - 85 * sin(s), 0, 2 * pi + .4, "a", 3), pt(285, 70, "a", 7), tx(c(240, 419, 598), 150, c("0", "π", "2π"), "m", 15), tx(182, 108, "sin θ", "a", 15, "start"), btn(80, 226, "obróć", TRUE)),

"Latarka i ściana" = sk(
  circ(180, 170, 80, "i"), ln(180, 8, 180, 250, "r", 1), ln(260, 8, 260, 250, "i", 5), mapp(c(20, 40, 55, 62), \(d) list(ln(180, 170, 260, 170 - 80 * tan(d * pi / 180), "g", 2.5), pt(260, 170 - 80 * tan(d * pi / 180), "g", 6))),
  ar(300, 170, 300, 24, "a"), tx(315, 110, "tg θ", "a", 19, "start", TRUE), pt(180, 170, "g", 8), ax(c(0, 90, 0, 6), fn(\(x) tan(x * pi / 180), 0, 80), ln(90, 0, 90, 6, "m", 1.5, TRUE), at = c(400, 20, 210, 200), xl = "90°")),

"Trzy pokrętła fali" = sk(
  ax(c(0, 13, -2.2, 2.2), fn(sin, col = "r"), fn(\(x) 1.7 * sin(1.5 * x + 0.8)), at = c(20, 8, 600, 165)), sl(30, 232, 165, 0.8, "głośność", "1.7"), sl(238, 232, 165, 0.6, "wysokość", "1.5"), sl(446, 232, 165, 0.3, "przesunięcie", "0.8")),

"Symetrie okręgu" = sk(
  ax(c(-1.3, 1.3, -1.2, 1.2), circ(0, 0, 1, "i"), mapp(c(35, 145, 215, 325), \(d) list(ln(0, 0, cos(d * pi / 180), sin(d * pi / 180), "r", 2), pt(cos(d * pi / 180), sin(d * pi / 180), if (d == 35) "a" else "n", 7))),
    poly(cos(c(35, 145, 215, 325) * pi / 180), sin(c(35, 145, 215, 325) * pi / 180), NA, "g", w = 1.5), tx(c(1, -1.12, -1.12, 1.02), c(.6, .6, -.72, -.72), c("θ", "π − θ", "π + θ", "−θ"), c("a", "n", "n", "n"), 18, b = TRUE), at = c(20, 6, 330, 248), eq = TRUE),
  tx(490, 80 + 38 * 0:2, c("sin(π − θ) = sin θ", "cos(π + θ) = −cos θ", "sin(−θ) = −sin θ"), "i", 18)),

"Mapa funkcji" = sk(mapp(1:4, \(i) list(ax(list(c(0, 2, 0, 4), c(0, 4, 0, 16), c(0, 8, -1, 3), c(0, 13, -1.4, 1.4))[[i]], fn(list(\(x) x^2, \(x) 2^x, \(x) log2(pmax(x, .3)), sin)[[i]], col = c("n", "a", "s", "v")[i]), at = pn(i, 4) - c(0, 0, 0, 60), ti = c("potęga", "wykładnicza", "logarytm", "sinus")[i]), tx(88 + 156 * (i - 1), 225, c("skala", "wzrost", "po ilu latach?", "drganie")[i], "i", 17, b = TRUE))))
)
