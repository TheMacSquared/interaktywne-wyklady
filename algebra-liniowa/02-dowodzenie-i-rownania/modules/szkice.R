# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Czterdzieści trafień z rzędu" = sk(
  tx(320, 26, "n² + n + 41", "i", 20, b = TRUE), mapp(0:40, \(k) rc(40 + 40 * (k %% 14), 48 + 40 * (k %/% 14), 34, 34, if (k == 40) "a" else "s", if (k == 40) "a" else "s", 0.45, 1.5, 4)),
  tx(57 + 40 * c(0, 1, 2), 70, c(41, 43, 47), "i", 14), tx(562, 151, "1681", "a", 17, "start", TRUE),
  tx(320, 200, "n = 40:  1681 = 41 · 41", "a", 18, b = TRUE), btn(220, 220, "+1"), btn(270, 220, "+10", TRUE), tx(420, 239, "trafień: 40", "s", 16)),

"Suma liczb nieparzystych" = sk(
  mapp(1:5, \(k) mapp(1:5, \(j) rc(60 + 38 * (k - 1), 210 - 38 * (j - 1) - 18, 34, 34, c("a", "g", "s", "n", "v")[max(k, j)], c("a", "g", "s", "n", "v")[max(k, j)], 0.5, 1.5, 3))),
  tx(440, 60 + 34 * 0:4, c("1 = 1²", "1 + 3 = 2²", "1 + 3 + 5 = 3²", "1 + 3 + 5 + 7 = 4²", "1 + 3 + 5 + 7 + 9 = 5²"), c("a", "g", "s", "n", "v"), 18, b = TRUE)),

"Anatomia twierdzenia" = sk(cards(c("Założenie", "n to liczba", "naturalna"), c("Teza", "n² + n + 41", "jest pierwsza"), c("Dowód", "powód dla", "każdego n"), c("Kontrprzykład", "n = 40", "teza upada"), on = 4, y = 60, h = 110, size = 15), ar(155, 200, 480, 200, "m", 2), tx(320, 228, "obietnica z warunkami", "m", 15)),

"Łańcuch do sprzeczności" = sk(
  flow(c("√2 = p/q", "nieskracalny"), c("p² = 2q²", "p parzyste"), c("p = 2k", "q² = 2k²"), c("q też", "parzyste"), y = 60, h = 70, size = 16, on = 4),
  par(\(s) 320 + 245 * cos(s), \(s) 136 + 84 * sin(s), 0.05, pi - 0.1, "a", 3), ar(80, 152, 74, 138, "a"), tx(320, 175, "sprzeczność: ułamek dałoby się skrócić przez 2", "a", 17, b = TRUE)),

"Ten sam dowód dla √4" = sk(
  flow(c("√4 = p/q", "nieskracalny"), c("p² = 4q²", "p parzyste"), c("p = 2k", "q² = k²"), c("q parzyste?", "nie wynika"), y = 60, h = 70, size = 16),
  ln(455, 70, 485, 122, "a", 5), ln(485, 70, 455, 122, "a", 5), tx(320, 185, "łańcuch pęka, i dobrze: √4 = 2/1", "i", 18, b = TRUE), btn(270, 212, "√2"), btn(326, 212, "√4", TRUE)),

"Trzy drogi do tezy" = sk(mapp(1:3, \(i) { x <- 110 + 210 * (i - 1); list(tx(x, 24, c("wprost", "kontrapozycja", "sprzeczność")[i], "i", 17, b = TRUE),
  card(x - 42, 45, 84, 42, NULL, c("p", "nie q", "p i nie q")[i], size = 17), ar(x, 92, x, 168, c("s", "n", "a")[i], 4), card(x - 42, 174, 84, 42, NULL, c("q", "nie p", "fałsz")[i], size = 17, on = TRUE), tx(x + 12, 135, c("n parzyste", "n nieparzyste", "√2 = p/q")[i], "m", 14, "start")) })),

"Domino" = sk(
  ln(20, 190, 620, 190, "m", 3), mapp(1:5, \(i) poly(60 + 42 * (i - 1) + c(0, 12, 12 + 70 * sin(1.1 - .22 * i), 70 * sin(1.1 - .22 * i)), 190 - c(0, 0, 80 * cos(1.1 - .22 * i), 80 * cos(1.1 - .22 * i)), "a", op = 0.5)),
  rc(270 + 42 * c(0, 1), 105, 12, 85, "n", "n", 0.5), rc(354, 105, 12, 85, NA, "a", sw = 2), tx(360, 95, "wyjęty", "a", 15), rc(396 + 42 * 0:4, 105, 12, 85, "n", "n", 0.5), ar(20, 118, 72, 128, "i"), tx(520, 230, "te już nie upadną", "n", 15), btn(40, 212, "popchnij", TRUE), btn(140, 212, "wyjmij klocek")),

"Od n do n + 1" = sk(
  mapp(1:5, \(k) mapp(1:k, \(j) rc(70 + 40 * (k - 1), 222 - 40 * j, 36, 36, if (k == 5) "a" else "n", if (k == 5) "a" else "n", 0.45, 1.5, 3))),
  tx(450, 80, "1 + 2 + 3 + 4 = 10", "n", 18), ar(450, 95, 450, 130, "a"), tx(464, 118, "+ 5", "a", 17, "start", TRUE), tx(450, 156, "1 + … + 5 = 15", "a", 18, b = TRUE), tx(450, 205, "n(n + 1)/2", "i", 20)),

"Domino co drugi klocek" = sk(
  ln(20, 170, 620, 170, "m", 3), rc(50 + 65 * 0:8, 90, 12, 80, rep(c("a", "n"), 5)[1:9], "i", 0.5), mapp(c(0, 2, 4, 6), \(i) list(par(\(s) 121 + 65 * i + 62 * cos(s), \(s) 84 - 38 * sin(s), 0.25, pi, "a", 2.5), ar(178 + 65 * i, 72, 182 + 65 * i, 86, "a"))),
  tx(56 + 65 * 0:8, 195, 1:9, "m", 15), tx(320, 235, "jedno popchnięcie przewraca tylko nieparzyste", "a", 16)),

"Gdzie pęka dowód" = sk(
  tx(160, 26, "brak początku", "i", 17, b = TRUE), tx(480, 26, "przerwa między 1 a 2", "i", 17, b = TRUE), ln(20, 170, 300, 170, "m", 3), ln(340, 170, 620, 170, "m", 3),
  rc(50 + 34 * 0:6, 90, 11, 80, "n", "n", 0.5), circ(55, 130, 46, "a", NA, w = 3, dash = TRUE), tx(160, 205, "nikt nie popchnął pierwszego", "a", 15), poly(c(370, 381, 420, 409), c(170, 170, 98, 92), "a", op = 0.5), rc(500 + 30 * 0:3, 90, 11, 80, "n", "n", 0.5), circ(455, 145, 34, "a", NA, w = 3, dash = TRUE), tx(480, 205, "krok działa dopiero od n = 2", "a", 15)),

"Zgubione rozwiązania" = sk(
  ax(c(-4, 4, -3, 3), fn(\(x) 1 / x, -4, -0.05, "a"), fn(\(x) 1 / x, 0.05, 4, "a"), ln(-4, 1, 4, 1, "n", 2.5), tx(3, 1.3, "y = 1", "n", 15), at = c(20, 10, 330, 235)),
  tx(500, 40, "1/x < 1", "i", 18, b = TRUE), ln(390, 75, 610, 75, "m", 2), ln(390, 75, 485, 75, "s", 9), ln(520, 75, 610, 75, "s", 9), tx(c(485, 520), 100, c("0", "1"), "m", 14),
  tx(500, 140, "po pomnożeniu przez x", "a", 16), ln(390, 170, 610, 170, "m", 2), ln(520, 170, 610, 170, "s", 9), ln(390, 170, 485, 170, "a", 3, TRUE), tx(437, 200, "zgubione", "a", 16, b = TRUE), tx(520, 195, "1", "m", 14)),

"Fałszywe rozwiązanie" = sk(
  ax(c(-0.5, 6, -2.5, 4), fn(\(x) sqrt(pmax(x, 0)), 0, 6, "a"), fn(\(x) x - 2, col = "n"), pt(4, 2, "s", 7), tx(4, 2, "x = 4", "s", 16, dy = -14, dx = -10, b = TRUE), at = pn(1, 2), ti = "√x = x − 2"),
  ax(c(-0.5, 6, -2.5, 4), fn(\(x) x, 0, 6, "a"), fn(\(x) (x - 2)^2, col = "n"), pt(4, 4, "s", 7), pt(1, 1, "a", 7, TRUE), tx(1, 1, "x = 1 ?", "a", 16, "start", dx = 12, dy = 6, b = TRUE), at = pn(2, 2), ti = "x = (x − 2)²")),

"Moduł to odległość" = sk(
  ln(30, 130, 610, 130, "m", 2), ln(200, 130, 440, 130, "a", 9), pt(c(200, 440), 130, "a", 7, TRUE), pt(320, 130, "i", 7), tx(c(200, 320, 440), 165, c("a − r", "a", "a + r"), "i", 18, b = TRUE),
  ar(320, 95, 440, 95, "n", 2), ar(320, 95, 200, 95, "n", 2), tx(c(260, 380), 84, "r", "n", 18), tx(320, 38, "|x − a| < r", "a", 21, b = TRUE), sl(90, 225, 200, 0.5, "a", "4"), sl(350, 225, 200, 0.4, "r", "2")),

"Która metoda do której tezy?" = sk(mapp(1:4, \(i) list(card(12, 8 + 62 * (i - 1), 320, 52, NULL, c("dla każdego n suma wynosi …", "nie istnieje ułamek równy √2", "jeśli n² parzyste, to n parzyste", "wszystkie liczby tej postaci …")[i], size = 16),
  ar(340, 34 + 62 * (i - 1), 410, 34 + 62 * (i - 1), "m"), card(420, 8 + 62 * (i - 1), 208, 52, NULL, c("indukcja", "sprzeczność", "kontrapozycja", "szukaj kontrprzykładu")[i], size = 16, on = TRUE))))
)
