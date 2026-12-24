# Szkice poglądowe do planu z szkic.R, po tytule widgetu (rysowanie: shared/lc_sketch.R).

.szkice <- list(

"Kto zaliczył?" = sk(
  card(12, 12, 616, 44, NULL, "( projekt  i  kolokwium )  lub  egzamin", on = TRUE, size = 17),
  mapp(1:4, \(i) list(who(80 + 160 * (i - 1), 130, if (i %in% c(1, 3)) "s" else "a", 1.2, c("Ola", "Kuba", "Ewa", "Jan")[i]),
    tx(80 + 160 * (i - 1), 188, c("projekt, kolokwium", "tylko projekt", "tylko egzamin", "tylko kolokwium")[i], "m", 14),
    tx(80 + 160 * (i - 1), 222, c("zalicza", "nie zalicza", "zalicza", "nie zalicza")[i], if (i %in% c(1, 3)) "s" else "a", 16, b = TRUE)))),

"Cztery dni i jedna obietnica" = sk(
  mapp(1:4, \(i) { x <- 14 + 156 * (i - 1); rain <- i <= 2; umb <- i %in% c(1, 3); list(
    rc(x, 20, 144, 175, if (i == 2) "a" else "w", if (i == 2) "a" else "r", if (i == 2) 0.15 else 1, 2, 6),
    if (rain) ln(x + seq(20, 125, 15), 40, x + seq(14, 119, 15), 58, "n", 2) else circ(x + 110, 48, 14, "g", "g", 0.5),
    who(x + 72, 165, "i"),
    if (umb) list(par(\(s) x + 72 + 34 * cos(s), \(s) 116 - 28 * sin(s), 0, pi, "v", 3, "v"), ln(x + 38, 116, x + 106, 116, "v", 3)),
    tx(x + 72, 222, if (i == 2) "obietnica złamana" else "w porządku", if (i == 2) "a" else "s", 15, b = i == 2)) })),

"Cztery zdania z jednej obietnicy" = sk(
  card(20, 14, 270, 92, "Pada, więc parasol", "obietnica", on = TRUE), card(350, 14, 270, 92, "Parasol, więc pada", "odwrócona"),
  card(20, 154, 270, 92, "Nie pada, więc bez", "z zaprzeczeniami"), card(350, 154, 270, 92, "Bez parasola, więc nie pada", "odwrócona i zaprzeczona", on = TRUE),
  ar(292, 108, 348, 152, "s"), ar(348, 152, 292, 108, "s"), tx(300, 142, "to samo", "s", 15, "end", TRUE), ln(292, 60, 348, 60, "a", 2, TRUE), tx(320, 50, "≠", "a", 20, b = TRUE)),

"Co wynika z zaprzeczenia" = sk(
  mapp(1:3, \(i) list(card(12, 12 + 82 * (i - 1), 280, 70, "Nieprawda, że …", c("projekt i test", "projekt lub test", "jeśli test, to nagroda")[i]),
    ar(300, 47 + 82 * (i - 1), 350, 47 + 82 * (i - 1), "m"),
    card(360, 12 + 82 * (i - 1), 268, 70, NULL, c("brak projektu lub brak testu", "ani projektu, ani testu", "test jest, a nagrody nie ma")[i], on = TRUE, size = 16)))),

"Dwa zdania, wspólna tabela" = sk(
  btn(200, 8, "nie (p i q)"), btn(400, 8, "(nie p) lub (nie q)"),
  tb(60, 50, list(c("p", "q", "", ""), c("1", "1", "0", "0"), c("1", "0", "1", "1"), c("0", "1", "1", "1"), c("0", "0", "1", "1")), c(60, 60, 170, 230), 36, size = 18),
  rc(215, 88, 340, 140, "s", "s", 0.12), tx(385, 252, "kolumny identyczne, więc zdania znaczą to samo", "s", 15)),

"Filtry w sklepie" = sk(
  btn(120, 10, "czarne"), btn(212, 10, "i", TRUE), btn(256, 10, "lub"), btn(316, 10, "bez"), btn(376, 10, "przecenione"),
  mapp(1:8, \(i) { x <- 45 + 76 * (i - 1); black <- i %in% c(1, 3, 4, 7); sale <- i %in% c(2, 3, 7, 8); on <- black && sale; list(
    if (on) rc(x - 12, 90, 68, 100, "g", "g", 0.35, 2, 6),
    poly(x + c(0, 16, 20, 44, 44, 0), 150 + c(-30, -30, -12, -2, 12, 12), if (black) "i" else "r", "i", if (on) 0.9 else 0.4),
    if (sale) tx(x + 22, 184, "−30%", "a", 14, b = TRUE)) }),
  ln(20, 200, 620, 200, "m", 3), tx(320, 235, "zostają 2 pary z 8", "i", 16)),

"Obszary na diagramie" = sk(
  circ(270, 100, 72, "a", "a", 0.15), circ(360, 100, 72, "n", "n", 0.15), circ(315, 172, 72, "s", "s", 0.15),
  poly(c(284, 315, 346, 335, 295), c(120, 108, 120, 158, 158), "g", op = 0.8), tx(c(232, 398, 315), c(88, 88, 218), c("A", "B", "C"), c("a", "n", "s"), 20, b = TRUE),
  card(470, 90, 150, 70, NULL, c("A ∩ B ∩ C", "zaznaczony obszar"), on = TRUE), sl(20, 210, 130, 0.4, "obszar", "1 z 8")),

"Pusta półka" = sk(
  btn(150, 12, "czarne", TRUE), btn(240, 12, "i", TRUE), btn(284, 12, "nieczarne", TRUE), ln(120, 130, 520, 130, "m", 4), ln(120, 60, 120, 140, "m", 3), ln(520, 60, 520, 140, "m", 3),
  tx(320, 104, "0 par", "m", 20), card(90, 160, 460, 80, "„Każdy but na tej półce jest za darmo”", "prawda: nikt nie wskaże kontrprzykładu", on = TRUE, size = 15)),

"Warunek i jego zbiór" = sk(
  ln(30, 60, 610, 60, "m", 1.5), ln(30, 125, 610, 125, "m", 1.5), ln(30, 200, 610, 200, "i", 2), tx(seq(50, 590, 90), 222, -3:3, "m", 14),
  ln(230, 60, 610, 60, "a", 8), pt(230, 60, "a", 7, TRUE), tx(40, 45, "x > −1", "a", 17, "start", TRUE), ln(30, 125, 500, 125, "n", 8), pt(500, 125, "n", 7), tx(600, 110, "x ≤ 2", "n", 17, "end", TRUE),
  ln(230, 200, 500, 200, "g", 11), pt(230, 200, "g", 7, TRUE), pt(500, 200, "g", 7), ln(230, 60, 230, 200, "m", 1, TRUE), ln(500, 125, 500, 200, "m", 1, TRUE), tx(320, 250, "„i” zostawia część wspólną", "i", 16)),

"Każdy i istnieje" = sk(
  mapp(0:1, \(k) list(mapp(1:3, \(i) list(who(60 + 320 * k + 90 * (i - 1), 235, "n"), who(60 + 320 * k + 90 * (i - 1), 75, "a"))),
    if (k == 0) ar(60 + 90 * 0:2, 180, 60 + 90 * c(1, 0, 2), 95, "i", 2) else ar(380 + 90 * 0:2, 180, 470, 95, "i", 2),
    tx(150 + 320 * k, 20, c("każdy ma jakiegoś promotora", "jest promotor wszystkich")[k + 1], "i", 16, b = TRUE))), ln(320, 10, 320, 250, "r", 2)),

"Jak obalić „każdy”" = sk(
  tx(320, 26, "„Każdy zdał”", "i", 20, b = TRUE), mapp(1:10, \(i) list(who(46 + 61 * (i - 1), 140, if (i == 7) "a" else "s", 1.1), tx(46 + 61 * (i - 1), 178, if (i == 7) "2.0" else "zdał", if (i == 7) "a" else "s", 15, b = i == 7))),
  rc(384, 84, 57, 108, NA, "a", sw = 3, rx = 8), tx(320, 228, "wystarczy jedna osoba, nie trzeba, żeby oblali wszyscy", "i", 16)),

"Słownik: zdanie i zbiór" = sk(
  mapp(1:4, \(i) { x <- 85 + 157 * (i - 1); list(tx(x, 32, c("p i q", "p lub q", "nie p", "jeśli p, to q")[i], "i", 17, b = TRUE), ar(x, 44, x, 72, "m", 2),
    if (i == 1) list(circ(c(x - 20, x + 20), 135, 38, "i"), poly(c(x, x + 14, x, x - 14), c(104, 135, 166, 135), "a", op = 0.7)),
    if (i == 2) circ(c(x - 20, x + 20), 135, 38, "a", "a", 0.5), if (i == 3) list(rc(x - 60, 88, 120, 94, "a", "i", 0.5), circ(x, 135, 32, "i", "w", 1)),
    if (i == 4) list(circ(x, 135, 46, "n", "n", 0.2), circ(x - 8, 142, 22, "a", "a", 0.6)),
    tx(x, 220, c("A ∩ B", "A ∪ B", "A′", "A ⊂ B")[i], "a", 20, b = TRUE)) }))
)
