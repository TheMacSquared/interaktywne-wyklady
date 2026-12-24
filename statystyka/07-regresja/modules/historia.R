# Historia na otwarcie wykładu 07: wzrost rodziców i dzieci (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: F. Galton, „Regression towards Mediocrity in Hereditary Stature”,
# Journal of the Anthropological Institute, 1886: 928 dorosłych dzieci, 205 par
# rodziców, wzrost kobiet mnożony przez 1.08, odchylenie dzieci to średnio 2/3
# odchylenia rodziców.

.h7_man <- function(x, y, h, coat = 1, ...) rs_at(x, y, rs_person(c("#365475", "#5d6b4a", "#7a5b3c")[coat], c("#203653", "#465238", "#5a4129")[coat], "#2f3a40", hair = c("#472733", "#844932", "#2b2422")[coat], ...), sx = h / 158)
.h7_woman <- function(x, y, h, coat = 1, ...) rs_at(x, y, rs_person(c("#ad4935", "#347789", "#8a6a94")[coat], c("#7c2f33", "#214d5f", "#664c70")[coat], c("#7c2f33", "#214d5f", "#664c70")[coat], hair = c("#844932", "#472733", "#c98f3a")[coat], skirt = TRUE, long = TRUE, ...), sx = h / 158)
.h7_rule <- function(x, y, h) rs_at(x, y, rs_box(0, -h, 26, h, "#fff0bd", 2), rs_l(paste0("M0 ", -seq(12, h - 6, 12), "H", c(18, 11, 11), collapse = ""), "#8a5a2f", 1.8))
# Odchylenia od średniej na wykresie, w centymetrach.
h7_dev <- c(15, 10)
stopifnot(isTRUE(all.equal(h7_dev[2] / h7_dev[1], 2 / 3)))

h_galton <- lc_story("Wzrost rodziców i dzieci (Galton, 1886)", list(
  list(name = "Rodzinne pomiary",
    text = "Francis Galton chciał wiedzieć, jak wzrost przechodzi z rodziców na dzieci. Zebrał dane o 205 parach rodziców i ich 928 dorosłych dzieciach.",
    svg = rs_scene("s7-a", "Salon z epoki wiktoriańskiej. Przy miarce stoi rodzina: ojciec, matka i troje dorosłych dzieci, a badacz z bokobrodami notuje wzrost.",
      rs_box(0, 0, 800, 318, "#6f9683"), rs_l(paste0("M", seq(20, 780, 40), " 0V236", collapse = ""), "#7fa693", 8), rs_box(0, 232, 800, 86, "#8a5a42"), rs_box(0, 224, 800, 12, "#fff0d2"), rs_p("M150 262H720L780 318H90Z", "#ad4935"), rs_p("M170 268H702L744 308H126Z", "#c4654a"),
      rs_box(56, 26, 92, 112, "#d9b48a", 3), rs_box(65, 35, 74, 94, "#365475"), rs_dots(102, 74, 16, "#f3c79c"), rs_p("M76 129Q78 96 102 94Q126 96 128 129Z", "#142842"),
      rs_box(636, 24, 120, 150, "#fff0d2"), rs_box(645, 33, 102, 132, "#bfe0e8"), rs_l("M696 33V165M645 98H747", "#fff0d2", 6), rs_p("M622 16H662Q664 110 630 186H618ZM770 16H730Q728 110 762 186H774Z", "#7c2f33"),
      .h7_rule(262, 288, 268), .h7_man(328, 292, 208, 1), .h7_woman(400, 292, 188, 1), .h7_man(474, 292, 200, 3, mood = "pleased"), .h7_woman(544, 292, 182, 2, mood = "pleased"), .h7_man(612, 292, 192, 2),
      rs_at(150, 198, rs_profile("#2f3a40", "#1d262b", hair = "#8d8a86", mood = "focused"), rs_p("M-18-22L-4-20Q2-2 12 6L-4 14Q-20 0-18-22Z", "#a7a39d"), rs_p("M4 48L66 30L80 68L18 86Z", "#fff8e4"), rs_l("M20 56L62 44M24 66L66 54", "#7d98a4", 2.4), rs_dots(22, 72, 8, "#f7b77f")), tag = "Londyn, lata 80. XIX wieku")),
  list(name = "Jedna liczba dla rodziców",
    text = "Kobiety są średnio niższe od mężczyzn, więc wzrost każdej kobiety Galton mnożył przez 1.08. Potem liczył średnią wzrostu ojca i matki. Każda para rodziców dostała w ten sposób jedną liczbę.",
    svg = rs_diagram("Ojciec 180 cm i matka 165 cm. Po pomnożeniu wzrostu matki przez 1.08 wychodzi 178 cm, a średnia pary to 179 cm.",
      rs_l("M30 262H770", "#7d98a4", 2), .h7_man(110, 262, 198, 1), .h7_woman(250, 262, 181, 1), rs_text(110, 290, "180 cm", 18, weight = 700), rs_text(250, 290, "165 cm", 18, weight = 700),
      rs_l("M312 160H404M390 149L406 160L390 171", "#347789", 4), rs_text(358, 140, "× 1.08", 20, "#347789", 700), .h7_woman(476, 262, 196, 1), rs_text(476, 290, "178 cm", 18, weight = 700),
      rs_text(562, 172, "średnia", 16, "var(--upwr-ink-soft)", 400), rs_l("M534 190H598M584 179L600 190L584 201", "#347789", 4), rs_text(692, 172, "179 cm", 34, "#347789", 700), rs_text(692, 204, "wzrost pary rodziców", 14), rs_text(692, 290, "liczby przykładowe", 13, "var(--upwr-ink-soft)", 400))),
  list(name = "Bliżej średniej",
    text = "Dzieci wysokich rodziców też były wysokie, ale zwykle mniej niż oni. Dzieci niskich rodziców były niskie, ale też mniej. Średnio odchylenie dzieci od przeciętnego wzrostu wynosiło dwie trzecie odchylenia rodziców.",
    svg = rs_diagram("Dwie rodziny względem linii przeciętnego wzrostu. Wysocy rodzice są wyżej nad linią niż ich dzieci, niscy rodzice niżej pod linią niż ich dzieci.",
      rs_series(1:2, function(j) rs_at(c(0, 400)[j], 0, rs_text(210, 28, c("Wysocy rodzice", "Niscy rodzice")[j], 18, weight = 700),
        rs_series(1:2, function(i) { d <- c(1, -1)[j] * h7_dev[i] * 2.6; x <- c(88, 272)[i]; top <- 262 - 166 - d
          paste0(if (i == 1) .h7_man(x, 262, 166 + d, 1) else .h7_man(x, 262, 166 + d, 3), rs_l(sprintf("M%g %gV%g", x + 50, 96, top), c("#347789", "#ad4935")[i], 7), rs_l(sprintf("M%g %gH%g", x - 26, top, x + 58), c("#347789", "#ad4935")[i], 2.4),
            rs_text(x + 62, (96 + top) / 2 + 6, paste0(if (j == 1) "+" else "−", h7_dev[i], " cm"), 16, c("#347789", "#ad4935")[i], 700, "start"), rs_text(x, 286, c("rodzice", "dzieci")[i], 15)) }))),
      rs_l("M20 96H780", "#7d98a4", 2.4, `stroke-dasharray` = "8 6"), rs_l("M20 262H780", "#7d98a4", 2), rs_l("M400 20V262", "#c9d6db", 1.5), rs_text(400, 310, "linia przerywana: przeciętny wzrost; różnice narysowano w powiększeniu", 13, "var(--upwr-ink-soft)", 400))),
  list(name = "Prosta na wykresie",
    text = "Tę zależność Galton opisał jedną prostą. Można z niej odczytać, jakiego wzrostu dzieci spodziewać się przy danym wzroście rodziców, choć konkretne dziecko może się od tej wartości różnić.",
    svg = rs_scene("s7-d", "Galton przy tablicy z wykresem. Na osi poziomej wzrost rodziców, na pionowej wzrost dzieci, przez chmurę punktów biegnie prosta.",
      rs_box(0, 0, 800, 318, "#7c4a36"), rs_p("M0 0H800V50L0 170Z", "#8a5a42"), rs_box(0, 268, 800, 50, "#4b2f27"), rs_box(296, 16, 470, 256, "#d9b48a", 3), rs_box(306, 26, 450, 236, "#fff8e4"),
      rs_l("M360 44V218H736", "#142842", 3), rs_text(548, 246, "wzrost rodziców", 15, "#142842"), rs_at(338, 132, rs_text(0, 0, "wzrost dzieci", 15, "#142842"), rotate = -90),
      local({ set.seed(1886); x <- pmin(pmax(rnorm(110, 548, 62), 376), 724); rs_dots(x, pmin(pmax(131 - (x - 548) * (2 / 3) * .55 + rnorm(110, 0, 21), 52), 210), 4, "#537595", .75) }),
      rs_l("M372 195.5L728 65", "#ad4935", 5),
      rs_at(170, 186, rs_profile("#2f3a40", "#1d262b", hair = "#8d8a86", mood = "pleased"), rs_p("M-18-22L-4-20Q2-2 12 6L-4 14Q-20 0-18-22Z", "#a7a39d"), rs_p("M18 32L92 0L100 14L38 66Z", "#2f3a40"), rs_dots(100, 4, 9, "#f7b77f"), rs_l("M96 5L187 9", "#e0a94f", 4), sx = 1.08), tag = "Prosta Galtona"))
))
