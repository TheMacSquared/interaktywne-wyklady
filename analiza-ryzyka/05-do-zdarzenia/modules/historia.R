# Historia na otwarcie wykładu 05: numer 53 we włoskim lotto (rozdział 00).
# Narzędzia: R/risk_story.R.
#
# Źródła faktów: 9Colonne i Quotidiano Nazionale (182 losowania bez numeru 53 na
# kole weneckim, powrót 9 lutego 2005); The Irish Times, luty 2005 (ostatnio
# w maju 2003, około 3.2 mld euro stawek w 18 miesięcy).

h5_p <- 5 / 90   # szansa numeru w jednym losowaniu: 5 kul z 90

.h5_ball <- function(x, y, n, r = 24, fill = rs_cream, size = r * .85) paste0(
  rs_circle(x, y, r, fill), rs_text(x, y + size * .36, n, size, weight = 700))
.h5_balls <- c(11, 74, 38, 90, 5, 62, 27, 81, 46, 19, 68, 33, 53, 8, 57, 40, 85, 22)
.h5_drum <- function(balls = .h5_balls) {
  ang <- seq_along(balls) * 2.399963; rad <- 21 * sqrt(seq_along(balls))
  paste0(rs_path("M150 246L196 176M330 246L284 176", stroke = rs_ink, `stroke-width` = 11),
    rs_path("M150 246L196 176M330 246L284 176", stroke = "#b98a4a", `stroke-width` = 6),
    rs_circle(240, 128, 112, "#cfe4ea"),
    paste(mapply(function(x, y, n) .h5_ball(x, y, n, 17, if (n == 53) rs_gold else rs_cream),
      240 + rad * cos(ang), 128 + rad * sin(ang), balls), collapse = ""),
    rs_path("M170 66Q196 34 236 30", stroke = "#ffffff", `stroke-width` = 5),
    rs_rect(228, 6, 24, 14, "#b98a4a", rx = 3))
}

h5_story <- risk_story("Numer 53 w loterii weneckiej (2003–2005)", list(
  list(name = "Pięć kul z dziewięćdziesięciu",
    text = "We włoskim lotto na każdym kole losuje się 5 kul z 90. Na kole weneckim numer 53 padł w maju 2003 roku. Potem przyszło kolejne losowanie bez niego, i następne. Nikogo to jeszcze nie dziwiło.",
    svg = risk_story_svg("Bęben z ponumerowanymi kulami i pięć wylosowanych kul bez numeru 53.",
      rs_bg("#e4d6c3"), rs_flat("M0 236H800V300H0Z", "#b7947a"), .h5_drum(),
      rs_text(580, 80, "Wylosowane kule", 18, weight = 700),
      rs_rect(420, 100, 320, 78, "#a94438", rx = 10),
      .h5_ball(460, 139, 17), .h5_ball(520, 139, 64), .h5_ball(580, 139, 29), .h5_ball(640, 139, 88), .h5_ball(700, 139, 3),
      rs_label("5 kul z 90 w każdym losowaniu"))),
  list(name = "Kolejne losowania",
    text = "Mijały miesiące, a numer 53 nie wracał. Gazety liczyły losowania, a gracze nabierali przekonania, że 53 „musi” wreszcie wypaść. Każdy kolejny brak traktowali jak dowód, że wygrana jest bliżej.",
    svg = risk_story_svg("Sto osiemdziesiąt dwa kwadraty, po jednym na każde losowanie bez numeru 53.",
      rs_bg("#e6eff0"),
      { i <- 0:181; rs_rect(61 + (i %% 26) * 26.3, 40 + (i %/% 26) * 28.5, 21, 21, "#c9d6da", rx = 3, sw = 1.2) },
      rs_label("182 losowania bez numeru 53"))),
  list(name = "Pieniądze na jeden numer",
    text = "W ciągu półtora roku Włosi postawili na 53 ponad 3 miliardy euro. Niektórzy pożyczali na to pieniądze, bo wierzyli, że wygrana jest już pewna. Prasa opisywała bankructwa i rodzinne tragedie.",
    svg = risk_story_svg("Coraz wyższe stosy monet, przed nimi kupony z numerem 53.",
      rs_bg("#e4d6c3"), rs_flat("M0 236H800V300H0Z", "#b7947a"),
      paste(vapply(1:6, function(k) paste(vapply(seq_len(k * 2 + 1), function(j)
        sprintf('<ellipse cx="%g" cy="%g" rx="34" ry="9" fill="%s"/>', 90 + k * 82, 240 - j * 13, if (j %% 2) "#f1c14f" else "#dba638"), ""),
        collapse = ""), ""), collapse = ""),
      rs_group(694, 196, rotate = 8, rs_rect(-46, -56, 92, 112, rs_cream, rx = 4), rs_text(0, -28, "LOTTO", 17, rs_red, 700),
        rs_text(0, 16, "53", 38, weight = 700), rs_path("M-32 34H32", stroke = "#a08d6c", `stroke-width` = 3)),
      rs_label("Ponad 3 miliardy euro w półtora roku"))),
  list(name = "9 lutego 2005",
    text = "Numer 53 wypadł dopiero po 182 losowaniach bez niego. W każdym losowaniu, także w ostatnim, jego szansa była taka sama: 5 na 90, czyli około 0.056. Kule nie wiedzą, jak długo ktoś na nie czeka. (Pozostałe numery na rysunku są przykładowe.)",
    svg = risk_story_svg("Bęben z kulami i pięć wylosowanych kul, wśród nich numer 53.",
      rs_bg("#e4d6c3"), rs_flat("M0 236H800V300H0Z", "#b7947a"), .h5_drum(replace(.h5_balls, .h5_balls == 53, 31)),
      rs_text(580, 80, "Wylosowane kule", 18, weight = 700),
      rs_rect(420, 100, 320, 78, "#a94438", rx = 10),
      .h5_ball(460, 139, 42), .h5_ball(520, 139, 71), .h5_ball(580, 139, 53, 30, rs_gold), .h5_ball(640, 139, 12), .h5_ball(700, 139, 86),
      rs_label("Szansa w każdym losowaniu: 5 na 90")))
))
