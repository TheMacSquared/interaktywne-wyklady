# Historia na otwarcie wykładu 06: Mars Climate Orbiter (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: NASA, „Mars Climate Orbiter Mishap Investigation Board Phase I
# Report”, 1999: plik z danymi o manewrach w funtosekundach zamiast w niutono-
# sekundach (4.45 raza), plan 226 km, rzeczywisty przelot około 57 km, granica
# przetrwania około 80 km.

source(file.path(project_root, "R", "story_illustrations.R"), local = TRUE)

.h6_probe <- function(x, y, s, angle) rs_at(x, y, sx = s, rotate = angle,
  rs_l("M-90 0H4M0 0L64-45M20 24L44 79", "#b3c7c9", 6),
  rs_series(0:2, function(i) rs_at(-239 + i * 62, -53,
    rs_box(0, 0, 59, 106, "#accddd"), rs_box(3, 3, 53, 100, "#2c527d"),
    rs_box(4 + 13 * (1:3), 3, 1, 100, "#80a5c4"), rs_box(3, 14 + (0:7) * 12, 53, 1, "#80a5c4"),
    rs_p("M3 63L56 10V32L3 85Z", "#bce6ed", opacity = .16))),
  rs_p("M-40-40L12-59L64-30V34L7 53L-40 29Z", "#bb6d30"),
  rs_p("M-40-40L12-59L64-30L7-13Z", "#ffe4a0"), rs_p("M7-13L64-30V34L7 53Z", "#e7a23e"),
  rs_p("M-30-21L-6-6V23L-30 12Z", st_ink), rs_l("M21-8V38M35-12V33M49-16V28", "#ffe290", 4),
  rs_at(68, -52, rotate = 34, rs_p("M-55-1Q0 68 55-1Z", "#91b1bf"),
    rs_oval(0, -2, 55, 13, "#edf3e6"), rs_l("M-38 0L0-44L38 0M0-44V5", "#658293", 3), rs_dots(0, -45, 6, st_gold)),
  rs_box(31, 70, 26, 14, "#bfcac6"), rs_box(37, 84, 15, 9, st_ink))
.h6_ground <- paste0(
  rs_p("M0 290Q400 225 800 290V318H0Z", "#f59b61"),
  rs_p("M0 309Q200 254 358 274T800 294V318H0Z", "#c25736"),
  rs_oval(c(229, 603, 668), c(301, 292, 306), c(56, 32, 14), c(8, 6, 4), "#9c4031"))

h_mco <- lc_story("Sonda Mars Climate Orbiter (1999)", list(
  list(name = "Dziewięć miesięcy lotu",
    text = "W grudniu 1998 roku NASA wysłała na Marsa sondę Mars Climate Orbiter. Po drodze silniki korygowały jej ustawienie, a zespół na Ziemi obliczał, jak każda korekta zmienia tor lotu.",
    svg = rs_scene("s6-a", "Sonda z panelem słonecznym leci przez kosmos w stronę Marsa. W oddali Ziemia.",
      rs_night, rs_stars(125, 318),
      rs_at(99, 69, rs_dots(0, 0, 33, "#a9e3eb"), rs_dots(0, 0, 30, "#418ab4"),
        rs_p("M-23-19L-5-26L12-19L-5-7L5 0L-9 13L-13-3L-25-8Z", "#96bf8d"),
        rs_p("M-21 21Q24 28 27-12Q42 18 2 30Q-13 30-21 21Z", "#1a506e")),
      rs_at(807, 236, rs_dots(0, 0, 241, "#d77041", .21), rs_dots(0, 0, 231, "#ffb36b"), rs_dots(9, 8, 232, "#dd7844"),
        rs_p("M-223 13L-197-21L-178-9L-131-45L-69-42L-11-106L23-57V120H-184Z", "#c45332"),
        rs_p("M-125-181Q-37-144-61-65T-178 93H50V-224Z", "#993e31"),
        rs_oval(c(-142, -98, -186), c(-94, -83, 13), c(27, 11, 14), c(17, 8, 23), "#b34c31")),
      .h6_probe(410, 158, 1.23, -15), tag = "W drodze na Marsa")),
  list(name = "Dwie jednostki siły",
    text = "Jeden program zapisywał działanie silników w jednostkach amerykańskich, a drugi czytał te same liczby jako jednostki metryczne. Wartości były przez to 4.45 raza za małe. Program nie zgłosił błędu, bo liczby wyglądały zwyczajnie.",
    svg = rs_scene("s6-b", "Dwa komputery połączone kablem. Pierwszy zapisuje 100 funtosekund, drugi odczytuje 100 niutonosekund.",
      rs_night, st_desk(232), rs_l("M223 181H334V112H466V181H600", "#87b8bd", 7),
      rs_p("M381 93L414 112L381 131Z", st_gold),
      rs_series(1:2, function(i) rs_at(c(160, 640)[i], 0,
        rs_box(-79, 174, 158, 71, "#8a9b9e", 9), rs_box(-101, 232, 202, 15, "#d3d4c4", 4),
        rs_box(-131, 18, 262, 201, "#abbaba", 13), rs_box(-131, 18, 262, 191, "#e5e0cc", 13),
        rs_box(-116, 32, 232, 150, "#123447", 16), rs_box(72, 191, 26, 7, "#447777", 3),
        rs_text(0, 65, c("Program zapisuje", "Program czyta")[i], 17, "#d3ebed"),
        rs_text(0, 119, "100", 48, st_paper, 700),
        rs_text(0, 157, c("funtosekund", "niutonosekund")[i], 19, c(st_gold, "#92e6d4")[i]))),
      rs_card(305, 155, 190, "4.45 raza", "taka jest różnica", "plain"), tag = "Ta sama liczba, inna jednostka")),
  list(name = "Niewyjaśnione rozbieżności",
    text = "Podczas lotu nawigatorzy widzieli, że obliczenia nie całkiem zgadzają się z pomiarami. Mówili o tym nieoficjalnie, ale nikt nie sprawdził, skąd się to bierze. Założono, że dane są w porządku.",
    svg = rs_scene("s6-c", "Pokój nawigatorów. Dwie osoby patrzą na ekran, na którym tor obliczony i tor zmierzony powoli się rozchodzą.",
      rs_box(0, 0, 800, 318, "#294961"), rs_box(164, 10, 479, 219, "#93a5ae", 10),
      rs_box(176, 21, 455, 193, "#10273e", 6),
      rs_box(190, 62 + 34 * (0:3), 426, 1, "#264459"), rs_box(211 + 45 * (0:8), 36, 1, 163, "#264459"),
      rs_l("M210 186Q366 164 591 47", st_gold, 4), rs_l("M210 186Q366 164 591 126", "#c1f3eb", 4, `stroke-dasharray` = "9 6"),
      rs_text(387, 81, "tor obliczony", 18, st_gold), rs_text(484, 184, "tor zmierzony", 18, "#c1f3eb"),
      rs_box(358, 229, 95, 31, "#78929c"), st_desk(254),
      rs_at(87, 181, sx = 1.36, st_bun(), rs_profile("#578c99", "#254256", "#472733", mood = "worried"), st_point("#47748a")),
      rs_at(727, 165, sx = -1.45, rs_profile("#557291", "#233954", "#a9a69a", glasses = TRUE, mood = "doubtful")),
      tag = "Zespół nawigacji")),
  list(name = "Utrata sondy",
    text = "We wrześniu 1999 roku sonda miała minąć Marsa na wysokości 226 km. Przeleciała na około 57 km, a poniżej 80 km nie mogła przetrwać. Rachunki były poprawne, ale opierały się na założeniu, którego nikt nie sprawdził.",
    svg = rs_diagram("Wysokość przelotu nad Marsem: plan 226 km, granica przetrwania 80 km, rzeczywisty przelot 57 km.",
      rs_box(0, 0, 800, 318, "#142842", 18), rs_stars(58, 249),
      rs_box(0, 178, 800, 87, "#70373a", 0, .66),
      rs_series(1:3, function(i) {
        y <- 258 - c(226, 80, 57)[i]
        color <- c("#a5e9e9", st_paper, "#ffb368")[i]
        rs_at(0, y, rs_l("M246 0H582", color, 3, `stroke-dasharray` = if (i == 2) "7 6" else "none"),
          rs_text(230, c(6, -6, 20)[i], c("Planowany przelot", "Granica przetrwania", "Rzeczywisty przelot")[i], 18, color, 600, "end"),
          rs_text(598, c(8, -6, 23)[i], paste(c(226, 80, 57)[i], "km"), 24, color, 700, "start"))
      }),
      .h6_probe(418, 32, .29, 0), .h6_probe(418, 201, .29, 0), .h6_ground, rs_text(400, 303, "Mars", 18, st_paper)))
))
