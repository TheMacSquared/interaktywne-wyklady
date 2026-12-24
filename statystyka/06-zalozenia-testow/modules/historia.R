# Historia na otwarcie wykładu 06: Mars Climate Orbiter (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: NASA, „Mars Climate Orbiter Mishap Investigation Board Phase I
# Report”, 1999: plik z danymi o manewrach w funtosekundach zamiast w niutono-
# sekundach (4.45 raza), plan 226 km, rzeczywisty przelot około 57 km, granica
# przetrwania około 80 km.

.h6_orbiter <- function(x, y, s = 1, rotate = 0) rs_at(x, y,
  rs_box(28, -8, 20, 6, "#adbcc4"), rs_p("M46-34H146V22H46Z", "#365475"), rs_p("M46-6H146V22H46Z", "#2c4866"), rs_l("M66-34V22M86-34V22M106-34V22M126-34V22M46-6H146", "#adcbd8", 1.8),
  rs_p("M-34-32H22L34-22V28L22 34H-34Z", "#e0a94f"), rs_p("M22-32L34-22V28L22 34Z", "#a8713a"), rs_p("M-34 10H22V34H-34Z", "#c98f3a"), rs_l("M-20-32L-8 34M8-32L-2 34", "#f4cf86", 2),
  rs_box(-8, -48, 6, 18, "#adbcc4"), rs_p("M-34-66Q-6-34 24-66Z", "#eef3f4"), rs_p("M4-52Q14-56 24-66H10Z", "#adbcc4"), rs_l("M-5-66V-82", "#adbcc4", 3), rs_dots(-5, -83, 4, "#ad4935"),
  rs_p("M-34-12L-50-20V22L-34 14Z", "#7d929e"), sx = s, rotate = rotate)
.h6_mars <- function(x, y, r) rs_at(x, y, rs_dots(0, 0, r * 1.035, "#e9a06f", .35), rs_dots(0, 0, r, "#d0693f"),
  rs_p(sprintf("M%g %gA%g %g 0 0 1 %g %gA%g %g 0 0 0 %g %gZ", 0, -r, r, r, 0, r, r * 1.25, r * 1.25, 0, -r), "#ad4935"),
  rs_oval(c(-.45, -.1, -.6) * r, c(-.3, .25, .3) * r, c(.2, .26, .12) * r, c(.06, .07, .04) * r, "#b9552f"))

h_mco <- lc_story("Sonda Mars Climate Orbiter (1999)", list(
  list(name = "Dziewięć miesięcy lotu",
    text = "W grudniu 1998 roku NASA wysłała na Marsa sondę Mars Climate Orbiter. Po drodze silniki korygowały jej ustawienie, a zespół na Ziemi obliczał, jak każda korekta zmienia tor lotu.",
    svg = rs_scene("s6-a", "Sonda z panelem słonecznym leci przez kosmos w stronę Marsa. W oddali Ziemia.",
      rs_night, rs_dots(76, 88, 34, "#4b91b0"), rs_p("M48 72Q66 58 84 70Q78 88 60 90ZM78 98Q96 90 104 104Q92 118 80 114Z", "#94b8a6"), rs_p("M76 54A34 34 0 0 1 76 122A44 44 0 0 0 76 54Z", "#214d5f", opacity = .7),
      .h6_mars(730, 236, 150), rs_l("M116 96Q330 60 560 168", "#adcbd8", 2.4, `stroke-dasharray` = "7 8"), rs_p("M556 158L574 175L550 174Z", "#adcbd8"),
      .h6_orbiter(326, 150, 1.25, 10), tag = "W drodze na Marsa")),
  list(name = "Dwie jednostki siły",
    text = "Jeden program zapisywał działanie silników w jednostkach amerykańskich, a drugi czytał te same liczby jako jednostki metryczne. Wartości były przez to 4.45 raza za małe. Program nie zgłosił błędu, bo liczby wyglądały zwyczajnie.",
    svg = rs_scene("s6-b", "Dwa komputery połączone kablem. Pierwszy zapisuje 100 funtosekund, drugi odczytuje 100 niutonosekund.",
      rs_box(0, 0, 800, 318, "#cfe0dc"), rs_p("M0 0H800V60L0 170Z", "#dcebe7"), rs_box(0, 250, 800, 68, "#8a5a42"), rs_box(0, 244, 800, 9, "#b97a45"),
      rs_series(1:2, function(i) rs_at(c(170, 630)[i], 0, rs_box(-128, 34, 256, 172, "#d9ccb4", 8), rs_box(98, 34, 30, 172, "#b7a88f", 8), rs_box(-112, 48, 206, 138, "#142842", 5), rs_box(-34, 206, 68, 22, "#b7a88f"), rs_box(-74, 228, 148, 16, "#d9ccb4", 3), rs_dots(112, 190, 4, "#94b8a6"),
        rs_text(-9, 78, c("program zapisuje", "program czyta")[i], 15, "#adcbd8", 400), rs_text(-9, 128, "100", 44, "#fffdf3", 700), rs_text(-9, 162, c("funtosekund", "niutonosekund")[i], 19, c("#ffce88", "#9fd6c0")[i], 700))),
      rs_l("M300 124H494M478 110L496 124L478 138", "#365475", 6), rs_box(362, 92, 70, 64, "#fffdf3", 4), rs_l("M374 108H420M374 120H420M374 132H404", "#7d98a4", 3),
      rs_card(307, 176, 186, "4.45 raza", "taka jest różnica", "bad"), tag = "Ta sama liczba, inna jednostka")),
  list(name = "Niewyjaśnione rozbieżności",
    text = "Podczas lotu nawigatorzy widzieli, że obliczenia nie całkiem zgadzają się z pomiarami. Mówili o tym nieoficjalnie, ale nikt nie sprawdził, skąd się to bierze. Założono, że dane są w porządku.",
    svg = rs_scene("s6-c", "Pokój nawigatorów. Dwie osoby patrzą na ekran, na którym tor obliczony i tor zmierzony powoli się rozchodzą.",
      rs_box(0, 0, 800, 318, "#203653"), rs_p("M0 0H800V40L0 140Z", "#2c4866"), rs_box(196, 20, 408, 188, "#101e31", 6), rs_box(206, 30, 388, 168, "#1f4a5c", 3),
      rs_l(paste0(paste0("M", seq(244, 560, 40), " 30V198", collapse = ""), paste0("M206 ", c(64, 98, 132, 166), "H594", collapse = "")), "#2f6073", 1.4),
      rs_l("M222 172Q380 150 574 66", "#ffce88", 4), rs_l("M222 172Q390 158 574 112", "#d6edf0", 4, `stroke-dasharray` = "9 7"), rs_text(452, 80, "tor obliczony", 14, "#ffce88"), rs_text(520, 160, "tor zmierzony", 14, "#d6edf0"),
      rs_box(0, 262, 800, 56, "#5d4030"),
      rs_at(130, 174, rs_profile("#94b8a6", "#6f9683", hair = "#2b2422", mood = "doubtful"), sx = 1.08), rs_at(672, 174, rs_profile("#ad4935", "#7c2f33", hair = "#844932", glasses = TRUE, mood = "worried"), rs_p("M-32-46Q-48-14-30 4L-14-6L-18-42Z", "#844932"), sx = -1.08),
      rs_box(0, 268, 800, 50, "#8a5a42"), rs_box(0, 262, 800, 8, "#b97a45"), rs_p("M352 262L362 242H440L450 262Z", "#39424c"), rs_l("M368 250H434M364 256H438", "#7d929e", 2.4), tag = "Zespół nawigacji")),
  list(name = "Utrata sondy",
    text = "We wrześniu 1999 roku sonda miała minąć Marsa na wysokości 226 km. Przeleciała na około 57 km, a poniżej 80 km nie mogła przetrwać. Rachunki były poprawne, ale opierały się na założeniu, którego nikt nie sprawdził.",
    svg = rs_diagram("Wysokość przelotu nad Marsem: plan 226 km, granica przetrwania 80 km, rzeczywisty przelot 57 km.",
      rs_p("M0 268Q400 236 800 268V318H0Z", "#d0693f"), rs_p("M0 290Q400 262 800 290V318H0Z", "#ad4935"), rs_text(400, 306, "Mars", 16, "#fffdf3", 700),
      rs_series(1:3, function(i) { y <- 252 - c(226, 80, 57)[i] * .9
        paste0(rs_l(sprintf("M230 %gH600", y), c("#347789", "#7d98a4", "#ad4935")[i], c(4, 2.5, 4)[i], `stroke-dasharray` = c("none", "7 6", "none")[i]),
          rs_text(214, y + c(6, -4, 14)[i], c("planowany przelot", "granica przetrwania", "rzeczywisty przelot")[i], 16, anchor = "end"),
          rs_text(616, y + c(7, -4, 16)[i], c("226 km", "80 km", "57 km")[i], 21, c("#347789", "var(--upwr-ink-soft)", "#ad4935")[i], 700, "start")) }),
      .h6_orbiter(400, 52, .42), rs_l("M330 58V198M321 186L330 200L339 186", "#ad4935", 2.6)))
))
