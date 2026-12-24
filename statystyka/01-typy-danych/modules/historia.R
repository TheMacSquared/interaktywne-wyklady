# Historia na otwarcie wykładu 01: przeciętny pilot (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: G. S. Daniels, „The «Average Man»?”, Wright Air Development
# Center, 1952 (DTIC AD010203): 4063 lotników, środkowe 30% w każdym wymiarze,
# po kolejnych wymiarach zostaje 1055, 302, 143, …, 0 osób.

source(file.path(project_root, "R", "story_illustrations.R"), local = TRUE)

h1_left <- c(4063, 1055, 302, 143)

.h1_suit <- function(x, y, measures = FALSE) rs_at(x, y,
  rs_p("M-16 0L-60 14L-94 121L-67 130L-40 68L-49 225H-9L0 134L10 225H50L39 68L70 130L96 121L59 14L17 0Z", "#577367"),
  rs_p("M-60 14L-40 68L-67 130L-94 121ZM0 134L10 225H50L25 180L19 121L41 95L39 68L70 130L52 28L17 0H0Z", "#354f50"),
  rs_p("M-23 1L0 29L24 1L14-8H-16Z", "#263e43"),
  rs_box(c(-34, 10), 38, 24, 26, "#82937a", 2), rs_box(-41, 88, 82, 10, "#253e43"),
  rs_l("M0 26V123M-33 42H-9M10 42H34", "#bdc29c"),
  if (measures) rs_l("M-43 32H43M-43 26V38M43 26V38M62 21L92 111M55 24L69 18M85 114L99 108M-108 0V225M-114 0H-102M-114 225H-102", st_gold, 3))

h_pilot <- lc_story("Przeciętny pilot (1952)", list(
  list(name = "Pomiary lotników",
    text = "W 1950 roku lotnictwo Stanów Zjednoczonych zmierzyło ponad cztery tysiące lotników: wzrost, obwód klatki piersiowej, długość rękawa i wiele innych wymiarów. Takie dane służą do projektowania odzieży i wyposażenia.",
    svg = rs_scene("s1-a", "Gabinet pomiarowy. Lotnik stoi przy miarce na ścianie, technik notuje wynik, a za nim czeka kolejka następnych lotników. Za oknem samolot.",
      rs_box(0, 0, 800, 318, "#93b7b9"), st_window(12, 326,
        rs_box(0, 146, 326, 50, "#649199"),
        rs_p("M16 122L57 125L131 109L83 67L104 65L179 100Q258 89 286 100L188 123L130 162L108 162L136 126L54 136L15 128Z", "#365475")),
      rs_box(362, 0, 43, 318, st_paper), rs_box(362, 6 + 10 * (0:30), rep(c(36, 16, 16, 16, 16), 7)[1:31], 2, st_ink),
      rs_series(1:3, function(i) rs_at(c(70, 193, 471)[i], c(210, 192, 139)[i], sx = c(1, 1.12, 1.47)[i],
        rs_profile("#658271", "#334f4e", c("#623632", st_ink, "#824832")[i], mood = c("tired", "listening", "calm")[i]),
        rs_box(13, 51, 22, 10, "#eed19d"), rs_l("M-54 42L-43 49L-33 41M-54 49L-43 56L-33 48", st_gold, 3))),
      rs_box(357, 19, 170, 9, "#364650"),
      rs_at(717, 155, sx = -1.43, rs_profile("#f5f2e5", "#9ebfc7", "#443032", glasses = TRUE, mood = "reading"), st_notes("#d2e3e3")),
      tag = "Badanie z 1950 roku")),
  list(name = "Projekt dla przeciętnego",
    text = "Kuszące rozwiązanie jest proste: policzyć średnią każdego wymiaru i zaprojektować strój dla człowieka o takich wymiarach. Skoro jest przeciętny, powinien pasować na większość.",
    svg = rs_scene("s1-b", "Pracownia krawiecka. Kombinezon na manekinie z zaznaczonymi wymiarami, obok stół z wykrojami i projektantka.",
      rs_box(0, 0, 800, 318, "#285661"), rs_p("M0 0H430L197 318H0Z", "#34717a"),
      st_window(526, 240), rs_box(189, 24, 31, 294, "#b78658", 10), rs_dots(204, 27, 16, "#d5a96d"),
      .h1_suit(204, 58, TRUE),
      rs_at(666, 141, sx = -1.49, st_bun(), rs_profile(st_rust, "#702f37", "#472733", mood = "focused"), st_notes("#ce6044")),
      st_desk(252), rs_p("M321 264L704 250L774 299L426 304Z", "#fff1c7"),
      rs_l("M436 284Q492 251 555 288L685 276", st_rust, 2, `stroke-dasharray` = "7 4"),
      rs_at(309, 240, rotate = 6, rs_box(0, 0, 214, 18, st_gold), rs_box(3 + 7 * (0:29), 0, 2, c(11, 6), "#704a34")),
      tag = "Projekt odzieży lotniczej")),
  list(name = "Kolejne wymiary",
    text = "Gilbert Daniels sprawdził, ilu lotników jest naprawdę blisko średniej. Przyjął hojne kryterium: środkowe 30% w danym wymiarze. Wzrost spełniało 1055 z 4063 osób. Gdy dodał klatkę piersiową, zostały 302, a po długości rękawa 143.",
    svg = rs_diagram("Cztery rzędy sylwetek, jedna oznacza około 50 osób. Liczba lotników przeciętnych maleje: 4063, 1055, 302, 143.",
      rs_text(26, 29, "Ilu lotników spełnia wszystkie dotychczasowe kryteria?", 19, weight = 700, anchor = "start"),
      rs_series(1:4, function(i) rs_at(0, 88 + (i - 1) * 55,
        rs_text(26, 6, c("Wszyscy", "Wzrost", "+ klatka piersiowa", "+ rękaw")[i], 16, anchor = "start"),
        rs_series(0:(round(h1_left[i] / 50) - 1), function(j) rs_at(208 + (j %% 41) * 12, 9 - (j %/% 41) * 23,
          rs_dots(0, -13, 3.5, st_teal), rs_p("M-5-7Q0-11 5-7V0H3V5H-3V0H-5Z", st_teal))),
        rs_text(773, 6, h1_left[i], 22, weight = 700, anchor = "end"))),
      rs_text(400, 302, "Jedna sylwetka to około 50 lotników", 15))),
  list(name = "Nikt nie został",
    text = "Po dziesięciu wymiarach nie został ani jeden lotnik. Średnie policzono poprawnie, tylko że nie opisywały żadnego człowieka. Sama średnia nie mówi, jak bardzo ludzie się od siebie różnią.",
    svg = rs_scene("s1-d", "Szatnia lotnicza. Kombinezon uszyty na przeciętnego lotnika wisi na wieszaku, obok pusta ławka i szafki.",
      rs_box(0, 0, 800, 318, "#172f43"),
      rs_series(c(0, 1, 2, 6, 7), function(i) rs_at(101 * i, 0,
        rs_box(2, 0, 96, 278, "#40647a"), rs_box(7, 7, 84, 265, "#547b8e"),
        rs_box(24, 23 + 9 * (0:3), 49, 5, "#294559"), rs_box(14, 111, 12, 35, st_ink, 3), rs_dots(20, 119, 3, st_gold))),
      rs_l("M306 15H605", "#a9bdc6", 6), rs_l("M440 24C438 4 466 8 455 24L450 33L373 72H527L450 33", "#ebba70", 5),
      .h1_suit(450, 49), rs_p("M325 0H490L730 318H200Z", st_paper, opacity = .09),
      rs_box(c(143, 672), 254, 21, 64, "#152436"), rs_p("M86 262L144 232H684L747 262Z", "#e7a65e"),
      rs_box(86, 262, 661, 16, "#985335"), rs_l("M112 248H717", "#ae6942", 3),
      rs_card(38, 85, 222, "0 z 4063 lotników", "po dziesięciu wymiarach", "plain"), tag = "Szatnia lotnicza"))
))
