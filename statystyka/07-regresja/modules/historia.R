# Historia na otwarcie wykładu 07: wzrost rodziców i dzieci (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: F. Galton, „Regression towards Mediocrity in Hereditary Stature”,
# Journal of the Anthropological Institute, 1886: 928 dorosłych dzieci, 205 par
# rodziców, wzrost kobiet mnożony przez 1.08, odchylenie dzieci to średnio 2/3
# odchylenia rodziców.

source(file.path(project_root, "R", "story_illustrations.R"), local = TRUE)

# Odchylenia od średniej na wykresie, w centymetrach.
h7_dev <- c(15, 10)
stopifnot(isTRUE(all.equal(h7_dev[2] / h7_dev[1], 2 / 3)))

.h7_galton <- function(mood) paste0(
  rs_profile("#344356", "#19283b", "#9d9891", mood = mood),
  rs_p("M-7-35L6-54Q3-38 7-26Q9-19 14-17L12-15L16-10Q17-3 12 1L7 3L8 0Q1 3-4-4L-6-2Q-12-9-10-19Q-1-18 0-27Q0-33-7-35Z", "#9d9891"),
  rs_p("M3-34Q6-19 12-17L10-15L14-10Q15-5 11-1L11-5L7-2Q1-2-2-9L2-7Q-2-15 3-34Z", "#c9c3b7"),
  rs_p("M-15 17L0 22L15 17L14 30L0 25L-15 30Z", st_ink))
.h7_family <- function(i, mood) {
  hair <- c("#513239", "#703837", "#492836", "#a36436", "#4a3130")[i]
  paste0(if (i %in% c(2, 3)) st_bun(hair),
    rs_profile(c("#365475", st_rust, "#815568", "#437675", "#906344")[i],
      c("#203653", "#742e39", "#55324c", "#25505a", "#633c36")[i], hair, mood = mood),
    if (i %in% c(2, 3)) rs_dots(-1, 21, 6, st_gold) else
      rs_p("M-13 18L0 22L13 18L12 31L0 26L-13 31Z", st_ink))
}

h_galton <- lc_story("Wzrost rodziców i dzieci (Galton, 1886)", list(
  list(name = "Rodzinne pomiary",
    text = "Francis Galton chciał wiedzieć, jak wzrost przechodzi z rodziców na dzieci. Zebrał dane o 205 parach rodziców i ich 928 dorosłych dzieciach.",
    svg = rs_scene("s7-a", "Salon z epoki wiktoriańskiej. Przy miarce stoi rodzina: ojciec, matka i troje dorosłych dzieci, a badacz z bokobrodami notuje wzrost.",
      rs_box(0, 0, 800, 318, "#497774"), st_window(258, 370),
      rs_box(0, 200, 800, 118, "#724639"), st_shelf(0, 85, 13),
      rs_p("M250 0H366Q339 88 284 127L322 205H240ZM638 0H554Q558 75 609 116L593 205H657Z", "#923f3a"),
      rs_box(710, 0, 46, 318, "#f5d399"), rs_box(710, 10 * (0:31), rep(c(34, 15, 15, 15), 8), 2, "#7b4335"),
      rs_series(1:5, function(i) rs_at(213 + i * 95, c(149, 181, 165, 133, 155)[i],
        sx = -1.02, rs_p("M-70 122H53L60 197H-78Z", c("#203653", "#742e39", "#55324c", "#25505a", "#633c36")[i]),
        .h7_family(i, c("calm", "smile", "pleased", "listening", "focused")[i]))),
      rs_at(91, 165, sx = 1.33, .h7_galton("reading"), st_notes("#344356")),
      tag = "Francis Galton, 1886")),
  list(name = "Jedna liczba dla rodziców",
    text = "Kobiety są średnio niższe od mężczyzn, więc wzrost każdej kobiety Galton mnożył przez 1.08. Potem liczył średnią wzrostu ojca i matki. Każda para rodziców dostała w ten sposób jedną liczbę.",
    svg = rs_diagram("Ojciec 180 cm i matka 165 cm. Po pomnożeniu wzrostu matki przez 1.08 wychodzi 178 cm, a średnia pary to 179 cm.",
      rs_text(655, 35, "Liczby przykładowe", 15),
      rs_series(1:2, function(i) rs_at(105, c(84, 232)[i],
        rs_lens(paste0("parent", i), 0, 0, 64, NULL, rs_at(-5, 23, sx = .98, .h7_family(i, "calm")), bg = "#d8eced"),
        rs_text(92, -10, c("Ojciec", "Matka")[i], 18, anchor = "start"),
        rs_text(92, 24, c("180 cm", "165 cm")[i], 24, weight = 700, anchor = "start"))),
      rs_l("M301 84H550L592 145M301 232H550L592 171", "#7799aa", 3),
      rs_box(324, 209, 98, 45, "#ffda90", 6), rs_text(373, 239, "× 1.08", 19, st_ink, 700),
      rs_text(487, c(70, 216), c("180 cm", "178 cm"), 20, weight = 700),
      rs_dots(672, 158, 95, "#1f4b60"), rs_text(672, 136, "Średnia pary", 17, st_paper),
      rs_text(672, 180, "179 cm", 31, "#ffce88", 700))),
  list(name = "Bliżej średniej",
    text = "Dzieci wysokich rodziców też były wysokie, ale zwykle mniej niż oni. Dzieci niskich rodziców były niskie, ale też mniej. Średnio odchylenie dzieci od przeciętnego wzrostu wynosiło dwie trzecie odchylenia rodziców.",
    svg = rs_diagram("Dwie rodziny względem linii przeciętnego wzrostu. Wysocy rodzice są wyżej nad linią niż ich dzieci, niscy rodzice niżej pod linią niż ich dzieci.",
      rs_text(c(195, 604), 27, c("Wysocy rodzice", "Niscy rodzice"), 19, weight = 700),
      rs_l("M25 154H776", "#859fac", 2, `stroke-dasharray` = "8 5"),
      rs_l("M400 14V267", "#859fac", 1),
      rs_series(1:2, function(j) rs_at((j - 1) * 403, 154,
        rs_l(if (j == 1) "M100-75L290-50" else "M100 75L290 50", "#90a8b2", 3),
        rs_series(1:2, function(i) {
          d <- c(-1, 1)[j] * h7_dev[i] * 5
          col <- c(st_teal, st_rust)[i]
          rs_at(c(100, 290)[i], 0,
            rs_box(-23, min(0, d), 46, abs(d), col, 3), rs_dots(0, d, 8, "#ffbe58"),
            rs_text(0, d + c(-14, 26)[j], paste0(c("+", "−")[j], h7_dev[i], " cm"), 19, weight = 700),
            rs_text(0, 125, c("rodzice", "dzieci")[i], 16))
        }))),
      rs_text(400, 309, "Linia przerywana oznacza przeciętny wzrost  ·  Liczby przykładowe", 15))),
  list(name = "Prosta na wykresie",
    text = "Tę zależność Galton opisał jedną prostą. Można z niej odczytać, jakiego wzrostu dzieci spodziewać się przy danym wzroście rodziców, choć konkretne dziecko może się od tej wartości różnić.",
    svg = rs_scene("s7-d", "Galton przy tablicy z wykresem. Na osi poziomej wzrost rodziców, na pionowej wzrost dzieci, przez chmurę punktów biegnie prosta.",
      rs_box(0, 0, 800, 318, "#834937"), rs_box(12, 12, 776, 267, "#1c4850"),
      rs_box(0, 277, 800, 10, "#da9966"), rs_box(695, 271, 43, 6, st_paper, 3),
      data_layer = list(rs_l("M360 35V220H735", st_paper, 3), rs_text(548, 254, "wzrost rodziców", 17, st_paper),
      rs_text(345, 91, "wzrost dzieci", 16, st_paper, 600, "end"),
      local({
        set.seed(1886)
        x <- pmin(pmax(rnorm(110, 548, 62), 376), 724)
        rs_dots(x, pmin(pmax(131 - (x - 548) * (2 / 3) * .55 + rnorm(110, 0, 21), 52), 210), 4, "#a9dbda", .83)
      }),
      rs_l("M376 194L724 66.5", st_gold, 4)),
      rs_at(98, 158, sx = 1.49, .h7_galton("speaking"), st_point("#344356")),
      rs_l("M295 127L488 153", "#e7b572", 4), tag = "Francis Galton, 1886"))
))
