# Historia na otwarcie wykładu 03: latające bomby nad Londynem (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: R. D. Clarke, „An application of the Poisson distribution”,
# Journal of the Institute of Actuaries, 1946: 576 kwadratów po ¼ km², 537
# trafień. Tabelę liczymy tu z obu tych liczb.

h3_seen <- c(229, 211, 93, 35, 7, 1)
h3_chance <- round(576 * c(dpois(0:4, 537 / 576), ppois(4, 537 / 576, lower.tail = FALSE)))
stopifnot(sum(h3_seen) == 576, identical(h3_chance, c(227, 211, 99, 31, 7, 2)))

# Schematyczny plan: 24 × 10 kwadratów, trafienia losowe (nie są to dane Clarke'a).
h3_hits <- local({ set.seed(1944); n <- round(537 / 576 * 240); cbind(runif(n, 0, 24), runif(n, 0, 10)) })

.h3_v1 <- paste0(rs_p("M-74 0Q-52-13 0-13Q48-13 76 0Q48 13 0 13Q-52 13-74 0Z", "#adbcc4"), rs_p("M-74 0Q0 10 76 0Q48 13 0 13Q-52 13-74 0Z", "#7d929e"),
  rs_p("M-6 2L-34 38H-12L24 4Z", "#94a8b3"), rs_p("M-68-4L-86-26H-70L-50-8Z", "#94a8b3"), rs_box(-92, -34, 62, 13, "#94a8b3", 6), rs_box(-56, -22, 7, 14, "#adbcc4"),
  rs_p("M-92-34L-146-28L-92-21Z", "#ffce88"), rs_p("M-92-31L-122-28L-92-24Z", "#fffdf3"))
.h3_skyline <- function(y, fill, seed, lit = NULL, h = 60) {
  w <- c(44, 58, 36, 66, 48, 54, 40, 62)
  x <- c(0, cumsum(rep(w, 3)))
  rs_series(which(x[-length(x)] < 800), function(i) {
    ht <- h * (.55 + ((i * seed) %% 9) / 14); wd <- rep(w, 3)[i]
    paste0(rs_box(x[i], y - ht, wd + 1, ht + 120, fill), if (i %% 3 == 0) rs_p(sprintf("M%g %gL%g %gL%g %gZ", x[i], y - ht, x[i] + wd / 2, y - ht - 18, x[i] + wd, y - ht), fill), rs_box(x[i] + 8, y - ht - 12, 8, 14, fill),
      if (!is.null(lit) && i %% 2) rs_box(x[i] + 14, y - ht + 16, 8, 11, lit))
  })
}
.h3_paul <- function(x, y, fill, s = 1) rs_at(x, y, rs_box(-60, -44, 120, 60, fill), rs_box(-30, -70, 60, 30, fill), rs_p("M-32-68Q-34-112 0-116Q34-112 32-68Z", fill), rs_box(-7, -132, 14, 18, fill), rs_l("M0-130V-150M-5-142H5", fill, 3),
  rs_box(c(-58, 38), -84, 20, 50, fill), rs_p("M-58-84L-48-108L-38-84ZM38-84L48-108L58-84Z", fill), sx = s)
.h3_map <- function(x, y, s, grid = FALSE) rs_at(x, y,
  rs_box(0, 0, 24 * s, 10 * s, "#f3e4c3"), rs_p(sprintf("M0 %gH%gV%gH0Z", 0, 0, 0), "none"),
  rs_l(sprintf("M0 %gC%g %g %g %g %g %gS%g %g %g %g", 5.6 * s, 4 * s, 3.6 * s, 6 * s, 8 * s, 10 * s, 6 * s, 15 * s, 3 * s, 24 * s, 6.4 * s), "#8fbfcd", s * .7),
  if (grid) rs_l(paste0(paste0("M", 0:24 * s, " 0V", 10 * s, collapse = ""), paste0("M0 ", 0:10 * s, "H", 24 * s, collapse = "")), "#a08d68", 1.1),
  rs_dots(h3_hits[, 1] * s, h3_hits[, 2] * s, s * .15, "#ad4935"))

h_bombs <- lc_story("Latające bomby nad Londynem (1944)", list(
  list(name = "Bomby V-1",
    text = "W 1944 roku na Londyn spadały latające bomby V-1. Nie miały pilota, a mieszkańcy próbowali odgadnąć, czy uderzają w wybrane miejsca, czy na oślep. Od odpowiedzi zależało, czy w mieście są bezpieczniejsze dzielnice.",
    svg = rs_scene("s3-a", "Nocne niebo nad Londynem przecięte światłem reflektorów. Nad katedrą Świętego Pawła leci bomba latająca V-1.",
      rs_box(0, 0, 800, 318, "#1c3350"), rs_p("M0 150Q400 90 800 160V318H0Z", "#365475"), rs_stars(46, 140),
      rs_p("M150 260L330 0H430Z", "#ffe5ac", opacity = .28), rs_p("M640 260L420 0H330Z", "#ffe5ac", opacity = .22),
      .h3_skyline(236, "#2c4866", 5, h = 70), .h3_paul(560, 236, "#223a56", 1.05), .h3_skyline(274, "#142842", 7, h = 56), rs_box(0, 282, 800, 36, "#101e31"),
      rs_at(400, 92, .h3_v1, sx = 1.12, rotate = 4), tag = "Londyn, lato 1944")),
  list(name = "Mapa pełna skupisk",
    text = "Na mapie trafień było widać skupiska. Wielu ludzi uznało je za dowód, że bomby są celowane. Tylko czy przypadkowe trafienia rozłożyłyby się po mieście równo?",
    svg = rs_scene("s3-b", "Dwoje ludzi przed dużą mapą miasta z czerwonymi punktami trafień. Kobieta wskazuje skupisko.",
      rs_box(0, 0, 800, 318, "#456a5f"), rs_p("M0 0H800V40L0 130Z", "#54796c"), rs_box(0, 268, 800, 50, "#5d4030"),
      rs_box(202, 22, 410, 186, "#7c4a36", 3), .h3_map(215, 35, 16),
      rs_l(sprintf("M%g %ga34 27 0 1 0 1 0", 215 + 16 * 5.2, 35 + 16 * 1.2), "#142842", 3, `stroke-dasharray` = "6 4"),
      rs_l(sprintf("M%g %ga30 25 0 1 0 1 0", 215 + 16 * 17.5, 35 + 16 * 5.4), "#142842", 3, `stroke-dasharray` = "6 4"),
      rs_at(120, 196, rs_profile("#ad4935", "#7c2f33", hair = "#844932", mood = "worried"), rs_p("M-32-44Q-44-20-30-2L-16-8L-18-40Z", "#844932"), rs_p("M22 34L92-46L104-36L44 66Z", "#ad4935"), rs_dots(100, -46, 9, "#f7b77f"), rs_l("M104-52L118-68", "#f7b77f", 5)),
      rs_at(694, 196, rs_profile("#365475", "#203653", hair = "#3a2a26", mood = "doubtful"), sx = -1), rs_card(300, 226, 236, "Celują?", "co mówią skupiska na mapie", "plain"), tag = "Mapa trafień")),
  list(name = "Siatka kwadratów",
    text = "Statystyk R. D. Clarke podzielił południowy Londyn na 576 kwadratów, każdy o powierzchni ćwierci kilometra kwadratowego. Spadło tam 537 bomb. Policzył, ile kwadratów nie dostało żadnej, ile jedną, ile dwie i tak dalej.",
    svg = rs_scene("s3-c", "Biurko statystyka. Na planie miasta narysowano siatkę kwadratów, a dłoń z ołówkiem liczy trafienia. W lupie kwadraty z liczbami trafień.",
      rs_box(0, 0, 800, 318, "#8a5a42"), rs_l("M0 70H800M0 160H800M0 250H800", "#7a4d38", 4), rs_p("M40 34L560 24L566 262L46 268Z", "#5d4030", opacity = .4),
      .h3_map(44, 26, 21.4, TRUE),
      rs_lens("s3-lens", 656, 100, 84, "M418 150L574 116", rs_box(-90, -90, 180, 180, "#f3e4c3"), rs_l("M-28-90V90M28-90V90M-90-28H90M-90 28H90", "#a08d68", 2),
        rs_dots(c(-10, 12, 46, -58, -48, 8, 60), c(-8, 12, 4, 44, 60, -56, -50), 5, "#ad4935"), rs_text(-20, 22, "2", 17, "#142842", 700), rs_text(68, 22, "1", 17, "#142842", 700), rs_text(-62, 6, "0", 17, "#142842", 700)),
      rs_p("M800 250L700 214Q640 196 566 214L552 230Q600 236 622 250L640 318H800Z", "#365475"), rs_p("M622 206Q584 192 548 206L528 222Q532 234 552 230L590 236L626 250Z", "#f7b77f"), rs_l("M584 192L508 236", "#ffce88", 9), rs_p("M512 228L498 242L518 238Z", "#142842"),
      rs_card(22, 218, 250, "576 kwadratów", "537 trafień", "plain"), tag = "Obliczenia Clarke’a")),
  list(name = "Sam przypadek",
    text = "Potem policzył, ilu takich kwadratów należałoby się spodziewać, gdyby bomby spadały całkiem przypadkowo. Obie listy liczb prawie się pokryły. Skupiska na mapie nie były więc dowodem celowania, bo sam przypadek też je tworzy.",
    svg = rs_diagram("Liczba kwadratów z 0, 1, 2, 3, 4 oraz 5 i więcej trafieniami. Zaobserwowano 229, 211, 93, 35, 7, 1; sam przypadek dałby 227, 211, 99, 31, 7, 2.",
      rs_text(60, 30, "Liczba kwadratów", 17, weight = 700, anchor = "start"),
      rs_box(420, 18, 16, 16, "#347789", 2), rs_text(444, 31, "policzone na mapie", 14, anchor = "start"), rs_box(604, 18, 16, 16, "#e0a870", 2), rs_text(628, 31, "gdyby tylko przypadek", 14, anchor = "start"),
      rs_series(1:6, function(i) { x <- 70 + (i - 1) * 118; a <- h3_seen[i] * .8; b <- h3_chance[i] * .8
        paste0(rs_box(x, 256 - a, 44, a, "#347789", 2), rs_box(x + 48, 256 - b, 44, b, "#e0a870", 2), rs_text(x + 22, 249 - a, h3_seen[i], 15, weight = 700), rs_text(x + 70, 249 - b, h3_chance[i], 15, weight = 700), rs_text(x + 46, 278, c(0:4, "5 i więcej")[i], 15)) }),
      rs_l("M56 256H764", "#7d98a4", 2), rs_text(410, 304, "liczba trafień w kwadrat", 14, "var(--upwr-ink-soft)", 400)))
))
