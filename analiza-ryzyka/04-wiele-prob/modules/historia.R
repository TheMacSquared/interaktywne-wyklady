# Historia na otwarcie wykładu 04: zakłady kawalera de Méré (rozdział 00).
# Narzędzia: R/risk_story.R.
#
# Źródło faktów: list Pascala do Fermata z 29 lipca 1654 roku (szanse zakładu
# o szóstkę w czterech rzutach jak 671 do 625, zakład w 24 rzutach niekorzystny).

h4_p_one <- 1 - (5 / 6)^4       # 0.518
h4_p_two <- 1 - (35 / 36)^24    # 0.491
stopifnot(round(1296 * h4_p_one) == 671)

# Kostka: ścianka z cieniem, szóstka ma czerwone oczka.
.h4_pips <- list(c(0, 0), c(-1, -1, 1, 1), c(-1, -1, 0, 0, 1, 1), c(-1, -1, -1, 1, 1, 1, 1, -1),
  c(-1, -1, -1, 1, 0, 0, 1, 1, 1, -1), c(-1, -1, -1, 0, -1, 1, 1, -1, 1, 0, 1, 1))
.h4_die <- function(x, y, value, size = 30, rotate = 0, face = "#fffdf3") {
  p <- matrix(.h4_pips[[value]], ncol = 2, byrow = TRUE) * size * .26; a <- size / 2
  rs_at(x, y, rotate = rotate, rs_box(-a + size * .1, -a + size * .13, size, size, "#142842", size * .18, .28),
    rs_box(-a, -a, size, size, face, size * .18), rs_p(sprintf("M%g %gV%gQ%g %g %g %gH%gQ%g %g %g %gZ", a, -a * .6, a * .64, a, a, a * .64, a, -a * .6, a * .72, a * .72, a, -a * .6), "#dfd3bb"),
    rs_dots(p[, 1], p[, 2], size * .09, if (value == 6) "#c23b2e" else "#142842"))
}
# Szlachcic z XVII wieku: loki, koronkowy kołnierz, kapelusz z piórem.
.h4_noble <- function(x, y, s, coat, dark, hair, hat, feather, arm = "", flip = FALSE) rs_man(x, y, s, coat, dark, hair = hair, flip = flip, extra = paste0(
  rs_p("M-12-8Q-27-4-24 12Q-31 23-23 33Q-13 41-5 32Q-9 24-7 16Q-11 6-7-3Z", hair),
  rs_l("M-20 6Q-16 12-21 20M-14 12Q-10 20-15 29", "#fffdf3", 1.2, opacity = .25),
  rs_p("M-13 25L9 21L17 33L6 42L-4 35L-16 40Z", "#fffdf3"), rs_p("M9 21L17 33L6 42L4 31Z", "#d8e2e2"),
  rs_p("M-15-13L-11-34Q0-39 10-34L13-14Z", hat), rs_p("M-14-19H12L13-14H-15Z", feather),
  rs_p("M-32-11Q-6-23 30-15Q24-7 0-9T-32-11Z", hat), rs_p("M-8-22Q-30-52-52-26Q-46-27-42-22Q-28-28-10-17Z", feather), arm))
.h4_arm <- function(coat, held) paste0(rs_p("M-22 44Q-2 38 10 50L42 54V67L6 70Q-20 66-22 44Z", coat), rs_p("M38 51L48 54L47 69L38 70Z", "#fffdf3"),
  rs_p("M47 55Q60 53 62 60Q61 68 48 67Z", "#e8b58c"), held)
.h4_candle <- function(x, y, s = 1) rs_at(x, y, sx = s, rs_dots(0, -44, 30, "#ffce88", .16), rs_dots(0, -44, 17, "#ffce88", .26),
  rs_p("M-3-34H3V-6H-3Z", "#fffdf3"), rs_p("M0-52Q7-42 0-35Q-7-42 0-52Z", "#ffce88"), rs_p("M-12-7H12L8 0H-8ZM-4 0H4V8H-4ZM-14 8H14L10 13H-10Z", "#cfa77e"))
# Okno z widokiem na Paryż o zmierzchu.
.h4_window <- function(x, y, w = 150, h = 158) rs_at(x, y, rs_box(-8, -8, w + 16, h + 16, "#8a5a3b"), rs_box(0, 0, w, h, "#f6c79a"), rs_box(0, h * .45, w, h * .55, "#ffdfb0"),
  rs_dots(w * .72, h * .56, 17, "#fff3d6"),
  rs_p(sprintf("M0 %g h14v-14l9-10 9 10v14h12v-40h9v-8h6v8h9v40h8l11-22 11 22h10v-28h16v12h9v16h30V%gH0Z", h - 34, h), "#537595"),
  rs_p(sprintf("M0 %gQ40 %g 80 %gT%g %gV%gH0Z", h - 20, h - 28, h - 19, w, h - 24, h), "#365475"),
  rs_box(w / 2 - 3, 0, 6, h, "#a8714b"), rs_box(0, h * .42, w, 5, "#a8714b"))
.h4_room <- paste0(rs_box(0, 0, 800, 318, "#214d5f"), rs_box(0, 0, 800, 14, "#8a5a3b"), rs_box(0, 14, 800, 4, "#cfa77e"),
  rs_box(c(250, 402, 554), 44, 128, 168, "#285a6d", 3), rs_box(c(260, 412, 564), 54, 108, 148, "#214d5f", 2))
.h4_coins <- function(x, y, n, s = 1) rs_at(x, y, sx = s, paste(vapply(seq_len(n), function(k) paste0(
  rs_oval(0, 3 - 5 * k, 13, 5, "#bd7339"), rs_oval(0, 1 - 5 * k, 13, 5, "#ffce88")), ""), collapse = ""))
.h4_cup <- paste0(rs_p("M-15-34H15L11 0Q0 5-11 0Z", "#8a4a32"), rs_p("M4-34H15L11 0Q8 3 3 3Z", "#6b3526"), rs_oval(0, -34, 15, 4.6, "#4d2620"), rs_l("M-13-22H13", "#cfa77e", 2))

.h4_rolls <- c(3, 5, 6, 2, 1, 4, 4, 6, 2, 2, 5, 3, 6, 1, 3, 3, 1, 5, 4, 2, 6, 3, 5, 5, 2, 4, 1, 1, 3, 6, 4, 5, 2, 6, 5, 1,
  6, 6, 3, 4, 1, 2, 4, 4, 5, 6, 2, 3)

h4_story <- risk_story("Zakłady kawalera de Méré (1654)", list(
  list(name = "Zakład o jedną szóstkę",
    text = "We Francji XVII wieku popularny był zakład: w czterech rzutach kostką wypadnie co najmniej jedna szóstka. Kawaler de Méré, dworzanin i gracz, wiedział, że ten zakład się opłaca. W długiej serii gier wygrywał nieco częściej, niż przegrywał.",
    svg = rs_scene("h4-a", "Paryski salon przy świecach. Dwaj gracze w strojach z epoki siedzą przy stole, na suknie leżą cztery kostki, na jednej wypadła szóstka.",
      .h4_room, .h4_window(52, 40),
      rs_p("M18 14H92Q86 96 34 142Q44 190 24 232H0V14Z", "#ad4935"), rs_p("M18 14H40Q42 92 20 150Q28 194 14 232H0V14Z", "#8a3528"), rs_p("M182 14H252Q250 70 228 118Q234 180 246 232H214Q196 120 182 14Z", "#ad4935"), rs_p("M222 14H252Q250 70 228 118Q234 180 246 232H234Q214 120 222 14Z", "#8a3528"),
      rs_box(620, 52, 134, 96, "#cfa77e", 2), rs_box(628, 60, 118, 80, "#94b8a6"), rs_p("M628 118Q660 88 690 108T746 96V140H628Z", "#347789"), rs_dots(716, 80, 9, "#ffce88"),
      .h4_noble(300, 116, 1.62, "#ad4935", "#7d3029", "#3b2a2a", "#142842", "#fffdf3", .h4_arm("#c25a41", rs_at(62, 62, .h4_cup, sx = .62, rotate = 64))),
      .h4_noble(640, 126, 1.56, "#537595", "#365475", "#a8714b", "#3b2a2a", "#d7633c", .h4_arm("#6889a7", ""), flip = TRUE),
      rs_p("M150 246Q450 196 762 246L800 318H96Z", "#6b3a28"), rs_p("M172 250Q452 208 740 250L778 318H122Z", "#2f7a62"), rs_p("M172 250Q452 208 740 250L746 260Q452 220 166 260Z", "#3d9075"),
      .h4_candle(252, 238, 1.05), .h4_coins(654, 262, 5), .h4_coins(684, 268, 3), .h4_coins(630, 272, 2),
      .h4_die(392, 262, 2, 27, -9), .h4_die(438, 274, 4, 27, 12), .h4_die(484, 258, 6, 27, -5), .h4_die(530, 274, 1, 27, 16),
      rs_card(354, 28, 220, "Co najmniej jedna szóstka", "w czterech rzutach kostką", "plain"), tag = "Paryż, połowa XVII wieku")),
  list(name = "Zakład o dwie szóstki",
    text = "Drugi zakład dotyczył pary kostek: w 24 rzutach co najmniej raz wypadną dwie szóstki naraz. De Méré rozumował proporcją: wyników jest sześć razy więcej, więc wystarczy sześć razy więcej rzutów. Według niego oba zakłady powinny być równie dobre.",
    svg = rs_scene("h4-b", "Stół do gry widziany z góry. Dwadzieścia cztery pary kostek leżą w trzech rzędach, w jednej parze są dwie szóstki.",
      rs_box(0, 0, 800, 318, "#6b3a28"), rs_l("M0 6H800M0 312H800", "#8a5a3b", 12), rs_box(22, 20, 756, 278, "#246350", 16), rs_box(28, 26, 744, 266, "#2f7a62", 12),
      rs_p("M28 200Q240 120 480 170T772 110V292H28Z", "#2a6f59"), rs_l("M44 42H756V276H44Z", "#cfa77e", 1.6, opacity = .55),
      rs_dots(262, 186, 46, "#ffce88", .2), rs_box(224, 164, 76, 44, "#ffce88", 9),
      paste(vapply(0:23, function(i) {
        x <- 86 + (i %% 8) * 88; y <- 74 + (i %/% 8) * 56; tilt <- c(-7, 5, 0, 9, -4, 7, -9, 3)[(i * 3) %% 8 + 1]
        if (i == 18) tilt <- 0
        paste0(.h4_die(x - 17, y, .h4_rolls[2 * i + 1], 28, tilt), .h4_die(x + 17, y, .h4_rolls[2 * i + 2], 28, -tilt))
      }, ""), collapse = ""),
      rs_at(676, 256, .h4_cup, sx = 1, rotate = -78), .h4_coins(306, 276, 4, .95), .h4_coins(334, 280, 2, .95),
      rs_card(372, 220, 236, "Co najmniej raz dwie szóstki", "w 24 rzutach parą kostek", "plain"), tag = "Dwie kostki, 36 wyników")),
  list(name = "List do Fermata",
    text = "Rachunek nie chciał się zgodzić z proporcją i de Méré opowiedział o tym Blaise’owi Pascalowi. 29 lipca 1654 roku Pascal opisał sprawę w liście do Pierre’a de Fermata. Ich korespondencję uważa się za początek rachunku prawdopodobieństwa.",
    svg = rs_scene("h4-c", "Pascal pisze list gęsim piórem przy biurku pod oknem. Na biurku stoi jego maszyna do liczenia, obok zbliżenie listu do Fermata.",
      rs_box(0, 0, 800, 318, "#94b8a6"), rs_box(0, 0, 800, 12, "#8a5a3b"), rs_p("M0 212H800V318H0Z", "#7da08f"),
      .h4_window(36, 36, 156, 150), rs_p("M36 36H192L330 318H110Z", "#fff3d6", opacity = .2),
      rs_box(590, 24, 190, 220, "#6b3a28"), rs_box(598, 32, 174, 58, "#4d2a20"), rs_box(598, 98, 174, 58, "#4d2a20"), rs_box(598, 164, 174, 72, "#4d2a20"),
      local({ w <- c(12, 9, 14, 10, 12, 8, 13, 11, 10, 14, 9, 12); x <- 602 + cumsum(c(0, w[-12] + 1.5)); h <- c(46, 40, 50, 44, 38, 48, 42, 50, 45, 39, 47, 43)
        paste(vapply(0:2, function(r) rs_box(x, c(90, 156, 236)[r + 1] - h, w, h, rep(c("#ad4935", "#365475", "#cfa77e", "#347789", "#8a5a3b"), 3)[(1:12) + r]), ""), collapse = "") }),
      rs_man(268, 122, 1.72, "#365475", "#223c58", hair = "#5b3626", extra = paste0(
        rs_p("M-12-8Q-24-2-22 12Q-26 22-18 29Q-9 32-5 25Q-9 16-6-2Z", "#5b3626"), rs_p("M-13 25L9 22L15 33L4 39L-14 37Z", "#fffdf3"),
        rs_p("M-22 46Q-4 38 10 52L40 62L36 74H-6Q-22 66-22 46Z", "#466a8e"), rs_p("M36 60L46 64L42 76L34 74Z", "#fffdf3"))),
      rs_p("M120 244H800V262H120Z", "#a8714b"), rs_p("M120 258H800V318H120Z", "#8a5a3b"), rs_box(150, 270, 140, 34, "#7a4c31", 3), rs_box(470, 270, 140, 34, "#7a4c31", 3), rs_dots(c(220, 540), 287, 4, "#ffce88"),
      rs_p("M322 232L432 226L446 244H318Z", "#f8e6bf"), rs_l("M340 236L420 231M344 240L402 237", "#a08d6c", 1.4),
      rs_p("M341 226Q350 222 356 228Q356 238 345 240L336 236Z", "#e8b58c"), rs_p("M352 230Q364 186 400 156Q400 194 358 228Z", "#f7fcfc"), rs_l("M349 236Q366 194 396 162", "#8fb6c7", 1.6),
      rs_p("M452 244V222H470V244Z", "#142842"), rs_p("M448 216H474V223H448Z", "#365475"),
      rs_at(536, 244, rs_box(-52, -34, 104, 34, "#d6a14f", 4), rs_box(-52, -10, 104, 10, "#b57d38", 3), rs_dots(seq(-38, 38, 19), -17, 7, "#fffdf3"), rs_dots(seq(-38, 38, 19), -17, 2.4, "#6b3a28"), rs_box(seq(-42, 34, 19), -31, 8, 5, "#142842")),
      rs_lens("h4-cl", 484, 96, 70, "M430 228L446 196L452 164", rs_box(-70, -70, 140, 140, "#cfa77e"), rs_at(0, 0, rotate = -5, rs_box(-46, -54, 92, 118, "#fffdf3"),
        rs_text(-38, -34, "Paryż,", 12, "#142842", 700, "start"), rs_text(-38, -20, "29 lipca 1654", 12, "#142842", 700, "start"), rs_l("M-38-8H36M-38 2H40M-38 12H30", "#a08d6c", 2), .h4_die(-14, 34, 6, 20, -8), .h4_die(12, 36, 6, 20, 9))),
      tag = "Paryż, 29 lipca 1654")),
  list(name = "Dwa zakłady policzone",
    text = "W pierwszym zakładzie szansa wygranej wynosi 0.518, w drugim 0.491. Różnica jest mała, ale rozstrzyga, kto w długiej serii zarabia. O wyniku nie decyduje proporcja, tylko liczba powtórzeń i szansa w pojedynczym rzucie, brane razem.",
    svg = local({
      x0 <- 300; w <- function(p) 440 * p / .7
      row <- function(y, p, l1, l2, ok) paste0(rs_text(172, y + 24, l1, 16, weight = 700, anchor = "start"), rs_text(172, y + 45, l2, 13, "var(--upwr-ink-subtle)", 400, "start"),
        rs_box(x0, y + 6, w(p), 44, if (ok) "#7fb59a" else "#d98d88", 3), rs_text(x0 + 16, y + 35, sprintf("%.3f", p), 20, "#142842", 700, "start"), rs_badge(x0 + w(p) + 28, y + 28, ok, 13))
      rs_diagram("Dwa paski: szansa 0.518 leży powyżej granicy 0.5, szansa 0.491 poniżej.",
        row(70, h4_p_one, "Jedna szóstka", "4 rzuty kostką", TRUE), row(176, h4_p_two, "Dwie szóstki", "24 rzuty parą", FALSE),
        .h4_die(116, 98, 6, 46, face = "#f8e6bf"), .h4_die(80, 204, 6, 42, -6, "#f8e6bf"), .h4_die(128, 204, 6, 42, 6, "#f8e6bf"),
        rs_l(sprintf("M%g 44V258", x0 + w(.5)), "#33424f", 1.8, `stroke-dasharray` = "6 5"), rs_text(x0 + w(.5), 34, "0.5: zakład wyrównany", 14),
        rs_text(x0, 288, "szansa wygranej w jednej grze", 14, "var(--upwr-ink-subtle)", 400, "start"))
    }))
))
