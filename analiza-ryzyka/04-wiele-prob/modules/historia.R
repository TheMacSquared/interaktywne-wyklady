# Historia na otwarcie wykładu 04: zakłady kawalera de Méré (rozdział 00).
# Narzędzia: R/risk_story.R.
#
# Źródło faktów: list Pascala do Fermata z 29 lipca 1654 roku (szanse zakładu
# o szóstkę w czterech rzutach jak 671 do 625, zakład w 24 rzutach niekorzystny).

h4_p_one <- 1 - (5 / 6)^4       # 0.518
h4_p_two <- 1 - (35 / 36)^24    # 0.491
stopifnot(round(1296 * h4_p_one) == 671)

.h4_table <- paste0(rs_bg("#6d2f2c"), rs_flat("M0 70H800V300H0Z", "#2f6b57"), rs_rect(0, 58, 800, 14, "#a7683d", stroke = "none"))
.h4_pips <- list(c(0, 0), c(-1, -1, 1, 1), c(-1, -1, 0, 0, 1, 1), c(-1, -1, -1, 1, 1, 1, 1, -1),
  c(-1, -1, -1, 1, 0, 0, 1, 1, 1, -1), c(-1, -1, -1, 0, -1, 1, 1, -1, 1, 0, 1, 1))
.h4_die <- function(x, y, value, size = 60, fill = rs_cream, rotate = 0) {
  p <- matrix(.h4_pips[[value]], ncol = 2, byrow = TRUE) * size * .27
  rs_group(x, y, rotate = rotate, rs_rect(-size / 2, -size / 2, size, size, fill, rx = size * .17, sw = if (size > 30) 2.2 else 1.3),
    rs_circle(p[, 1], p[, 2], size * .085, if (value == 6) rs_red else rs_ink, "none", 0))
}
.h4_rolls <- c(3, 5, 6, 2, 1, 4, 4, 6, 2, 2, 5, 3, 6, 1, 3, 3, 1, 5, 4, 2, 6, 3, 5, 5, 2, 4, 1, 1, 3, 6, 4, 5, 2, 6, 5, 1,
  6, 6, 3, 4, 1, 2, 4, 4, 5, 6, 2, 3)

h4_story <- risk_story("Zakłady kawalera de Méré (1654)", list(
  list(name = "Zakład o jedną szóstkę",
    text = "We Francji XVII wieku popularny był zakład: w czterech rzutach kostką wypadnie co najmniej jedna szóstka. Kawaler de Méré, dworzanin i gracz, wiedział, że ten zakład się opłaca. W długiej serii gier wygrywał nieco częściej, niż przegrywał.",
    svg = risk_story_svg("Cztery kostki na stole do gry, na trzeciej wypadła szóstka.",
      .h4_table, .h4_die(190, 160, 2, 88, rotate = -8), .h4_die(330, 168, 4, 88, rotate = 6),
      .h4_die(470, 160, 6, 88, rotate = -5), .h4_die(610, 166, 1, 88, rotate = 9),
      rs_label("4 rzuty jedną kostką"))),
  list(name = "Zakład o dwie szóstki",
    text = "Drugi zakład dotyczył pary kostek: w 24 rzutach co najmniej raz wypadną dwie szóstki naraz. De Méré rozumował proporcją: wyników jest sześć razy więcej, więc wystarczy sześć razy więcej rzutów. Według niego oba zakłady powinny być równie dobre.",
    svg = risk_story_svg("Dwadzieścia cztery rzuty parą kostek ułożone w trzech rzędach. W jednym wypadły dwie szóstki.",
      .h4_table,
      rs_rect(230, 196, 78, 44, "#f3c969", rx = 8),
      paste(vapply(0:23, function(i) {
        x <- 93 + (i %% 8) * 88 ; y <- 104 + (i %/% 8) * 57
        paste0(.h4_die(x - 16, y, .h4_rolls[2 * i + 1], 29), .h4_die(x + 16, y, .h4_rolls[2 * i + 2], 29))
      }, ""), collapse = ""),
      rs_label("24 rzuty parą kostek"))),
  list(name = "List do Fermata",
    text = "Rachunek nie chciał się zgodzić z proporcją i de Méré opowiedział o tym Blaise’owi Pascalowi. 29 lipca 1654 roku Pascal opisał sprawę w liście do Pierre’a de Fermata. Ich korespondencję uważa się za początek rachunku prawdopodobieństwa.",
    svg = risk_story_svg("List na biurku, obok kałamarz z piórem i dwie kostki.",
      rs_bg("#8a5a3b"), rs_path("M0 60H800M0 150H800M0 236H800", stroke = "#734830"),
      rs_group(390, 132, rotate = -3, rs_path("M-190-108H190V116H-190Z", "#f7edd2"),
        rs_text(-164, -74, "Paryż, 29 lipca 1654", 18, weight = 700, anchor = "start"),
        rs_path("M-164-46H150M-164-22H164M-164 2H138M-164 26H160M-164 50H60", stroke = "#a08d6c", `stroke-width` = 3),
        rs_text(160, 88, "Pascal", 22, weight = 700, anchor = "end")),
      rs_group(676, 176, rs_path("M-30 40Q-38-6-14-12H14Q38-6 30 40Z", "#24394b"), rs_rect(-16, -24, 32, 13, "#3d5a70", rx = 3),
        rs_path("M0-24Q18-90 60-128Q66-76 6-24Z", rs_cream), rs_path("M2-24Q26-76 56-120")),
      .h4_die(110, 214, 6, 44, rotate = 12), .h4_die(164, 226, 6, 44, rotate = -10),
      rs_label("Pascal pisze do Fermata"))),
  list(name = "Dwa zakłady policzone",
    text = "W pierwszym zakładzie szansa wygranej wynosi 0.518, w drugim 0.491. Różnica jest mała, ale rozstrzyga, kto w długiej serii zarabia. O wyniku nie decyduje proporcja, tylko liczba powtórzeń i szansa w pojedynczym rzucie, brane razem.",
    svg = {
      x0 <- 300; w <- function(p) 420 * p / .7
      row <- function(y, p, l1, l2, col) paste0(
        rs_text(276, y + 14, l1, 16, weight = 700, anchor = "end"), rs_text(276, y + 35, l2, 14, "#50616f", 400, "end"),
        rs_rect(x0, y, w(p), 46, col), rs_text(x0 + w(p) + 40, y + 31, sprintf("%.3f", p), 21, weight = 700))
      risk_story_svg("Dwa paski: szansa 0.518 leży powyżej granicy 0.5, szansa 0.491 poniżej.",
        rs_bg("#e6eff0"), row(62, h4_p_one, "Jedna szóstka", "4 rzuty kostką", "#5aa08c"),
        row(150, h4_p_two, "Dwie szóstki naraz", "24 rzuty parą kostek", "#d0766c"),
        rs_line(x0 + w(.5), 40, x0 + w(.5), 214, dash = "6 5"), rs_text(x0 + w(.5), 30, "0.5", 15),
        rs_label("Szansa wygranej w jednej grze"))
    })
))
