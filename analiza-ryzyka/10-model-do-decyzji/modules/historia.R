# Historia na otwarcie wykładu 10: decyzja o starcie Challengera (rozdział 00).
# Narzędzia: R/risk_story.R.
#
# Źródła faktów: Report of the Presidential Commission on the Space Shuttle
# Challenger Accident (1986), rozdz. V i VI (zalecenie 53°F, zmiana stanowiska,
# porównanie tylko lotów z uszkodzeniami). Dane 23 lotów: UCI „Challenger USA
# Space Shuttle O-Ring” (D. Draper; Dalal, Fowlkes, Hoadley, 1989), temperatura
# w °F i to, czy któryś pierścień był uszkodzony.

h10_temp_f <- c(66, 70, 69, 68, 67, 72, 73, 70, 57, 63, 70, 78, 67, 53, 67, 75, 70, 81, 76, 79, 75, 76, 58)
h10_damage <- c(0, 1, 0, 0, 0, 0, 0, 0, 1, 1, 1, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1, 0, 1) == 1
stopifnot(length(h10_temp_f) == 23L, all(h10_damage[h10_temp_f < 65]), sum(h10_damage[h10_temp_f > 65]) == 3L)

# Prom na rakietach: zbiornik, dwie rakiety boczne, orbiter. (0, 0) u podstawy.
.h10_shuttle <- function(x, y, scale = 1) rs_group(x, y, scale = scale,
  rs_path("M-20-10V-160Q0-206 20-160V-10Z", "#c9763f"),
  rs_path("M-40 0V-150L-31-168L-22-150V0ZM40 0V-150L31-168L22-150V0Z", "#e8eeee"),
  rs_path("M-44 6L-40-8H-22L-18 6ZM44 6L40-8H22L18 6Z", "#5d6f7c"),
  rs_path("M-15-14V-104Q0-150 15-104V-14Z", rs_cream), rs_path("M-15-64L-38-20V-10H-15ZM15-64L38-20V-10H15Z", "#d7e0e1"),
  rs_path("M-9-108Q0-124 9-108Z", "#24394b"), rs_path("M0-66V-16", stroke = "#24394b", `stroke-width` = 4))
.h10_tower <- paste0(rs_path("M520 236V40H566V236M520 80L566 40M520 120L566 80M520 160L566 120M520 200L566 160M520 236L566 200M520 80H566M520 120H566M520 160H566M520 200H566", stroke = "#8b99a1", `stroke-width` = 4),
  rs_path("M520 96H446", stroke = "#8b99a1", `stroke-width` = 6))
.h10_icicles <- paste(vapply(seq(452, 560, 12), function(x)
  rs_path(sprintf("M%g %gl4 %g l4-%gZ", x, if (x < 516) 99 else 122, 14 + (x %% 5) * 3, 14 + (x %% 5) * 3), "#d9f0f6", `stroke-width` = 1.2), ""), collapse = "")
.h10_person <- function(x, y, coat, skin = "#edb178") rs_group(x, y,
  rs_path("M-24 44Q-24 8 0 8T24 44Z", coat), rs_circle(0, -8, 15, skin),
  rs_path("M-15-8Q-16-26 0-25T15-8Q6-16-15-8Z", "#293d4d"))

h10_story <- risk_story("Decyzja o starcie promu Challenger (1986)", list(
  list(name = "Mroźna noc",
    text = "27 stycznia 1986 roku prom Challenger czekał na start zaplanowany na następny ranek. Prognoza zapowiadała mróz, a na wieży tworzyły się sople. Gumowe pierścienie uszczelniające rakiety boczne nigdy nie były używane w takim zimnie.",
    svg = risk_story_svg("Prom na wyrzutni nocą, na wieży wiszą sople.",
      rs_bg("#1b3049"), rs_stars(30, 190), rs_flat("M0 236H800V300H0Z", "#3d5a70"), .h10_tower, .h10_icicles,
      .h10_shuttle(400, 230), rs_label("Prognoza na ranek: kilka stopni mrozu"))),
  list(name = "Narada telefoniczna",
    text = "Wieczorem inżynierowie producenta rakiet rozmawiali z NASA. Najzimniejszy dotychczasowy start odbył się przy około 12°C i właśnie wtedy uszkodzenia pierścieni były największe. Zalecili, żeby nie startować w niższej temperaturze.",
    svg = risk_story_svg("Dwa zespoły przy stołach połączone telefonem. Inżynierowie zalecają nie startować.",
      rs_bg("#dcebe6"), rs_line(400, 30, 400, 236, "#b7cfc9", 4),
      rs_text(200, 238, "Inżynierowie", 15), rs_text(600, 238, "NASA", 15),
      .h10_person(110, 150, "#397581"), .h10_person(196, 150, "#ce7750", "#c88459"), .h10_person(560, 150, "#506c91"), .h10_person(650, 150, "#6b7f5a", "#ae694b"),
      rs_rect(50, 186, 300, 18, "#a7683d", rx = 3), rs_rect(450, 186, 300, 18, "#a7683d", rx = 3),
      rs_path("M300 184Q340 120 400 128T500 184", stroke = "#24394b", `stroke-width` = 3),
      rs_rect(274, 170, 46, 16, "#24394b", rx = 4), rs_rect(480, 170, 46, 16, "#24394b", rx = 4),
      rs_path("M62 34H338Q348 34 348 44V88Q348 98 338 98H214L198 118L188 98H62Q52 98 52 88V44Q52 34 62 34Z", rs_cream, `stroke-width` = 1.8),
      rs_text(200, 61, "Nie startować", 17, rs_red, 700), rs_text(200, 84, "poniżej 12°C", 17, rs_red, 700),
      rs_label("Wieczór, 27 stycznia 1986"))),
  list(name = "Zmiana zalecenia",
    text = "NASA zakwestionowała te argumenty, a dyrekcja producenta po naradzie we własnym gronie zmieniła zalecenie. Rano prom wystartował. Uszczelnienie zawiodło i po 73 sekundach zginęło siedmioro astronautów.",
    svg = risk_story_svg("Prom wznosi się nad wyrzutnią, za nim słup dymu.",
      rs_bg("#8fbacb"), rs_flat("M0 236H800V300H0Z", "#5d7f6a"),
      rs_flat("M372 236Q350 200 384 176L392 160H408L416 176Q450 200 428 236Z", "#fff4dc"),
      rs_circle(c(330, 368, 410, 452, 484, 300, 516), c(228, 212, 220, 210, 230, 238, 240), c(26, 28, 30, 28, 24, 18, 18), "#f3f6f4", "none", 0),
      rs_path("M390 158L396 190L400 164L404 190L410 158Z", "#ffb747", `stroke-width` = 1.4),
      .h10_shuttle(400, 158, .78), rs_label("28 stycznia 1986, rano"))),
  list(name = "Wszystkie dane razem",
    text = "Podczas narady porównywano tylko loty z uszkodzeniami, a te zdarzały się i w chłodzie, i w cieple. Dopiero po dodaniu lotów bez uszkodzeń widać zależność: poniżej 18°C uszkodzenia wystąpiły w każdym locie, powyżej w 3 z 19.",
    svg = {
      tc <- (h10_temp_f - 32) / 1.8
      px <- function(t) 90 + (t - 10) * 34
      ord <- order(h10_temp_f); t2 <- tc[ord]; d2 <- h10_damage[ord]; k <- stats::ave(t2, t2, d2, FUN = seq_along)
      risk_story_svg("Dwadzieścia trzy loty na osi temperatury. Wszystkie cztery najzimniejsze miały uszkodzenia.",
        rs_bg("#e6eff0"), rs_rect(px(10), 24, px(18) - px(10), 192, "#f3dcd6", stroke = "none"),
        rs_line(80, 218, 710, 218), rs_line(px(seq(10, 28, 2)), 218, px(seq(10, 28, 2)), 224),
        rs_text(px(seq(10, 28, 2)), 241, seq(10, 28, 2), 14, weight = 400), rs_text(756, 241, "°C", 14, weight = 400),
        rs_text(px(10) + 8, 44, "Loty z uszkodzeniami", 14, anchor = "start"), rs_text(px(10) + 8, 194, "Loty bez uszkodzeń", 14, anchor = "start"),
        rs_circle(px(t2), ifelse(d2, 80, 190) - (k - 1) * 19, 8.5, ifelse(d2, "#d0766c", "#5aa08c"), sw = 1.5),
        rs_label("23 loty przed katastrofą", y = 262))
    })
))
