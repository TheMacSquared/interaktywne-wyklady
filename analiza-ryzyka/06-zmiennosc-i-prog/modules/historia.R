# Historia na otwarcie wykładu 06: powódź w Holandii w 1953 roku (rozdział 01).
# Narzędzia: R/risk_story.R.
#
# Źródła faktów: D. van Dantzig, „Economic Decision Problems for Flood Prevention”
# i wykład na kongresie matematyków w 1954 roku (CWI); „Pieter Jacobus
# Wemelsfelder” (Wikipedia): 3.28 m i 3.85 m nad NAP w Hoek van Holland, norma
# 10⁻⁴ na rok dla środkowej Holandii. Rysunek przekroju nie zachowuje skali.

# Przekrój: morze po lewej, wał, niżej położony teren z domami po prawej.
.h6_y <- function(m) 232 - 36 * m             # wysokość w metrach nad NAP → piksele
.h6_house <- function(x, y, s = 1) rs_group(x, y, scale = s,
  rs_rect(-26, -34, 52, 34, rs_cream), rs_path("M-33-34L0-62L33-34Z", "#b5583f"),
  rs_rect(-17, -24, 13, 12, "#9cc7d6", sw = 1.5), rs_rect(5, -24, 12, 24, "#6d4a34", sw = 1.5))
.h6_scene <- function(water, dike, flooded = FALSE, marks = list()) {
  yw <- .h6_y(water); yd <- .h6_y(dike)
  sky <- if (flooded) "#8fa3ad" else "#cfe4ea"
  wave <- sprintf("M0 %g%s%sV300H0Z", yw, paste(rep("q17-9 34 0t34 0", if (flooded) 5 else 6), collapse = ""), if (flooded) "H352" else "")
  paste0(rs_bg(sky),
    if (flooded) rs_path("M60 30l-14 34M170 20l-14 34M290 44l-14 34M420 18l-14 34M540 40l-14 34M660 22l-14 34M750 50l-14 34", stroke = "#6f8590"),
    if (flooded) "" else rs_circle(700, 56, 24, "#ffdd90", "none", 0),
    rs_flat("M400 252H800V300H400Z", "#7ba268"),
    .h6_house(600, 252), .h6_house(690, 252, 1.15), .h6_house(530, 252, .85),
    if (flooded) paste0(rs_flat("M430 230q22-8 44 0t44 0t44 0t44 0t44 0t44 0t44 0t44 0t44 0V300H400Z", "#3f7d96", .88)) else "",
    rs_flat(wave, "#3f7d96"),
    rs_path(sprintf("M250 300L%g %gH%gL470 300Z", 350, yd, 392), "#a58a5c"),
    rs_path(sprintf("M%g %gH%g", 350, yd, 392), stroke = "#5f8a4e", `stroke-width` = 6),
    if (flooded) rs_path(sprintf("M300 %gQ360 %g 402 %gQ436 %g 446 236", yw + 2, yw - 9, yw + 18, yw + 50),
      stroke = "#cfe8ef", `stroke-width` = 9) else "",
    paste(vapply(marks, function(k) paste0(
      rs_line(14, .h6_y(k$m), k$to, .h6_y(k$m), dash = "6 5"),
      rs_text(20, .h6_y(k$m) - 8, k$text, 14, anchor = "start")), ""), collapse = ""))
}

h6_story <- risk_story("Powódź w Holandii w 1953 roku i wysokość wałów", list(
  list(name = "Wał z zapasem",
    text = "Duża część Holandii leży poniżej poziomu morza i chronią ją wały. Budowano je według najwyższej wody, jaką dotąd zapisano. W Hoek van Holland było to 3.28 m powyżej poziomu odniesienia.",
    svg = risk_story_svg("Przekrój: morze, wał wyższy od kreski dawnego rekordu i domy na niższym terenie.",
      .h6_scene(1.2, 3.9, marks = list(list(m = 3.28, to = 372, text = "dotychczasowy rekord: 3.28 m"))),
      rs_label("Wysokość wału ustalona według rekordu"))),
  list(name = "1 lutego 1953",
    text = "W nocy na 1 lutego sztorm spiętrzył wodę do 3.85 m. Wały pękły w kilkudziesięciu miejscach i zginęło ponad 1800 osób. Rekord okazał się tylko najwyższą wartością z krótkiej serii obserwacji, a nie granicą możliwości morza.",
    svg = risk_story_svg("Woda przelewa się przez wał i zalewa domy.",
      .h6_scene(3.85, 3.5, flooded = TRUE, marks = list(list(m = 3.85, to = 330, text = "3.85 m"))),
      rs_label("Woda 57 cm powyżej rekordu"))),
  list(name = "Rejestr poziomów wody",
    text = "Inżynier Pieter Wemelsfelder już w 1939 roku spojrzał na zapisy inaczej. Nie szukał jednego rekordu, tylko policzył, jak często woda przekracza kolejne poziomy. Im wyższy poziom, tym rzadsze przekroczenia, ale nie widać wysokości, od której stają się niemożliwe.",
    svg = {
      n <- c(26, 17, 11, 7, 4, 2, 1)
      risk_story_svg("Schemat: im wyższy poziom wody, tym mniej przekroczeń.",
        rs_bg("#e6eff0"), rs_line(210, 26, 210, 246), rs_path("M203 36L210 24L217 36", rs_ink),
        rs_text(196, 40, "wyższy", 14, anchor = "end"), rs_text(196, 58, "poziom", 14, anchor = "end"),
        rs_text(196, 240, "niższy", 14, anchor = "end"),
        paste(vapply(seq_along(n), function(i) rs_circle(212 + 17 * seq_len(n[i]), 236 - (i - 1) * 31, 6.5,
          if (i > 5) rs_red else "#3f7d96", "none", 0), ""), collapse = ""),
        rs_text(420, 66, "Każda kropka to jedno przekroczenie", 15, "#50616f", 400, "start"),
        rs_text(420, 88, "danego poziomu (schemat)", 15, "#50616f", 400, "start"),
        rs_label("Im wyżej, tym rzadziej", y = 266))
    }),
  list(name = "Nowa norma",
    text = "Po powodzi komisja, w której pracowali też matematycy, zmieniła pytanie. Zamiast „jak wysoka woda już była?” zapytała „jak często woda może przekroczyć wał?”. Dla środkowej Holandii przyjęto poziom przekraczany średnio raz na 10 000 lat.",
    svg = risk_story_svg("Podwyższony wał. Kreska normy leży powyżej poziomu z 1953 roku.",
      .h6_scene(1.2, 5.3, marks = list(list(m = 3.85, to = 336, text = "powódź 1953: 3.85 m"),
        list(m = 5, to = 352, text = "norma: 1 raz na 10 000 lat"))),
      rs_label("Wysokość ustalona według prawdopodobieństwa")))
))
