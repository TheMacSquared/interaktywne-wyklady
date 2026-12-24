# Historia na otwarcie wykładu 06: powódź w Holandii w 1953 roku (rozdział 01).
# Narzędzia: R/risk_story.R.
#
# Źródła faktów: D. van Dantzig, „Economic Decision Problems for Flood Prevention”
# i wykład na kongresie matematyków w 1954 roku (CWI); „Pieter Jacobus
# Wemelsfelder” (Wikipedia): 3.28 m i 3.85 m nad NAP w Hoek van Holland, norma
# 10⁻⁴ na rok dla środkowej Holandii. Rysunek przekroju nie zachowuje skali.

.h6_y <- function(m) 215 - 26 * m             # wysokość w metrach nad NAP → piksele

.h6_house <- function(x, y, s = 1, roof = "#c4633f", wall = "#fffdf3") rs_at(x, y, sx = s,
  rs_box(-28, -36, 56, 36, wall), rs_box(10, -36, 18, 36, "#142842", opacity = .1), rs_p("M-34-34L-22-66H22L34-34Z", roof), rs_p("M8-66H22L34-34H16Z", "#8a3528"), rs_box(10, -78, 9, 16, "#8a3528"),
  rs_box(c(-21, 13), -25, 9, 12, "#365475"), rs_box(-6, -24, 12, 24, "#347789"), rs_box(-24, -11, 15, 3, "#4e8a7c"))
.h6_mill <- function(x, y, s = 1, rot = 20) rs_at(x, y, sx = s,
  rs_p("M-26 0L-15-86H15L26 0Z", "#a8714b"), rs_p("M4-86H15L26 0H8Z", "#7f5236"), rs_box(-34, -30, 68, 5, "#6b3a28"), rs_l("M-30-25L-22-12M30-25L22-12", "#6b3a28", 3),
  rs_p("M-18-84Q-14-108 0-108Q14-108 18-84Z", "#365475"), rs_p("M4-107Q14-106 18-84H8Z", "#223c58"), rs_box(-5, -68, 10, 13, "#ffce88"), rs_p("M-7 0V-18H7V0Z", "#5b3626"),
  rs_at(0, -92, rotate = rot, paste(vapply(c(0, 90, 180, 270), function(a) rs_at(0, 0, rotate = a, rs_box(2, -66, 14, 52, "#f8e6bf"), rs_l("M2-66V0M2-54H16M2-42H16M2-30H16M9-66V-14", "#8a5a3b", 1.8)), ""), collapse = "")), rs_dots(0, -92, 4, "#142842"))
.h6_cow <- function(x, y, s = 1) rs_at(x, y, sx = s, rs_p("M-16-16H12L20-22L25-17L20-11L15-10V0H11V-7H-10V0H-14V-9Z", "#fffdf3"), rs_p("M-10-16H0L-2-9H-10ZM14-19L20-22L22-16Z", "#142842"))
# Łata wodowskazowa w morzu.
.h6_gauge <- function(x, top, bottom = 262) paste0(rs_box(x - 8, top, 16, bottom - top, "#fffdf3"), rs_box(x + 3, top, 5, bottom - top, "#d8e2e2"),
  local({ m <- seq(ceiling((215 - bottom) / 26), floor((215 - top) / 26) - 1); rs_box(x - 8, .h6_y(m + 1), 16, 13, "#ad4935") }), rs_box(x - 11, top - 5, 22, 6, "#142842", 2))
.h6_mark <- function(m, x2, label, x = 24, col = "#142842") paste0(rs_l(sprintf("M%g %gH%g", x, .h6_y(m), x2), col, 2, `stroke-dasharray` = "7 5"), rs_text(x + 4, .h6_y(m) - 7, label, 14, col, 700, "start"))
.h6_dike <- function(top, breach = FALSE) paste0(
  rs_p(sprintf("M232 318V270L%g %gH%gL470 252V318Z", 336, top, 382), "#b98f66"), rs_p(sprintf("M%g %gH%gL470 252V318H420Z", 362, top, 382), "#99704a"),
  rs_p(sprintf("M%g 318L%g %gH%gL430 318Z", 290, 350, top + 26, 368), "#7f5a3c"),
  rs_l(sprintf("M262 236L%g %gH%gL456 236", 336, top, 382), if (breach) "#5d7f6a" else "#5f9474", 8, `stroke-linejoin` = "round"),
  rs_p("M232 318V270L262 236L274 250L252 318Z", "#6d7f8c"), rs_l("M240 276l22 10M236 296l20 8M256 250l12 6", "#537595", 2))
.h6_soil <- paste0(rs_p("M430 252H800V318H400Z", "#a8805a"), rs_p("M420 284Q600 276 800 286V318H410Z", "#8a6544"))
.h6_day <- paste0(rs_box(0, 0, 800, 318, "#d6edf0"), rs_dots(706, 62, 38, "#ffce88"), rs_cloud(160, 78, 1.05), rs_cloud(660, 92, .95), rs_cloud(494, 48, .7),
  rs_l("M66 40q10-3 17 5 5-10 19-11M206 34q8-2 14 5 6-9 17-9", "#37596e", 2.6),
  rs_p("M380 206Q520 188 640 196T800 190V252H380Z", "#b9d0bd"), rs_box(470, 180, 8, 18, "#7da08f"), rs_p("M466 182L474 158L482 182Z", "#537595"), rs_dots(c(500, 514, 744, 762, 780), c(192, 189, 188, 185, 189), 11, "#7da08f"),
  rs_p("M400 224Q560 204 800 214V256H400Z", "#94b8a6"),
  rs_p("M470 252L560 212H586L520 252ZM620 252L652 211H676L668 252Z", "#d7633c"), rs_p("M520 252L586 212H608L570 252ZM668 252L676 211H698L716 252Z", "#ffce88"), rs_p("M570 252L608 212H630L620 252ZM716 252L698 211H722L766 252Z", "#a8567a"),
  rs_box(420, 250, 380, 8, "#5f9474"))
.h6_sea_day <- paste0(rs_p("M0 199Q90 193 180 199T330 199V318H0Z", "#609aa9"), rs_p("M0 230Q100 222 200 230T330 230V318H0Z", "#347789"), rs_p("M0 270Q120 262 260 272V318H0Z", "#28637a"),
  rs_l("M20 212h54m90 6h44M60 246h70m40-8h50M20 258h30", "#bce2e6", 2.6, `stroke-linecap` = "round"))
.h6_ship <- rs_at(66, 196, rs_p("M-34-8H34L26 6H-26Z", "#ad4935"), rs_p("M-6-10V-54Q22-36 26-12ZM-10-10V-46Q-26-28-28-12Z", "#fffdf3"), rs_l("M-8-8V-58", "#6b3a28", 2.4))

h6_story <- risk_story("Powódź w Holandii w 1953 roku i wysokość wałów", list(
  list(name = "Wał z zapasem",
    text = "Duża część Holandii leży poniżej poziomu morza i chronią ją wały. Budowano je według najwyższej wody, jaką dotąd zapisano. W Hoek van Holland było to 3.28 m powyżej poziomu odniesienia.",
    svg = rs_scene("h6-a", "Przekrój przez wał. Po lewej morze z łatą wodowskazową, po prawej niżej położony teren z wiatrakiem, domami i polami tulipanów. Wał sięga ponad kreskę rekordu.",
      .h6_day, .h6_mill(560, 252, 1.12), .h6_house(660, 252, 1), .h6_house(738, 252, 1.12, "#ad4935", "#f8e6bf"), .h6_cow(494, 250, .8), .h6_cow(612, 251, .7),
      .h6_ship, .h6_sea_day, .h6_soil, .h6_dike(.h6_y(3.95)), .h6_gauge(252, .h6_y(4.6), 240),
      .h6_mark(3.28, 340, "dotychczasowy rekord: 3.28 m"), rs_grass(476, 306, .8), rs_grass(772, 312, 1.1), rs_card(402, 14, 222, "Wał powyżej rekordu", "poziom, którego nie przekroczono", "plain"),
      tag = "Holandia przed 1953 rokiem")),
  list(name = "1 lutego 1953",
    text = "W nocy na 1 lutego sztorm spiętrzył wodę do 3.85 m. Wały pękły w kilkudziesięciu miejscach i zginęło ponad 1800 osób. Rekord okazał się tylko najwyższą wartością z krótkiej serii obserwacji, a nie granicą możliwości morza.",
    svg = rs_scene("h6-b", "Nocny sztorm. Fale przelewają się przez wał, domy stoją w wodzie po dachy, ludzie ratują się łodzią.",
      rs_box(0, 0, 800, 318, "#20344f"), rs_p("M0 0H800V52Q700 78 600 56T390 64T180 54T0 70Z", "#2f4a68"), rs_p("M0 0H800V22Q660 48 520 26T250 34T0 26Z", "#142842"),
      rs_p("M0 130Q260 112 800 126V318H0Z", "#2c4a63"),
      rs_l(paste(sprintf("M%g %gl-13 32", (0:46 * 97) %% 790 + 14, (0:46 * 53) %% 190 + 8), collapse = ""), "#8ea6b8", 1.4, opacity = .55),
      .h6_mill(560, 252, 1.12, 42), .h6_house(660, 256, 1, "#8a3528", "#c9d3d6"), .h6_house(742, 256, 1.12, "#7d3029", "#bfae93"),
      rs_at(742, 180, sx = .46, rs_man(0, -76, 1, "#d7633c", "#ad4935", extra = rs_l("M-14 34L-38 2M16 36L40 4", "#d7633c", 9, `stroke-linecap` = "round"))),
      rs_p("M400 212Q440 204 480 212T560 212T640 212T720 212T800 210V318H400Z", "#347789"), rs_l("M470 224h50m70-4h44m60 8h70M520 246h60m90-2h60", "#7fb2c2", 2.6, `stroke-linecap` = "round"),
      rs_p(sprintf("M0 %g Q26 %g 52 %gT104 %gT156 %gT208 %gT260 %gT312 %gL352 %gV318H0Z", .h6_y(3.85), 96, 112, 114, 111, 115, 112, 114, 116), "#3f7f95"),
      rs_p("M0 150Q50 128 100 148T200 148T300 150L330 170V318H0Z", "#2b657c"), rs_p("M0 210Q80 192 160 210T320 212V318H0Z", "#1f5067"),
      rs_l("M8 112Q26 96 46 108M112 111Q132 96 150 108M216 111Q236 96 254 108M40 146Q62 132 86 144M146 146Q166 132 188 144", "#d6edf0", 4, `stroke-linecap` = "round"),
      .h6_dike(.h6_y(3.45), TRUE),
      rs_p("M290 112Q340 96 384 112Q424 132 446 214L486 214Q470 120 404 98Q340 80 290 104Z", "#7fb2c2"), rs_p("M306 108Q350 94 392 110Q440 134 462 214L480 214Q464 128 402 102Q350 86 306 104Z", "#d6edf0"),
      rs_dots(c(436, 456, 478, 498, 512, 446, 470, 490), c(210, 216, 210, 216, 210, 198, 200, 204), c(10, 13, 12, 9, 6, 7, 8, 5), "#eaf5f6"),
      .h6_gauge(252, .h6_y(4.6), 180), .h6_mark(3.28, 252, "dawny rekord", col = "#fffdf3"),
      rs_p("M420 254Q470 244 520 254T620 254T720 254T800 252V318H420Z", "#28637a"),
      rs_at(604, 280, sx = 1.05, rs_l("M-40-10L-70 14M36-8L62 14", "#cfa77e", 3, `stroke-linecap` = "round"), rs_at(-26, -40, rs_man(0, 0, .62, "#ffce88", "#d99a4e")), rs_at(6, -36, rs_man(0, 0, .56, "#8a5a7a", "#65405a", hair = "#a8714b")), rs_at(34, -38, rs_man(0, 0, .58, "#4e8a7c", "#356a60", flip = TRUE)), rs_p("M-66-12Q0 2 68-14L52 14Q0 20-48 14Z", "#a8714b"), rs_p("M-60 0Q0 10 60-2L52 14Q0 20-48 14Z", "#7f5236")),
      rs_card(560, 26, 210, "Woda sięga 3.85 m", "57 cm powyżej rekordu"), tag = "Noc na 1 lutego 1953", tag_fill = rs_col$navy)),
  list(name = "Rejestr poziomów wody",
    text = "Inżynier Pieter Wemelsfelder już w 1939 roku spojrzał na zapisy inaczej. Nie szukał jednego rekordu, tylko policzył, jak często woda przekracza kolejne poziomy. Im wyższy poziom, tym rzadsze przekroczenia, ale nie widać wysokości, od której stają się niemożliwe.",
    svg = local({
      n <- c(24, 16, 10, 6, 3, 2, 1); y <- 246 - 0:6 * 33
      rs_diagram("Schemat: na łacie wodowskazowej im wyższy poziom, tym mniej przekroczeń.",
        rs_box(96, 24, 26, 240, "#fffdf3", 3), rs_box(96, 24 + 0:5 * 40, 26, 20, "#ad4935"), rs_box(92, 18, 34, 7, "#142842", 2),
        rs_p("M62 262Q82 254 102 262T142 262V282H62Z", "#609aa9"), rs_text(82, 40, "wyższy", 14, anchor = "end"), rs_text(82, 58, "poziom", 14, anchor = "end"), rs_text(54, 250, "niższy", 14, anchor = "end"),
        paste(vapply(seq_along(n), function(i) paste0(rs_l(sprintf("M130 %gH%g", y[i], 150 + 17 * 24), "#cfd9e0", 1), rs_p(paste(sprintf("M%g %gq-7 9 0 13q7-4 0-13Z", 140 + 17 * seq_len(n[i]), y[i] - 7), collapse = ""), if (i > 4) "#931a34" else "#347789")), ""), collapse = ""),
        rs_text(150, 296, "jedna kropla to jedno przekroczenie danego poziomu (schemat)", 14, "var(--upwr-ink-subtle)", 400, "start"),
        rs_lens("h6-cl", 676, 98, 72, NULL, rs_box(-72, -72, 144, 144, "#d6edf0"), rs_box(-72, 30, 144, 50, "#609aa9"), rs_p("M-72 34L10 16L72 30V44H-72Z", "#94b8a6"), rs_man(-8, -14, 1.35, "#365475", "#223c58", hair = "#8a5a3b", extra = paste0(rs_p("M-8 25L6 23L12 34L2 46L-10 36Z", "#fffdf3"), rs_p("M2 32L6 36L4 58L-1 58L-1 36Z", "#ad4935"), rs_l("M5-4H12M-8-5H5", "#142842", 1.4), '<circle cx="8" cy="-3" r="4.4" fill="none" stroke="#142842" stroke-width="1.4"/>'), flip = TRUE)),
        rs_text(676, 196, "Pieter Wemelsfelder", 15, weight = 700), rs_text(676, 216, "inżynier, 1939", 13, "var(--upwr-ink-subtle)", 400))
    })),
  list(name = "Nowa norma",
    text = "Po powodzi komisja, w której pracowali też matematycy, zmieniła pytanie. Zamiast „jak wysoka woda już była?” zapytała „jak często woda może przekroczyć wał?”. Dla środkowej Holandii przyjęto poziom przekraczany średnio raz na 10 000 lat.",
    svg = rs_scene("h6-d", "Ten sam krajobraz z wyższym wałem. Kreska normy leży wyraźnie powyżej poziomu z 1953 roku, dawny wał zaznaczono linią przerywaną.",
      .h6_day, .h6_mill(560, 252, 1.12, 5), .h6_house(660, 252, 1), .h6_house(738, 252, 1.12, "#ad4935", "#f8e6bf"), .h6_cow(494, 250, .8), .h6_cow(612, 251, .7),
      .h6_ship, .h6_sea_day, .h6_soil, .h6_dike(.h6_y(5.3)), rs_l(sprintf("M262 262L336 %gH382L444 246", .h6_y(3.95)), "#fffdf3", 2.2, `stroke-dasharray` = "6 5"),
      rs_at(359, .h6_y(5.3) - 4, sx = .62, rs_l("M-18-9L-4-26H14L20-9M-4-26L4-9H-18M4-9L14-26M12-32H20", "#142842", 2.6), '<g fill="none" stroke="#142842" stroke-width="2.6"><circle cx="-18" cy="-9" r="10"/><circle cx="20" cy="-9" r="10"/></g>', rs_p("M-8-30Q-8-52 4-54L16-34L12-32L4-42L4-28Z", "#d7633c"), rs_dots(7, -61, 6.5, "#e8b58c"), rs_l("M-2-30L6-20L4-9", "#365475", 5, `stroke-linecap` = "round")),
      .h6_gauge(252, .h6_y(5.9), 240), .h6_mark(3.85, 338, "powódź 1953: 3.85 m"), .h6_mark(5, 340, "nowa norma", col = "#931a34"), rs_grass(476, 306, .8), rs_grass(772, 312, 1.1),
      rs_card(404, 14, 220, "Raz na 10 000 lat", "średnia częstość przekroczenia", "ok"), tag = "Holandia po powodzi"))
))
