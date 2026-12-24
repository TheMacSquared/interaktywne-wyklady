# Historia na otwarcie wykładu 10: decyzja o starcie Challengera (rozdział 00).
# Narzędzia: R/risk_story.R.
#
# Źródła faktów: Report of the Presidential Commission on the Space Shuttle
# Challenger Accident (1986), rozdz. V i VI (zalecenie 53°F, zmiana stanowiska,
# porównanie tylko lotów z uszkodzeniami). Dane 23 lotów: UCI „Challenger USA
# Space Shuttle O-Ring” (D. Draper; Dalal, Fowlkes, Hoadley, 1989), temperatura
# w °F i to, czy któryś pierścień był uszkodzony; tamże prognoza na start, 31°F.

h10_temp_f <- c(66, 70, 69, 68, 67, 72, 73, 70, 57, 63, 70, 78, 67, 53, 67, 75, 70, 81, 76, 79, 75, 76, 58)
h10_damage <- c(0, 1, 0, 0, 0, 0, 0, 0, 1, 1, 1, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1, 0, 1) == 1
stopifnot(length(h10_temp_f) == 23L, all(h10_damage[h10_temp_f < 65]), sum(h10_damage[h10_temp_f > 65]) == 3L)

# Prom na wyrzutni od strony orbitera; (0, 0) u podstawy, wysokość około 206.
.h10_shuttle <- paste0(
  rs_p("M-19-12V-160Q-19-190 0-206Q19-190 19-160V-12Z", "#d98b4a"), rs_p("M4-203Q19-188 19-160V-12H8V-160Q9-186 4-203Z", "#b5652f"), rs_l("M-19-150H19M-19-60H19", "#b5652f", 2),
  rs_p("M-42-6V-150L-33-172L-24-150V-6ZM24-6V-150L33-172L42-150V-6Z", "#fffdf3"), rs_p("M-32-170L-24-150V-6H-30V-150ZM34-170L42-150V-6H35V-150Z", "#adcbd8"), rs_l("M-42-142H-24M-42-104H-24M-42-66H-24M-42-28H-24M24-142H42M24-104H42M24-66H42M24-28H42", "#365475", 2.2), rs_p("M-46 4L-41-8H-25L-20 4ZM46 4L41-8H25L20 4Z", "#365475"),
  rs_p("M-14-62L-40-24V-13H-13ZM14-62L40-24V-13H13Z", "#e8eef0"), rs_p("M-40-24V-13H-13V-17Q-28-17-40-24ZM40-24V-13H13V-17Q28-17 40-24Z", "#142842"),
  rs_p("M-14-14V-110Q-13-136 0-144Q13-136 14-110V-14Z", "#fffdf3"), rs_p("M3-142Q13-134 14-110V-14H6V-110Q7-132 3-142Z", "#c9d8de"), rs_p("M-10-118Q-8-129 0-131Q8-129 10-118L5-116H-5Z", "#142842"), rs_l("M0-104V-46", "#adcbd8", 1.6), rs_p("M-3-52H3V-14H-3Z", "#365475"),
  rs_p("M-13-14L-16-2H-6L-4-14ZM13-14L16-2H6L4-14ZM-4-14L-6 0H6L4-14Z", "#20344f"))
.h10_tower <- function(ice = TRUE) paste0(
  rs_box(2, -276, 5, 60, "#fffdf3"), rs_p("M-26 0V-216H34V0Z", "#5f8296"), rs_l("M-26 0V-216M34 0V-216", "#ad4935", 6), rs_l(paste(sprintf("M-26 %gH34M-26 %gL34 %gM34 %gL-26 %g", seq(-216, -36, 36), seq(-216, -36, 36), seq(-180, 0, 36), seq(-216, -36, 36), seq(-180, 0, 36)), collapse = ""), "#8a3528", 3),
  rs_box(-34, -222, 76, 9, "#142842"), rs_box(34, -168, 62, 10, "#ad4935"), rs_box(88, -174, 20, 22, "#fffdf3"), rs_box(34, -112, 40, 8, "#ad4935"), rs_box(34, -58, 40, 8, "#ad4935"),
  if (ice) paste0(rs_p(paste(sprintf("M%g %gh8l-4 %gZ", c(38, 48, 58, 68, 78, 38, 48, 60, 38, 50, 62, -24, -10, 6, 20), c(rep(-158, 5), rep(-104, 3), rep(-50, 3), rep(-144, 4)), c(20, 28, 18, 25, 16, 22, 15, 24, 18, 26, 16, 24, 17, 28, 20)), collapse = ""), "#e2f4f9"), rs_l("M34-169H96M34-113H74M34-59H74M-34-223H42", "#e2f4f9", 4, `stroke-linecap` = "round")) else "")
.h10_pad <- paste0(rs_box(-190, -2, 330, 12, "#142842"), rs_box(-200, 8, 350, 7, "#537595"), rs_box(c(-170, 92), 14, 32, 16, "#142842"))
.h10_room <- function(x, w, wall, floor) paste0(rs_box(x, 0, w, 318, wall), rs_box(x, 232, w, 86, floor))

h10_story <- risk_story("Decyzja o starcie promu Challenger (1986)", list(
  list(name = "Mroźna noc",
    text = "27 stycznia 1986 roku prom Challenger czekał na start zaplanowany na następny ranek. Prognoza zapowiadała mróz, a na wieży tworzyły się sople. Gumowe pierścienie uszczelniające rakiety boczne nigdy nie były używane w takim zimnie.",
    svg = rs_scene("h10-a", "Prom na wyrzutni w mroźną noc, na wieży wiszą sople. W zbliżeniu złącze rakiety bocznej z dwoma pierścieniami uszczelniającymi.",
      rs_box(0, 0, 800, 318, "#142842"), rs_p("M0 84Q220 66 430 86T800 74V318H0Z", "#1b3553"), rs_p("M0 146Q260 128 520 148T800 138V318H0Z", "#2f5577"), rs_p("M0 190Q260 176 520 190T800 182V318H0Z", "#5b7f9e"), rs_stars(60, 150),
      rs_box(0, 212, 800, 106, "#28637a"), rs_l("M0 220h90m260-2h80m60 8h70m80-8h110", "#7fb2c2", 3), rs_p("M0 216L110 206L220 214L330 208L420 224L330 232L0 236Z", "#214d5f"),
      rs_p("M0 238Q200 226 400 240T800 232V318H0Z", "#6f94a0"), rs_p("M0 262L200 246L420 254L330 270L600 318H410L210 278L0 302Z", "#c9dde2"),
      rs_at(70, 240, rs_box(-3, -56, 6, 56, "#adcbd8"), rs_l("M-16 0L-5-54M16 0L5-54", "#adcbd8", 3), rs_oval(0, -66, 24, 17, "#e8eef0"), rs_p("M4-82Q24-78 24-66T4-50Q14-66 4-82Z", "#adcbd8")),
      rs_p("M196 244L290 20L384 244Z", "#fff0cf", opacity = .09), rs_p("M120 250L300 40L420 250Z", "#fff0cf", opacity = .08),
      rs_at(182, 236, .h10_tower(), sx = .84), rs_at(312, 236, .h10_shuttle, sx = 1.02), rs_at(272, 236, .h10_pad),
      rs_p("M0 284Q70 258 160 288L280 318H0ZM500 318Q620 280 690 288L800 254V318H500Z", "#28566a"), rs_grass(742, 296, 1.35, "#9cc3cf"), rs_grass(690, 304, .85, "#7fa9b8"), rs_grass(604, 314, .7, "#7fa9b8"), rs_grass(780, 306, .9, "#b9d8e0"),
      rs_lens("h10-al", 576, 94, 74, "M348 132L430 118L502 106",
        rs_box(-74, -74, 148, 148, "#d6edf0"), rs_box(-74, -74, 60, 148, "#f3c9a0"), rs_p("M-14-74H30V-6H14V18H-14Z", "#8fa9b8"), rs_p("M-14 74V24H14V-2H20V36H36V-42H44V74Z", "#537595"), rs_l("M30-74V-6M44-42V74", "#365475", 2), rs_dots(c(17, 17), c(4, 24), 7, "#142842"), rs_dots(c(15, 15), c(2, 22), 2.4, "#8ea6b8"),
        rs_text(-44, 5, "gaz", 14, "#8a3528", 700), rs_l("M74 6H28M28 6L25 22M28 6L25 4", "#142842", 1.8)),
      rs_text(664, 88, "pierścienie", 14, rs_col$cream, 700, "start"), rs_text(664, 106, "uszczelniające", 14, rs_col$cream, 700, "start"),
      rs_card(470, 190, 240, "Prognoza: mróz", "najzimniejszy dotąd start: około 12°C"), tag = "Przylądek Canaveral, Floryda", tag_fill = rs_col$navy)),
  list(name = "Narada telefoniczna",
    text = "Wieczorem inżynierowie producenta rakiet rozmawiali z NASA. Najzimniejszy dotychczasowy start odbył się przy około 12°C i właśnie wtedy uszkodzenia pierścieni były największe. Zalecili, żeby nie startować w niższej temperaturze.",
    svg = rs_scene("h10-b", "Dwa zespoły połączone telefonem. Po lewej inżynierowie w Utah, za oknem góry; po prawej NASA na Florydzie, za oknem prom na wyrzutni.",
      .h10_room(0, 440, "#2b526f", "#24476a"), rs_box(34, 38, 128, 96, "#a8714b", 3), rs_box(41, 45, 114, 82, "#142842"), rs_dots(c(56, 80, 104, 128, 144, 92), c(56, 64, 54, 66, 58, 74), 1.4, "#fffdf3"), rs_p("M41 127V104L62 84L78 98L102 74L126 100L138 90L155 106V127Z", "#537595"), rs_p("M62 84L70 91L62 96L54 92ZM102 74L112 85L103 90L93 84Z", "#fffdf3"),
      rs_l("M328 214L342 62M392 214L380 62", "#a8714b", 5), rs_box(320, 58, 80, 72, "#fffdf3", 2), rs_l("M330 121H392M330 121V67", "#365475", 2.4), rs_dots(c(340, 350, 354, 368, 382), c(76, 86, 84, 97, 95), 4, "#c23b2e"),
      rs_man(96, 164, 1.25, "#fffdf3", "#d8e2e2", hair = "#c9c3b8", extra = rs_p("M-2 26L4 25L7 44L1 56L-3 44Z", "#ad4935")), rs_man(200, 158, 1.32, "#4e8a7c", "#356a60", hair = "#5b3626", extra = paste0(rs_p("M-8 26L6 23L9 33L0 40Z", "#fffdf3"), rs_p("M-16 46Q4 42 14 52L34 36L40 44L18 68Q-8 68-16 46Z", "#5f9d8e"), rs_p("M33 36Q40 24 46 30Q48 40 39 45Z", "#e8b58c"))), rs_man(296, 168, 1.2, "#d99a4e", "#b57d38", skin = "#a86b48", shade = "#8a5436", hair = "#142842", flip = TRUE),
      rs_box(0, 240, 440, 78, "#8a5a3b"), rs_box(0, 236, 440, 12, "#a8714b"), rs_p("M60 236L70 228H124L118 236ZM252 236L258 229H306L304 236Z", "#fffdf3"),
      rs_at(354, 236, rs_p("M-26 0L-20-14H20L26 0Z", "#142842"), rs_box(-10, -11, 20, 6, "#adcbd8", 1), rs_dots(16, -8, 2.6, "#5fd08a")),
      rs_p("M436 0H800V318H376Z", "#d6e4dc"), rs_p("M392 232H800V318H376Z", "#a9c4b8"), rs_box(632, 34, 136, 100, "#fffdf3", 3), rs_box(639, 41, 122, 86, "#1b3553"), rs_p("M639 104Q690 96 761 106V127H639Z", "#2f5577"), rs_dots(c(652, 680, 742, 726, 664), c(52, 60, 54, 70, 74), 1.4, "#fffdf3"), rs_at(706, 118, .h10_shuttle, sx = .29), rs_at(682, 118, .h10_tower(FALSE), sx = .27), rs_box(639, 117, 122, 10, "#142842"),
      rs_dots(546, 72, 25, "#fffdf3"), rs_dots(546, 72, 21, "#24476a"), rs_text(546, 77, "NASA", 13, "#fffdf3", 700),
      rs_man(498, 166, 1.24, "#365475", "#223c58", skin = "#d79f74", hair = "#3b2a2a", flip = TRUE, extra = rs_p("M-8 26L6 23L9 33L0 40Z", "#fffdf3")), rs_man(608, 162, 1.28, "#fffdf3", "#d8e2e2", hair = "#8a5a3b", flip = TRUE, extra = rs_p("M-2 26L4 25L7 44L1 56L-3 44Z", "#365475")), rs_man(714, 170, 1.2, "#8a5a7a", "#65405a", skin = "#a86b48", shade = "#8a5436", hair = "#142842", flip = TRUE),
      rs_p("M391 240H800V318H376Z", "#8a5a3b"), rs_p("M392 236H800V248H389Z", "#a8714b"), rs_p("M640 236L646 228H700L694 236Z", "#fffdf3"),
      rs_at(446, 236, rs_p("M-24 0L-18-14H18L24 0Z", "#142842"), rs_box(-9, -11, 18, 6, "#adcbd8", 1), rs_dots(14, -8, 2.6, "#5fd08a")), rs_p("M432 0H441L381 318H372Z", "#fffdf3"),
      rs_l("M362 216Q402 176 440 216", "#ffce88", 3, `stroke-dasharray` = "4 5"),
      rs_p("M186 14H302Q312 14 312 24V74Q312 84 302 84H244L230 104L228 84H186Q176 84 176 74V24Q176 14 186 14Z", "#f7dbdf", stroke = "#931a34", `stroke-width` = 2), rs_text(244, 44, "Nie startować", 16, "#931a34", 700), rs_text(244, 66, "poniżej 12°C", 16, "#931a34", 700),
      tag = "Utah i Floryda, 27 stycznia 1986")),
  list(name = "Zmiana zalecenia",
    text = "NASA zakwestionowała te argumenty, a dyrekcja producenta po naradzie we własnym gronie zmieniła zalecenie. Rano prom wystartował. Uszczelnienie zawiodło i po 73 sekundach zginęło siedmioro astronautów.",
    svg = rs_scene("h10-c", "Poranny start promu nad wybrzeżem Florydy. Prom wznosi się na słupie ognia i dymu.",
      rs_box(0, 0, 800, 318, "#a9d3dd"), rs_p("M0 90Q220 74 430 92T800 80V318H0Z", "#c2e1e7"), rs_p("M0 160Q260 144 520 162T800 152V318H0Z", "#d6edf0"), rs_dots(690, 176, 42, "#ffce88"), rs_cloud(676, 204, 1), rs_cloud(118, 80, .9), rs_cloud(480, 50, .55),
      rs_box(0, 208, 800, 110, "#609aa9"), rs_l("M430 216h90m60 8h70m40-10h90M560 236h60", "#bce2e6", 3, `stroke-linecap` = "round"), rs_p("M0 214L94 202L190 210L420 214L500 228L330 236L0 238Z", "#347789"),
      rs_p("M0 238Q200 228 400 242T800 234V318H0Z", "#94b8a6"), rs_p("M0 264L190 246L420 256L330 270L590 318H410L210 280L0 304Z", "#f8e6bf"), rs_p("M250 274L430 318H480Z", "#cfa77e"),
      rs_at(166, 240, .h10_tower(FALSE), sx = .82), rs_at(238, 240, .h10_pad, sx = .82),
      # Słup spalin i kłęby przy ziemi
      rs_p("M292 130Q284 190 262 240H348Q322 190 316 130Z", "#fffdf3"), rs_p("M306 130Q314 190 330 240H348Q322 190 316 130Z", "#dbe6e8"),
      rs_dots(c(178, 214, 254, 300, 346, 390, 430, 464), c(238, 226, 218, 212, 220, 226, 234, 242), c(24, 30, 34, 38, 36, 32, 27, 18), "#e8eef0"), rs_dots(c(196, 238, 286, 332, 378, 420), c(240, 234, 230, 234, 238, 242), c(22, 27, 30, 29, 25, 20), "#fffdf3"),
      rs_p("M284 118L292 176L300 128L304 190L309 128L316 176L324 118Z", "#ffb75f"), rs_p("M297 118L304 164L311 118Z", "#fffdf3"),
      rs_at(304, 126, .h10_shuttle, sx = .58), rs_l("M200 60q10-3 17 5 5-10 19-11M412 92q8-2 14 5 6-9 17-9", "#37596e", 2.6),
      rs_p("M0 284Q70 258 160 288L280 318H0ZM500 318Q620 280 690 288L800 254V318H500Z", "#347789"), rs_grass(742, 296, 1.35), rs_grass(690, 304, .85), rs_grass(780, 306, .9), rs_p("M560 318Q700 292 800 286V318Z", rs_col$deep),
      rs_card(468, 92, 262, "Uszczelnienie zawiodło", "73 sekundy po starcie ginie załoga"), tag = "28 stycznia 1986")),
  list(name = "Wszystkie dane razem",
    text = "Podczas narady porównywano tylko loty z uszkodzeniami, a te zdarzały się i w chłodzie, i w cieple. Dopiero po dodaniu lotów bez uszkodzeń widać zależność: poniżej 18°C uszkodzenia wystąpiły w każdym locie, powyżej w 3 z 19.",
    svg = local({
      tc <- (h10_temp_f - 32) / 1.8; px <- function(t) 150 + (t + 2) * 20.6
      ord <- order(h10_temp_f); t2 <- tc[ord]; d2 <- h10_damage[ord]; k <- stats::ave(t2, t2, d2, FUN = seq_along)
      rs_diagram("Dwadzieścia trzy loty na osi temperatury. Wszystkie cztery najzimniejsze miały uszkodzenia. Prognoza na start Challengera leży daleko poniżej tych danych.",
        rs_box(px(10), 22, px(18) - px(10), 208, "#f7dbdf", 6, .65), rs_text(px(14), 42, "4 z 4 z uszkodzeniami", 13, "#931a34", 700), rs_text(px(23.4), 42, "3 z 19 z uszkodzeniami", 13, "#24704a", 700),
        rs_l(sprintf("M%g 230H%g", px(-2), px(28.6)), "#33424f", 2), rs_l(paste(sprintf("M%g 230v6", px(seq(0, 28, 4))), collapse = ""), "#33424f", 2), rs_text(px(seq(0, 28, 4)), 252, seq(0, 28, 4), 14, weight = 400),
        rs_text(px(13), 280, "temperatura przy starcie (°C)", 14, "var(--upwr-ink-subtle)", 400),
        rs_text(132, 94, "z uszkodzeniami", 14, anchor = "end"), rs_text(132, 208, "bez uszkodzeń", 14, anchor = "end"), rs_badge(142 + 6, 89, FALSE, 7), rs_badge(142 + 6, 203, TRUE, 7),
        rs_dots(px(t2), ifelse(d2, 90, 204) - (k - 1) * 13, 5.6, ifelse(d2, "#931a34", "#24704a")),
        rs_l(sprintf("M%g 128V228", px(-.6)), "#365475", 2, `stroke-dasharray` = "5 5"), rs_text(px(-.6) + 10, 142, "prognoza na start", 14, "#365475", 700, "start"), rs_text(px(-.6) + 10, 160, "Challengera", 14, "#365475", 700, "start"),
        rs_text(px(13), 306, "23 loty przed katastrofą, jedna kropka to jeden lot", 13, "var(--upwr-ink-subtle)", 400))
    }))
))
