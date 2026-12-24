# Historia na otwarcie wykładu 05: numer 53 we włoskim lotto (rozdział 00).
# Narzędzia: R/risk_story.R.
#
# Źródła faktów: 9Colonne i Quotidiano Nazionale (182 losowania bez numeru 53 na
# kole weneckim, powrót 9 lutego 2005); The Irish Times, luty 2005 (ostatnio
# w maju 2003, około 3.2 mld euro stawek w 18 miesięcy).

h5_p <- 5 / 90   # szansa numeru w jednym losowaniu: 5 kul z 90

.h5_ball <- function(x, y, n, r = 24, fill = "#fffdf3", shade = "#dfd3bb", size = r * .9) paste0(rs_dots(x, y, r, shade), rs_dots(x - r * .08, y - r * .1, r * .9, fill),
  rs_text(x - r * .05, y + size * .28, n, size, "#142842", 700))
.h5_balls <- c(11, 74, 38, 90, 5, 62, 27, 81, 46, 19, 68, 33, 53, 8, 57, 40, 85, 22)
# Bęben z kulami; (0, 0) w środku, promień 100.
.h5_drum <- function(balls = .h5_balls) {
  ang <- seq_along(balls) * 2.399963; rad <- 19 * sqrt(seq_along(balls))
  paste0(rs_p("M-66 62L-104 148H-84L-46 78ZM66 62L104 148H84L46 78Z", "#8a5a3b"), rs_p("M-46 78L-84 148H-92L-54 72ZM66 62L104 148H96L58 70Z", "#6b3a28"), rs_box(-112, 146, 224, 10, "#6b3a28", 3),
    rs_dots(0, 0, 100, "#adcbd8"), rs_dots(0, 0, 94, "#d6edf0"),
    paste(mapply(function(x, y, n) if (n == 53) .h5_ball(x, y, n, 16, "#ffce88", "#d99a4e") else .h5_ball(x, y, n, 16), rad * cos(ang), 4 + rad * sin(ang), balls), collapse = ""),
    rs_l("M-68-46Q-44-78-8-82", "#fff", 6, `stroke-linecap` = "round", opacity = .8), rs_l("M-100 0A100 34 0 0 0 100 0M0-100A40 100 0 0 1 0 100", "#537595", 1.6, opacity = .5),
    rs_box(-14, -112, 28, 16, "#cfa77e", 3), rs_p("M98-7H130V-34H140V3H98Z", "#8a5a3b"), rs_dots(135, -38, 8, "#d7633c"))
}
.h5_pole <- function(x, y, h, a = "#d7633c") rs_at(x, y, rs_box(-5, -h, 10, h, "#fffdf3"), rs_p(paste(sprintf("M-5 %gL5 %gV%gL-5 %gZ", seq(-h + 20, -14, 22), seq(-h + 10, -24, 22), seq(-h + 20, -14, 22), seq(-h + 30, -4, 22)), collapse = ""), a), rs_dots(0, -h - 4, 7, "#ffce88"))
.h5_arch <- function(x, y, n, step, w, h, fill) rs_p(paste(sprintf("M%g %gV%gA%g %g 0 0 1 %g %gV%gZ", x + step * (0:(n - 1)), y, y - h, w / 2, w / 2, x + step * (0:(n - 1)) + w, y - h, y), collapse = ""), fill)
.h5_gondola <- paste0(rs_p("M-120-16Q-126-34-112-46Q-114-26-98-14Q-10 8 88-12Q104-18 112-40Q122-18 100 0Q0 22-98 2Q-114-4-120-16Z", "#142842"), rs_l("M-98-13Q-10 9 88-11", "#ffce88", 2),
  rs_p("M-116-44h12v3h-11ZM-118-36h12v3h-11ZM-119-28h11v3h-11Z", "#adcbd8"), rs_p("M-34-2Q-32-26-10-26H18Q34-24 34-2Q0 4-34-2Z", "#ad4935"), rs_p("M14-26H18Q34-24 34-2Q28 0 20 0Q24-16 14-26Z", "#8a3528"))

h5_story <- risk_story("Numer 53 w loterii weneckiej (2003–2005)", list(
  list(name = "Pięć kul z dziewięćdziesięciu",
    text = "We włoskim lotto na każdym kole losuje się 5 kul z 90. Na kole weneckim numer 53 padł w maju 2003 roku. Potem przyszło kolejne losowanie bez niego, i następne. Nikogo to jeszcze nie dziwiło.",
    svg = rs_scene("h5-a", "Wenecja od strony laguny: dzwonnica, pałac dożów, gondola. W zbliżeniu bęben z ponumerowanymi kulami.",
      rs_box(0, 0, 800, 318, "#d6edf0"), rs_dots(690, 66, 40, "#ffce88"), rs_cloud(118, 74, 1), rs_cloud(676, 98, 1.05), rs_cloud(480, 42, .6),
      rs_p("M0 186L60 176V160H92V178L140 172V184H800V214H0Z", "#94b8a6"), rs_box(560, 158, 240, 50, "#cfa77e"), rs_box(c(576, 620, 664, 708, 752), 168, 14, 20, "#8a5a3b"), rs_p("M552 160L596 144H800V160Z", "#ad4935"),
      rs_p("M40 208V174Q40 152 62 146Q82 152 82 174V208ZM56 146V134H68V146Z", "#7da08f"),
      # Bazylika i pałac dożów
      rs_p("M196 208V150H300V208Z", "#e9d7bb"), rs_p("M198 150Q198 126 219 122Q240 126 240 150ZM236 150Q236 114 262 108Q288 114 288 150Z", "#7da9b8"), rs_p("M219 122Q240 126 240 150H226Q230 132 219 122ZM262 108Q288 114 288 150H272Q278 124 262 108Z", "#537595"), rs_l("M219 122V110M262 108V94", "#cfa77e", 2.4), .h5_arch(204, 208, 4, 24, 15, 24, "#8a5a3b"),
      rs_box(296, 138, 224, 70, "#f3cdb0"), rs_box(296, 132, 224, 7, "#fffdf3"), rs_p(paste(sprintf("M%g 132l5-10l5 10Z", seq(298, 508, 14)), collapse = ""), "#fffdf3"), rs_box(496, 138, 24, 70, "#dba98a"),
      .h5_arch(306, 170, 6, 35, 16, 12, "#365475"), rs_box(296, 176, 224, 4, "#fffdf3"), .h5_arch(300, 208, 12, 18.4, 12, 16, "#5b3626"),
      # Dzwonnica
      rs_box(150, 72, 42, 136, "#c4633f"), rs_box(176, 72, 16, 136, "#a34a2e"), rs_l("M160 84V206M170 84V206", "#a34a2e", 1.6), rs_box(146, 46, 50, 28, "#fffdf3"), rs_box(180, 46, 16, 28, "#d8cdb4"), .h5_arch(152, 72, 4, 10.5, 7, 13, "#365475"), rs_box(152, 34, 38, 12, "#c4633f"), rs_p("M150 34L171-6L192 34Z", "#4e8a7c"), rs_p("M171-6L192 34H176Z", "#356a60"),
      rs_box(0, 206, 800, 112, "#609aa9"), rs_box(0, 204, 800, 5, "#f8e6bf"), rs_l("M20 222h70m52 8h92m70-8h46m90 6h74m92-8h60m60 10h88M10 246h48m320 4h70m180-10h72", "#bce2e6", 3, `stroke-linecap` = "round"),
      rs_l("M150 214v14M170 212v24M184 214v12M320 216h60m20 8h70", "#d39a84", 4, opacity = .45),
      rs_p("M0 262Q90 246 200 258T420 260T640 256T800 260V318H0Z", "#347789"),
      rs_at(300, 268, .h5_gondola, rs_stand(66, -8, .74, "#fffdf3", "#d8e2e2", arm = "M2-78Q20-74 32-62", extra = paste0(rs_l("M-15-76H13M-16-66H14M-16-56H15M-15-46H15", "#ad4935", 4), rs_p("M-20-113Q0-120 20-113L18-109H-18Z", "#f8e6bf"), rs_p("M-9-114V-122H10V-114Z", "#f8e6bf"), rs_l("M-10-115H11", "#ad4935", 3)), flip = TRUE), rs_l("M48-88L4 40", "#cfa77e", 4)),
      rs_p("M0 300Q200 284 420 298T800 288V318H0Z", "#28637a"), .h5_pole(722, 312, 104), .h5_pole(756, 318, 134, "#365475"), .h5_pole(690, 318, 78, "#365475"),
      rs_lens("h5-al", 592, 92, 66, "M494 134L528 118", rs_at(0, 0, .h5_drum(), sx = .57)),
      rs_card(478, 192, 196, "Padł numer 53", "koło weneckie, maj 2003", "plain"), tag = "Wenecja, 2003")),
  list(name = "Kolejne losowania",
    text = "Mijały miesiące, a numer 53 nie wracał. Gazety liczyły losowania, a gracze nabierali przekonania, że 53 „musi” wreszcie wypaść. Każdy kolejny brak traktowali jak dowód, że wygrana jest bliżej.",
    svg = rs_diagram("Sto osiemdziesiąt dwie kartki, po jednej na każde losowanie bez numeru 53.",
      local({ i <- 0:181; x <- 40 + (i %% 26) * 21.4; y <- 34 + (i %/% 26) * 32
        paste0(rs_box(x, y, 17, 23, "#dbe7ec", 2.5), rs_box(x, y, 17, 6, "#537595", 2.5), rs_l(paste(sprintf("M%g %gl6 6m0-6l-6 6", x + 5.5, y + 11), collapse = ""), "#931a34", 1.7, `stroke-linecap` = "round")) }),
      .h5_ball(692, 104, 53, 50, "#ffce88", "#d99a4e"), rs_badge(730, 142, FALSE, 14),
      rs_text(692, 194, "182 losowania", 18, weight = 700), rs_text(692, 217, "z rzędu bez numeru 53", 14, "var(--upwr-ink-subtle)", 400),
      rs_text(40, 290, "jedna kartka to jedno losowanie", 14, "var(--upwr-ink-subtle)", 400, "start"))),
  list(name = "Pieniądze na jeden numer",
    text = "W ciągu półtora roku Włosi postawili na 53 ponad 3 miliardy euro. Niektórzy pożyczali na to pieniądze, bo wierzyli, że wygrana jest już pewna. Prasa opisywała bankructwa i rodzinne tragedie.",
    svg = rs_scene("h5-c", "Wenecka uliczka. Przed punktem lotto z plakatem numeru 53 stoi kolejka ludzi z banknotami.",
      rs_box(0, 0, 800, 318, "#d6edf0"), rs_p("M0 0H300V260H0Z", "#e2a878"), rs_p("M300 0H330V260H300Z", "#c48556"), rs_p("M470 0H800V260H470Z", "#efc9a4"), rs_p("M448 20L470 0V260H448Z", "#d0a07a"),
      rs_box(330, 120, 118, 140, "#94b8a6"), rs_p("M340 120V84L388 60L438 84V120Z", "#ad4935"), rs_p("M388 60L438 84V120H400Z", "#8a3528"), rs_box(330, 100, 118, 90, "#c4633f"), .h5_arch(346, 160, 3, 34, 20, 26, "#5b3626"),
      rs_p("M330 214Q388 172 448 214V230Q388 192 330 230Z", "#f8e6bf"), rs_p("M330 236Q388 224 448 236V262H330Z", "#609aa9"),
      rs_box(c(494, 576, 658, 740), 18, 42, 56, "#365475", 2), rs_box(c(482, 564, 646, 728), 18, 11, 56, "#4e8a7c"), rs_box(c(537, 619, 701, 783), 18, 11, 56, "#4e8a7c"), rs_box(c(488, 570, 652, 734), 76, 54, 7, "#fffdf3"),
      rs_dots(c(498, 512, 526, 662, 676, 692), 72, 7, "#4e8a7c"), rs_dots(c(505, 520, 670, 684), 67, 4, "#d7633c"),
      rs_box(c(26, 108, 200), 26, 46, 62, "#365475", 2), rs_box(c(14, 96, 188), 26, 11, 62, "#8a5a3b"), rs_box(c(73, 155, 247), 26, 11, 62, "#8a5a3b"),
      rs_l("M300 40Q386 78 470 34", "#365475", 1.6), rs_p("M334 53h16v22h-16ZM364 60h18v24h-18ZM398 59h14v26h-14ZM424 53h18v18h-18Z", "#fffdf3"),
      # Punkt lotto
      rs_box(498, 112, 274, 34, "#24476a", 3), rs_text(635, 136, "LOTTO", 22, "#ffce88", 700), rs_box(512, 158, 128, 102, "#2b526f"), rs_box(518, 164, 116, 84, "#ffe3b0"), rs_box(658, 158, 92, 102, "#6b3a28"), rs_box(668, 168, 72, 82, "#ffe3b0"),
      rs_box(534, 176, 84, 62, "#fffdf3", 3), rs_text(576, 222, "53", 42, "#c23b2e", 700),
      rs_p("M488 146H782L796 168H474Z", "#fffdf3"), rs_p(paste(sprintf("M%g 146h24l%g 22h-26Z", seq(488, 740, 49), seq(-14, 8, length.out = 6)), collapse = ""), "#d7633c"),
      rs_p("M0 256H800V318H0Z", "#cfa77e"), rs_p("M330 256H448L520 318H262Z", "#e0bf95"), rs_l("M0 272H800M0 292H800M90 256l-26 62M230 256l-16 62M560 256l24 62M700 256l34 62", "#b98f66", 1.8),
      rs_p("M40 304Q300 290 640 300L620 308Q300 304 60 312Z", "#142842", opacity = .16),
      local({ bill <- function(x = 22, y = -56) rs_at(x, y, rs_box(-6, -5, 20, 11, "#7fb59a", 1), rs_box(-2, -2.5, 12, 6, "#d7eadd", 1)); hold <- "M2-78Q10-60 20-56"
        paste0(rs_stand(694, 304, 1.02, "#347789", "#214d5f", arm = hold, extra = bill()), rs_stand(502, 306, .96, "#ad4935", "#8a3528", "#365475", "#d79f74", "#8a5a3b"),
          rs_stand(440, 304, 1.05, "#365475", "#223c58", "#3b2a2a", hair = "#c9c3b8", arm = hold, extra = bill()), rs_stand(378, 306, .98, "#cfa77e", "#ab815a", "#365475", "#e8b58c", "#142842", arm = hold, extra = bill()),
          rs_stand(316, 304, 1, "#4e8a7c", "#356a60", "#142842", "#d79f74", "#5b3626"), rs_stand(254, 306, 1.04, "#8a5a7a", "#65405a", "#142842", "#f0c5a0", "#a8714b", arm = hold, extra = bill()), rs_stand(194, 304, .97, "#d7633c", "#ad4935", "#24476a", "#e8b58c", "#3b2a2a")) }),
      rs_card(42, 116, 232, "Ponad 3 miliardy euro", "postawione na numer 53"), tag = "Wenecja, 2004")),
  list(name = "9 lutego 2005",
    text = "Numer 53 wypadł dopiero po 182 losowaniach bez niego. W każdym losowaniu, także w ostatnim, jego szansa była taka sama: 5 na 90, czyli około 0.056. Kule nie wiedzą, jak długo ktoś na nie czeka. (Pozostałe numery na rysunku są przykładowe.)",
    svg = rs_scene("h5-d", "Sala losowania z kurtyną i reflektorami. Obok bębna stoi pięć wylosowanych kul, wśród nich numer 53.",
      rs_box(0, 0, 800, 318, "#24476a"), rs_p(paste(sprintf("M%g 0h26v250h-26Z", seq(0, 780, 52)), collapse = ""), "#1f3f60"),
      rs_p("M250 0L70 262H410ZM560 0L380 262H740Z", "#ffce88", opacity = .13), rs_box(0, 0, 800, 16, "#142842"), rs_p("M232 10H268L262 34H238ZM542 10H578L572 34H548Z", "#142842"), rs_p("M238 34H262L260 39H240ZM548 34H572L570 39H550Z", "#ffce88"),
      rs_p("M0 0H104Q98 110 30 168Q46 220 34 262H0Z", "#ad4935"), rs_p("M0 0H42Q40 104 10 168Q22 216 14 262H0ZM74 0H104Q98 110 30 168Q70 92 74 0Z", "#8a3528"), rs_p("M800 0H696Q702 110 770 168Q754 220 766 262H800Z", "#ad4935"), rs_p("M800 0H758Q760 104 790 168Q778 216 786 262H800ZM726 0H696Q702 110 770 168Q730 92 726 0Z", "#8a3528"),
      rs_p("M0 256H800V318H0Z", "#8a5a3b"), rs_p("M0 256H800V264H0Z", "#cfa77e"), rs_l("M0 284H800M0 302H800", "#7a4c31", 2),
      rs_oval(240, 280, 140, 14, "#142842", .22),
      rs_at(240, 142, .h5_drum(replace(.h5_balls, .h5_balls == 53, 31)), sx = .96),
      rs_p("M424 214H706L690 280H440Z", "#24476a"), rs_p("M424 214H706L703 226H427Z", "#365475"), rs_box(414, 204, 302, 12, "#cfa77e", 4), rs_text(565, 256, "WENECJA", 18, "#ffce88", 700),
      .h5_ball(448, 182, 42, 22), .h5_ball(500, 182, 71, 22), .h5_ball(565, 172, 53, 33, "#ffce88", "#d99a4e"), .h5_ball(630, 182, 12, 22), .h5_ball(682, 182, 86, 22),
      rs_card(450, 52, 230, "5 na 90, około 0.056", "szansa w każdym losowaniu", "plain"), tag = "9 lutego 2005"))
))
