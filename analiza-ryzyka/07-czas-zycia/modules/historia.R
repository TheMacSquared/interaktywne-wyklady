# Historia na otwarcie wykładu 07: samoloty Comet (rozdział 01).
# Narzędzia: R/risk_story.R.
#
# Źródła faktów: FAA Lessons Learned, „De Havilland DH-106 Comet 1” (1290, 900,
# ok. 3060 i 16 000 cykli, wpływ próby nadciśnieniowej); A. Evans (Aerossurance),
# „Common Comet Misconceptions” (daty i liczba ofiar).

h7_cycles <- c(16000, 3060, 1290, 900)

# Kadłub Cometa z boku, dziób w prawo; (0, 0) w środku, długość około 390.
.h7_hull <- paste0(rs_p("M-196-6Q-150-24-88-28H124Q172-25 196 2Q176 20 120 22H-66Q-150 16-196-6Z", "#f7fcfc"),
  rs_p("M-196-6Q-150 0-70 6H194L196 2Q176 20 120 22H-66Q-150 16-196-6Z", "#adcbd8"), rs_p("M-188-8Q-140-6-80-5H196Q194 2 190 5H-70Q-140 4-194-5Z", "#24476a"), rs_l("M-184-10Q-140-9-80-8H195", "#cfa77e", 1.6),
  rs_box(seq(-92, 112, 17), -21, 9.5, 9.5, "#24476a", 1), rs_box(-112, -22, 9, 22, "#d6edf0", 2), rs_p("M140-24Q160-21 172-13H146Z", "#142842"), rs_l("M152-22L154-13M162-18L163-13", "#adcbd8", 1.4))
.h7_plane <- paste0(rs_p("M44-26L2-66H-18L-14-27Z", "#7fa9bd"), rs_p("M-168-14L-200-88H-168L-112-27Z", "#24476a"), rs_p("M-200-88H-168L-164-80H-196ZM-186-56H-150L-145-48H-183Z", "#ffce88"), rs_p("M-150-24L-184-88H-168L-112-27Z", "#142842", opacity = .22),
  .h7_hull, rs_p("M-154-6L-214 14H-234L-192-10Z", "#8fb0c2"),
  rs_p("M58 8Q30 0 6 4L-104 82H-142L-66 10Q0 22 58 8Z", "#c3d6df"), rs_p("M-26 14L-124 82H-142L-66 10Z", "#8fb0c2"), rs_at(38, 8, rotate = -14, rs_oval(0, 0, 9, 4.4, "#f7fcfc"), rs_oval(0, 0, 7, 3, "#142842")), rs_at(17, 14, rotate = -14, rs_oval(0, 0, 9, 4.4, "#f7fcfc"), rs_oval(0, 0, 7, 3, "#142842")), rs_l("M-92 60L-60 38M-108 72L-100 66", "#7fa9bd", 2))

h7_story <- risk_story("Czas życia kadłubów samolotu Comet (1952–1954)", list(
  list(name = "Pierwszy odrzutowiec pasażerski",
    text = "W 1952 roku brytyjski Comet zaczął latać jako pierwszy odrzutowy samolot pasażerski. Leciał wysoko, więc przed każdym lotem kabinę napompowywano, a po locie ciśnienie spadało. Dla kadłuba jeden lot to jeden cykl rozciągania i odprężania.",
    svg = rs_scene("h7-a", "Comet leci wysoko nad chmurami i wybrzeżem. W zbliżeniu przekrój kadłuba, który rozpiera ciśnienie w kabinie.",
      rs_box(0, 0, 800, 318, "#a9d3dd"), rs_p("M0 70Q220 54 430 74T800 60V318H0Z", "#c2e1e7"), rs_p("M0 140Q260 122 520 142T800 132V318H0Z", "#d6edf0"), rs_dots(92, 70, 40, "#ffce88"), rs_cloud(70, 104, .9), rs_cloud(330, 40, .55),
      rs_p("M0 236L120 222L260 232L400 220L560 236L800 222V318H0Z", "#609aa9"), rs_p("M0 246L90 232L210 240L330 232L380 246L300 262L420 282L380 318H0Z", "#94b8a6"),
      rs_p("M30 250L96 238L150 250L86 268Z", "#cfa77e"), rs_p("M150 250L214 243L270 256L200 270Z", "#5f9474"), rs_p("M86 270L196 272L170 300L60 296Z", "#f8e6bf"), rs_p("M210 272L290 264L360 288L250 304Z", "#7da08f"), rs_l("M0 276Q120 254 200 272T340 250", "#fffdf3", 3),
      rs_l("M470 252h60m60 14h70m-30-26h50M500 290h70m120 6h70", "#bce2e6", 3, `stroke-linecap` = "round"),
      rs_l("M10 138H112M34 152H126", "#fffdf3", 5, `stroke-linecap` = "round", opacity = .8),
      rs_at(318, 142, .h7_plane, sx = 1.06, rotate = -5),
      rs_cloud(130, 262, 1.5, "#fffdf3"), rs_cloud(470, 286, 1.7, "#f3fbfd"), rs_cloud(716, 270, 1.5, "#fffdf3"), rs_p("M0 300Q120 270 260 296T520 298T800 284V318H0Z", "#fffdf3"),
      rs_lens("h7-al", 670, 88, 66, "M452 126L540 116L604 104", rs_dots(0, 0, 47, "#537595"), rs_dots(0, 0, 42, "#fff3d6"), rs_p("M-41 10H41Q36 41 0 42Q-36 41-41 10Z", "#cfa77e"), rs_box(-41, 8, 82, 4, "#8a5a3b"),
        rs_box(c(-28, 14), -10, 14, 18, "#347789", 3), rs_box(c(-28, 14), -20, 14, 9, "#214d5f", 3), rs_l("M0-6V-28M-5-23L0-29L5-23M-4-2L-4-2M-8 0H-34M-29-5L-35 0L-29 5M8 0H34M29-5L35 0L29 5", "#c23b2e", 3, `stroke-linecap` = "round")),
      rs_card(556, 172, 224, "Jeden lot to jeden cykl", "napełnienie i spadek ciśnienia", "plain"), tag = "Londyn–Johannesburg, 1952")),
  list(name = "Dwie katastrofy",
    text = "10 stycznia 1954 roku Comet rozpadł się w powietrzu koło Elby po 1290 lotach. Po przerwie samoloty wróciły do służby, a 8 kwietnia drugi rozpadł się koło Neapolu po zaledwie 900. Zginęło łącznie 56 osób. Oba samoloty były prawie nowe.",
    svg = rs_scene("h7-b", "Po lewej statek ratowniczy wydobywa z morza fragment kadłuba koło Elby. Po prawej łódź szuka szczątków koło Neapolu, w tle Wezuwiusz.",
      rs_box(0, 0, 800, 318, "#d6edf0"), rs_cloud(130, 62, .9),
      rs_p("M0 158L52 120L96 136L150 92L214 130L262 112L330 150L430 164V190H0Z", "#7da08f"), rs_p("M150 92L214 130L262 112L330 150L430 164V190H190L176 140Z", "#5d8a7a"), rs_box(c(24, 38, 52, 66), c(158, 152, 160, 155), 11, c(20, 26, 18, 23), c("#fffdf3", "#f3cdb0", "#f8e6bf", "#fffdf3")), rs_p("M22 158l7-6 7 6ZM36 152l8-6 7 6ZM50 160l8-6 7 6ZM64 155l8-6 7 6Z", "#c4633f"),
      rs_box(0, 178, 460, 140, "#609aa9"), rs_l("M14 194h50m90 4h40m150-4h44M20 232h40m270 10h60", "#bce2e6", 3, `stroke-linecap` = "round"),
      # Statek ratowniczy z dźwigiem
      rs_l("M176 206V92M176 96L300 116M176 110L262 112M176 92L128 176", "#8a5a3b", 5, `stroke-linecap` = "round"), rs_l("M176 92L300 116M296 116V150", "#142842", 1.8),
      rs_box(84, 170, 66, 40, "#fffdf3", 2), rs_box(96, 148, 42, 24, "#fffdf3", 2), rs_box(c(101, 118), 154, 13, 9, "#365475"), rs_box(c(92, 108, 124), 182, 9, 9, "#365475", 5), rs_box(130, 148, 8, 24, "#adcbd8"), rs_box(142, 170, 8, 40, "#adcbd8"), rs_p("M104 148V126H122V148Z", "#d7633c"), rs_box(104, 126, 18, 7, "#142842"),
      rs_p("M54 206H250L228 246H78Z", "#24476a"), rs_p("M62 224H240L228 246H78Z", "#ad4935"), rs_l("M56 208H249", "#fffdf3", 3),
      rs_at(298, 178, rotate = -14, rs_p("M-44-22L30-26L44-12L36 2L46 14L-36 22L-46 8L-38-6Z", "#f7fcfc"), rs_p("M-44 6L42 2L46 14L-36 22L-46 8Z", "#adcbd8"), rs_box(c(-26, -4, 18), -14, 12, 12, "#24476a", 1), rs_l("M-38-6L44-12", "#24476a", 0)), rs_l("M276 194v14M298 200v16M320 190v14", "#bce2e6", 2.4, `stroke-dasharray` = "4 5"),
      rs_p("M0 250Q80 238 160 250T320 250T480 248V318H0Z", "#347789"),
      # Zatoka Neapolitańska
      rs_p("M452 0H800V318H392Z", "#f6d3a8"), rs_p("M446 40H800V150H424Z", "#fbe2bd"), rs_dots(540, 104, 28, "#fff3d6"),
      rs_p("M412 190L500 168L580 150L642 86L664 94L684 84L742 142L800 158V204H410Z", "#7a6a86"), rs_p("M684 84L742 142L800 158V204H700L676 130Z", "#5c5070"), rs_p("M650 84Q640 62 662 52Q656 36 676 28Q668 50 682 58Q690 74 676 88Z", "#fffdf3", opacity = .75),
      rs_box(seq(470, 780, 22), 178 + c(0, 5, -3, 3, 6, -2, 2, 5, -4, 1, 4, 0, 5, -2, 3), 18, 26, c("#fffdf3", "#f3cdb0", "#e2a878")), rs_p("M414 198H800V318H392Z", "#4a8396"), rs_l("M450 214h50m90 6h60m50-8h70M440 246h36m244 4h50", "#c7dfe2", 3, `stroke-linecap` = "round"),
      rs_at(560, 232, rs_box(-22, -30, 30, 24, "#fffdf3", 2), rs_box(-17, -25, 9, 8, "#365475"), rs_l("M14-8V-42M14-42L36-10", "#8a5a3b", 2.4), rs_p("M-50-8H54L42 12H-40Z", "#d7633c"), rs_p("M-46 2H48L42 12H-40Z", "#ad4935")),
      rs_at(690, 262, rs_p("M-13 0L-7-26H7L13 0Z", "#ad4935"), rs_p("M2-26H7L13 0H4Z", "#8a3528"), rs_box(-10, -14, 20, 5, "#fffdf3"), rs_dots(0, -32, 5, "#ffce88"), rs_oval(0, 0, 19, 5, "#24476a")),
      rs_p("M402 262Q480 250 560 262T720 262T800 258V318H392Z", "#28637a"), rs_p("M449 0H457L397 318H389Z", "#fffdf3"),
      rs_card(228, 22, 178, "1290 lotów", "Elba, 10 stycznia 1954"), rs_card(476, 22, 178, "900 lotów", "Neapol, 8 kwietnia 1954"), tag = "Morze Śródziemne, 1954")),
  list(name = "Próba w zbiorniku",
    text = "Śledczy zanurzyli cały kadłub innego Cometa w zbiorniku z wodą i napełniali go oraz opróżniali, jakby stale latał. Po około 3060 cyklach pękł przy narożniku okna. Przyczyną było zmęczenie metalu: mikropęknięcia rosły z każdym cyklem.",
    svg = rs_scene("h7-c", "Hala badawcza. Kadłub Cometa leży w wielkim zbiorniku z wodą, na pomoście stoją inżynierowie. W zbliżeniu pęknięcie przy narożniku okna.",
      rs_box(0, 0, 800, 318, "#bfd5d6"), rs_p("M0 0H800V22H0Z", "#537595"), rs_l("M0 22L50 52L100 22L150 52L200 22L250 52L300 22L350 52L400 22L450 52L500 22L550 52L600 22L650 52L700 22L750 52L800 22M0 54H800", "#7f9aa8", 4),
      rs_box(c(36, 156, 276, 396), 70, 84, 60, "#e6f3f2", 2), rs_l("M78 70v60M198 70v60M318 70v60M438 70v60M36 100h84M156 100h84M276 100h84M396 100h84", "#9fbcc2", 2.4),
      rs_box(0, 286, 800, 32, "#7f9aa8"), rs_box(0, 286, 800, 5, "#9fb4bd"),
      # Zbiornik
      rs_box(84, 142, 560, 146, "#365475", 5), rs_box(94, 142, 540, 136, "#8fc6d6"), rs_p("M94 152Q128 146 162 152T230 152T298 152T366 152T434 152T502 152T570 152T634 152V278H94Z", "#609aa9"), rs_p("M94 220H634V278H94Z", "#4a8396"),
      rs_box(c(200, 330, 460), 250, 34, 28, "#365475"), rs_at(362, 218, .h7_hull, sx = 1.18), rs_p("M94 160H634V278H94Z", "#609aa9", opacity = .2),
      rs_dots(c(120, 134, 126, 600, 612, 604, 590), c(250, 226, 200, 246, 214, 184, 170), c(4, 3, 5, 4, 5, 3, 4), "#d6edf0", .8),
      rs_box(c(84, 224, 364, 504, 634), 142, 10, 146, "#24476a"), rs_l("M84 142H644", "#24476a", 6),
      # Pomost i ludzie
      rs_stand(150, 138, .7, "#fffdf3", "#d8e2e2", "#365475", arm = "M2-78Q14-72 24-62"), rs_stand(196, 138, .68, "#d99a4e", "#b57d38", "#24476a", "#d79f74", "#142842", flip = TRUE), rs_l("M94 112H262M94 126H262M100 110V140M154 110V140M208 110V140M258 110V140", "#d7633c", 2.6),
      # Pompa z manometrem
      rs_l("M660 252H706V206M660 268H728", "#ad4935", 11), rs_box(690, 224, 88, 64, "#ad4935", 6), rs_box(746, 224, 32, 64, "#8a3528", 6), rs_dots(734, 206, 25, "#142842"), rs_dots(734, 206, 20, "#fffdf3"), rs_l("M720 212A15 15 0 0 1 748 212", "#537595", 3), rs_l("M734 210L743 196", "#c23b2e", 3, `stroke-linecap` = "round"),
      rs_lens("h7-cl", 574, 88, 66, "M452 194L490 160L520 128", rs_box(-66, -66, 132, 132, "#dfe9ec"), rs_l("M-66-40H66M-66 42H66M52-66V66", "#adcbd8", 2), rs_dots(c(seq(-56, 56, 14), seq(-56, 56, 14)), rep(c(-46, 48), each = 9), 1.8, "#8fa9b5"), rs_box(-38, -26, 58, 54, "#8fa9b5", 5), rs_box(-32, -20, 46, 42, "#24476a", 3), rs_p("M-32-20H-4L-24 22H-32Z", "#365475"), rs_l("M16-24L24-31L23-39L35-44L38-55L50-62", "#c23b2e", 4, `stroke-linejoin` = "round")),
      rs_card(296, 66, 200, "Pęknięcie kadłuba", "po około 3060 cyklach"), tag = "Farnborough, 1954")),
  list(name = "Cztery czasy życia",
    text = "Wcześniej producent badał kadłub, który wytrzymał 16 000 cykli. Ten egzemplarz przeszedł jednak najpierw próbę podwójnym ciśnieniem, a ona wzmocniła narożniki okien. Jeden dobry wynik nie powiedział, kiedy pękną samoloty na liniach.",
    svg = local({
      x0 <- 300; w <- 388 * h7_cycles / 16000; y <- 34 + 0:3 * 60
      rs_diagram("Paski czasu życia: 16 000, około 3060, 1290 i 900 cykli.",
        paste(vapply(1:4, function(i) rs_at(66, y[i] + 21, if (i <= 2) .h7_hull else .h7_plane, sx = .25), ""), collapse = ""),
        rs_text(136, y + 19, c("Test producenta", "Test w zbiorniku", "Samolot koło Elby", "Samolot koło Neapolu"), 15, weight = 700, anchor = "start"),
        rs_text(136, y + 37, c("po próbie podwójnym ciśnieniem", "kadłub z linii lotniczej", "10 stycznia 1954", "8 kwietnia 1954"), 12, "var(--upwr-ink-subtle)", 400, "start"),
        rs_box(x0 + 20, y + 4, w, 34, c("#adcbd8", "#609aa9", "#d98d88", "#d98d88"), 3), rs_text(x0 + 32 + w, y + 27, c("16 000", "ok. 3060", "1290", "900"), 18, weight = 700, anchor = "start"),
        rs_text(x0 + 20, 296, "liczba cykli do pęknięcia kadłuba", 14, "var(--upwr-ink-subtle)", 400, "start"))
    }))
))
