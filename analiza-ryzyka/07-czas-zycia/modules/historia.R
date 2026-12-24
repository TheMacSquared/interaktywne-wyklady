# Historia na otwarcie wykładu 07: samoloty Comet (rozdział 01).
# Narzędzia: R/risk_story.R.
#
# Źródła faktów: FAA Lessons Learned, „De Havilland DH-106 Comet 1” (1290, 900,
# ok. 3060 i 16 000 cykli, wpływ próby nadciśnieniowej); A. Evans (Aerossurance),
# „Common Comet Misconceptions” (daty i liczba ofiar).

# Comet z boku, dziób w prawo; punkt (0, 0) w środku kadłuba.
.h7_body <- "M-190-6Q-150-30-60-32H110Q176-30 206-4Q208 6 192 12Q150 28 80 28H-60Q-130 24-190 2Z"
.h7_plane <- function(x, y, scale = 1, wings = TRUE) rs_group(x, y, scale = scale,
  if (wings) rs_path("M-176-10L-214-78H-184L-126-26Z", "#2f5673") else "",
  rs_path(.h7_body, rs_cream), rs_path("M-186 0H200", stroke = "#2f5673", `stroke-width` = 5),
  rs_rect(seq(-72, 96, 28), -21, 15, 13, "#5b93ab", rx = 2.5, sw = 1.6),
  rs_path("M160-21H178L190-9H160Z", "#5b93ab"),
  if (wings) paste0(rs_path("M36 10L-62 74H-104L-50 10Z", "#c3d2d6"), rs_path("M-162 0L-206 22H-226L-190-2Z", "#c3d2d6")) else "")

h7_cycles <- c(16000, 3060, 1290, 900)

h7_story <- risk_story("Czas życia kadłubów samolotu Comet (1952–1954)", list(
  list(name = "Pierwszy odrzutowiec pasażerski",
    text = "W 1952 roku brytyjski Comet zaczął latać jako pierwszy odrzutowy samolot pasażerski. Leciał wysoko, więc przed każdym lotem kabinę napompowywano, a po locie ciśnienie spadało. Dla kadłuba jeden lot to jeden cykl rozciągania i odprężania.",
    svg = risk_story_svg("Samolot Comet leci nad chmurami.",
      rs_bg("#9cc7d6"), rs_circle(690, 60, 26, "#ffdd90", "none", 0),
      rs_flat("M0 236Q60 200 130 222Q190 184 270 216Q350 190 420 222Q500 188 580 218Q660 192 720 222Q770 206 800 216V300H0Z", rs_cream),
      .h7_plane(400, 118, 1.15), rs_label("Jeden lot to jeden cykl ciśnienia"))),
  list(name = "Dwie katastrofy",
    text = "10 stycznia 1954 roku Comet rozpadł się w powietrzu koło Elby po 1290 lotach. Po przerwie samoloty wróciły do służby, a 8 kwietnia drugi rozpadł się koło Neapolu po zaledwie 900. Zginęło łącznie 56 osób. Oba samoloty były prawie nowe.",
    svg = risk_story_svg("Dwie boje na morzu w miejscach katastrof, podpisane liczbą lotów.",
      rs_bg("#c9d6da"), rs_flat("M0 128L70 96L150 128L240 84L340 128H800V300H0Z", "#8aa3a5"),
      rs_flat("M0 128H800V300H0Z", "#3f7d96"),
      rs_path("M60 226q18-8 36 0t36 0M330 212q18-8 36 0t36 0M660 230q18-8 36 0t36 0", stroke = "#7fb2c2"),
      paste(mapply(function(x, l1, l2) paste0(
        rs_path(sprintf("M%g 206L%g 160H%gL%g 206Z", x - 24, x - 9, x + 9, x + 24), rs_red),
        rs_line(x, 160, x, 146), rs_circle(x, 142, 5, rs_gold),
        rs_rect(x - 82, 48, 164, 66, rs_cream, rx = 6, sw = 1.6),
        rs_text(x, 74, l1, 18, weight = 700), rs_text(x, 99, l2, 15, weight = 400)),
        c(230, 570), c("1290 lotów", "900 lotów"), c("Elba, 10 stycznia", "Neapol, 8 kwietnia")), collapse = ""),
      rs_label("Dwa samoloty, dwa różne czasy życia"))),
  list(name = "Próba w zbiorniku",
    text = "Śledczy zanurzyli cały kadłub innego Cometa w zbiorniku z wodą i napełniali go oraz opróżniali, jakby stale latał. Po około 3060 cyklach pękł przy narożniku okna. Przyczyną było zmęczenie metalu: mikropęknięcia rosły z każdym cyklem.",
    svg = risk_story_svg("Kadłub samolotu w zbiorniku z wodą, pęknięcie przy narożniku okna.",
      rs_bg("#e4d6c3"), rs_rect(130, 40, 540, 200, "#7fb2c2", rx = 4, sw = 5),
      rs_flat("M133 62q20-8 41 0t41 0t41 0t41 0t41 0t41 0t41 0t41 0t41 0t41 0t41 0t41 0t42 0V43H133Z", "#dfeaec"),
      .h7_plane(392, 150, 1.12, wings = FALSE),
      rs_path("M436 142l9 12l-5 9l12 9l-4 9", stroke = rs_red, `stroke-width` = 4),
      rs_circle(443, 158, 32, "none", rs_red, 3),
      rs_path("M40 96H130M40 200H130", stroke = "#5d6f7c", `stroke-width` = 13),
      rs_label("Pęknięcie po około 3060 cyklach"))),
  list(name = "Cztery czasy życia",
    text = "Wcześniej producent badał kadłub, który wytrzymał 16 000 cykli. Ten egzemplarz przeszedł jednak najpierw próbę podwójnym ciśnieniem, a ona wzmocniła narożniki okien. Jeden dobry wynik nie powiedział, kiedy pękną samoloty na liniach.",
    svg = {
      x0 <- 290; w <- 400 * h7_cycles / 16000; y <- 38 + 0:3 * 53
      lab <- c("Test producenta", "Test w zbiorniku", "Samolot koło Elby", "Samolot koło Neapolu")
      risk_story_svg("Paski czasu życia: 16 000, około 3060, 1290 i 900 cykli.",
        rs_bg("#e6eff0"), rs_text(x0 - 18, y + 23, lab, 16, anchor = "end"),
        rs_rect(x0, y, w, 34, c("#b9c7cc", "#5b93ab", "#d0766c", "#d0766c")),
        rs_text(x0 + w + 12, y + 23, c("16 000", "ok. 3060", "1290", "900"), 17, weight = 700, anchor = "start"),
        rs_label("Liczba cykli do pęknięcia kadłuba"))
    })
))
