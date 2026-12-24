# Historia na otwarcie wykładu 01: Titanic (rozdział 00). Narzędzia: R/risk_story.R.
#
# Źródła faktów: British Wreck Commissioner's Inquiry, „Findings of the Court”
# (1912); Law Library of Congress, „Failure to Update the Law: A Titanic Mistake”.

.h1_sky <- paste0(rs_bg("#1b3049"), rs_stars(34, 150))
.h1_sea <- paste0(rs_flat("M0 186Q100 178 200 186T400 186T600 186T800 186V300H0Z", "#1f4a63"),
  rs_path("M20 222q18-8 36 0t36 0M250 238q18-8 36 0t36 0M610 226q18-8 36 0t36 0M470 212q14-6 28 0t28 0", stroke = "#4d7f93"))
# Góra lodowa z częścią podwodną.
.h1_ice <- function(x) rs_group(x, 0,
  rs_flat("M-88 188L-70 236L-12 258L52 244L96 188Z", "#7fb2c2", .45),
  rs_path("M-84 188L-60 132L-38 140L-10 82L22 108L40 98L72 150L92 188Z", "#e6f3f5"),
  rs_flat("M-10 82L22 108L6 188H-30L-22 140Z", "#bcdbe3"))
# Parowiec: kadłub, nadbudówki, cztery kominy, światła. Punkt (0, 0) na linii wody.
.h1_ship <- function(x, y, rotate = 0, scale = 1, lights = TRUE) rs_group(x, y, rotate = rotate, scale = scale,
  rs_path("M-20-82V-44M150-92V-44", stroke = "#e9dfc6"),
  paste(vapply(c(20, 56, 92, 128), function(k) paste0(
    rs_path(sprintf("M%g-46L%g-88H%gL%g-46Z", k, k + 4, k + 22, k + 20), "#d99a55"),
    rs_rect(k + 3.5, -88, 19, 9, "#24394b")), ""), collapse = ""),
  rs_rect(-6, -52, 170, 14, rs_cream), rs_rect(-22, -39, 202, 14, rs_cream),
  rs_path("M-66-26H214L200 12H-44Z", "#24394b"), rs_path("M-47 4H203", stroke = "#a94438", `stroke-width` = 5),
  rs_circle(seq(-34, 190, 16), -13, 2.4, if (lights) rs_gold else "#5d6f7c", "none", 0),
  rs_circle(seq(-12, 172, 14), -32, 2, if (lights) rs_gold else "#5d6f7c", "none", 0))
# Człowiek jako pionek (100 osób).
.h1_person <- function(x, y, color) paste0(rs_circle(x, y, 9, color),
  rs_path(sprintf("M%g %gQ%g %g %g %gT%g %gV%gH%gZ", x - 14, y + 34, x - 13, y + 13, x, y + 12, x + 14, y + 34, y + 38, x - 14), color))

h1_story <- risk_story("Katastrofa Titanica (1912)", list(
  list(name = "Ostrzeżenia o lodzie",
    text = "14 kwietnia 1912 roku Titanic płynął nocą przez północny Atlantyk. Radio przekazywało ostrzeżenia o lodzie na trasie, ale statek nie zwolnił: płynął około 22 węzłów. Lód był groźny, lecz sam w sobie nikomu jeszcze nie zaszkodził.",
    svg = risk_story_svg("Oświetlony parowiec płynie nocą w stronę odległej góry lodowej.",
      .h1_sky, rs_group(690, 74, scale = .6, .h1_ice(0)), .h1_sea,
      .h1_ship(190, 206), rs_label("Prędkość około 22 węzłów mimo ostrzeżeń"))),
  list(name = "Zderzenie",
    text = "O 23.40 obserwator zauważył górę lodową na wprost statku. Na zatrzymanie albo pełny skręt było już za późno. Burta otarła się o lód i woda zaczęła wlewać się do kolejnych przedziałów.",
    svg = risk_story_svg("Parowiec ociera się burtą o górę lodową.",
      .h1_sky, .h1_ice(560), .h1_sea, .h1_ship(312, 206),
      rs_path("M512 176l14-14M520 190l20-6M506 164l4-18", stroke = "#ffcf73", `stroke-width` = 4),
      rs_label("14 kwietnia 1912, godzina 23.40"))),
  list(name = "Zatonięcie",
    text = "Statek zatonął po dwóch godzinach i czterdziestu minutach. Na pokładzie było ponad 2200 osób, a ocalało 712. Ta sama góra lodowa bez statku w pobliżu nie spowodowałaby żadnej straty.",
    svg = risk_story_svg("Parowiec tonie, przechylony dziobem w dół. Obok odpływają szalupy.",
      .h1_sky, .h1_ship(330, 192, rotate = 17),
      .h1_ice(720), .h1_sea,
      paste(vapply(list(c(110, 214), c(210, 238), c(620, 240)), function(k) rs_group(k[1], k[2],
        rs_circle(c(-18, -6, 6, 18), -8, 5, "#edb178"), rs_path("M-34-4H34L24 12H-24Z", rs_cream)), ""), collapse = ""),
      rs_label("Ocalało 712 z ponad 2200 osób"))),
  list(name = "Miejsca w szalupach",
    text = "W szalupach było 1178 miejsc, czyli dla mniej więcej połowy ludzi na pokładzie. Statek spełniał przepisy, bo liczba łodzi zależała od tonażu, a najwyższy próg obejmował wszystkie statki powyżej 10 000 ton. Zgodność z przepisem nie mówiła, co się stanie, gdy szalupy będą potrzebne wszystkim naraz.",
    svg = risk_story_svg("Dwadzieścia dwie sylwetki, każda oznacza 100 osób. Dla dwunastu wystarczało miejsc w szalupach, dla dziesięciu nie.",
      rs_bg("#e6eff0"),
      paste(vapply(0:21, function(i) .h1_person(100 + (i %% 11) * 60, 72 + (i %/% 11) * 92,
        if (i < 12) "#5aa08c" else "#d0766c"), ""), collapse = ""),
      rs_circle(218, 232, 7, "#5aa08c"), rs_text(234, 237, "miejsce w szalupie", 15, anchor = "start"),
      rs_circle(430, 232, 7, "#d0766c"), rs_text(446, 237, "brak miejsca", 15, anchor = "start"),
      rs_label("Jedna sylwetka to 100 osób")))
))
