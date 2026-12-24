# Historia na otwarcie wykładu 00: sondaż „Literary Digest” (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: D. Lusinchi, „«President» Landon and the 1936 Literary Digest
# Poll”, Social Science History, 2012: ok. 10 mln kart, prawie 2.4 mln odpowiedzi,
# prognoza 54% : 41%, wynik Roosevelta 61%, karty odesłała mniej więcej co trzecia
# osoba popierająca Landona i co piąta popierająca Roosevelta.

source(file.path(project_root, "R", "story_illustrations.R"), local = TRUE)

.h0_mail <- function(x, y, s = 1, angle = 0) rs_at(x, y, sx = s, rotate = angle,
  rs_box(-24, -15, 48, 32, "#c59b67", 2), rs_box(-24, -17, 48, 31, st_paper, 2),
  rs_p("M-24-15L0 6L24-15L0 0Z", "#d3b88a"))

h_digest <- lc_story("Sondaż tygodnika „Literary Digest” (1936)", list(
  list(name = "Dziesięć milionów kart",
    text = "Jesienią 1936 roku Amerykanie wybierali prezydenta. Tygodnik „Literary Digest” rozesłał około 10 milionów kart z pytaniem, na kogo zagłosują. Adresy brano między innymi ze spisów właścicieli telefonów i samochodów.",
    svg = rs_scene("s0-a", "Listonosz z torbą pełną kart idzie ulicą amerykańskiego miasteczka. W zbliżeniu karta do głosowania.",
      rs_coast, rs_dots(155, 67, 45, "#ffd289"),
      rs_p("M0 160Q95 75 252 137T540 128T800 153V248H0Z", "#699795"),
      rs_series(0:4, function(i) rs_at(172 * i - 12, 240,
        rs_box(0, -87, 155, 87, c("#f5d6a0", "#ce774e")[1 + i %% 2]),
        rs_box(110, -136, 18, 46, "#9e5041"), rs_p("M-9-83L50-135H130L165-83Z", "#365475"),
        rs_p("M-9-83L50-135L108-83Z", st_ink), rs_box(c(12, 62, 115), -67, 25, c(34, 67, 34), "#34536a"),
        rs_box(c(15, 118), -64, 18, 13, "#fff1bd"))),
      rs_box(0, 240, 800, 78, "#e4ae76"), rs_box(0, 261, 800, 57, "#70868f"),
      rs_series(c(48, 475, 743), function(x) rs_at(x, 253,
        rs_dots(c(-28, 23, 0), c(-94, -106, -144), c(46, 45, 52), c("#ca5f39", "#eb913b", "#ffba4b")),
        rs_p("M-8 0L-3-81L-30-110L-3-91L0-153L4-97L33-127L4-83L9 0Z", "#663638"))),
      rs_at(272, 152, sx = 1.58, rs_profile("#537595", "#203653", mood = "smile"),
        rs_p("M-34-62Q-54-94 15-91L50-80L40-58Z", "#325478"),
        rs_p("M-29-64L43-69L62-56L-24-53Z", st_ink), rs_dots(23, -73, 6, st_gold),
        rs_l("M-36 8L24 96", "#754033", 13),
        .h0_mail(57, 57, 1.7, 12), .h0_mail(24, 55, 1.6, -13),
        rs_p("M-8 55L96 65L89 124H-18Z", "#854733"), rs_p("M-8 55L96 65L90 89L-10 78Z", "#bd7443"),
        rs_box(36, 76, 11, 20, st_gold), st_arm("#416688")),
      rs_lens("postcard", 630, 133, 111, "M383 235L538 187",
        rs_box(-112, -112, 224, 224, st_paper), rs_text(0, -52, "Literary Digest", 20, st_rust, 700),
        rs_l("M-82-36H82M-74-17h17v17h-17ZM-74 23h17v17h-17Z", st_ink),
        rs_text(-42, c(-2, 39), c("Landon", "Roosevelt"), 18, st_ink, 600, "start")),
      rs_card(498, 238, 264, "10 mln wysłanych kart", type = "plain"), tag = "USA, jesień 1936")),
  list(name = "Pewna prognoza",
    text = "Wróciło prawie 2.4 miliona kart, znacznie więcej niż w jakimkolwiek zwykłym sondażu. Według nich Alf Landon miał dostać 54% głosów, a urzędujący prezydent Franklin Roosevelt 41%. Przy takiej liczbie odpowiedzi trudno było wątpić.",
    svg = rs_scene("s0-b", "Redakcja tygodnika. Między stosami odesłanych kart redaktor trzyma gazetę z prognozą: Landon 54%, Roosevelt 41%.",
      rs_box(0, 0, 800, 318, "#254656"), st_window(50, 270),
      st_shelf(540, 96, 14), st_shelf(540, 184, 14),
      rs_at(283, 140, sx = 1.47, rs_profile("#457875", "#203653", "#58403b", glasses = TRUE, mood = "pleased"),
        rs_p("M-12 36L0 25L14 38L0 44Z", st_rust)),
      st_desk(252),
      rs_at(405, 50, rotate = 5, rs_box(6, 6, 222, 209, st_ink), rs_box(0, 0, 222, 209, st_paper),
        rs_text(111, 34, "Literary Digest", 23, st_rust, 700), rs_l("M13 44H209M13 49H209", st_ink),
        rs_text(111, 77, "PROGNOZA", 16, st_ink), rs_text(20, c(115, 150), c("Landon", "Roosevelt"), 19, st_ink, 600, "start"),
        rs_text(203, c(115, 150), c("54%", "41%"), 23, st_ink, 700, "end"), rs_box(19, c(168, 177, 186), 184, 4, "#c6bda8")),
      rs_at(257, 154, sx = 1.35, st_arm("#346261")),
      rs_series(c(55, 139, 650, 735), function(x) rs_series(0:(8 + x %% 8), function(j)
        .h0_mail(x, 269 - j * 9, 1.56, (j * 7) %% 13 - 6))),
      rs_card(20, 26, 201, "2.4 mln odpowiedzi", type = "plain"), tag = "Redakcja „Literary Digest”")),
  list(name = "Wynik wyborów",
    text = "Roosevelt nie przegrał, tylko wygrał z ogromną przewagą. Dostał 61% głosów, o 20 punktów procentowych więcej, niż zapowiadał tygodnik.",
    svg = rs_diagram("Dwa paski poparcia Roosevelta: prognoza 41%, wynik wyborów 61%.",
      st_compare("Poparcie dla Franklina Roosevelta", c("Prognoza tygodnika", "Wynik wyborów"), c(41, 61), "%", c("#537595", st_teal)),
      rs_text(760, 42, "+20 p.p.", 25, weight = 700, anchor = "end"))),
  list(name = "Kto odesłał kartę",
    text = "Późniejsze badania pokazały, że kartę odesłał mniej więcej co trzeci zwolennik Landona i tylko co piąty zwolennik Roosevelta. Miliony odpowiedzi opisywały więc tych, którym chciało się odpisać, a nie wszystkich wyborców.",
    svg = rs_diagram("Dwa rzędy po piętnaście sylwetek z kopertami. Wśród zwolenników Landona kartę odesłało pięć osób, wśród zwolenników Roosevelta trzy.",
      rs_series(1:2, function(i) rs_at(0, 26 + 151 * (i - 1),
        rs_text(23, 0, c("Zwolennicy Landona", "Zwolennicy Roosevelta")[i], 18, weight = 700, anchor = "start"),
        rs_text(777, 0, c("Odpisała co trzecia osoba", "Odpisała co piąta osoba")[i], 16, anchor = "end"),
        rs_series(1:15, function(j) {
          sent <- j %% c(3, 5)[i] == 0
          col <- if (sent) c(st_rust, st_teal)[i] else "#96acb9"
          rs_at(50 * j, 65, rs_dots(0, -20, 12, col), rs_p("M-20 24V6Q-20-6 0-5Q20-6 20 6V24Z", col),
            if (sent) .h0_mail(0, 27, .88, -7))
        })))))
))
