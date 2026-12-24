# Historia na otwarcie wykładu 00: sondaż „Literary Digest” (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: D. Lusinchi, „«President» Landon and the 1936 Literary Digest
# Poll”, Social Science History, 2012: ok. 10 mln kart, prawie 2.4 mln odpowiedzi,
# prognoza 54% : 41%, wynik Roosevelta 61%, karty odesłała mniej więcej co trzecia
# osoba popierająca Landona i co piąta popierająca Roosevelta.

.h0_envelope <- function(fill = "#fffdf3", shade = "#d9c9a5") paste0(
  rs_box(-22, -15, 44, 30, fill, 2), rs_l("M-22-14L0 4L22-14", shade, 2.4), rs_box(11, 4, 7, 7, "#ad4935", 1))
.h0_pile <- function(n, cols, dx = 40, dy = 21) rs_series(seq_len(n) - 1, function(i)
  rs_at((i %% cols) * dx + (i %/% cols %% 2) * 14, -(i %/% cols) * dy, .h0_envelope(), rotate = (i * 47) %% 23 - 11))
.h0_cap <- function(fill, shade) paste0(rs_p("M-31-56Q-34-91 8-92Q44-90 43-63L38-52Z", fill), rs_p("M-31-60H46L62-49H-28Z", shade))

.h0_house <- function(x, w, h, wall, roof) rs_at(x, 232, rs_box(0, -h, w, h, wall), rs_p(sprintf("M-7 %gL%g %gL%g %gZ", -h, w / 2, -h - 38, w + 7, -h), roof),
  rs_box(c(12, w - 32), -h + 16, 20, 24, "#ffe5ac", 1), rs_box(w / 2 - 9, -38, 18, 38, "#8a4b3b"), rs_dots(w / 2 + 5, -18, 1.6, "#ffce88"))

h_digest <- lc_story("Sondaż tygodnika „Literary Digest” (1936)", list(
  list(name = "Dziesięć milionów kart",
    text = "Jesienią 1936 roku Amerykanie wybierali prezydenta. Tygodnik „Literary Digest” rozesłał około 10 milionów kart z pytaniem, na kogo zagłosują. Adresy brano między innymi ze spisów właścicieli telefonów i samochodów.",
    svg = rs_scene("s0-a", "Listonosz z torbą pełną kart idzie ulicą amerykańskiego miasteczka. W zbliżeniu karta do głosowania.",
      rs_box(0, 0, 800, 318, "#f6dcb0"), rs_dots(118, 74, 44, "#ffce88"), rs_cloud(330, 70, 1.1, "#fff6e0"), rs_cloud(706, 54, 1, "#fff6e0"),
      rs_p("M0 196Q180 150 380 186T800 160V318H0Z", "#94b8a6"),
      .h0_house(28, 104, 86, "#fffdf3", "#ad4935"), .h0_house(166, 92, 74, "#adcbd8", "#365475"), .h0_house(454, 98, 80, "#e9ac76", "#7c3f3a"), .h0_house(680, 104, 90, "#fffdf3", "#365475"),
      rs_box(0, 232, 800, 86, "#cfb492"), rs_p("M0 258H800V318H0Z", "#8f8478"), rs_l("M0 288H800", "#f8e6bf", 4, `stroke-dasharray` = "34 26"),
      rs_box(66, 196, 6, 46, "#5d4030"), rs_p("M44 196V180Q44 168 56 168H84Q96 168 96 180V196Z", "#365475"), rs_box(92, 160, 4, 20, "#ad4935"), rs_box(92, 160, 14, 9, "#ad4935"),
      rs_at(334, 196, rs_profile("#365475", "#203653", hair = "#844932", mood = "pleased"), .h0_cap("#365475", "#142842"),
        rs_l("M-40 14L34 106", "#8a4b3b", 9), rs_p("M4 78H78V123H4Z", "#a8623f"), rs_at(24, 72, .h0_envelope(), rotate = -14, sx = .8), rs_at(52, 70, .h0_envelope(), rotate = 11, sx = .8), rs_p("M2 78H80V100L41 110L2 100Z", "#8a4b3b")),
      rs_lens("s0-card", 608, 104, 84, "M392 262L540 152", rs_box(-90, -90, 180, 180, "#d6edf0"),
        rs_at(0, 0, rs_box(-56, -46, 112, 92, "#fffdf3", 3), rs_text(0, -24, "Na kogo zagłosujesz?", 10.5, "#142842", 700),
          rs_l("M-44-13H44", "#cfa77e", 1.6), rs_box(-42, -1, 13, 13, "#fff"), rs_l("M-42-1H-29V12H-42ZM-42 20H-29V33H-42Z", "#365475", 1.8), rs_l("M-39 25L-36 30L-28 17", "#ad4935", 3),
          rs_text(-22, 10, "Landon", 12, "#142842", 600, "start"), rs_text(-22, 31, "Roosevelt", 12, "#142842", 600, "start"), rotate = -4)),
      tag = "USA, jesień 1936")),
  list(name = "Pewna prognoza",
    text = "Wróciło prawie 2.4 miliona kart, znacznie więcej niż w jakimkolwiek zwykłym sondażu. Według nich Alf Landon miał dostać 54% głosów, a urzędujący prezydent Franklin Roosevelt 41%. Przy takiej liczbie odpowiedzi trudno było wątpić.",
    svg = rs_scene("s0-b", "Redakcja tygodnika. Między stosami odesłanych kart redaktor trzyma gazetę z prognozą: Landon 54%, Roosevelt 41%.",
      rs_box(0, 0, 800, 318, "#214d5f"), rs_p("M0 0H800V70L0 190Z", "#2d6072"),
      rs_box(40, 24, 210, 138, "#adcbd8"), rs_p("M40 162V118L70 104V70H98V112L124 98V52H152V104L184 90V122L214 78V110L250 100V162Z", "#5b8397"), rs_l("M40 24H250V162H40ZM145 24V162M40 92H250", "#8a5a42", 7),
      rs_box(0, 244, 800, 74, "#7c4a36"), rs_box(0, 238, 800, 9, "#a8623f"),
      rs_at(44, 226, .h0_pile(24, 6)), rs_at(588, 226, .h0_pile(20, 5)), rs_at(616, 142, .h0_pile(3, 3)),
      rs_at(332, 128, rs_profile("#fffdf3", "#c4d4d6", hair = "#142842", glasses = TRUE, mood = "pleased"), rs_l("M-34 20L-22 118", "#8d3942", 9), rs_p("M-6 22H8L12 92L2 104L-8 92Z", "#8d3942")),
      rs_at(480, 158, rs_box(-92, -64, 184, 142, "#d9c9a5", 2), rs_box(-96, -68, 184, 142, "#fff8e4", 2), rs_text(-4, -44, "PROGNOZA WYBORCZA", 14, "#142842", 700), rs_l("M-84-34H76", "#142842", 2),
        rs_box(-80, -14, 108, 20, "#ad4935", 2), rs_text(-76, 2, "Landon", 13, "#fffdf3", 600, "start"), rs_text(38, 3, "54%", 18, "#142842", 700, "start"),
        rs_box(-80, 16, 82, 20, "#365475", 2), rs_text(-76, 31, "Roosevelt", 13, "#fffdf3", 600, "start"), rs_text(38, 33, "41%", 18, "#142842", 700, "start"), rs_l("M-80 50H70M-80 60H34", "#c9b88f", 2.5), rotate = 3),
      rs_dots(c(388, 574), c(196, 206), 10, "#f7b77f"),
      rs_card(556, 16, 226, "2.4 mln odpowiedzi", "z 10 mln wysłanych kart", "plain"), tag = "Redakcja „Literary Digest”")),
  list(name = "Wynik wyborów",
    text = "Roosevelt nie przegrał, tylko wygrał z ogromną przewagą. Dostał 61% głosów, o 20 punktów procentowych więcej, niż zapowiadał tygodnik.",
    svg = rs_diagram("Dwa paski poparcia Roosevelta: prognoza 41%, wynik wyborów 61%.",
      rs_text(40, 40, "Głosy na Roosevelta", 18, weight = 700, anchor = "start"),
      rs_series(1:2, function(i) rs_at(0, c(104, 194)[i], rs_text(222, 6, c("prognoza tygodnika", "wynik wyborów")[i], 16, anchor = "end"),
        rs_box(240, -23, 450, 46, "#8fa9b5", 3, .25), rs_box(240, -23, c(41, 61)[i] * 4.5, 46, c("#8fa9b5", "#347789")[i], 3),
        rs_text(228 + c(41, 61)[i] * 4.5, 8, c("41%", "61%")[i], 24, c("#142842", "#fffdf3")[i], 700, "end"))),
      rs_l("M465 66V232", "var(--upwr-ink-soft)", 2, `stroke-dasharray` = "6 5"), rs_text(465, 54, "połowa głosów", 14, "var(--upwr-ink-soft)"),
      rs_l("M424.5 252V268H514.5V252", "#ad4935", 2.5), rs_text(470, 294, "pomyłka: 20 punktów procentowych", 16, weight = 700))),
  list(name = "Kto odesłał kartę",
    text = "Późniejsze badania pokazały, że kartę odesłał mniej więcej co trzeci zwolennik Landona i tylko co piąty zwolennik Roosevelta. Miliony odpowiedzi opisywały więc tych, którym chciało się odpisać, a nie wszystkich wyborców.",
    svg = rs_diagram("Dwa rzędy po piętnaście sylwetek z kopertami. Wśród zwolenników Landona kartę odesłało pięć osób, wśród zwolenników Roosevelta trzy.",
      rs_series(1:2, function(i) {
        k <- c(5, 3)[i]; x <- 236 + 35 * (0:14); y <- c(118, 252)[i]
        paste0(rs_text(206, y - 32, c("zwolennicy", "zwolennicy")[i], 15, anchor = "end"), rs_text(206, y - 12, c("Landona", "Roosevelta")[i], 17, weight = 700, anchor = "end"),
          rs_icon(x, y, ifelse(seq_len(15) <= k, c("#ad4935", "#347789")[i], "#b9c6cc"), 1.75),
          rs_series(seq_len(k), function(j) rs_at(x[j], y - 70, .h0_envelope("#fff8e4", "#c79a5b"), sx = .56)),
          rs_text(236 + 35 * k, y - 65, c("kartę odesłał co trzeci", "kartę odesłał co piąty")[i], 15, anchor = "start"))
      }), rs_text(400, 298, "wartości zaokrąglone", 13, "var(--upwr-ink-soft)", 400)))
))
