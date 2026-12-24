# Historia na otwarcie wykładu 09: geny zamienione w daty (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: M. Ziemann, Y. Eren, A. El-Osta, „Gene name errors are widespread
# in the scientific literature”, Genome Biology, 2016 (704 z 3597 artykułów);
# E. Bruford i in., „Guidelines for human gene nomenclature”, Nature Genetics,
# 2020 (MARCH1 → MARCHF1, SEPT1 → SEPTIN1).

.h9_sheet <- function(x, y, genes, bad = integer(), w = 210, title = "gen") rs_at(x, y, rs_box(0, 0, w, 30 + 30 * length(genes), "#ffffff", 3), rs_box(0, 0, w, 30, "#347789", 3), rs_box(0, 0, 34, 30 + 30 * length(genes), "#dfe9ec"),
  rs_text(46, 20, title, 14, "#fffdf3", 700, "start"),
  rs_series(seq_along(genes), function(i) paste0(if (i %in% bad) rs_box(35, 30 * i + 1, w - 36, 28, "#f8d5c9"), rs_text(17, 30 * i + 20, i, 12, "#5b6b76", 400), rs_text(46, 30 * i + 20, genes[i], 15, if (i %in% bad) "#8f2f1f" else "#1f2a36", if (i %in% bad) 700 else 400, "start"))),
  rs_l(paste0("M0 ", 30 * seq_along(genes), "H", w, collapse = ""), "#c9d6db", 1.2))
.h9_helix <- function(x, y, s = 1) rs_at(x, y, rs_series(0:8, function(i) { a <- 22 * sin(i * pi / 4); rs_l(sprintf("M%g %gH%g", -a, i * 18, a), c("#ffce88", "#ef9fa0", "#adcbd8")[i %% 3 + 1], 5) }),
  rs_l(paste0("M", paste(round(22 * sin(0:32 * pi / 16), 1), 0:32 * 4.5, collapse = "L")), "#609aa9", 6), rs_l(paste0("M", paste(round(-22 * sin(0:32 * pi / 16), 1), 0:32 * 4.5, collapse = "L")), "#d7633c", 6), sx = s)

h_genes <- lc_story("Geny zamienione w daty (2016–2020)", list(
  list(name = "Lista genów",
    text = "Biolodzy przechowują wyniki badań w arkuszach, a geny zapisują krótkimi symbolami. Dwa z nich to SEPT2 i MARCH1.",
    svg = rs_scene("s9-a", "Biolożka w laboratorium wpisuje do arkusza symbole genów, między innymi SEPT2 i MARCH1.",
      rs_box(0, 0, 800, 318, "#cfe0dc"), rs_p("M0 0H800V40L0 160Z", "#dcebe7"), rs_box(34, 30, 170, 190, "#365475", 4), .h9_helix(80, 50, 1.04), .h9_helix(156, 50, 1.04),
      rs_at(300, 166, rs_profile("#fffdf3", "#c4d4d6", hair = "#472733", glasses = TRUE, mood = "focused"), rs_p("M-32-46Q-46-10-32 16L-14 8L-18-42Z", "#472733"), rs_p("M14 44L92 66L90 82L20 78Z", "#fffdf3"), rs_dots(94, 75, 8, "#f7b77f"), sx = 1.05),
      rs_box(0, 256, 800, 62, "#8fa9b5"), rs_box(0, 250, 800, 9, "#eef3f4"),
      rs_box(446, 20, 280, 198, "#2f3a40", 8), rs_box(456, 30, 260, 178, "#eef3f4", 3), .h9_sheet(470, 38, c("TP53", "SEPT2", "BRCA1", "MARCH1"), w = 232), rs_box(570, 218, 32, 24, "#7d929e"), rs_box(526, 240, 120, 11, "#5b6b76", 3), rs_box(388, 243, 104, 9, "#39424c", 3),
      rs_at(754, 250, rs_p("M-9-58H9V-36L24 0H-24L-9-36Z", "#eef7f7"), rs_p("M-15-20H15L24 0H-24Z", "#d7633c"), rs_box(-12, -62, 24, 6, "#adbcc4")), tag = "Laboratorium genetyczne")),
  list(name = "Uczynny arkusz",
    text = "Arkusz kalkulacyjny uznał te symbole za daty. Zamiast SEPT2 zapisał 2 września, a zamiast MARCH1 pierwszy marca. Nie pojawiło się żadne ostrzeżenie.",
    svg = rs_diagram("Dwie kolumny arkusza. Symbole TP53 i BRCA1 pozostały bez zmian, SEPT2 zmienił się w 2 września, a MARCH1 w 1 marca.",
      rs_text(60, 46, "Wpisane", 18, weight = 700, anchor = "start"), rs_text(480, 46, "Zapisane w pliku", 18, weight = 700, anchor = "start"), .h9_sheet(60, 66, c("TP53", "SEPT2", "BRCA1", "MARCH1", "MYC"), w = 260), .h9_sheet(480, 66, c("TP53", "2 wrz", "BRCA1", "1 mar", "MYC"), c(2, 4), w = 260),
      rs_series(c(2, 4), function(i) rs_l(sprintf("M342 %gH456M442 %gL458 %gL442 %g", 81 + 30 * i, 71 + 30 * i, 81 + 30 * i, 91 + 30 * i), "#ad4935", 4)), rs_text(400, 288, "symbolu genu nie da się już odczytać", 15, "var(--upwr-ink-soft)", 400))),
  list(name = "Co piąty artykuł",
    text = "W 2016 roku sprawdzono arkusze dołączone do 3597 artykułów z genetyki. Błędne nazwy genów były w 704 z nich, czyli mniej więcej w co piątym. Przeoczyli je autorzy, recenzenci i redakcje.",
    svg = rs_diagram("Pięćdziesiąt kartek ułożonych w pięciu rzędach, dziesięć zaznaczonych na czerwono: około 20% artykułów miało błędne nazwy genów.",
      rs_series(0:49, function(i) { bad <- i %in% c(3, 8, 14, 17, 21, 29, 32, 36, 40, 47)
        rs_at(40 + (i %% 10) * 44, 24 + (i %/% 10) * 52, rs_p("M0 0H24L34 10V44H0Z", if (bad) "#ad4935" else "#b9c9d0"), rs_p("M24 0V10H34Z", if (bad) "#7c2f33" else "#8fa9b5"), rs_l("M6 18H28M6 26H28M6 34H20", if (bad) "#f3b8a6" else "#eef3f4", 2.4)) }),
      rs_text(520, 100, "704 z 3597", 34, weight = 700, anchor = "start"), rs_text(520, 130, "artykułów z błędnymi", 16, anchor = "start"), rs_text(520, 152, "nazwami genów", 16, anchor = "start"), rs_text(520, 214, "około 20%", 24, "#ad4935", 700, "start"), rs_text(255, 304, "jedna kartka to około 72 artykuły", 13, "var(--upwr-ink-soft)", 400))),
  list(name = "Nowe nazwy genów",
    text = "W 2020 roku łatwiej było zmienić nazwy genów niż przyzwyczajenia i programy. MARCH1 nazywa się teraz MARCHF1, a SEPT1 to SEPTIN1. Dane trzeba więc obejrzeć, zanim zacznie się na nich liczyć.",
    svg = rs_scene("s9-d", "Naukowiec zmienia tabliczki z nazwami genów w kartotece: MARCH1 na MARCHF1 i SEPT1 na SEPTIN1.",
      rs_box(0, 0, 800, 318, "#214d5f"), rs_p("M0 0H800V60L0 180Z", "#2d6072"), rs_box(0, 268, 800, 50, "#142842"),
      rs_box(300, 22, 450, 252, "#537595", 4), rs_box(728, 22, 22, 252, "#365475", 4),
      rs_series(0:5, function(i) rs_at(314 + (i %% 2) * 208, 34 + (i %/% 2) * 78, rs_box(0, 0, 198, 68, "#7896ab", 3), rs_box(0, 60, 198, 8, "#5f7f96", 3), rs_box(76, 46, 46, 8, "#dfe9ec", 4), rs_box(18, 9, 162, 30, "#fff8e4", 2),
        rs_text(99, 30, c("TP53", "BRCA1", "MARCHF1", "SEPTIN1", "MYC", "EGFR")[i + 1], 18, if (i %in% 2:3) "#1c5f4a" else "#142842", 700))),
      rs_badge(502, 118, TRUE), rs_badge(710, 118, TRUE),
      rs_at(158, 192, rs_profile("#fffdf3", "#c4d4d6", hair = "#2b2422", mood = "pleased"), rs_p("M18 34L112-10L120 6L38 68Z", "#fffdf3"), rs_dots(122, -4, 9, "#f7b77f"), sx = 1.1),
      rs_at(232, 288, rs_box(-52, -26, 100, 24, "#d9c9a5", 2), rs_text(-2, -8, "MARCH1", 15, "#7a5b3c", 600), rs_l("M-46-14H42", "#ad4935", 2.5), rotate = -6), rs_at(356, 304, rs_box(-52, -26, 100, 24, "#d9c9a5", 2), rs_text(-2, -8, "SEPT1", 15, "#7a5b3c", 600), rs_l("M-46-14H42", "#ad4935", 2.5), rotate = 5), tag = "Nowe symbole, 2020"))
))
