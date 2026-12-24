# Historia na otwarcie wykładu 09: geny zamienione w daty (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: M. Ziemann, Y. Eren, A. El-Osta, „Gene name errors are widespread
# in the scientific literature”, Genome Biology, 2016 (704 z 3597 artykułów);
# E. Bruford i in., „Guidelines for human gene nomenclature”, Nature Genetics,
# 2020 (MARCH1 → MARCHF1, SEPT1 → SEPTIN1).

source(file.path(project_root, "R", "story_illustrations.R"), local = TRUE)

.h9_symbols <- c("TP53", "SEPT2", "BRCA1", "MARCH1", "MYC")
.h9_sheet <- function(title, converted = FALSE, selected = FALSE) paste0(
  rs_box(0, 0, 270, 232, "#fcfdf9", 5), rs_box(0, 0, 270, 42, "#22666a", 4),
  rs_text(54, 28, title, 18, st_paper, 700, "start"),
  rs_box(0, 42, 40, 190, "#dce9ec"), rs_box(0, 42 + (1:5) * 38, 270, 1, "#9ab0bb"),
  rs_series(1:5, function(i) {
    changed <- converted && i %in% c(2, 4)
    rs_at(0, 42 + (i - 1) * 38,
      if (changed) rs_box(41, 1, 229, 37, "#ffe0cd"),
      rs_text(20, 25, i, 15, "#375167"),
      rs_text(54, 26, if (changed) c("2 września", "1 marca")[i / 2] else .h9_symbols[i],
              19, if (changed) "#a22c29" else st_ink, 600, "start"))
  }),
  if (selected) rs_l("M42 157H268V193H42ZM147 164V186", "#338479", 3))

h_genes <- lc_story("Geny zamienione w daty (2016–2020)", list(
  list(name = "Lista genów",
    text = "Biolodzy przechowują wyniki badań w arkuszach, a geny zapisują krótkimi symbolami. Dwa z nich to SEPT2 i MARCH1.",
    svg = rs_scene("s9-a", "Biolożka w laboratorium wpisuje do arkusza symbole genów, między innymi SEPT2 i MARCH1.",
      rs_box(0, 0, 800, 318, "#99c3cb"), st_window(30, 258),
      rs_box(0, 172, 800, 146, "#3b7182"),
      rs_series(0:5, function(i) rs_at(658 + 24 * i, 137,
        rs_box(-9, -104, 18, 104, "#e4f6f1", 8), rs_box(-6, -63, 12, 60, c("#da7452", "#36999c")[1 + i %% 2], 6),
        rs_box(-10, -104, 20, 13, st_ink, 2))),
      rs_box(632, 90, 168, 10, "#4e7a8a"), rs_box(632, 138, 168, 12, "#325569"),
      rs_box(423, 160, 83, 106, "#445f6c"), rs_box(295, 9, 337, 236, st_ink, 12),
      rs_box(307, 21, 313, 210, "#c7dbde", 4), rs_at(346, 26, sx = .86, .h9_sheet("Symbol genu", selected = TRUE)),
      st_desk(264), rs_p("M302 259H563L600 290H270Z", "#d4e5e3"), rs_box(328 + 16 * (0:14), 266, 12, 7, "#75929c"),
      rs_at(149, 168, sx = 1.58, st_bun(), rs_profile("#fbfaf3", "#9abac9", "#472733", glasses = TRUE, mood = "focused"),
        rs_p("M82 61Q101 51 130 67L138 74H83Z", "#f7b77f"),
        rs_p("M-46 45Q-28 17-11 45L5 78L88 56L94 84L13 110Q-35 121-46 45Z", "#e6f0ed")),
      rs_p("M686 269L714 210V181H737V210L766 269Z", "#e5f5ee"), rs_p("M694 264L710 231H741L757 264Z", "#dd7453"),
      tag = "Laboratorium genetyczne")),
  list(name = "Uczynny arkusz",
    text = "Arkusz kalkulacyjny uznał te symbole za daty. Zamiast SEPT2 zapisał 2 września, a zamiast MARCH1 pierwszy marca. Nie pojawiło się żadne ostrzeżenie.",
    svg = rs_diagram("Dwie kolumny arkusza. Symbole TP53 i BRCA1 pozostały bez zmian, SEPT2 zmienił się w 2 września, a MARCH1 w 1 marca.",
      rs_at(44, 22, .h9_sheet("Wpisane")), rs_at(486, 22, .h9_sheet("Zapisane w pliku", TRUE)),
      rs_series(c(2, 4), function(i) rs_at(400, 45 + 38 * i,
        rs_l("M-65 0H63L47-12M63 0L47 12", st_rust, 5))),
      rs_text(400, 296, "Z daty nie da się już odczytać symbolu genu", 17))),
  list(name = "Co piąty artykuł",
    text = "W 2016 roku sprawdzono arkusze dołączone do 3597 artykułów z genetyki. Błędne nazwy genów były w 704 z nich, czyli mniej więcej w co piątym. Przeoczyli je autorzy, recenzenci i redakcje.",
    svg = rs_diagram("Pięćdziesiąt kartek ułożonych w pięciu rzędach, dziesięć zaznaczonych na czerwono: około 20% artykułów miało błędne nazwy genów.",
      rs_series(0:49, function(i) {
        bad <- i %in% c(3, 8, 14, 17, 21, 29, 32, 36, 40, 47)
        rs_at(22 + i %% 10 * 46, 21 + i %/% 10 * 56,
          rs_p("M0 0H23L34 11V44H0Z", if (bad) "#ae3540" else "#7196a7"),
          rs_p("M23 0V11H34Z", "#cee0e6"),
          if (bad) rs_l("M10 17L24 33M24 17L10 33", "#fff", 3) else rs_box(6, c(17, 24, 31), c(22, 22, 15), 3, "#e1eef0"))
      }),
      rs_text(635, 69, "2016", 18), rs_text(635, 122, "704 z 3597", 32, weight = 700),
      rs_text(635, c(157, 181), c("artykułów z błędnymi", "nazwami genów"), 18),
      rs_box(534, 210, 202, 50, "#ffe0cd", 6), rs_text(635, 243, "około 20%", 24, "#912632", 700))),
  list(name = "Nowe nazwy genów",
    text = "W 2020 roku łatwiej było zmienić nazwy genów niż przyzwyczajenia i programy. MARCH1 nazywa się teraz MARCHF1, a SEPT1 to SEPTIN1. Dane trzeba więc obejrzeć, zanim zacznie się na nich liczyć.",
    svg = rs_scene("s9-d", "Naukowiec zmienia tabliczki z nazwami genów w kartotece: MARCH1 na MARCHF1 i SEPT1 na SEPTIN1.",
      rs_box(0, 0, 800, 318, "#82b4b9"), st_window(29, 263),
      rs_box(303, 0, 497, 318, "#1d384b"),
      rs_series(0:5, function(i) rs_at(316 + 239 * (i %% 2), 11 + 91 * (i %/% 2),
        rs_box(0, 0, 231, 82, "#416981", 4), rs_box(0, 0, 231, 74, "#547e93", 4),
        rs_box(35, 9, 163, 40, st_ink, 4), rs_box(39, 13, 155, 32, if (i %in% 2:3) "#b2efd9" else st_paper),
        rs_text(116, 35, c("TP53", "BRCA1", "MARCHF1", "SEPTIN1", "MYC", "EGFR")[i + 1], 19, st_ink, 700),
        rs_box(77, 56, 76, 11, "#244052", 5))),
      rs_at(171, 159, sx = 1.52, rs_profile("#e6f0ed", "#94b6bf", "#844932", mood = "smile"),
        st_point("#d3e6e5")), st_desk(265),
      rs_series(1:2, function(i) rs_at(183 + 176 * i, 292, rotate = c(-4, 5)[i],
        rs_box(-75, -16, 150, 32, st_paper, 3), rs_text(0, 7, c("MARCH1", "SEPT1")[i], 19, st_ink, 700),
        rs_l("M-60-6L60 5", st_rust, 3))), tag = "Rok 2020"))
))
