# Historia na otwarcie wykładu 05: próba szczepionki na polio (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: P. Meier, „The Biggest Public Health Experiment Ever: The 1954
# Field Trial of the Salk Poliomyelitis Vaccine”: 200 745 zaszczepionych i 57
# zachorowań, 201 229 w grupie placebo i 142 zachorowania.

h5_n <- c(200745, 201229)
h5_cases <- c(57, 142)
stopifnot(identical(round(1e5 * h5_cases / h5_n), c(28, 71)))

.h5_kid <- function(x, y, i, s = .92) rs_at(x, y, rs_person(
  top = c("#ad4935", "#347789", "#e0a94f", "#94b8a6", "#7a6a9a", "#d98a6a")[i %% 6 + 1],
  shade = c("#7c2f33", "#214d5f", "#b98036", "#6f9683", "#594b77", "#b0664a")[i %% 6 + 1],
  bottom = c("#203653", "#5d4030", "#365475")[i %% 3 + 1], hair = c("#472733", "#844932", "#c98f3a", "#2b2422")[i %% 4 + 1],
  skin = c("#f7b77f", "#f3c79c", "#b87a55")[i %% 3 + 1], skirt = i %% 2 == 1, long = i %% 2 == 1,
  mood = c("calm", "pleased", "worried")[i %% 3 + 1]), sx = s)
.h5_vial <- function(x, y, label, s = 1) rs_at(x, y,
  rs_box(-13, -58, 26, 14, "#6f8c99", 2), rs_box(-9, -46, 18, 8, "#dfeef0"), rs_box(-18, -40, 36, 52, "#dfeef0", 5),
  rs_box(-15, -30, 30, 39, "#ef9fa0", 3), rs_box(-18, -20, 36, 20, "#fffdf3"), rs_text(0, -5, label, 13, "#142842", 700), sx = s)

h_polio <- lc_story("Próba szczepionki na polio (1954)", list(
  list(name = "Polio",
    text = "Polio atakowało głównie dzieci i mogło skończyć się paraliżem. Chorowało niewiele osób, a liczba zachorowań mocno zmieniała się z roku na rok. Gdyby po szczepieniach spadła, nie byłoby wiadomo, czy to zasługa szczepionki.",
    svg = rs_scene("s5-a", "Puste miejskie kąpielisko latem, zamknięte z powodu polio. Przed ogrodzeniem stoi dwoje dzieci.",
      rs_box(0, 0, 800, 318, "#bfe0e8"), rs_dots(690, 56, 32, "#ffce88"), rs_cloud(200, 64, 1.2), rs_cloud(480, 48, 1), rs_p("M0 130Q160 94 340 122T800 110V200H0Z", "#94b8a6"),
      rs_box(70, 84, 180, 72, "#fffdf3"), rs_p("M60 84H260L240 62H80Z", "#ad4935"), rs_box(c(92, 142, 192), 104, 34, 52, "#7fa9b8", 2),
      rs_box(0, 156, 800, 162, "#e6d6b6"), rs_p("M180 172H700L770 238H110Z", "#fffdf3"), rs_p("M196 178H686L744 232H136Z", "#5fb0c6"), rs_p("M196 178H686L692 184H190Z", "#3d8ba3"), rs_l("M290 184L262 230M390 184L378 230M490 184L494 230M590 184L612 230", "#a9dbe6", 3),
      rs_l("M640 170V118H596M652 170V118M640 134H652M640 150H652", "#365475", 5),
      rs_l(paste0("M", seq(10, 790, 20), " 318V222", collapse = ""), "#537595", 3), rs_l("M0 232H800M0 300H800", "#537595", 5),
      rs_box(440, 196, 226, 66, "#fff8e4", 3), rs_l("M440 196H666V262H440Z", "#ad4935", 4), rs_text(553, 224, "KĄPIELISKO", 17, "#142842", 700), rs_text(553, 247, "zamknięte: polio", 16, "#ad4935", 600),
      .h5_kid(262, 312, 2, .98), .h5_kid(328, 312, 5, .88), tag = "Lato, początek lat 50.")),
  list(name = "Dwie identyczne fiolki",
    text = "W 1954 roku dzieci dzielono losowo. Połowa dostała szczepionkę, a połowa zastrzyk z obojętnego płynu. Ani rodzice, ani lekarze oceniający zachorowania nie wiedzieli, kto dostał co.",
    svg = rs_scene("s5-b", "Szkolna sala szczepień. Pielęgniarka ze strzykawką i dzieci w kolejce, na stole dwie jednakowe fiolki oznaczone tylko kodami.",
      rs_box(0, 0, 800, 318, "#d9e8dc"), rs_box(0, 140, 800, 104, "#9cc0b2"), rs_box(0, 136, 800, 6, "#fffdf3"), rs_box(0, 244, 800, 74, "#c9a27c"),
      rs_box(300, 20, 200, 100, "#8a5a42", 3), rs_box(307, 27, 186, 86, "#2f5148"), rs_text(400, 66, "Szczepienia", 20, "#eef7f0", 600), rs_text(400, 92, "klasy 1–3", 16, "#c4dccf", 400),
      rs_series(0:4, function(i) .h5_kid(438 + i * 78, 292, i, .9 + (i %% 2) * .06)),
      rs_at(92, 158, rs_profile("#fffdf3", "#c4d4d6", hair = "#844932", mood = "smile"), rs_p("M-30-52Q-20-74 8-70L30-58L24-48Q0-58-28-42Z", "#fffdf3"), rs_text(6, -55, "+", 17, "#ad4935", 700),
        rs_p("M20 38L82 26L88 42L36 74Z", "#fffdf3"), rs_dots(90, 32, 9, "#f7b77f"), rs_box(92, 24, 46, 13, "#dfeef0", 2), rs_box(106, 26, 28, 9, "#ef9fa0"), rs_l("M138 30H160M92 30H80M80 23V37", "#537595", 3)),
      rs_p("M0 252H352L370 318H0Z", "#8fa9b5"), rs_box(0, 246, 356, 9, "#dfe9ec"), .h5_vial(284, 234, "A17", 1.05), .h5_vial(330, 234, "K42", 1.05), tag = "Szkoła, wiosna 1954")),
  list(name = "Czterysta tysięcy dzieci",
    text = "W każdej grupie było ponad 200 tysięcy dzieci. Wśród zaszczepionych na polio zachorowało 57, a w grupie z obojętnym zastrzykiem 142.",
    svg = rs_diagram("Dwie grupy: 200 745 dzieci zaszczepionych i 57 zachorowań oraz 201 229 dzieci z obojętnym zastrzykiem i 142 zachorowania. Jedna kropka to jedno chore dziecko.",
      rs_series(1:2, function(i) { k <- seq_len(h5_cases[i]) - 1
        rs_at(c(40, 420)[i], 0, rs_text(0, 34, c("Szczepionka", "Obojętny zastrzyk")[i], 19, weight = 700, anchor = "start"),
          rs_text(0, 58, c("200 745 dzieci", "201 229 dzieci")[i], 15, "var(--upwr-ink-soft)", 400, "start"),
          rs_dots(8 + 17 * (k %% 20), 88 + 17 * (k %/% 20), 6, c("#347789", "#ad4935")[i]),
          rs_text(0, 262, h5_cases[i], 34, weight = 700, anchor = "start"), rs_text(c(50, 72)[i], 260, c("zachorowań", "zachorowania")[i], 16, anchor = "start")) }),
      rs_l("M392 20V270", "#c9d6db", 1.5), rs_text(400, 304, "jedna kropka to jedno chore dziecko", 13, "var(--upwr-ink-soft)", 400))),
  list(name = "Przypadek czy szczepionka",
    text = "Różnica wygląda wyraźnie, ale w dwóch losowych grupach liczby zachorowań i tak nie byłyby identyczne. Trzeba było rozstrzygnąć, czy tak dużą różnicę mógł zrobić sam przypadek.",
    svg = rs_scene("s5-d", "Dwoje badaczy przy biurku nad wynikami próby. Na tablicy liczby 57 i 142 oraz pytanie, czy to mógł być przypadek.",
      rs_box(0, 0, 800, 318, "#365475"), rs_p("M0 0H800V50L0 170Z", "#416482"), rs_box(228, 18, 344, 166, "#d9b48a", 3), rs_box(238, 28, 324, 146, "#fff8e4"),
      rs_text(320, 62, "szczepionka", 14, "#44505c"), rs_text(480, 62, "obojętny zastrzyk", 14, "#44505c"), rs_text(320, 108, "57", 40, "#347789", 700), rs_text(480, 108, "142", 40, "#ad4935", 700),
      rs_l("M400 48V116M262 126H538", "#cfa77e", 2), rs_text(400, 157, "Czy to mógł być przypadek?", 19, "#142842", 700),
      rs_at(126, 170, rs_profile("#fffdf3", "#c4d4d6", hair = "#844932", mood = "doubtful"), rs_p("M-32-46Q-50-34-40-14Q-28-10-22-22L-18-42Z", "#844932")),
      rs_at(676, 168, rs_profile("#94b8a6", "#6f9683", hair = "#2b2422", glasses = TRUE, mood = "focused"), sx = -1.04),
      rs_box(0, 262, 800, 56, "#8a5a42"), rs_box(0, 256, 800, 9, "#b97a45"), rs_p("M290 256L330 236H470L500 256Z", "#fff8e4"), rs_l("M334 244H456M326 250H470", "#b9c6cc", 2),
      .h5_vial(546, 248, "A17", .8), .h5_vial(588, 248, "K42", .8), tag = "Ocena wyników"))
))
