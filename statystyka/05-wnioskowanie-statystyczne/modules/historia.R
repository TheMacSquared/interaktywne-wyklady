# Historia na otwarcie wykładu 05: próba szczepionki na polio (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: P. Meier, „The Biggest Public Health Experiment Ever: The 1954
# Field Trial of the Salk Poliomyelitis Vaccine”: 200 745 zaszczepionych i 57
# zachorowań, 201 229 w grupie placebo i 142 zachorowania.

source(file.path(project_root, "R", "story_illustrations.R"), local = TRUE)

h5_n <- c(200745, 201229)
h5_cases <- c(57, 142)
stopifnot(identical(round(1e5 * h5_cases / h5_n), c(28, 71)))

.h5_child <- function(i, mood) paste0(
  if (i == 1) st_bun("#663038"),
  rs_profile(c("#e59039", "#3f7893", "#ac4335")[i], c("#bb5138", "#25465f", "#792d38")[i],
             c("#663038", "#783e2f", st_ink)[i], c("#f7b77f", "#f7b77f", "#d88b60")[i], mood = mood),
  if (i == 2) rs_p("M-31-54Q-20-103 40-68L65-56H34L-4-60Z", "#b74736"),
  if (i == 1) rs_p("M-23-61L-49-75L-44-44Z", "#ffbe5a"))
.h5_bottles <- function(x, y, s = 1) rs_at(x, y, sx = s,
  rs_series(1:2, function(i) rs_at(i * 68 - 102, 0,
    rs_box(-16, -80, 32, 35, "#cbebe9"), rs_box(-25, -64, 50, 64, "#e1f4ef", 9),
    rs_box(-21, -48, 42, 44, "#66aeba", 4), rs_box(-25, -43, 50, 31, st_paper),
    rs_text(0, -21, c("A17", "K42")[i], 17, st_ink, 700), rs_box(-19, -86, 38, 13, "#557585", 3))))

h_polio <- lc_story("Próba szczepionki na polio (1954)", list(
  list(name = "Polio",
    text = "Polio atakowało głównie dzieci i mogło skończyć się paraliżem. Chorowało niewiele osób, a liczba zachorowań mocno zmieniała się z roku na rok. Gdyby po szczepieniach spadła, nie byłoby wiadomo, czy to zasługa szczepionki.",
    svg = rs_scene("s5-a", "Puste miejskie kąpielisko latem, zamknięte z powodu polio. Przed ogrodzeniem stoi dwoje dzieci.",
      rs_coast, rs_box(0, 100, 800, 218, "#efc286"),
      rs_series(0:10, function(i) rs_at(81 * i, 114, rs_box(-6, -63, 12, 72, "#784534"),
        rs_dots(0, -49, 42 + (17 * i) %% 25, c("#4e8875", "#346362")[1 + i %% 2]))),
      rs_p("M106 119H680L829 250H-27Z", st_paper), rs_p("M119 126H673L798 238H6Z", "#3190a5"),
      rs_ripples(121, 127, 522, 105, "#e3fcf4", 40),
      rs_l("M194 226L276 130M390 226V130M580 226L508 130", "#fbe8b6", 4, `stroke-dasharray` = "12 5"),
      rs_l("M662 175V115Q674 88 686 115V139M624 175V115Q636 88 648 115V139M624 144H662M624 160H662", st_paper, 6),
      rs_box(0, 58, 800, 10, "#385463"), rs_box(8 + 43 * (0:18), 60, 6, 258, "#385463"),
      rs_box(0, 256, 800, 10, "#385463"), rs_l("M325 104L438 58L549 104", "#553635", 3),
      rs_box(308, 93, 262, 105, st_paper, 5), rs_box(316, 101, 246, 51, st_rust),
      rs_text(439, 135, "ZAMKNIĘTE", 25, st_paper, 700), rs_text(439, 180, "z powodu polio", 18, st_ink),
      rs_at(109, 200, sx = 1.24, .h5_child(1, "worried")), rs_at(233, 226, .h5_child(2, "tired")),
      tag = "Lato, początek lat 50.")),
  list(name = "Dwie identyczne fiolki",
    text = "W 1954 roku dzieci dzielono losowo. Połowa dostała szczepionkę, a połowa zastrzyk z obojętnego płynu. Ani rodzice, ani lekarze oceniający zachorowania nie wiedzieli, kto dostał co.",
    svg = rs_scene("s5-b", "Szkolna sala szczepień. Pielęgniarka ze strzykawką i dzieci w kolejce, na stole dwie jednakowe fiolki oznaczone tylko kodami.",
      rs_box(0, 0, 800, 318, "#93b9b8"), st_window(457, 298), rs_box(0, 189, 800, 129, "#467180"),
      rs_box(30, 20, 343, 153, "#335961"), rs_box(23, 169, 362, 9, "#a86a49"),
      rs_at(177, 154, sx = 1.47, st_bun(), rs_profile("#f5f8ee", "#b7d0d5", "#472733", mood = "smile"),
        rs_p("M-26-66L-42-94H37L28-70Z", st_paper), rs_l("M0-90V-76M-7-83H7", st_rust, 4),
        rs_at(91, 28, rotate = 14, rs_box(-6, -60, 12, 68, "#b8d5dc"), rs_l("M0-60V-91M-11 0H11", st_ink, 2),
          rs_box(-5, -46 + 7 * (0:4), 6, 2, st_ink)), st_arm("#d4e5e3")),
      rs_at(730, 204, sx = -1.02, .h5_child(3, "listening")), rs_at(603, 215, sx = -1, .h5_child(1, "worried")),
      rs_at(470, 201, sx = -1.13, .h5_child(2, "curious")),
      rs_box(0, 249, 373, 69, "#34546b"), rs_box(0, 245, 379, 12, "#8cbdc3"),
      .h5_bottles(91, 249, 1.16), tag = "USA, 1954")),
  list(name = "Czterysta tysięcy dzieci",
    text = "W każdej grupie było ponad 200 tysięcy dzieci. Wśród zaszczepionych na polio zachorowało 57, a w grupie z obojętnym zastrzykiem 142.",
    svg = rs_diagram("Dwie grupy: 200 745 dzieci zaszczepionych i 57 zachorowań oraz 201 229 dzieci z obojętnym zastrzykiem i 142 zachorowania. Jedna kropka to jedno chore dziecko.",
      rs_series(1:2, function(i) {
        j <- seq_len(h5_cases[i]) - 1
        rs_at(c(24, 418)[i], 0,
          rs_text(0, 33, c("Szczepionka", "Obojętny zastrzyk")[i], 21, weight = 700, anchor = "start"),
          rs_text(0, 60, paste(format(h5_n[i], big.mark = " "), "dzieci"), 16, anchor = "start"),
          rs_box(0, 79, 355, 134, "#95aebb", 9, .16),
          rs_dots(16 + j %% 20 * 17, 93 + j %/% 20 * 15, 5.8, c(st_teal, st_rust)[i]),
          rs_text(0, 253, paste(h5_cases[i], "zachorowań"), 24, weight = 700, anchor = "start"))
      }),
      rs_text(400, 300, "Jedna kropka to jedno chore dziecko", 16))),
  list(name = "Przypadek czy szczepionka",
    text = "Różnica wygląda wyraźnie, ale w dwóch losowych grupach liczby zachorowań i tak nie byłyby identyczne. Trzeba było rozstrzygnąć, czy tak dużą różnicę mógł zrobić sam przypadek.",
    svg = rs_scene("s5-d", "Dwoje badaczy przy biurku nad wynikami próby. Na tablicy liczby 57 i 142 oraz pytanie, czy to mógł być przypadek.",
      rs_box(0, 0, 800, 318, "#658896"), rs_box(102, 9, 596, 228, "#a16443"),
      rs_box(113, 19, 574, 208, "#1c4850"), rs_text(400, 65, "Czy to mógł być przypadek?", 21, st_paper),
      rs_text(c(301, 498), 147, c(57, 142), 57, c("#a1dfdb", "#ffbe75"), 700),
      rs_text(c(301, 498), 183, c("szczepionka", "obojętny zastrzyk"), 16, st_paper),
      rs_at(79, 182, sx = 1.23, rs_profile("#f0eee3", "#a4c2c9", "#6a4132", glasses = TRUE, mood = "doubtful"), st_notes("#d2dfdd")),
      rs_at(709, 166, sx = -1.51, st_bun(), rs_profile("#47798d", "#203653", "#472733", mood = "speaking"), st_arm("#365475")),
      st_desk(264), .h5_bottles(468, 278, .86), tag = "Ocena wyników"))
))
