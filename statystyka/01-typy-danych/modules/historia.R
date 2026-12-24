# Historia na otwarcie wykładu 01: przeciętny pilot (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: G. S. Daniels, „The «Average Man»?”, Wright Air Development
# Center, 1952 (DTIC AD010203): 4063 lotników, środkowe 30% w każdym wymiarze,
# po kolejnych wymiarach zostaje 1055, 302, 143, …, 0 osób.

h1_left <- c(4063, 1055, 302, 143)

.h1_airman <- function(..., arms = "down", mood = "calm") rs_person("#7d8f5a", "#5f7044", "#5f7044",
  arms = arms, mood = mood, extra = paste0(
    rs_p("M-19-74H19V-67H-19Z", "#3d4a33"),
    rs_l("M0-118V-76", "#dfe3b8", 1.8), rs_box(-16, -108, 10, 8, "#dfe3b8", 1),
    rs_p("M-15-150Q-14-166 1-167Q15-166 15-150L-15-152Z", "#43563a"), rs_p("M-15-152H18L20-147H-14Z", "#2c3a2b"), ...))

.h1_plane <- paste0(
  rs_p("M-86-3Q-60-17-20-15H52L74-38H86L78-8Q30 12-40 9Q-76 8-86-3Z", "#dfe9ec"),
  rs_p("M-84 0Q-20 8 78-8Q30 12-40 9Q-76 8-84 0Z", "#93aebb"),
  rs_p("M-42-15Q-32-29-8-28Q8-26 15-15Z", "#365475"), rs_p("M-14 0L38 30H56L30-1Z", "#7894a5"))

# Kombinezon bez człowieka: na manekinie i na wieszaku.
.h1_suit <- function(front = "#7d8f5a", shade = "#5f7044") paste0(
  rs_p("M-34-150L-12-160H12L34-150L56-72L41-66L27-108L29-72L28 40H4L0-36L-4 40H-28L-29-72L-27-108L-41-66L-56-72Z", front),
  rs_p("M0-150L12-160L34-150L56-72L41-66L27-108L29-72L28 40H4L0-36Z", shade),
  rs_p("M-12-160L0-144L12-160L18-155L0-134L-18-155Z", "#3d4a33"),
  rs_l("M0-140V-40", "#dfe3b8", 2.4), rs_box(-29, -78, 58, 9, "#3d4a33"),
  rs_box(c(-23, 9), -122, 14, 15, "#94a56e", 2), rs_l("M-24-10H-9M9-10H24", "#dfe3b8", 2))

h_pilot <- lc_story("Przeciętny pilot (1952)", list(
  list(name = "Pomiary lotników",
    text = "W 1950 roku lotnictwo Stanów Zjednoczonych zmierzyło ponad cztery tysiące lotników: wzrost, obwód klatki piersiowej, długość rękawa i wiele innych wymiarów. Takie dane służą do projektowania odzieży i wyposażenia.",
    svg = rs_scene("s1-a", "Gabinet pomiarowy. Lotnik stoi przy miarce na ścianie, technik notuje wynik, a za nim czeka kolejka następnych lotników. Za oknem samolot.",
      rs_box(0, 0, 800, 318, "#cfe0dc"), rs_p("M0 0H800V34L0 78Z", "#e3eeea"), rs_box(0, 232, 800, 86, "#a7805f"), rs_box(0, 226, 800, 8, "#7d5a42"),
      rs_box(452, 28, 306, 128, "#fffdf3", 4), rs_box(460, 36, 290, 112, "#a9d3e0"), rs_p("M460 118L540 104L640 116L750 98V148H460Z", "#8fae8f"),
      rs_at(612, 88, .h1_plane, sx = 1.05), rs_box(602, 28, 7, 128, "#fffdf3"),
      rs_box(64, 14, 46, 240, "#fff0bd", 3), rs_l(paste0("M64 ", seq(30, 246, 12), "H", c(92, 80, 80), collapse = ""), "#8a5a2f", 2),
      rs_oval(160, 280, 62, 9, "#5d4030", .35), rs_at(158, 280, .h1_airman(), sx = 1.52),
      rs_p("M64 23H190V31H64Z", "#ad4935"),
      rs_oval(302, 288, 60, 9, "#5d4030", .35),
      rs_at(300, 288, rs_person("#fffdf3", "#c4d4d6", "#365475", hair = "#844932", arms = "hold",
        extra = paste0(rs_box(-15, -104, 30, 34, "#b97a45", 2), rs_box(-12, -100, 24, 28, "#fffdf3"),
          rs_l("M-8-94H8M-8-88H8M-8-82H3", "#7d98a4", 1.8), rs_dots(c(-14, 14), -82, 4.6, "#f7b77f"))), sx = 1.4),
      rs_series(0:5, function(i) rs_at(458 + i * 62, 276 - i * 3, .h1_airman(mood = c("calm", "pleased", "calm")[i %% 3 + 1]), sx = 1.08 - i * .045)),
      tag = "Badanie z 1950 roku")),
  list(name = "Projekt dla przeciętnego",
    text = "Kuszące rozwiązanie jest proste: policzyć średnią każdego wymiaru i zaprojektować strój dla człowieka o takich wymiarach. Skoro jest przeciętny, powinien pasować na większość.",
    svg = rs_scene("s1-b", "Pracownia krawiecka. Kombinezon na manekinie z zaznaczonymi wymiarami, obok stół z wykrojami i projektantka.",
      rs_box(0, 0, 800, 318, "#e9d3b0"), rs_p("M0 0H800V56L0 120Z", "#f3e2c5"), rs_box(0, 246, 800, 72, "#8a5a42"),
      rs_box(34, 40, 190, 112, "#c99b6d", 4), rs_box(42, 48, 174, 96, "#fff8e4"),
      rs_at(88, 126, .h1_suit("#c9d3b0", "#aebb92"), sx = .38), rs_at(166, 126, .h1_suit("#c9d3b0", "#aebb92"), sx = .38),
      rs_oval(400, 294, 74, 10, "#4b2f27", .4), rs_box(395, 252, 10, 38, "#4b2f27"), rs_p("M360 296L400 280L440 296Z", "#4b2f27"),
      rs_at(400, 220, rs_dots(0, -170, 17, "#d9b48a"), rs_box(-7, -168, 14, 14, "#c0946a"), .h1_suit(), sx = 1.08),
      rs_l("M326 26V263M318 26H334M318 263H334", "#ad4935", 2.6), rs_l("M362 96H438M362 89V103M438 89V103", "#ffce88", 3),
      rs_l("M437 58L474 142", "#ad4935", 2.6, `stroke-dasharray` = "5 4"), rs_l("M369 143H431M369 137V149M431 137V149", "#ffce88", 3),
      rs_at(610, 118, rs_profile("#ad4935", "#7c2f33", hair = "#472733", mood = "pleased"), sx = -1.06),
      rs_p("M500 226H800V318H484Z", "#b97a45"), rs_p("M500 226H800V236H498Z", "#dba868"),
      rs_p("M520 214L606 208L612 226H514Z", "#fff8e4"), rs_l("M530 218L596 213", "#7d98a4", 2),
      rs_p("M572 178Q540 186 520 206L532 216Q556 202 590 206Z", "#ad4935"), rs_dots(522, 212, 9, "#f7b77f"),
      rs_l("M516 208L494 194", "#142842", 4, `stroke-linecap` = "round"),
      rs_card(24, 172, 278, "Średnia każdego wymiaru", "wzrost, klatka piersiowa, rękaw…", "plain"),
      tag = "Projekt odzieży lotniczej")),
  list(name = "Kolejne wymiary",
    text = "Gilbert Daniels sprawdził, ilu lotników jest naprawdę blisko średniej. Przyjął hojne kryterium: środkowe 30% w danym wymiarze. Wzrost spełniało 1055 z 4063 osób. Gdy dodał klatkę piersiową, zostały 302, a po długości rękawa 143.",
    svg = rs_diagram("Cztery rzędy sylwetek, jedna oznacza około 50 osób. Liczba lotników przeciętnych maleje: 4063, 1055, 302, 143.",
      rs_series(1:4, function(i) {
        n <- round(h1_left[i] / 50); y <- c(84, 156, 216, 276)[i]
        paste0(rs_text(196, y - c(28, 8, 8, 8)[i], c("wszyscy", "przeciętny wzrost", "i klatka piersiowa", "i długość rękawa")[i], 15, anchor = "end"),
          rs_icon(222 + 11.6 * ((seq_len(n) - 1) %% 41), y - 38 * (if (i == 1) (seq_len(n) - 1) %/% 41 == 0 else 0), if (i == 1) "#8fa9b5" else "#347789", .84),
          rs_text(716, y - c(24, 6, 6, 6)[i], c("4063", "1055", "302", "143")[i], 22, weight = 700, anchor = "start"))
      }),
      rs_l("M20 100H780", "#c9d6db", 1.5), rs_text(400, 308, "jedna sylwetka to około 50 osób", 13, "var(--upwr-ink-soft)", 400))),
  list(name = "Nikt nie został",
    text = "Po dziesięciu wymiarach nie został ani jeden lotnik. Średnie policzono poprawnie, tylko że nie opisywały żadnego człowieka. Sama średnia nie mówi, jak bardzo ludzie się od siebie różnią.",
    svg = rs_scene("s1-d", "Szatnia lotnicza. Kombinezon uszyty na przeciętnego lotnika wisi na wieszaku, obok pusta ławka i szafki.",
      rs_box(0, 0, 800, 318, "#365475"), rs_box(0, 250, 800, 68, "#203653"),
      rs_series(0:7, function(i) rs_at(i * 102 - 6, 26, rs_box(0, 0, 96, 224, if (i %% 2) "#5b83a0" else "#537595", 3), rs_box(82, 0, 14, 224, "#416482"),
        rs_l("M22 22H70M22 32H70M22 42H70", "#365475", 4), rs_box(70, 112, 6, 24, "#adcbd8", 2))),
      rs_p("M300 0H500L590 318H210Z", "#ffe5ac", opacity = .2),
      rs_box(250, 40, 300, 7, "#d9b48a"), rs_l("M400 44Q412 28 404 20Q394 16 392 26", "#fff0bd", 4), rs_l("M356 74L400 46L444 74", "#d9b48a", 7),
      rs_at(400, 226, .h1_suit(), sx = .98), rs_oval(400, 284, 90, 9, "#101e31", .5),
      rs_box(560, 244, 210, 12, "#c98b55", 2), rs_box(584, 256, 10, 36, "#8a5a42"), rs_box(734, 256, 10, 36, "#8a5a42"),
      rs_at(664, 243, rs_p("M-34 0Q-36-30 0-32Q32-30 32-6L48 0Z", "#43563a"), rs_p("M-34-4H32V0H-34Z", "#2c3a2b")),
      rs_card(564, 78, 204, "0 z 4063 osób", "przeciętnych w 10 wymiarach"),
      tag = "Po dziesięciu wymiarach"))
))
