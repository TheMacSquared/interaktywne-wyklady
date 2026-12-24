# Historia na otwarcie wykładu 04: piwowar i małe próby (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: J. F. Box, „Guinness, Gosset, Fisher, and Small Samples”,
# Statistical Science, 1987; Student, „The Probable Error of a Mean”, Biometrika, 1908.

.h4_gosset <- function(mood = "calm", ...) paste0(
  rs_profile("#7a5b3c", "#5a4129", hair = "#5a3a26", glasses = TRUE, mood = mood),
  rs_l("M21-10Q28-14 34-9", "#5a3a26", 5), rs_p("M-4 26L8 20L20 26L12 62H4Z", "#347789"), ...)
.h4_barley <- function(x, y, s = 1, fill = "#e0a94f") rs_at(x, y,
  rs_l("M0 0Q2-40 0-70", "#b98a3c", 3),
  rs_series(0:5, function(i) paste0(
    rs_at(-5, -52 - i * 8, rs_oval(0, 0, 3.6, 7, fill), rotate = -28),
    rs_at(5, -52 - i * 8, rs_oval(0, 0, 3.6, 7, "#c98f3a"), rotate = 28))),
  rs_l("M-4-94L-12-122M0-98V-128M4-94L12-122", "#b98a3c", 1.6), sx = s)
.h4_sack <- function(x, y, s = 1) rs_at(x, y,
  rs_p("M-34 0Q-44-44-28-78L28-78Q44-44 34 0Z", "#d9b48a"), rs_p("M10-78H28Q44-44 34 0H14Q26-40 10-78Z", "#b98d62"),
  rs_p("M-28-78Q0-94 28-78Q0-66-28-78Z", "#e0a94f"), rs_l("M-12-46H12M-12-36H6", "#8a5a42", 3), sx = s)
.h4_barrel <- function(x, y) rs_at(x, y, rs_p("M-26 0Q-36-26-26-52H26Q36-26 26 0Z", "#8a5a33"),
  rs_p("M10-52H26Q36-26 26 0H10Z", "#6b4327"), rs_l("M-31-14H31M-31-38H31", "#2f3a40", 5))

h_gosset <- lc_story("Piwowar i małe próby (1908)", list(
  list(name = "Browar w Dublinie",
    text = "W 1899 roku młody chemik William Gosset zaczął pracę w browarze Guinnessa w Dublinie. Browar kupował ogromne ilości jęczmienia i chmielu, a od ich jakości zależał smak każdej warki.",
    svg = rs_scene("s4-a", "Dziedziniec browaru w Dublinie z kominami i beczkami. Młody chemik ogląda kłos jęczmienia.",
      rs_box(0, 0, 800, 318, "#f3d9b1"), rs_cloud(560, 54, 1.3, "#fff2d8"), rs_p("M0 170Q240 120 520 150T800 140V318H0Z", "#c9b48f"),
      rs_box(c(96, 700), c(18, 40), 30, 180, "#94524a"), rs_box(c(116, 720), c(18, 40), 10, 180, "#6f3b38"), rs_box(c(91, 695), c(14, 36), 40, 9, "#6f3b38"),
      rs_box(30, 96, 300, 152, "#a8623f"), rs_p("M30 96L80 66V96L130 66V96L180 66V96L230 66V96L280 66V96L330 66V96Z", "#5d4030"),
      rs_box(54 + 0:4 * 54, 124, 30, 44, "#ffe5ac", 14), rs_box(54 + 0:4 * 54, 184, 30, 40, "#7f4631", 3),
      rs_box(520, 116, 260, 132, "#b87a55"), rs_p("M508 116L650 60L792 116Z", "#4b3a3a"), rs_box(610, 168, 80, 80, "#5d4030"), rs_l("M650 168V248", "#3a2a26", 3), rs_text(650, 150, "BROWAR", 20, "#fff0d2", 700),
      rs_box(0, 246, 800, 72, "#a89a84"), rs_l("M0 268H800M0 294H800", "#968872", 3),
      .h4_barrel(590, 246), .h4_barrel(658, 246), .h4_barrel(556, 300), .h4_barrel(624, 300), .h4_barrel(692, 300),
      rs_at(400, 196, .h4_gosset("pleased", rs_p("M20 40L74 34L78 50L34 78Z", "#7a5b3c"), rs_dots(80, 40, 9, "#f7b77f"))),
      .h4_barley(482, 246, .95), tag = "Browar Guinnessa, Dublin")),
  list(name = "Kilka pomiarów",
    text = "Dostawę oceniało się po kilku garściach ziarna. Gdy Gosset badał próbki z jednej dostawy, za każdym razem dostawał trochę inny wynik. Na setki powtórzeń nie było ani czasu, ani pieniędzy.",
    svg = rs_scene("s4-b", "Laboratorium browaru. Gosset patrzy na cztery naczynia z ziarnem z jednego worka, przy każdym inny wynik pomiaru.",
      rs_box(0, 0, 800, 318, "#cfe0dc"), rs_p("M0 0H800V50L0 150Z", "#dcebe7"), rs_box(420, 58, 350, 8, "#8a5a42"),
      rs_series(0:7, function(i) { h <- 22 + (i * 5) %% 9
        rs_at(446 + i * 42, 58, rs_box(-11, -h, 22, h, c("#7fae9a", "#e0a94f", "#94b9c9", "#ad6a4a")[i %% 4 + 1], 3), rs_box(-6, -h - 7, 12, 8, "#5d4030")) }),
      rs_at(236, 152, .h4_gosset("doubtful", rs_p("M-6 78L70 58L74 74L4 100Z", "#5a4129"), rs_dots(76, 64, 9, "#f7b77f"))),
      rs_box(0, 236, 800, 82, "#8a5a42"), rs_box(0, 230, 800, 10, "#b97a45"), .h4_sack(70, 232, 1.25),
      rs_series(1:4, function(i) rs_at(c(376, 484, 592, 700)[i], 230,
        rs_p("M-34-46H34L24 0H-24Z", "#eef7f7"), rs_p("M-31-34Q0-46 31-34L24 0H-24Z", "#e0a94f"), rs_p("M8-41Q24-40 31-34L24 0H8Z", "#c98f3a"),
        rs_box(-30, -112, 60, 34, "#fffdf3", 4), rs_l("M0-78V-62", "#7d98a4", 2), rs_text(0, -89, c("16.2", "17.1", "15.8", "16.6")[i], 17, "#142842", 700))),
      rs_text(538, 268, "ta sama dostawa, liczby przykładowe", 14, "#fff0d2"), tag = "Laboratorium browaru")),
  list(name = "Rok w Londynie",
    text = "Ówczesna statystyka zakładała duże próby i nie mówiła, ile można zaufać czterem pomiarom. Browar wysłał więc Gosseta do Londynu, do pracowni Karla Pearsona. Tam opracował metodę dla małych prób.",
    svg = rs_scene("s4-c", "Pracownia Pearsona w Londynie. Gosset i starszy uczony z brodą rozmawiają przy stole z papierami i mechaniczną maszyną do liczenia.",
      rs_box(0, 0, 800, 318, "#5d4030"),
      rs_series(0:3, function(j) paste0(rs_box(0, 60 + j * 60, 250, 7, "#8a5a42"), rs_series(0:12, function(i) {
        h <- 34 + (i * 7 + j * 5) %% 14
        rs_box(8 + i * 18, 60 + j * 60 - h, 14, h, c("#ad4935", "#347789", "#d9b48a", "#365475", "#94b8a6")[(i + j) %% 5 + 1], 1) }))),
      rs_box(328, 18, 190, 156, "#d6e2e4"), rs_p("M328 174V120H350V96L362 78L374 96V120H410V132H440V88H462V132H518V174Z", "#8fa9b5"), rs_l("M328 18H518V174H328ZM423 18V174M328 92H518", "#8a5a42", 8),
      rs_box(560, 30, 214, 112, "#d9b48a", 2), rs_box(568, 38, 198, 96, "#2f5148"), rs_l("M584 118H752M592 113C644 113 640 58 666 58S688 113 740 113", "#eef7f0", 3),
      rs_at(264, 160, .h4_gosset("listening")),
      rs_at(564, 158, rs_profile("#203653", "#142842", hair = "#d8d4cc", mood = "speaking"), rs_p("M-14-14Q-8 22 18 20Q32 8 30-3L16-1L6-10L-10-26Z", "#d8d4cc"), rs_l("M12-3Q18-8 28-3", "#b9b4aa", 5), sx = -1.05),
      rs_box(0, 256, 800, 62, "#a8623f"), rs_box(0, 250, 800, 9, "#c98b55"),
      rs_at(420, 252, rs_p("M-56 0L-48-42H48L56 0Z", "#39424c"), rs_p("M22-42H48L56 0H26Z", "#252d36"), rs_box(-36 + 0:4 * 13, -34, 9, 14, "#fffdf3", 1), rs_l("M52-22H72V-40", "#adb9c0", 5), rs_dots(72, -42, 6, "#ad4935")),
      rs_p("M120 250L190 238L214 250ZM620 250L690 240L720 250Z", "#fff8e4"), tag = "Pracownia Pearsona, Londyn")),
  list(name = "Podpis: Student",
    text = "Wyniki ukazały się w 1908 roku. Browar nie pozwalał pracownikom publikować pod nazwiskiem, więc Gosset podpisał artykuł „Student”. Pod tą nazwą metoda jest znana do dziś.",
    svg = rs_scene("s4-d", "Na biurku leży artykuł z 1908 roku podpisany Student, obok pióro, kłos jęczmienia i szklanka ciemnego piwa.",
      rs_box(0, 0, 800, 318, "#214d5f"), rs_p("M0 0H800V40L0 210Z", "#2d6072"), rs_p("M0 210L800 176V318H0Z", "#8a5a42"), rs_p("M0 210L800 176V184L0 220Z", "#b97a45"),
      rs_at(400, 158, rs_box(-150, -126, 310, 262, "#142842", 2, .35), rs_box(-160, -134, 310, 262, "#d9c9a5", 2), rs_box(-164, -138, 310, 262, "#fff8e4", 2),
        rs_text(-9, -108, "BIOMETRIKA, 1908", 13, "#7a5b3c", 600), rs_l("M-134-96H116", "#cfa77e", 2), rs_text(-9, -62, "The Probable Error", 23, "#142842", 700), rs_text(-9, -34, "of a Mean", 23, "#142842", 700),
        rs_text(-9, 6, "By STUDENT", 20, "#ad4935", 700), rs_l("M-134 34H116M-134 50H116M-134 66H116M-134 82H116M-134 98H40", "#d3c6a6", 4), rotate = -3),
      rs_at(108, 262, rs_oval(4, 2, 46, 8, "#4b2f27", .5), rs_p("M-34-122H34L26 0H-26Z", "#2b1a17"), rs_p("M-34-122H34L32-96H-32Z", "#f8e6bf"), rs_p("M-24-90L-19-8H-12L-16-90Z", "#5d3a30")),
      rs_at(600, 292, .h4_barley(0, 0, 1.2), rotate = 66), rs_at(610, 214, rs_p("M-4 0L78-86Q92-96 96-84Q92-74 6 6Z", "#ad4935"), rs_p("M-4 0L-18 18L6 6Z", "#ffce88")), tag = "Artykuł z 1908 roku"))
))
