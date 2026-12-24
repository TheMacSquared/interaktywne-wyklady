# Historia na otwarcie wykładu 02: cholera i dwa wodociągi (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: J. Snow, „On the Mode of Communication of Cholera”, 1855; tabela
# w podręczniku Data 8, rozdz. 2.2: Southwark & Vauxhall 40 046 domów, 1263 zgony;
# Lambeth 26 107 domów, 98 zgonów.

h2_rate <- round(10000 * c(1263, 98) / c(40046, 26107))
stopifnot(h2_rate[1] == 315)
h2_rate[2] <- 37   # Snow podaje 37 (dokładnie 37.5)

.h2_house <- function(x, y, wall, shade, s = 1) rs_at(x, y, sx = s,
  rs_box(0, -128, 92, 128, wall), rs_box(74, -128, 18, 128, shade), rs_box(-3, -136, 98, 10, "#4b3a3a"), rs_box(12, -158, 14, 24, "#6b4436"), rs_box(10, -161, 18, 5, "#4b3a3a"),
  rs_box(rep(c(12, 46), 2), rep(c(-114, -72), each = 2), 20, 28, "#fff8e4"), rs_box(rep(c(14, 48), 2), rep(c(-112, -70), each = 2), 16, 24, "#ffdf9a"),
  rs_l("M22-112V-88M14-100H30M56-112V-88M48-100H64M22-70V-46M14-58H30M56-70V-46M48-58H64", "#fff8e4", 2),
  rs_box(32, -36, 20, 36, "#2f4b58"), rs_dots(48, -17, 1.8, "#ffce88"))
.h2_drop <- function(x, y, fill, s = 1) rs_at(x, y, rs_p("M0-14Q-13 4 0 10Q13 4 0-14Z", fill), sx = s)

h_snow <- lc_story("Cholera i dwa wodociągi (Londyn, 1854)", list(
  list(name = "Jedna ulica, dwie rury",
    text = "W południowym Londynie wodę dostarczały dwie konkurujące firmy. Ich rury biegły często tą samą ulicą, więc jeden sąsiad pił wodę od jednej, a drugi od drugiej. Obie miały klientów bogatych i biednych. W mieście szerzyła się cholera.",
    svg = rs_scene("s2-a", "Rząd londyńskich domów i przekrój przez ulicę. Pod brukiem biegną dwie rury, niebieska i brązowa, a do każdego domu prowadzi odgałęzienie od jednej z nich.",
      rs_box(0, 0, 800, 318, "#b9c7c9"), rs_p("M0 0H800V60Q500 100 0 74Z", "#d3dcd8"), rs_cloud(150, 52, 1.2, "#e8ece6"), rs_cloud(640, 66, 1.3, "#e8ece6"),
      rs_series(0:7, function(i) .h2_house(10 + i * 99, 176, c("#a8623f", "#c08a5f", "#94524a", "#b87a55")[i %% 4 + 1], c("#7f4631", "#966744", "#6f3b38", "#8f5b3e")[i %% 4 + 1])),
      rs_box(0, 176, 800, 16, "#d9ccb4"), rs_box(0, 192, 800, 14, "#8f8478"), rs_box(0, 206, 800, 112, "#5a4238"),
      rs_dots((0:39 * 97) %% 800, 212 + (0:39 * 31) %% 100, 2.4, "#785a4a"),
      rs_box(0, 228, 800, 15, "#4b91b0"), rs_box(0, 230, 800, 4, "#8cc3d8"), rs_box(0, 264, 800, 15, "#8a7434"), rs_box(0, 266, 800, 4, "#b89f55"),
      rs_series(0:7, function(i) if (i %in% c(0, 3, 4, 6)) rs_l(sprintf("M%g 230V178", 52 + i * 99), "#4b91b0", 7) else rs_l(sprintf("M%g 266V178", 52 + i * 99), "#8a7434", 7)),
      rs_text(786, 257, "Lambeth", 14, "#fffdf3", anchor = "end"), rs_text(786, 295, "Southwark & Vauxhall", 14, "#fffdf3", anchor = "end"),
      tag = "Południowy Londyn, 1854")),
  list(name = "Skąd bierze się woda",
    text = "Różnica była niewidoczna z ulicy. Lambeth czerpała wodę z Tamizy powyżej miejsca, w którym spływały do niej ścieki. Southwark & Vauxhall czerpała ją poniżej.",
    svg = rs_scene("s2-b", "Tamiza płynąca przez miasto. Po lewej, przed ujściem ścieków, ujęcie wody firmy Lambeth. Po prawej, za ujściem ścieków, ujęcie firmy Southwark & Vauxhall w zabrudzonej wodzie.",
      rs_box(0, 0, 800, 318, "#e8d9b8"), rs_p("M0 118Q200 82 420 108T800 92V200H0Z", "#94b8a6"),
      rs_series(0:9, function(i) rs_at(372 + i * 44, 130, rs_box(0, -(26 + i * 37 %% 34), 34, 60 + i * 37 %% 34, c("#8f6d62", "#a8846c", "#75606a")[i %% 3 + 1]), rs_box(8, -(16 + i * 37 %% 34), 7, 10, "#ffe5ac"), rs_box(21, -(16 + i * 37 %% 34), 7, 10, "#ffe5ac"))),
      rs_p("M0 164Q230 140 420 158T800 150V318H0Z", "#609aa9"), rs_p("M0 214Q220 190 430 206T800 196V318H0Z", "#4d8798"),
      rs_p("M396 158Q470 178 560 176T800 170V318H470Q520 250 430 206Z", "#8a7a45", opacity = .85), rs_p("M440 200Q560 224 800 210V318H520Q540 250 440 200Z", "#6f6236", opacity = .75),
      rs_ripples(20, 180, 350, 100, "#cfe9ec", 26), rs_ripples(520, 200, 260, 90, "#b7a86a", 20),
      rs_series(0:1, function(i) rs_at(404 + i * 52, 152, rs_box(-18, -12, 36, 26, "#5d5a56"), rs_oval(0, 4, 11, 9, "#2c2a28"), rs_p("M-9 6Q-12 30 4 48H20Q8 28 9 6Z", "#6f6236"))),
      rs_series(0:1, function(i) rs_at(c(150, 666)[i + 1], 172, rs_box(-34, -74, 68, 78, c("#fffdf3", "#d8b18a")[i + 1]), rs_box(16, -74, 18, 78, c("#c4d4d6", "#a87c5a")[i + 1]), rs_p("M-42-74L0-104L42-74Z", "#365475"), rs_box(-22, -56, 14, 20, "#365475"), rs_box(0, -56, 14, 20, "#365475"),
        rs_l("M-10 0V52H-34", c("#4b91b0", "#8a7434")[i + 1], 11), .h2_drop(2, -14, c("#4b91b0", "#8a7434")[i + 1], 1.1))),
      rs_l("M236 262H330M318 252L332 262L318 272", "#fffdf3", 4), rs_text(282, 288, "nurt rzeki", 14, "#fffdf3"),
      rs_card(56, 10, 190, "Lambeth", "powyżej ścieków", "ok"), rs_card(552, 10, 228, "Southwark & Vauxhall", "poniżej ścieków"),
      tag = "Tamiza")),
  list(name = "Liczenie zgonów",
    text = "Lekarz John Snow ustalał, skąd miały wodę domy, w których ktoś zmarł na cholerę. Naliczył 1263 zgony wśród klientów Southwark & Vauxhall i 98 wśród klientów Lambeth. Te liczby jeszcze niczego nie dowodziły, bo pierwsza firma miała więcej klientów.",
    svg = rs_scene("s2-c", "Doktor Snow w cylindrze stoi przed drzwiami domu i zapisuje w notesie odpowiedź mieszkanki. Obok dwie liczby: 1263 i 98.",
      rs_box(0, 0, 800, 318, "#94524a"), rs_series(0:12, function(j) rs_l(paste0("M0 ", j * 24, "H800", paste0("M", (0:16) * 50 + (j %% 2) * 25, " ", j * 24, "v24", collapse = "")), "#7f423d", 2)),
      rs_box(0, 268, 800, 50, "#b7a88f"), rs_box(470, 34, 178, 240, "#fff0d2"), rs_box(486, 50, 146, 224, "#1f2f3a"), rs_p("M486 50H500V274H486Z", "#3c5866"), rs_box(456, 268, 208, 16, "#d9ccb4"),
      rs_p("M470 34Q559-28 648 34Z", "#d9b48a"), rs_box(676, 60, 96, 130, "#fff0d2"), rs_box(684, 68, 80, 114, "#ffdf9a"), rs_l("M724 68V182M684 124H764", "#fff0d2", 5),
      rs_at(582, 162, rs_profile("#347789", "#214d5f", hair = "#844932", mood = "worried"), rs_p("M-32-54Q-34-92 6-90Q38-88 38-62Q4-72-14-44L-24-28Z", "#fffdf3"), rs_p("M-32 40L4 34L36 44L30 123H-34Z", "#fffdf3"), sx = -1.02),
      rs_at(362, 158, rs_profile("#203653", "#101e31", hair = "#3a2a26", mood = "listening"), rs_p("M-28-32Q-26-8-6-8L-8-30L-16-44Z", "#3a2a26"), rs_p("M-40-62H52L56-54H-44Z", "#101e31"), rs_p("M-26-62L-30-122H40L36-62Z", "#142842"), rs_p("M-27-72H37L36-62H-26Z", "#8d3942"), sx = 1.06),
      rs_p("M344 238L414 214L420 236L356 270Z", "#203653"), rs_p("M414 206L462 194L472 246L424 258Z", "#fff8e4"), rs_l("M424 218L456 210M426 228L460 220M430 238L452 233", "#7d98a4", 2), rs_dots(420, 228, 9, "#f7b77f"),
      rs_card(26, 40, 218, "1263 zgony", "Southwark & Vauxhall"), rs_card(26, 122, 218, "98 zgonów", "Lambeth", "ok"),
      tag = "John Snow, od domu do domu")),
  list(name = "Uczciwe porównanie",
    text = "Snow podzielił więc liczbę zgonów przez liczbę domów. Na każde 10 000 domów Southwark & Vauxhall przypadło 315 zgonów, a na 10 000 domów Lambeth 37. Wiedząc, kto dostarcza wodę, można było sporo powiedzieć o ryzyku śmierci.",
    svg = rs_diagram("Dwa paski: 315 zgonów na 10 000 domów w Southwark & Vauxhall i 37 w Lambeth.",
      rs_text(230, 42, "Zgony na 10 000 domów", 18, weight = 700, anchor = "start"),
      rs_series(1:2, function(i) rs_at(0, c(112, 212)[i], .h2_drop(34, 0, c("#8a7434", "#4b91b0")[i], 1.7),
        rs_text(212, -2, c("Southwark & Vauxhall", "Lambeth")[i], 15, weight = 700, anchor = "end"), rs_text(212, 18, c("40 046 domów", "26 107 domów")[i], 13, "var(--upwr-ink-soft)", 400, "end"),
        rs_box(230, -25, h2_rate[i] * 1.5, 50, c("#ad4935", "#347789")[i], 3), rs_text(244 + h2_rate[i] * 1.5, 8, h2_rate[i], 24, weight = 700, anchor = "start"))),
      rs_l("M230 66V256", "#7d98a4", 2), rs_text(230, 292, "ta sama ulica, ta sama epidemia, inna woda", 15, "var(--upwr-ink-soft)", 400, "start")))
))
