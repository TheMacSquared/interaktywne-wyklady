# Historia na otwarcie wykładu 02: cholera i dwa wodociągi (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: J. Snow, „On the Mode of Communication of Cholera”, 1855; tabela
# w podręczniku Data 8, rozdz. 2.2: Southwark & Vauxhall 40 046 domów, 1263 zgony;
# Lambeth 26 107 domów, 98 zgonów.

source(file.path(project_root, "R", "story_illustrations.R"), local = TRUE)

h2_rate <- round(10000 * c(1263, 98) / c(40046, 26107))
stopifnot(h2_rate[1] == 315)
h2_rate[2] <- 37   # Snow podaje 37 (dokładnie 37.5)

.h2_street <- function(x, y, s = 1) rs_at(x, y, sx = s,
  rs_series(0:5, function(i) rs_at(135 * i, 0,
    rs_box(0, -122, 135, 122, c("#c47753", "#da9968", "#a65b47")[1 + i %% 3]),
    rs_box(104, -170, 18, 46, "#90483a"), rs_box(101, -172, 24, 7, "#693438"),
    rs_p("M0-120L20-151H126L135-120Z", "#304658"), rs_box(0, -121, 135, 7, st_paper),
    rs_box(c(13, 54, 95, 13, 95), c(-102, -102, -102, -49, -49), 26, 38, st_paper),
    rs_box(c(16, 57, 98, 16, 98), c(-99, -99, -99, -46, -46), 20, 31, "#26475b"),
    rs_box(c(16, 57, 98, 16, 98), c(-87, -87, -87, -34, -34), 20, 3, st_paper),
    rs_box(49, -56, 36, 56, "#254853"), rs_dots(76, -24, 3, st_gold))))

h_snow <- lc_story("Cholera i dwa wodociągi (Londyn, 1854)", list(
  list(name = "Jedna ulica, dwie rury",
    text = "W południowym Londynie wodę dostarczały dwie konkurujące firmy. Ich rury biegły często tą samą ulicą, więc jeden sąsiad pił wodę od jednej, a drugi od drugiej. Obie miały klientów bogatych i biednych. W mieście szerzyła się cholera.",
    svg = rs_scene("s2-a", "Rząd londyńskich domów i przekrój przez ulicę. Pod brukiem biegną dwie rury, niebieska i brązowa, a do każdego domu prowadzi odgałęzienie od jednej z nich.",
      rs_coast, .h2_street(0, 183), rs_box(0, 183, 800, 135, "#342f38"),
      rs_box(0, 183, 800, 17, "#6a7074"), rs_box(0:27 * 30, 185, 28, 8, "#969694", 2),
      rs_series(1:2, function(i) rs_at(0, c(227, 268)[i],
        rs_box(0, -10, 800, 20, c("#517e97", "#a65334")[i]),
        rs_box(0, -8, 800, 7, c("#9bdced", "#ffac69")[i]),
        rs_box(seq(120, 795, 135), -14, 10, 28, "#b3a995", 2))),
      rs_series(0:5, function(i) {
        j <- 1 + i %% 2
        rs_at(67 + 135 * i, 174, rs_box(-10, 0, 20, c(58, 99)[j], "#342f38"),
          rs_box(-7, 0, 14, c(57, 98)[j], c("#659fc1", "#ba6135")[j]),
          rs_box(-5, 0, 5, c(50, 91)[j], c("#9bdced", "#ffac69")[j]))
      }), tag = "Południowy Londyn, 1854")),
  list(name = "Skąd bierze się woda",
    text = "Różnica była niewidoczna z ulicy. Lambeth czerpała wodę z Tamizy powyżej miejsca, w którym spływały do niej ścieki. Southwark & Vauxhall czerpała ją poniżej.",
    svg = rs_scene("s2-b", "Tamiza płynąca przez miasto. Po lewej, przed ujściem ścieków, ujęcie wody firmy Lambeth. Po prawej, za ujściem ścieków, ujęcie firmy Southwark & Vauxhall w zabrudzonej wodzie.",
      rs_coast, .h2_street(0, 144, .59), .h2_street(476, 144, .59),
      rs_box(0, 136, 800, 182, "#438798"), rs_box(0, 126, 800, 22, "#75483d"),
      rs_p("M365 148Q390 217 545 228T800 316V148Z", "#827667"),
      rs_p("M382 156Q396 184 538 200T800 248V153Z", "#ad855e"),
      rs_p("M349 158V135A44 44 0 0 1 437 135V158Z", "#c48059"),
      rs_p("M361 158V136A32 32 0 0 1 425 136V158Z", "#342c32"),
      rs_p("M361 146H425L452 175Q403 185 368 168Z", "#be8956"),
      rs_ripples(0, 175, 790, 128, "#e1ece0", 48),
      rs_series(1:2, function(i) rs_at(c(146, 647)[i], 0,
        rs_l("M-48 103V169H0V212", st_ink, 20), rs_l("M-48 103V169H0V212", "#b2c5bc", 10),
        rs_box(-20, 207, 40, 15, st_ink, 3), rs_oval(0, 222, 29, 4, "#e2e4c4"))),
      rs_card(39, 20, 216, "Lambeth", type = "plain"), rs_card(516, 20, 260, "Southwark &amp; Vauxhall", type = "plain"),
      rs_card(314, 18, 158, "Ścieki", type = "plain"), rs_l("M393 62V97", st_ink, 3),
      rs_l("M274 271H522L507 258M522 271L507 284", st_paper, 4), rs_text(397, 257, "kierunek przepływu", 16, st_paper), tag = "Tamiza")),
  list(name = "Liczenie zgonów",
    text = "Lekarz John Snow ustalał, skąd miały wodę domy, w których ktoś zmarł na cholerę. Naliczył 1263 zgony wśród klientów Southwark & Vauxhall i 98 wśród klientów Lambeth. Te liczby jeszcze niczego nie dowodziły, bo pierwsza firma miała więcej klientów.",
    svg = rs_scene("s2-c", "Doktor Snow w cylindrze stoi przed drzwiami domu i zapisuje w notesie odpowiedź mieszkanki. Obok dwie liczby: 1263 i 98.",
      rs_box(0, 0, 800, 318, "#b86446"), rs_box(0, (0:15) * 22, 800, 3, "#e49964"),
      rs_box(298, 0, 247, 318, "#f5d399"), rs_box(317, 0, 207, 318, "#142d3c"),
      rs_box(335, 0, 97, 318, "#285563"), rs_box(345, 19, 76, 80, "#386e73"),
      rs_at(434, 159, sx = -1.38, st_bun("#693c35"), rs_profile("#557c80", "#214557", "#693c35", mood = "speaking")),
      rs_at(121, 174, sx = 1.38, rs_profile("#344b62", "#182837", "#392c30", mood = "reading"),
        rs_p("M-45-57L-32-66L-39-115L39-115L36-66L59-58Z", st_ink),
        rs_box(-33, -77, 70, 12, "#455367"), st_notes("#30425b")),
      rs_box(555, 49, 234, 213, st_paper, 5), rs_text(672, 81, "Liczba zgonów", 19, st_ink, 700),
      rs_text(672, c(116, 196), c("Southwark &amp; Vauxhall", "Lambeth"), 16, st_ink),
      rs_text(672, c(154, 234), c(1263, 98), 32, c(st_rust, st_teal), 700), tag = "John Snow, od domu do domu")),
  list(name = "Uczciwe porównanie",
    text = "Snow podzielił więc liczbę zgonów przez liczbę domów. Na każde 10 000 domów Southwark & Vauxhall przypadło 315 zgonów, a na 10 000 domów Lambeth 37. Wiedząc, kto dostarcza wodę, można było sporo powiedzieć o ryzyku śmierci.",
    svg = rs_diagram("Dwa paski: 315 zgonów na 10 000 domów w Southwark & Vauxhall i 37 w Lambeth.",
      st_compare("Zgony na 10 000 domów", c("Southwark &amp; Vauxhall", "Lambeth"), h2_rate, colors = c(st_rust, st_teal))))
))
