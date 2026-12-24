# Historia na otwarcie wykładu 03: latające bomby nad Londynem (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: R. D. Clarke, „An application of the Poisson distribution”,
# Journal of the Institute of Actuaries, 1946: 576 kwadratów po ¼ km², 537
# trafień. Tabelę liczymy tu z obu tych liczb.

source(file.path(project_root, "R", "story_illustrations.R"), local = TRUE)

h3_seen <- c(229, 211, 93, 35, 7, 1)
h3_chance <- round(576 * c(dpois(0:4, 537 / 576), ppois(4, 537 / 576, lower.tail = FALSE)))
stopifnot(sum(h3_seen) == 576, identical(h3_chance, c(227, 211, 99, 31, 7, 2)))
# Schematyczny plan: 24 × 10 kwadratów, trafienia losowe (nie są to dane Clarke'a).
h3_hits <- local({ set.seed(1944); n <- round(537 / 576 * 240); cbind(runif(n, 0, 24), runif(n, 0, 10)) })

.h3_map <- function(x, y, grid = FALSE) rs_at(x, y,
  rs_box(-12, -12, 552, 244, "#774536"), rs_box(-6, -6, 540, 232, "#f6e5c4"),
  rs_series(0:11, function(i) rs_at(44 * i, 0,
    rs_box(3, 5 + 27 * (0:7), 36, 21, "#e5d0aa", 4))),
  rs_l("M0 50L184 184L363 19L515 133M60 220L295 0M271 220L522 44M99 0L379 220", st_paper, 7),
  rs_l("M0 130C84 49 130 196 218 124S312 88 346 111S424 72 451 115S498 155 528 127", "#78afba", 15),
  if (grid) rs_l(paste0("M", 22 * (0:24), " 0V220M0 ", 22 * ((0:24) %% 11), "H528", collapse = ""), "#967e60", 1),
  rs_dots(h3_hits[, 1] * 22, h3_hits[, 2] * 22, 3.6, "#ac3429"))

h_bombs <- lc_story("Latające bomby nad Londynem (1944)", list(
  list(name = "Bomby V-1",
    text = "W 1944 roku na Londyn spadały latające bomby V-1. Nie miały pilota, a mieszkańcy próbowali odgadnąć, czy uderzają w wybrane miejsca, czy na oślep. Od odpowiedzi zależało, czy w mieście są bezpieczniejsze dzielnice.",
    svg = rs_scene("s3-a", "Nocne niebo nad Londynem przecięte światłem reflektorów. Nad katedrą Świętego Pawła leci bomba latająca V-1.",
      rs_night, rs_dots(683, 65, 38, "#fff0bc"),
      rs_series(0:20, function(i) rs_at(i * 41, 231 - (i * 17) %% 53,
        rs_box(0, 0, 42, 136, "#29455f"), rs_box(22, -24, 9, 25, "#29455f"))),
      rs_p("M54 280L250 0H388ZM606 277L178 0H310ZM738 275L749 0H800Z", "#ffedbb", opacity = .24),
      rs_at(533, 233, rs_box(-109, -43, 210, 78, st_ink),
        rs_box(-44, -80, 88, 59, st_ink), rs_box(-38 + 11 * (0:7), -77, 5, 28, "#35506a"),
        rs_p("M-49-81Q-44-133-7-139V-155H7V-139Q44-133 49-81Z", st_ink),
        rs_l("M0-150V-177M-6-171H6", st_ink, 3),
        rs_p("M-98-28V-74L-86-107L-74-74V-28ZM72-28V-72L85-98L98-72V-28Z", st_ink)),
      rs_series(0:14, function(i) rs_at(55 * i, 270 - (i * 37) %% 54,
        rs_p("M0 0L22-17L56 0V110H0ZM37-7V-30H46V-1Z", "#101e33"),
        if (i %% 3 == 0) rs_box(c(9, 23), 12, 7, 11, st_gold))),
      rs_at(265, 100, rotate = 7, sx = 1.14,
        # Dalsze skrzydło i usterzenie.
        rs_p("M-12-9L23-69L56-69L30-8Z", "#778e89"),
        rs_p("M23-69H56L30-8H25L52-66H22Z", "#c4cdaf"),
        rs_p("M-118-2L-101-28H-85L-96-1Z", "#8ba099"),
        rs_p("M-116 0L-121-38H-99L-81 0ZM-44-13L-40-32H-18L-12-13Z", "#405655"),
        # Kadłub zwęża się ku ogonowi. Jasny spód odcina się od reflektorów.
        rs_p("M-121-4L-24-14Q31-18 83-15Q115-13 134-4L138 0L134 5Q112 17 70 17H6L-121 5Z", "#d4dfd6"),
        rs_p("M-121-4L-24-14Q31-18 83-15Q119-13 136-3L130 3L92 1L70 5L39 0L-13 4L-121 1Z", "#435952"),
        rs_p("M-109-4L-24-14Q48-20 98-13L80-8L51-10L22-6L-12-9Z", "#809179"),
        rs_p("M-31 10Q90 21 132 6Q111 18 70 18H6Z", "#91b1ba"),
        rs_l("M83-15Q92 1 83 16M115-9Q121 1 115 11", "#263e44", 1.6),
        rs_l("M136 0H147M144-6V6", "#a9baca", 2),
        rs_p("M-119 0H-96L-113 26H-131ZM-19-2L30-1L-14 68H-51Z", "#293f47"),
        rs_p("M-119 0H-96L-114 23H-131ZM-19-3L30-2L-15 64H-51Z", "#748778"),
        rs_p("M24-2H30L-15 64H-20Z", "#b8c5a6"),
        rs_l("M-42 51H-12L0 33", "#435952", 1.6),
        # Silnik pulsacyjny nad kadłubem, widoczny wlot i krótki płomień.
        rs_p("M-146-47L-210-40L-182-39L-198-35L-146-32Z", "#ed8143"),
        rs_p("M-146-44L-181-39L-146-35Z", "#ffe29a"),
        rs_p("M-150-47H-86L-58-53H-12V-26H-58L-86-32H-150Z", "#344852"),
        rs_p("M-150-47H-86L-58-53H-12V-41H-60L-86-39H-150Z", "#899a94"),
        rs_l("M-149-46H-86L-58-52H-12", "#d1dcca", 2),
        rs_oval(-12, -39.5, 6, 14, "#afc0bd"), rs_oval(-11, -39.5, 4, 11, "#102335")),
      tag = "Londyn, lato 1944")),
  list(name = "Mapa pełna skupisk",
    text = "Na mapie trafień było widać skupiska. Wielu ludzi uznało je za dowód, że bomby są celowane. Tylko czy przypadkowe trafienia rozłożyłyby się po mieście równo?",
    svg = rs_scene("s3-b", "Dwoje ludzi przed dużą mapą miasta z czerwonymi punktami trafień. Kobieta wskazuje skupisko.",
      rs_box(0, 0, 800, 318, "#28505a"),
      foreground = list(rs_at(74, 193, sx = 1.33, st_bun("#894234"), rs_profile("#c4573a", "#802f37", "#894234", mood = "worried"), st_point("#b34634")),
      rs_at(729, 185, sx = -1.42, rs_profile("#527693", "#203653", "#392938", mood = "doubtful")),
      rs_card(283, 264, 237, "Celują?", type = "plain")),
      data_layer = list(.h3_map(136, 27),
      rs_l("M251 151a36 29 0 1 1-1 0M554 66a39 27 0 1 1-1 0", st_ink, 3, `stroke-dasharray` = "6 4")))),
  list(name = "Siatka kwadratów",
    text = "Statystyk R. D. Clarke podzielił południowy Londyn na 576 kwadratów, każdy o powierzchni ćwierci kilometra kwadratowego. Spadło tam 537 bomb. Policzył, ile kwadratów nie dostało żadnej, ile jedną, ile dwie i tak dalej.",
    svg = rs_scene("s3-c", "Biurko statystyka. Na planie miasta narysowano siatkę kwadratów, a dłoń z ołówkiem liczy trafienia. W lupie kwadraty z liczbami trafień.",
      rs_box(0, 0, 800, 318, "#874b34"), rs_box(0, (1:4) * 73, 800, 4, "#713b30"),
      data_layer = list(.h3_map(34, 29, TRUE),
      rs_l("M702 167L773 264", st_ink, 21, `stroke-linecap` = "round"),
      rs_box(386, 161, 66, 66, st_ink, 0, .13),
      rs_lens("counts", 672, 106, 92, "M451 173L585 132",
        rs_box(-94, -94, 188, 188, st_paper), rs_l("M-30-92V92M30-92V92M-92-30H92M-92 30H92", "#b79972"),
        # Powiększenie tych samych dziewięciu pól co na planie.
        local({
          cells <- floor(h3_hits)
          keep <- abs(cells[, 1] - 17) <= 1 & abs(cells[, 2] - 7) <= 1
          counts <- tabulate(cells[cells[, 2] == 7, 1] + 1, nbins = 24)
          paste0(rs_dots((h3_hits[keep, 1] - 17.5) * 60, (h3_hits[keep, 2] - 7.5) * 60, 5, st_rust),
            rs_box(c(-72, -12, 48), 5, 24, 23, st_paper, 3),
            rs_text(c(-60, 0, 60), 23, counts[17:19], 18, st_ink, 700))
        })),
      rs_p("M580 320L498 255L467 216L486 199Q505 191 562 219L645 263Z", "#d78054"),
      rs_l("M415 186L568 225", st_gold, 10), rs_p("M416 181L399 182L414 191Z", st_ink),
      rs_p("M603 260L560 216Q544 194 505 185L482 179Q468 178 475 190L513 210L466 199Q448 204 466 217L504 240L534 280Z", "#f7b77f"),
      rs_p("M505 291L591 232L777 318H525Z", "#345374"), rs_p("M505 291L591 232L575 221L494 275Z", st_paper),
      rs_text(32, 294, "576 kwadratów  ·  537 trafień", 21, st_paper, 700, "start")))),
  list(name = "Sam przypadek",
    text = "Potem policzył, ilu takich kwadratów należałoby się spodziewać, gdyby bomby spadały całkiem przypadkowo. Obie listy liczb prawie się pokryły. Skupiska na mapie nie były więc dowodem celowania, bo sam przypadek też je tworzy.",
    svg = rs_diagram("Liczba kwadratów z 0, 1, 2, 3, 4 oraz 5 i więcej trafieniami. Zaobserwowano 229, 211, 93, 35, 7, 1; sam przypadek dałby 227, 211, 99, 31, 7, 2.",
      rs_text(23, 28, "Liczba kwadratów", 19, weight = 700, anchor = "start"),
      rs_box(c(332, 547), 14, 16, 16, c(st_teal, "#dd9347"), 2),
      rs_text(c(357, 572), 28, c("Policzone na mapie", "Gdyby działał przypadek"), 15, anchor = "start"),
      rs_series(1:6, function(i) rs_at(78 + 129 * (i - 1), 246,
        rs_box(-56, -185, 112, 185, "#99b0bc", 5, .12),
        rs_series(1:2, function(j) {
          value <- c(h3_seen[i], h3_chance[i])[j]
          rs_at(c(-24, 24)[j], 0, rs_box(-20, -value * .74, 40, value * .74, c(st_teal, "#dd9347")[j]),
            rs_text(0, -value * .74 - 9, value, 17, weight = 700))
        }), rs_text(0, 26, c(0:4, "5 i więcej")[i], 17))),
      rs_text(400, 305, "Liczba trafień w kwadrat", 16)))
))
