# Historia na otwarcie wykładu 01: Titanic (rozdział 00). Narzędzia: R/risk_story.R.
#
# Źródła faktów: British Wreck Commissioner's Inquiry, „Findings of the Court”
# (1912); Law Library of Congress, „Failure to Update the Law: A Titanic Mistake”.

# Bezksiężycowa noc: niebo w trzech pasach i gwiazdy.
.h1_sky <- paste0(rs_box(0, 0, 800, 318, "#142842"), rs_p("M0 96Q210 78 430 98T800 84V318H0Z", "#1b3553"),
  rs_p("M0 146Q260 128 480 148T800 138V318H0Z", "#28496b"), rs_stars(64, 150))
# Morze: horyzont na y = 196, ciemniejszy pierwszy plan.
.h1_sea <- paste0(rs_box(0, 196, 800, 122, "#214d5f"), rs_p("M0 236Q90 226 190 236T400 236T610 236T800 234V318H0Z", "#1b4053"),
  rs_l("M20 212h74m40 8h40m276-9h58m90 12h70m66-10h48M60 254h64m92 8h40m180-8h84m112 6h52", "#4d8193", 2.4, `stroke-linecap` = "round"))
.h1_front <- rs_p("M0 284Q70 270 150 282T310 281T470 284T640 280T800 276V318H0Z", "#142f42")

# Parowiec, dziób w prawo; (0, 0) na linii wody w śródokręciu, długość około 350.
.h1_funnel <- function(x) paste0(rs_p(sprintf("M%g-55L%g-108H%gL%g-55Z", x, x - 9, x + 10, x + 19), "#e2a05c"),
  rs_p(sprintf("M%g-55L%g-108H%gL%g-55Z", x + 11, x + 3, x + 10, x + 19), "#bd7339"),
  rs_p(sprintf("M%g-95L%g-110H%gL%g-95Z", x - 7, x - 10, x + 11, x + 13), "#142842"))
.h1_ship <- paste0(
  rs_l("M-136-36V-128M120-40V-132M-136-126L120-130M-136-122L-172-38M120-126L172-46M-136-112L-96-46M120-114L86-56", "#8ea6b8", 1.1),
  rs_p("M-138-34V-128H-134V-34ZM118-38V-132H122V-38Z", "#cfa77e"),
  paste(vapply(c(-84, -42, 0, 42), .h1_funnel, ""), collapse = ""),
  rs_p("M-92-66H76V-55H-92ZM62-74H84V-55H62Z", "#fffdf3"), rs_p("M-104-55H92V-44H-104Z", "#e8eef0"), rs_p("M-120-44H104V-33H-120Z", "#fffdf3"),
  rs_p("M-92-58H76V-55H-92ZM-104-47H92V-44H-104ZM-120-36H104V-33H-120Z", "#adcbd8"),
  paste(sprintf("<path d='M%g-71h17l-3 6h-11Z' fill='#f7fcfc'/>", c(-88, -64, 14, 36)), collapse = ""),
  rs_p("M-176-38Q-60-30 60-32T178-46L172 6H-146Q-170-4-176-38Z", "#20344f"),
  rs_p("M-160-12Q0-8 175-14L172 6H-146Q-155 0-160-12Z", "#142842"),
  rs_l("M-175-35Q-60-27 60-29T177-43", "#ffce88", 1.6), rs_p("M-152 0H173L172 7H-146Z", "#b04a35"),
  rs_dots(seq(-150, 160, 10), -20, 1.5, "#ffce88"), rs_dots(seq(-142, 150, 14), -11, 1.3, "#ffce88", .75),
  rs_dots(seq(-112, 96, 8), -39.5, 1.4, "#ffb75f"), rs_dots(seq(-98, 84, 8), -50.5, 1.4, "#ffb75f"), rs_box(65, -70, 16, 5, "#ffce88"))
.h1_smoke <- paste0(rs_p("M-92-108Q-120-132-160-126Q-190-146-232-132Q-268-140-300-124Q-250-122-220-112Q-180-104-150-110Q-116-98-92-108Z", "#4b6784", opacity = .55),
  rs_p("M34-108Q0-136-40-128Q-72-146-108-130Q-60-124-30-114Q6-104 34-108Z", "#5b7793", opacity = .5))
.h1_glow <- rs_l("M-140 14h36m20 6h52m22-5h60m18 6h44m-190 9h34m40 3h50m30-4h28", "#ffce88", 2.2, `stroke-linecap` = "round", opacity = .55)

# Góra lodowa: strona jasna, cień i krawędzie; (0, 0) na linii wody.
.h1_ice <- paste0(rs_p("M-96 0L-80-34L-58-46L-44-86L-20-104L2-140L26-112L44-104L58-66L84-44L104 0Z", "#f3fbfd"),
  rs_p("M2-140L26-112L44-104L58-66L84-44L104 0H34L46-40L22-62L18-96Z", "#adcbd8"), rs_p("M58-66L84-44L104 0H64L68-34Z", "#7fa9bd"),
  rs_p("M-44-86L-20-104L-26-60L-52-28L-58-46Z", "#d6edf0"), rs_p("M-96 0L-80-34L-62-20L-40 0Z", "#c4dde5"),
  rs_l("M-20-104L-26-60L-6-34L-14 0M22-62L4-44", "#8fb6c7", 1.6))

.h1_boat <- function(x, y, s = 1, flip = FALSE) rs_at(x, y, sx = if (flip) -s else s, sy = s,
  rs_l("M-34-6L-62 14M4-6L-22 16M36-7L12 15", "#cfa77e", 2.6, `stroke-linecap` = "round"),
  paste(mapply(function(k, coat, skin, hat) rs_at(k, -14, rs_p("M-9 14Q-10-1 0-2T9 14Z", coat), rs_dots(0, -7, 5.4, skin), rs_p("M-6-8Q-6-14 0-14T6-8Z", hat)),
    c(-44, -28, -12, 4, 20, 36), c("#537595", "#8a5a4a", "#347789", "#365475", "#a4654a", "#4e7a72"),
    c("#e8b58c", "#d79f74"), c("#142842", "#3b2a2a", "#f7fcfc")), collapse = ""),
  rs_p("M-64-10Q0 2 66-12L52 14Q0 20-46 14Z", "#f7fcfc"), rs_p("M-58 0Q0 10 60-1L52 14Q0 20-46 14Z", "#adcbd8"), rs_l("M-63-9Q0 3 65-11", "#cfa77e", 2.6))

h1_story <- risk_story("Katastrofa Titanica (1912)", list(
  list(name = "Ostrzeżenia o lodzie",
    text = "14 kwietnia 1912 roku Titanic płynął nocą przez północny Atlantyk. Radio przekazywało ostrzeżenia o lodzie na trasie, ale statek nie zwolnił: płynął około 22 węzłów. Lód był groźny, lecz sam w sobie nikomu jeszcze nie zaszkodził.",
    svg = rs_scene("h1-a", "Oświetlony parowiec płynie gwiaździstą nocą. Radiotelegraf odebrał ostrzeżenie o lodzie. Przed dziobem, daleko na horyzoncie, stoi góra lodowa.",
      .h1_sky, rs_at(716, 200, .h1_ice, sx = .62), rs_at(610, 198, .h1_ice, sx = -.2, sy = .2), .h1_sea,
      rs_l("M676 208h78m-60 8h52", "#adcbd8", 2.2, opacity = .5),
      rs_at(262, 226, .h1_smoke, .h1_ship, .h1_glow, sx = 1.18),
      rs_l("M52 244q24-14 48-6", "#adcbd8", 3), .h1_front,
      rs_lens("h1-al", 520, 82, 58, "M403 72L436 76H462",
        rs_p("M-42-22L34-30L42 34L-36 40Z", "#f8e6bf"), rs_p("M-42-22L34-30L35-18L-41-10Z", "#cfa77e"),
        rs_text(-1, 8, "UWAGA", 14, "#142842", 700), rs_text(0, 25, "góry lodowe", 11.5, "#142842", 600)),
      tag = "Północny Atlantyk, około 22 węzłów", tag_fill = rs_col$navy)),
  list(name = "Zderzenie",
    text = "O 23.40 obserwator zauważył górę lodową na wprost statku. Na zatrzymanie albo pełny skręt było już za późno. Burta otarła się o lód i woda zaczęła wlewać się do kolejnych przedziałów.",
    svg = rs_scene("h1-b", "Przekrój przez wodę: pod powierzchnią góra lodowa dotyka burty, a przednie przedziały statku napełniają się wodą.",
      .h1_sky, rs_at(640, 154, .h1_ice, sx = 1.05), rs_p("M0 152Q110 144 220 152T440 152T660 152T800 150V318H0Z", "#347789"),
      rs_p("M0 206Q200 192 400 208T800 200V318H0Z", "#28637a"), rs_p("M0 262Q240 246 470 264T800 254V318H0Z", "#1f5067"),
      rs_p("M530 154L500 188L520 226L560 262L618 290L680 270L742 238L760 190L750 154Z", "#8fc0cf"),
      rs_p("M640 154L664 206L640 246L618 290L680 270L742 238L760 190L750 154Z", "#6ba3b8"), rs_l("M560 262L590 206L574 154M640 246L700 214", "#b8dbe4", 1.6),
      rs_at(318, 150, sx = 1.22, .h1_smoke, .h1_ship,
        rs_p("M-170-1H172L164 34Q160 42 146 42H-128Q-152 36-170-1Z", "#7d3a35"), rs_p("M-162 14H169L164 34Q160 42 146 42H-128Q-148 36-162 14Z", "#612c2f"),
        rs_box(c(-108, -84, -60, -36, -12, 12), 4, 21, 30, "#e2a05c", 2), rs_box(c(36, 60, 84, 108, 132), 4, 21, 30, "#adcbd8", 2),
        rs_box(c(36, 60, 84, 108, 132), c(22, 18, 14, 9, 6), 21, c(12, 16, 20, 25, 28), "#2d86ae", 2)),
      rs_l("M512 178l16-9M514 190l21-1M511 202l15 9", "#ffce88", 4, `stroke-linecap` = "round"),
      rs_l("M0 152Q110 144 220 152T440 152T660 152T800 150", "#bce2e6", 3),
      rs_card(306, 238, 262, "Woda w przednich przedziałach", "uszkodzona burta pod powierzchnią"), tag = "14 kwietnia 1912, 23.40", tag_fill = rs_col$navy)),
  list(name = "Zatonięcie",
    text = "Statek zatonął po dwóch godzinach i czterdziestu minutach. Na pokładzie było ponad 2200 osób, a ocalało 712. Ta sama góra lodowa bez statku w pobliżu nie spowodowałaby żadnej straty.",
    svg = rs_scene("h1-c", "Statek tonie dziobem w dół, rufa jest uniesiona. Na pierwszym planie odpływają szalupy z ludźmi.",
      .h1_sky, rs_at(742, 198, .h1_ice, sx = .42),
      rs_l("M300 92Q318 52 322 34", "#ffce88", 1.6, `stroke-dasharray` = "3 5"), rs_l("M322 30V14M322 30L308 20M322 30L337 20M322 30L311 40M322 30L334 41", "#fffdf3", 2.2, `stroke-linecap` = "round"), rs_dots(322, 30, 4, "#fffdf3"),
      rs_at(296, 188, .h1_ship, sx = 1.12, rotate = 15), .h1_sea,
      rs_l("M250 214h70m24 8h64m-90 10h52", "#ffce88", 2.2, `stroke-linecap` = "round", opacity = .55),
      rs_l("M330 200Q400 188 478 202M352 208Q410 200 460 210", "#adcbd8", 2.4), .h1_front,
      .h1_boat(560, 236, .62, TRUE), .h1_boat(120, 236, .7), .h1_boat(414, 276, 1.05, TRUE),
      rs_card(524, 66, 212, "Ocalało 712 osób", "z ponad 2200 na pokładzie"), tag = "15 kwietnia 1912, 2.20", tag_fill = rs_col$navy)),
  list(name = "Miejsca w szalupach",
    text = "W szalupach było 1178 miejsc, czyli dla mniej więcej połowy ludzi na pokładzie. Statek spełniał przepisy, bo liczba łodzi zależała od tonażu, a najwyższy próg obejmował wszystkie statki powyżej 10 000 ton. Zgodność z przepisem nie mówiła, co się stanie, gdy szalupy będą potrzebne wszystkim naraz.",
    svg = local({
      person <- function(x, y, i) rs_at(x, y, rs_p("M-13 40Q-15 13 0 12T13 40Z", c("#537595", "#8a5a4a", "#347789", "#a4654a", "#365475")[i %% 5 + 1]),
        rs_p("M2 12Q14 14 13 40H5Z", "#142842", opacity = .22), rs_dots(0, 3, 8, c("#e8b58c", "#d79f74", "#f0c5a0")[i %% 3 + 1]),
        rs_p("M-9 2Q-10-8 0-8T9 2Q0-4-9 2Z", c("#3b2a2a", "#142842", "#7a4a30")[(i * 2) %% 3 + 1]))
      rs_diagram("Dwadzieścia dwie sylwetki, każda oznacza 100 osób. Dwanaście mieści się w szalupie, dziesięć zostaje na pokładzie.",
        paste(vapply(0:5, function(i) person(94 + i * 43, 86, i), ""), collapse = ""), paste(vapply(0:5, function(i) person(74 + i * 52, 108, i + 7), ""), collapse = ""),
        rs_p("M24 128Q204 158 388 124L352 194Q206 212 72 196Z", "#f3fbfd", stroke = "#365475", `stroke-width` = 2),
        rs_p("M42 160Q206 184 370 158L352 194Q206 212 72 196Z", "#adcbd8"), rs_l("M26 129Q204 159 386 125", "#cfa77e", 7), rs_l("M34 146Q204 172 378 142", "#365475", 1.4),
        rs_badge(374, 78, TRUE, 13),
        paste(vapply(0:9, function(i) person(470 + (i %% 5) * 58 + (i %/% 5) * 22, 88 + (i %/% 5) * 32, i + 3), ""), collapse = ""),
        rs_box(438, 160, 336, 46, "#20344f", 3), rs_l("M438 142H774M452 142V160M506 142V160M560 142V160M614 142V160M668 142V160M722 142V160M762 142V160", "#365475", 3),
        rs_dots(seq(458, 756, 33), 183, 5.5, "#ffce88"), rs_badge(762, 78, FALSE, 13),
        rs_text(206, 240, "1178 miejsc w szalupach", 17, weight = 700), rs_text(606, 240, "ponad 1000 osób bez miejsca", 17, weight = 700),
        rs_text(400, 284, "jedna sylwetka to około 100 osób", 14, "var(--upwr-ink-subtle)", 400))
    }))
))
