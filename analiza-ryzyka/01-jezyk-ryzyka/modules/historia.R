# Historia na otwarcie wykładu 01: Titanic (rozdział 00). Narzędzia: shared/lc_story.R.
#
# Źródła faktów: British Wreck Commissioner's Inquiry, „Findings of the Court”
# (1912); Law Library of Congress, „Failure to Update the Law: A Titanic Mistake”.

.h1_funnel <- function(x) rs_at(x, -56,
  rs_l("M-25 3L-9-33L23 4M-2-34L30 4", "#7498ac", .85),
  rs_p("M-9 0L-17-47H4L12 0Z", "#eaa35d"),
  rs_p("M4-47L12 0H4L-4-47Z", "#ac593b"),
  rs_p("M-17-45L-19-58H3L5-45Z", "#101f32"),
  rs_l("M-19-58H3", "#58718a", 1.6))

.h1_ship <- rs_asset("liner",
  rs_l("M-131-28L-140-113L120-119L130-30M-177-34L-139-106L-80-48M72-49L120-113L178-42M-139-106Q-20-87 121-112", "#9eb8c7", .9),
  rs_l("M-131-28L-140-116M130-30L120-121", "#d9a475", 2.5),
  rs_p("M119-95h10l-2 6h-8Z", "#fffdf3"),
  rs_dots(c(121,-140), c(-120,-115), 2, "#fff3c9"),
  rs_series(c(-76,-32,12,56), .h1_funnel),
  rs_p("M-111-35V-48H-96V-59H77V-66H94V-49H109V-35Z", "#fff2ce"),
  rs_box(c(-108,-95), c(-46,-56), c(212,186), 6, "#496984"),
  rs_box(seq(-103,99,6), -45, 4, 4, "#ffd389"),
  rs_box(seq(-91,83,7), -55, 4, 4, "#fff0bc"),
  rs_box(seq(78,90,4), -64, 3, 4, "#203653"),
  rs_p(paste(sprintf("M%g-64h16l-3 5h-10Z", c(-100,-75,-51,-27,-3,21,45)), collapse = ""), "#b5d3dd"),
  rs_p("M-180-40L-119-37L-115-32H103L110-38L181-44L172 4H-143L-158-13Q-180-17-180-40Z", "#0c1d32"),
  rs_p("M-180-39L-120-36L-116-31H104L110-37L181-43L178-30Q-21-9-180-35Z", "#263f59"),
  rs_l("M-179-39L-119-36L-115-31H104L110-37L180-43", "#f6b362", 1.7),
  rs_p("M-150-3H173L172 5H-143Z", "#a54b37"),
  rs_dots(seq(-157,161,8), -20, 1.6, "#ffd794"),
  rs_dots(seq(-142,150,12), -11, 1.2, "#e29c5c"),
  rs_dots(164, -32, 3, "#0b172a"),
  rs_l("M-157 3H173", "#add7e2", 1.5))
.h1_smoke <- paste0(
  rs_p("M-93-113Q-136-127-155-120Q-181-137-216-128Q-244-148-286-122Q-214-127-187-110Q-146-114-93-113Z", "#3c5573"),
  rs_p("M-42-114Q-98-147-137-124Q-87-124-42-114ZM1-114Q-30-137-64-127L1-114Z", "#52708b", opacity = .6))
.h1_glow <- paste0(rs_ripples(-139, 10, 270, 34, "#e4a462", 36),
  rs_p("M173 3q9-12 22-8l-10 3 22 3-37 4ZM-152 3q-25-9-54-4l-38 4 53-1-6 4Z", "#d1e8ec"))

.h1_ice <- paste0(
  rs_p("M-107 0L-98-29L-79-38L-63-76L-42-80L-23-117L10-126L26-113L38-68L68-61L99-27L108 0Z", "#f3fbfd"),
  rs_p("M-107 0L-98-29L-79-38L-63-76L-58-53L-69-27L-42-42L-23-117L-11-92L-19-40L-2-62L10-126L26-113L38-68L68-61L99-27L108 0Z", "#b2dae6"),
  rs_p("M10-126L26-113L38-68L24-82L35-23L55-46L68-61L99-27L108 0H-18L9-35L-4-26Z", "#689ab3"),
  rs_p("M-101-8L-52-23L-62-8L-19-36L-29-8L14-16L20 0H-105ZM71-53L83-14L104-5L95-27Z", "#dff7f8"),
  rs_p("M27-86L55-37L46-10L66 0H20L31-30Z", "#427593"))

.h1_passenger <- function(i, mood = "calm") rs_at(0,0,
  rs_profile(c("#497a93","#b6563a","#347789","#6c5162")[i %% 4 + 1], "#203653", mood = mood),
  if (i %% 3 == 0) rs_p("M-46-50L-20-95H24L39-55L59-53L-53-40Z","#743b35") else if (i %% 2) rs_p("M-45-52L-34-72H16L55-49Z", "#142842"),
  rs_p("M-32 5L0 40L23 5L37 21L10 90H-12L-48 18Z", "#fff0bd"),
  sx = .24)

.h1_boat <- function(rows = 1, moods = "calm") paste0(
  rs_series(seq_len(rows), function(j) rs_series(1:6, function(i)
    rs_at(-137+i*38+10*j, -23-31*(rows-j), .h1_passenger(i+j, rep_len(moods, 6)[i])))),
  rs_p("M-166-16Q4 5 163-19L130 35Q3 55-127 36Z", "#e7f2ef"),
  rs_p("M-148 12Q8 30 147 8L130 35Q3 55-127 36Z", "#80a5ba"),
  rs_l("M-166-16Q4 5 163-19", "#ca8554", 7),
  rs_l("M-149-4Q3 14 150-7", "#365475", 3),
  rs_dots(seq(-110,110,44), 4, 3.5, "#214d5f"))

h1_story <- lc_story("Katastrofa Titanica (1912)", list(
  list(name = "Ostrzeżenia o lodzie",
    text = "14 kwietnia 1912 roku Titanic płynął nocą przez północny Atlantyk. Radio przekazywało ostrzeżenia o lodzie na trasie, ale statek nie zwolnił: płynął około 22 węzłów. Lód był groźny, lecz sam w sobie nikomu jeszcze nie zaszkodził.",
    svg = rs_scene("h1-a", "Oświetlony parowiec płynie gwiaździstą nocą. Radiotelegraf odebrał ostrzeżenie o lodzie. Przed dziobem, daleko na horyzoncie, stoi góra lodowa.",
      rs_night, rs_at(694,186,.h1_ice,sx=.77), rs_sea(184,TRUE),
      rs_at(257,225,.h1_smoke,.h1_ship,.h1_glow,sx=1.27),
      rs_ripples(612,186,159,38,"#b2dae6"),
      rs_l("M420 67q11 6 0 15M427 60q20 13 0 29", "#ffce88", 3),
      rs_lens("radio-room",525,91,78,"M438 74L450 76",
        rs_box(-80,-80,160,160,"#42647b"),
        rs_at(-24,10,rs_profile("#203653","#142842",mood="reading"),
          rs_p("M-42-55L-47-75Q5-103 52-74L39-54Z","#fffdf3"),
          rs_p("M-37-56H41L62-44H-36Z","#142842"),
          rs_l("M9-83Q-12-72-9-27V22","#b0c6d0",5),
          rs_dots(-8,-27,15,"#142842"), rs_dots(-8,-27,9,"#7896aa"),sx=.78),
        rs_p("M-7 12L75 1V70H-18Z","#fff0bd"),
        rs_text(30,33,"UWAGA",13,"#8d3129",700),
        rs_text(27,48,"lód",14,"#142842",700), line="#adcbd8"),
      tag="Północny Atlantyk, około 22 węzłów", tag_fill="#365475")),
  list(name = "Zderzenie",
    text = "O 23.40 obserwator zauważył górę lodową na wprost statku. Na zatrzymanie albo pełny skręt było już za późno. Burta otarła się o lód i woda zaczęła wlewać się do kolejnych przedziałów.",
    svg = rs_scene("h1-b", "Przekrój przez wodę: pod powierzchnią góra lodowa dotyka burty, a przednie przedziały statku napełniają się wodą.",
      rs_night, rs_at(662,153,.h1_ice,sx=1.12), rs_sea(150),
      rs_p("M542 151H782L763 239L698 263L648 316L536 248L510 187Z","#80b9cd"),
      rs_p("M674 151H782L741 236L702 244L647 315L621 217Z","#417995"),
      rs_p("M542 151H638L594 172L578 235L514 188Z","#a7d6de"),
      rs_at(325,150,.h1_smoke,.h1_ship,sx=1.12),
      rs_p("M161 151H518L502 213H205Z","#8f3f35"),
      rs_series(0:9, function(i) rs_at(205+29*i,162,
        rs_box(0,0,25,37,"#ffe2ac",2),
        if (i>=5) rs_box(0,30-6*(i-5),25,7+6*(i-5),"#3486ad"))),
      rs_l("M515 179l19-15M519 184l24 2M516 190l15 18","#ffb535",4),
      rs_l("M0 151H800","#d6edf0",2),
      rs_card(286,234,286,"Woda w przednich przedziałach","uszkodzona burta pod powierzchnią"),
      tag="14 kwietnia 1912, 23.40")),
  list(name = "Zatonięcie",
    text = "Statek zatonął po dwóch godzinach i czterdziestu minutach. Na pokładzie było ponad 2200 osób, a ocalało 712. Ta sama góra lodowa bez statku w pobliżu nie spowodowałaby żadnej straty.",
    svg = rs_scene("h1-c", "Statek tonie dziobem w dół, rufa jest uniesiona. Na pierwszym planie odpływają szalupy z ludźmi.",
      rs_night, rs_at(705,183,.h1_ice,sx=.3),
      rs_at(244,199,.h1_ship,sx=1.02,rotate=21), rs_sea(182,TRUE),
      rs_ripples(82,185,196,42,"#ffce88"), rs_at(116,217,.h1_boat(moods="worried"),sx=.34),
      rs_at(550,253,.h1_boat(moods=c("worried","tired","alert","focused","distressed","worried")),sx=-1.24),
      rs_l("M475 248l-91 62M583 248l-98 68M695 243l-97 67","#e1a16d",6),
      rs_p("M300 318Q520 285 800 299V318Z","#0e243b"),
      rs_card(505,36,246,"Ocalało 712 osób","z ponad 2200 na pokładzie"),
      tag="15 kwietnia 1912, 2.20", tag_fill="#365475")),
  list(name = "Miejsca w szalupach",
    text = "W szalupach było 1178 miejsc, czyli dla mniej więcej połowy ludzi na pokładzie. Statek spełniał przepisy, bo liczba łodzi zależała od tonażu, a najwyższy próg obejmował wszystkie statki powyżej 10 000 ton. Zgodność z przepisem nie mówiła, co się stanie, gdy szalupy będą potrzebne wszystkim naraz.",
    svg = rs_diagram("Dwadzieścia dwie sylwetki, każda oznacza 100 osób. Dwanaście mieści się w szalupie, dziesięć zostaje na pokładzie.",
      rs_at(194,146,.h1_boat(2)),
      rs_series(0:9,function(i) rs_at(490+52*(i%%5)+18*(i%/%5),86+36*(i%/%5),.h1_passenger(i))),
      rs_box(444,146,320,43,"#203653",4), rs_dots(seq(470,740,30),167,6,"#ffce88"),
      rs_l("M444 131H764M458 131v16M534 131v16M610 131v16M686 131v16M754 131v16","#365475",4),
      rs_badge(348,59,TRUE,14), rs_badge(750,59,FALSE,14),
      rs_text(c(194,604),235,c("1178 miejsc w szalupach","ponad 1000 osób bez miejsca"),18,weight=700),
      rs_text(400,284,"jedna sylwetka to około 100 osób",15)))
))
