# Historia na otwarcie wykładu 10: decyzja o starcie Challengera (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródła faktów: Report of the Presidential Commission on the Space Shuttle
# Challenger Accident (1986), rozdz. V i VI (zalecenie 53°F, zmiana stanowiska,
# porównanie tylko lotów z uszkodzeniami). Dane 23 lotów: UCI „Challenger USA
# Space Shuttle O-Ring” (D. Draper; Dalal, Fowlkes, Hoadley, 1989), temperatura
# w °F i to, czy któryś pierścień był uszkodzony; tamże prognoza na start, 31°F.

h10_temp_f <- c(66, 70, 69, 68, 67, 72, 73, 70, 57, 63, 70, 78, 67, 53, 67, 75, 70, 81, 76, 79, 75, 76, 58)
h10_damage <- c(0, 1, 0, 0, 0, 0, 0, 0, 1, 1, 1, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1, 0, 1) == 1
stopifnot(length(h10_temp_f) == 23L, all(h10_damage[h10_temp_f < 65]), sum(h10_damage[h10_temp_f > 65]) == 3L)

.h10_orbiter <- paste0(
  rs_p("M-30-10V-168Q-29-204 0-230Q30-203 30-168V-10Z","#e89450"),
  rs_p("M0-230Q30-203 30-168V-10H13V-163Q13-201 0-230Z","#b36134"),
  rs_l("M-30-167H30M-30-155H30","#984f2b",3),
  rs_series(c(-1,1),function(dir) rs_at(0,0,sx=dir,
    rs_p("M31-6V-163L42-192L53-163V-6Z","#fffdf3"),
    rs_p("M42-192L53-163V-6H45V-163Z","#8bacbf"),
    rs_box(31,seq(-159,-18,35),22,3,"#365475"),
    rs_p("M25 0L32-14H52L59 0Z","#1f344e"),
    rs_p("M13-98L23-67L63-27V-17H10Z","#142842"),
    rs_p("M13-98L23-67L60-26L14-31Z","#e1edf0"),
    rs_l("M25-50L43-31","#84a0b0",2))),
  rs_p("M-19-24V-119Q-17-149 0-155Q17-149 19-119V-24Z","#fffdf3"),
  rs_p("M0-155Q17-149 19-119V-24H9V-109Z","#aac5d2"),
  rs_p("M-15-123L-7-134H7L15-123L4-125H-4ZM-7-24L0-85L7-24ZM-24-9L-17-24H17L24-9Z","#142842"),
  rs_l("M-12-114V-46M-9-112H10","#8ba9bd",1.5))
.h10_gantry <- function(frost) paste0(
  rs_box(-6,-252,4,50,"#fffdf3"),rs_box(-27,-206,38,206,"#526e83"),
  rs_l("M-46 0V-211M20 0V-211","#a13e31",7),
  rs_series(1:6,function(i) rs_at(0,-35*i,
    rs_l("M-46 0L20 35M20 0L-46 35","#c45a3d",4),
    rs_box(-53,-3,81,7,"#502e3a"),rs_box(-53,-5,81,3,"#ec985a"))),
  rs_series(1:3,function(i) rs_at(18,-54*i,
    rs_box(0,-10,71,12,"#ad4935"),rs_box(57,-15,21,21,"#fffdf3"),
    rs_l("M0-11L21 2L38-11L56 2","#ffb266",3),
    if(frost) rs_p("M0 0H63L57 23L51 7L42 34L36 6L27 20L20 6L14 26L9 5Z","#def8ff"))))
.h10_base <- function(frost) paste0(
  if(frost) rs_night else rs_coast,rs_sea(196,frost),
  rs_p("M0 196L106 181L330 204L427 230L0 238Z","#347789"),
  rs_p("M0 234L255 216L436 244L800 222V318H0Z",if(frost) "#7396a9" else "#8bb097"),
  rs_p("M0 278L162 235L354 254L646 318H439L221 266L0 301Z",if(frost) "#c2dfe8" else "#f5daa6"),
  rs_at(160,249,.h10_gantry(frost),sx=.92),
  rs_box(67,246,355,12,"#142842"),rs_box(c(81,354),258,49,14,"#203653"),
  rs_p("M430 318L697 272L800 257V318Z","#214d5f"),
  rs_series(0:4,function(i) rs_grass(564+i*58,322-i*8,c(.9,1.3,.7,1.4,1.1)[i+1],
    if(frost) "#accbda" else "#347789")))
.h10_call <- function(coat,shadow,talk) paste0(
  rs_profile(coat,shadow,if(talk) "#7b5947" else "#142842",glasses=talk,
    mood=if(talk) "speaking" else "doubtful"),
  rs_p("M-58 52Q-42 27-21 55L7 78L8 16L36 23L44 101Q42 132 6 120L-52 90Z",shadow),
  rs_p("M2 42L-1 18L34 11L39 35Z","#fffdf3"),
  rs_p("M-21-46Q-4-55 6-37L-4-22L18 6L34-2Q60 5 52 21L31 34Q-10 21-26-26Z","#111f35"),
  rs_p("M4 28L-9-7L-18-28Q-18-38-11-34L1-16L-3-34Q-1-42 5-35L20-10L27 19Z","#f7b77f"),
  rs_l("M44 21Q76 40 56 85T96 116","#101e31",4))

h10_story <- lc_story("Decyzja o starcie promu Challenger (1986)", list(
  list(name = "Mroźna noc",
    text = "27 stycznia 1986 roku prom Challenger czekał na start zaplanowany na następny ranek. Prognoza zapowiadała mróz, a na wieży tworzyły się sople. Gumowe pierścienie uszczelniające rakiety boczne nigdy nie były używane w takim zimnie.",
    svg = rs_scene("h10-a", "Prom na wyrzutni w mroźną noc, na wieży wiszą sople. W zbliżeniu złącze rakiety bocznej z dwoma pierścieniami uszczelniającymi.",
      .h10_base(TRUE),rs_p("M35 249L265 32L410 245Z","#ffe2a8",opacity=.12),
      rs_at(280,245,.h10_orbiter),
      rs_lens("joint",575,108,93,"M330 155L485 125",
        rs_box(-94,-94,188,188,"#c1d9e3"),
        rs_box(-94,-94,68,188,"#ffcf90"),
        rs_p("M-26-96H54V-42H6V54H-26ZM-26 57H9V-39H54V96H-26Z","#6286a0"),
        rs_dots(8,c(-16,28),12,"#142842"),rs_dots(6,c(-18,26),5,"#91b3c5"),
        rs_l("M20-16H47L68 6H89M20 28H47L68 6","#fffdf3",3),
        rs_text(-57,6,"gaz",17,"#813d38",700),line="#f3fbfd"),
      rs_text(676,c(105,124),c("pierścienie","uszczelniające"),15,"#fffdf3",700,"start"),
      rs_card(445,228,267,"Prognoza: mróz","najzimniejszy dotąd start: około 12°C"),
      tag="Przylądek Canaveral, Floryda")),
  list(name = "Narada telefoniczna",
    text = "Wieczorem inżynierowie producenta rakiet rozmawiali z NASA. Najzimniejszy dotychczasowy start odbył się przy około 12°C i właśnie wtedy uszkodzenia pierścieni były największe. Zalecili, żeby nie startować w niższej temperaturze.",
    svg = rs_scene("h10-b", "Dwa zespoły połączone telefonem. Po lewej inżynierowie w Utah, za oknem góry; po prawej NASA na Florydzie, za oknem prom na wyrzutni.",
      rs_night,rs_p("M0 170L91 53L131 115L188 73L257 167V265H0Z","#6787a4"),
      rs_p("M34 128L91 53L122 103L83 86L70 106L65 95ZM154 101L188 73L223 121L181 96Z","#d6edf0"),
      rs_box(0,185,800,133,"#446379"),rs_box(621,18,161,172,"#d6edf0"),
      rs_box(628,25,147,157,"#203653"),rs_at(677,172,.h10_gantry(FALSE),sx=.51),
      rs_at(739,172,.h10_orbiter,sx=.52),
      rs_at(40,199,rs_profile("#adcbd8","#537595","#d5aa86",mood="worried"),sx=.83),
      rs_at(247,164,.h10_call("#fffdf3","#7092ab",TRUE),sx=1.03),
      rs_at(770,211,rs_profile("#b95a3c","#753c38","#753c38",mood="listening"),sx=-.74),
      rs_at(529,171,.h10_call("#527697","#203653",FALSE),sx=-1),
      rs_box(0,269,800,49,"#7f4e3a"),rs_box(0,265,800,10,"#c77d52"),
      rs_p("M419 0H430L381 318H370Z","#fffdf3"),
      rs_dots(527,48,37,"#fffdf3"),rs_dots(527,48,33,"#245083"),
      rs_text(527,54,"NASA",18,"#fffdf3",700),
      rs_p("M113 12H373V73H318L305 109L292 73H113Z","#fffdf3"),
      rs_text(243,39,"Nie startować",20,"#931a34",700),
      rs_text(243,61,"poniżej 12°C",18,"#931a34",700),tag="Utah i Floryda, 27 stycznia 1986")),
  list(name = "Zmiana zalecenia",
    text = "NASA zakwestionowała te argumenty, a dyrekcja producenta po naradzie we własnym gronie zmieniła zalecenie. Rano prom wystartował. Uszczelnienie zawiodło i po 73 sekundach zginęło siedmioro astronautów.",
    svg = rs_scene("h10-c", "Poranny start promu nad wybrzeżem Florydy. Prom wznosi się na słupie ognia i dymu.",
      .h10_base(FALSE),
      rs_p("M268 126L214 246H371L307 126Z","#fff2d6"),
      rs_p("M260 118L248 211L275 143L289 220L295 145L320 211L314 118Z","#ff9637"),
      rs_p("M261 117L254 169L270 122L286 184L298 118L314 166L312 117Z","#fffde8"),
      rs_at(287,134,.h10_orbiter,sx=.55),
      rs_p("M30 259Q29 209 89 224Q102 179 158 199Q166 163 212 184Q250 136 291 177Q331 158 361 195Q419 163 450 222Q540 183 572 250Q638 225 685 262Z","#c0d7dc"),
      rs_p("M0 268Q9 227 91 242Q131 202 175 232Q196 180 247 214Q280 165 335 207Q380 180 406 225Q488 200 500 244Q569 223 622 266Q470 291 336 273T0 268Z","#fffdf3"),
      rs_card(478,92,270,"Uszczelnienie zawiodło","73 sekundy po starcie ginie załoga"),tag="28 stycznia 1986")),
  list(name = "Wszystkie dane razem",
    text = "Podczas narady porównywano tylko loty z uszkodzeniami, a te zdarzały się i w chłodzie, i w cieple. Dopiero po dodaniu lotów bez uszkodzeń widać zależność: poniżej 18°C uszkodzenia wystąpiły w każdym locie, powyżej w 3 z 19.",
    svg = rs_diagram("Dwadzieścia trzy loty na osi temperatury. Wszystkie cztery najzimniejsze miały uszkodzenia. Prognoza na start Challengera leży daleko poniżej tych danych.",
      local({
        px <- function(f) 200+(f-31)*10.7
        stack <- ave(seq_along(h10_temp_f),h10_temp_f,h10_damage,FUN=seq_along)
        rs_at(0,0,rs_box(174,38,px(64.4)-174,193,"#e1f1f5"),
          rs_text(365,26,"poniżej 18°C",15),rs_text(665,26,"powyżej 18°C",15),
          rs_l("M200 45V232","#a63d34",2,`stroke-dasharray`="5 4"),
          rs_text(215,60,"prognoza −0.6°C",14,"#a63d34",700,"start"),
          rs_text(164,c(99,203),c("z uszkodzeniami","bez uszkodzeń"),16,anchor="end"),
          rs_l("M174 94H772M174 198H772M174 232H772","#99b6c1",1.5),
          rs_dots(px(h10_temp_f),ifelse(h10_damage,94,198)-14*(stack-1),4.8,
            ifelse(h10_damage,"#a63d34","#347789")),
          rs_text(px(32+1.8*seq(0,25,5)),253,seq(0,25,5),15),
          rs_text(472,277,"temperatura przy starcie (°C)",15),
          rs_text(472,305,"23 loty przed katastrofą, jedna kropka to jeden lot",14))
      })))
))
