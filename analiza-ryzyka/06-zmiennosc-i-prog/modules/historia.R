# Historia na otwarcie wykładu 06: powódź w Holandii w 1953 roku (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródła faktów: D. van Dantzig, „Economic Decision Problems for Flood Prevention”
# i wykład na kongresie matematyków w 1954 roku (CWI); „Pieter Jacobus
# Wemelsfelder” (Wikipedia): 3.28 m i 3.85 m nad NAP w Hoek van Holland, norma
# 10⁻⁴ na rok dla środkowej Holandii. Rysunek przekroju nie zachowuje skali.

.h6_level <- function(m) 239-32*m

.h6_line <- function(m, label, color="#142842") rs_at(0,.h6_level(m),
  rs_l("M20 0H343",color,2,`stroke-dasharray`="6 4"),
  rs_text(22,-7,label,15,color,700,"start"))

.h6_mill <- function(angle) rs_at(573,248,
  rs_p("M-37 0L-18-113H18L37 0Z","#b57348"),
  rs_p("M2-113H18L37 0H9Z","#76412e"),
  rs_p("M-25-109Q-21-150 0-151Q22-146 25-109Z","#213952"),
  rs_box(-6,-86,12,16,"#ffcf76"),rs_box(-8,-28,16,28,"#382f38"),
  rs_l("M-39-45H39M-36-44l13 17M36-44L23-27","#55352d",5),
  rs_series(0:3,function(i) rs_at(0,-119,rotate=90*i+angle,
    rs_p("M1-80H16V-21L1-16Z","#fff0cb"),
    rs_l("M1 0V-83M9-80V-21M0-69H17M0-55H17M0-41H17M0-27H17","#6e4131",2))),
  rs_dots(0,-119,6,"#142842"))

.h6_land <- function(storm=FALSE) paste0(
  if(storm) rs_night else rs_coast,
  rs_p("M369 193L499 171L612 184L720 158L800 168V318H369Z",if(storm) "#244158" else "#8bb9a8"),
  rs_p("M407 207L800 190V318H407Z",if(storm) "#203553" else "#508576"),
  rs_p("M434 252L590 198H615L485 252ZM520 252L638 197H660L571 252Z","#ce593f"),
  rs_p("M485 252L615 198H638L520 252ZM571 252L660 197H676L627 252Z","#ffce88"),
  .h6_mill(if(storm) 47 else 21),
  rs_series(0:1,function(i) rs_at(662+85*i,248,
    rs_p("M-34 0V-54L-5-92L27-54V0Z","#fff2d6"),
    rs_p("M-5-92H24L46-55V0H26V-54Z","#bc744c"),
    rs_p("M-41-52L-6-100H26L54-52H25L-5-87L-32-52Z","#953e30"),
    rs_box(12,-110,10,26,"#903d31"),rs_box(c(-24,4),-48,12,17,if(storm) "#ffca62" else "#365475"),
    rs_box(-15,-24,18,24,"#214d5f"),sx=.78+i*.17)),
  rs_box(389,246,411,72,"#996947"),
  rs_p("M400 271L588 266L800 288V318H400Z","#704936"),
  rs_l("M420 248H800","#325e4f",8))

.h6_wall <- function(h) sprintf("M209 318L329 %gH386L481 253L505 318Z",.h6_level(h))
.h6_bank <- function(h) paste0(
  rs_p(.h6_wall(h),"#c49968"),rs_p(sprintf("M361 %gL442 318H286Z",.h6_level(h)+10),"#805130"),
  rs_l(sprintf("M263 209L329 %gH386L481 251",.h6_level(h)),"#508576",9),
  rs_p("M210 318L261 205L284 220L250 318Z","#536b79"),
  rs_l("M252 230l20 12M241 256l20 11M230 283l22 10","#263e56",3),
  rs_box(235,42,18,215,"#fffdf3"),
  rs_box(235,seq(47,239,32),18,16,"#ac432f"),rs_box(231,39,26,6,"#142842"))

.h6_day <- function(h) paste0(.h6_land(),
  rs_at(92,209,rs_p("M-54-12H50L34 6H-36Z","#ad4935"),
    rs_p("M-5-16V-65Q27-52 37-16ZM-10-16H-43L-10-62Z","#fffdf3")),
  rs_at(0,0,rs_sea(207),sx=.47,sy=1),.h6_bank(h),rs_grass(546,318,1.3),rs_grass(762,322,1.9),rs_grass(709,326))

h6_story <- lc_story("Powódź w Holandii w 1953 roku i wysokość wałów", list(
  list(name = "Wał z zapasem",
    text = "Duża część Holandii leży poniżej poziomu morza i chronią ją wały. Budowano je według najwyższej wody, jaką dotąd zapisano. W Hoek van Holland było to 3.28 m powyżej poziomu odniesienia.",
    svg = rs_scene("h6-a", "Przekrój przez wał. Po lewej morze z łatą wodowskazową, po prawej niżej położony teren z wiatrakiem, domami i polami tulipanów. Wał sięga ponad kreskę rekordu.",
      .h6_day(3.95),.h6_line(3.28,"dotychczasowy rekord: 3.28 m"),
      rs_card(291,12,234,"Wał powyżej rekordu","poziom, którego nie przekroczono","plain"),
      tag="Holandia przed 1953 rokiem")),
  list(name = "1 lutego 1953",
    text = "W nocy na 1 lutego sztorm spiętrzył wodę do 3.85 m. Wały pękły w kilkudziesięciu miejscach i zginęło ponad 1800 osób. Rekord okazał się tylko najwyższą wartością z krótkiej serii obserwacji, a nie granicą możliwości morza.",
    svg = rs_scene("h6-b", "Nocny sztorm. Fale przelewają się przez wał, domy stoją w wodzie po dachy, ludzie ratują się łodzią.",
      .h6_land(TRUE),
      rs_p("M0 50Q80-6 153 38Q222-8 301 23Q427-4 553 22L800 8V0H0Z","#101e31"),
      rs_series(0:36,function(i) rs_at((i*97)%%820,(i*53)%%170,
        rs_l("M0 0l-14 28","#96b4cb",1.3))),
      rs_p("M0 117Q59 65 135 118Q190 147 247 103L343 111V318H0Z","#347789"),
      rs_p("M0 147Q81 100 160 148L275 133V318H0Z","#214d5f"),
      .h6_bank(3.45),
      rs_p("M430 181Q518 168 573 190T800 181V318H429Z","#347789"),
      rs_p("M420 223Q547 202 678 228T800 206V318H410Z","#245470"),
      rs_p("M250 115Q402 51 480 185L511 196L468 211L484 192L425 199L445 185Q382 96 250 128Z","#a7dce2"),
      rs_p("M0 111Q91 47 140 120Q71 80 0 124ZM254 115Q384 42 478 180Q389 69 254 115Z","#effcfc"),
      rs_ripples(432,187,344,119,"#a6d4e4"),
      .h6_line(3.28,"dawny rekord","#fffdf3"),
      rs_at(611,267,
        rs_series(0:2,function(i) rs_at(i*49-50,-41,rs_profile(c("#e99237","#b34d39","#528c99")[i+1],"#263c58",
          mood=c("focused","distressed","worried")[i+1]),sx=-.49)),
        rs_p("M-126-18Q0 9 111-15L80 26H-83Z","#c87642"),
        rs_p("M-99 7H95L80 26H-83Z","#874130"),rs_l("M-36-17L76 45","#ffce88",6)),
      rs_card(553,19,225,"Woda sięga 3.85 m","57 cm powyżej rekordu"),tag="Noc na 1 lutego 1953")),
  list(name = "Rejestr poziomów wody",
    text = "Inżynier Pieter Wemelsfelder już w 1939 roku spojrzał na zapisy inaczej. Nie szukał jednego rekordu, tylko policzył, jak często woda przekracza kolejne poziomy. Im wyższy poziom, tym rzadsze przekroczenia, ale nie widać wysokości, od której stają się niemożliwe.",
    svg = rs_diagram("Schemat: na łacie wodowskazowej im wyższy poziom, tym mniej przekroczeń.",
      rs_box(81,26,24,234,"#e4f3f4"),rs_box(81,seq(26,230,34),24,17,"#ad4935"),
      rs_text(69,c(39,246),c("wyższy","niższy"),14,anchor="end"),
      rs_series(1:7,function(i) rs_at(133,37+(i-1)*34,
        rs_l("M0 0H415","#d6e3e7",1.5),
        rs_series(seq_len(c(1,2,3,6,10,16,24)[i]),function(j) rs_at((j-1)*17,0,
          rs_p("M0-11Q-13 8 0 9Q13 8 0-11Z",if(i<=2) "#ad4935" else "#347789"))))),
      rs_lens("engineer",669,111,88,NULL,rs_box(-90,-90,180,180,"#d6edf0"),
        rs_p("M-90 16L90-3V100H-90Z","#609aa9"),
        rs_at(5,14,rs_profile("#365475","#142842","#874535",glasses=TRUE,mood="focused"),
          rs_p("M-5 24H6L10 88H-8Z","#ac3d39"),sx=-1.05)),
      rs_text(669,226,"Pieter Wemelsfelder",17,weight=700),rs_text(669,248,"inżynier, 1939",15),
      rs_text(365,295,"jedna kropla to jedno przekroczenie danego poziomu (schemat)",15))),
  list(name = "Nowa norma",
    text = "Po powodzi komisja, w której pracowali też matematycy, zmieniła pytanie. Zamiast „jak wysoka woda już była?” zapytała „jak często woda może przekroczyć wał?”. Dla środkowej Holandii przyjęto poziom przekraczany średnio raz na 10 000 lat.",
    svg = rs_scene("h6-d", "Ten sam krajobraz z wyższym wałem. Kreska normy leży wyraźnie powyżej poziomu z 1953 roku, dawny wał zaznaczono linią przerywaną.",
      .h6_day(5.3),rs_l(.h6_wall(3.95),"#fff0bd",3,`stroke-dasharray`="6 4"),
      .h6_line(3.85,"powódź 1953: 3.85 m"),.h6_line(5,"nowa norma","#216655"),
      rs_card(406,8,232,"Raz na 10 000 lat","średnia częstość przekroczenia","ok"),
      tag="Holandia po powodzi"))
))
