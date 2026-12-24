# Historia na otwarcie wykładu 08: lot British Airways 9 (rozdział 00).
# Narzędzia: shared/lc_story.R. Kadry osadza stop_proto_hi.R jako punkt P28.
#
# Źródła faktów: „British Airways Flight 009” (Wikipedia); J. Albright,
# „Case Study: British Airways 9” (code7700.com). Źródła podają ponowny rozruch
# na wysokości 12 000–13 500 stóp (około 4 km). Noc była bezksiężycowa (nów 21 czerwca).

.h8_fan <- function(on) rs_asset(if (on) "fan" else "stopped",
  rs_dots(0,0,23,"#adcbd8"),rs_dots(0,0,20,"#0e2035"),
  rs_series(0:11,function(i) rs_at(0,0,rotate=i*30,
    rs_p("M-2-2Q-8-12-5-18L1-19Q-3-8 2-3Z",if(on) "#60acb8" else "#435671"))),
  rs_dots(0,0,5,"#f3fbfd"),rs_dots(0,0,3,"#365475"))

# Widok od przodu. Pylon i gondola obracają się razem ze skrzydłem.
.h8_half <- function(on) paste0(
  rs_p("M0-15L121-35L126-30L4 2Z","#7facc3"),
  rs_p("M6 4L302-27L297-19L40 26Z","#dfedf1"),
  rs_p("M10 15L298-22L284-13L36 33Z","#769db5"),
  rs_series(0:1,function(i) rs_at(94+i*103,38-i*15,
    rs_p("M-10-28L10-31L13-15H-11Z","#809daf"),.h8_fan(on))),
  if(!on) rs_l("M47 0L302-27M176-23l10-17M193-24l20-13M218-29l14-17","#96e9f4",3))

.h8_jet <- function(on=TRUE) paste0(
  rs_p("M-16-30L-6-110H6L16-30Z","#e5eef0"),rs_box(-6,-110,12,24,"#c33e31"),
  .h8_half(on),rs_at(0,0,.h8_half(on),sx=-1),
  rs_p("M-47 1Q-47-21-35-32Q-32-66 0-66Q32-66 35-32Q47-21 47 1A47 46 0 0 1-47 1Z","#fffdf3"),
  rs_p("M-46 6Q0 21 46 6Q39 47 0 47Q-39 47-46 6Z","#24476a"),
  rs_p("M-34-33L-21-47H21L34-33L18-36H-18Z","#12263b"),
  rs_l("M0-47V-36M-17-47L-21-36M17-47L21-36","#d6edf0",2),
  rs_l("M-47 3Q0 19 47 3","#b94330",4),
  rs_dots(c(-33,33),-12,4,"#ffce88"),
  if(!on) rs_l("M-42-17Q-30-63 0-65Q30-63 42-17M-12-80L-15-93M10-79l13-16","#b7f4ff",3))

.h8_status <- function(on, label) rs_at(579,25,
  rs_box(0,0,204,101,"#f3fbfd",10),
  rs_series(0:3,function(i) rs_at(31+47*i,37,
    rs_at(0,0,.h8_fan(on),sx=.91),rs_badge(14,15,on,8))),
  rs_text(102,84,label,15,"#142842",700))

.h8_dust <- function(y) rs_at(0,y,
  rs_p("M0 70Q31 3 98 37Q153-20 240 19Q329-14 373 35Q461-9 547 26Q654-7 705 22L800 3V147H0Z","#504a50"),
  rs_p("M0 87Q175 13 274 74Q340 28 469 57Q541 33 616 73L800 31V131Q498 178 0 141Z","#776a63"),
  rs_dots((1:135*73)%%800,40+(1:135*47)%%97,1.8,"#302e39",.7))
.h8_palm <- function(x,y,s) rs_at(x,y,
  rs_p("M-8 0Q-7-70 22-111L29-108Q2-50 6 0ZM23-107Q-13-147-52-108Q-16-124 16-97Q-31-109-43-66Q-13-95 21-100Q28-62 60-57L33-100Q70-118 88-87Q81-137 34-109Q44-139 64-149Q21-146 23-107Z","#0e2035"),sx=s)

h8_frames <- list(
  list(name = "Cztery silniki",
    text = "24 czerwca 1982 roku Boeing 747 linii British Airways leciał nocą z Kuala Lumpur do Perth. Na pokładzie było 247 pasażerów. Samolot miał cztery silniki, a utrata jednego z nich nie przerywa lotu. Trudno o lepszy przykład zapasu.",
    svg = rs_scene("h8-a", "Boeing 747 leci w nocy nad oceanem, wysoko nad chmurami. Pracują wszystkie cztery silniki.",
      rs_night,rs_sea(207,TRUE),rs_cloud(181,196,2.4,"#577994"),
      rs_cloud(677,226,2.7,"#50718e"),rs_cloud(440,258,1.8,"#41617d"),
      rs_at(319,144,.h8_jet(),sx=1.02,rotate=6),
      rs_p("M0 302Q48 224 171 266Q284 226 342 279Q471 266 513 318H0Z","#7295b1"),
      .h8_status(TRUE,"pracują 4 z 4 silników"),
      tag="Ocean Indyjski, 11 km nad wodą")),
  list(name = "Awaria wszystkich silników",
    text = "Na południe od Jawy w ciągu kilku minut zgasły wszystkie cztery. Kapitan Eric Moody powiedział pasażerom, że mają mały problem: stanęły wszystkie silniki. Samolot szybował, a załoga przez kilkanaście minut próbowała je uruchomić.",
    svg = rs_scene("h8-b", "Ten sam samolot opada w mętnym, ciemnym powietrzu. Dziób i krawędzie skrzydeł jarzą się, silniki nie pracują.",
      rs_night,rs_sea(220,TRUE),.h8_dust(0),
      rs_p("M0 118L800 166V234L0 187Z","#364357",opacity=.75),
      rs_l("M138 51Q451 84 709 267","#ffc481",3,`stroke-dasharray`="10 8"),
      rs_p("M688 241L726 280L673 264Z","#ffc481"),
      rs_at(303,166,.h8_jet(FALSE),sx=.96,rotate=14),
      rs_dots((1:68*79)%%800,133+(1:68*11)%%84,1.2,"#b8b8b5"),
      .h8_status(FALSE,"pracuje 0 z 4 silników"),
      tag="Lot szybowy na południe od Jawy")),
  list(name = "Wspólna przyczyna",
    text = "Silniki nie zepsuły się niezależnie od siebie. Samolot wleciał w chmurę popiołu z wulkanu Galunggung i każdy silnik zassał to samo powietrze. Radar pogodowy nie ostrzegł załogi, bo wykrywa wilgoć, a popiół był suchy. Gdyby awarie były niezależne, utrata czterech silników naraz byłaby niemal niemożliwa.",
    svg = rs_scene("h8-c", "Wulkan Galunggung wyrzuca słup popiołu. Chmura rozciąga się na trasę samolotu, w zbliżeniu popiół wpada do silnika.",
      rs_night,.h8_dust(-5),
      rs_p("M83 183Q117 157 65 127Q20 107 52 64Q74 22 132 48Q182 1 232 49Q328 20 363 107L263 130Q180 123 172 182Z","#796b65"),
      rs_p("M102 183Q143 132 74 97Q51 72 106 64Q186 85 144 121Q196 109 173 164Z","#574c4b"),
      rs_p("M0 263L91 184L132 169L184 176L256 230L401 279L800 228V318H0Z","#23354a"),
      rs_p("M0 277L133 177L83 243L123 221L111 267L418 317H0Z","#39576a"),
      rs_p("M91 183L130 165L185 175L152 191L181 249L140 204L146 189L119 195L79 241L105 193Z","#e65e30"),
      rs_l("M112 175Q84 134 72 149M132 167Q123 104 94 102M147 167Q172 82 206 110M163 165Q189 134 224 149","#ffbc49",4),
      rs_p("M0 284Q173 238 358 268T800 245V318H0Z","#13283c"),
      .h8_palm(365,318,.66),.h8_palm(300,326,.49),
      rs_at(399,111,.h8_jet(FALSE),sx=.42,rotate=7),
      rs_lens("ash-intake",661,207,82,"M475 132L585 180",
        rs_at(0,0,.h8_fan(FALSE),sx=3.45),
        rs_dots((1:80*37)%%142-76,(1:80*19)%%137-65,2.6,"#d4b28e"),line="#adcbd8"),
      rs_card(538,18,249,"Jedna chmura popiołu","to samo powietrze w czterech silnikach"),
      tag="Wulkan Galunggung, Jawa")),
  list(name = "Wyjście z chmury",
    text = "Poniżej chmury silniki dały się uruchomić. Jeden trzeba było później znowu wyłączyć, ale samolot wylądował w Dżakarcie i nikt nie zginął. O losie lotu zdecydowała nie tylko liczba silników, lecz także to, co było dla nich wspólne.",
    svg = rs_scene("h8-d", "Samolot leci pod warstwą popiołu w stronę świateł Dżakarty. Silniki znów pracują.",
      rs_night,.h8_dust(-99),
      rs_p("M0 218L211 177L366 205L557 146L800 185V318H0Z","#274860"),
      rs_series(0:20,function(i) rs_at(25+39*i,251,
        rs_box(0,-83,37,83,"#142842"), rs_box(5,seq(-78,-10,12),9,4,"#ffcd75"),
        rs_box(20,seq(-56,-10,16),7,4,"#ffc872"),sy=.28+((i*7)%%13)/14)),
      rs_box(0,249,800,69,"#0e2035"),
      rs_p("M345 250H402L637 318H113Z","#365475"),
      rs_series(0:6,function(i) rs_dots(c(341-i*i*6,406+i*i*6),251+i*i*1.7,1+i*.55,"#ffd48a")),
      rs_at(340,165,.h8_jet(),sx=.93,rotate=-3),
      rs_p("M309 156L185 298H324ZM370 152L399 301H522Z","#fff0bd",opacity=.19),
      .h8_palm(725,318,1.1),.h8_palm(651,318,.7),.h8_status(TRUE,"silniki znów pracują"),
      tag="Podejście do Dżakarty"))
)
