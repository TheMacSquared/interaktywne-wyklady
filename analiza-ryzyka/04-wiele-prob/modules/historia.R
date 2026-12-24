# Historia na otwarcie wykładu 04: zakłady kawalera de Méré (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródło faktów: list Pascala do Fermata z 29 lipca 1654 roku (szanse zakładu
# o szóstkę w czterech rzutach jak 671 do 625, zakład w 24 rzutach niekorzystny).

h4_p_one <- 1 - (5 / 6)^4       # 0.518
h4_p_two <- 1 - (35 / 36)^24    # 0.491
stopifnot(round(1296 * h4_p_one) == 671)

.h4_rolls <- c(3, 5, 6, 2, 1, 4, 4, 6, 2, 2, 5, 3, 6, 1, 3, 3, 1, 5, 4, 2, 6, 3, 5, 5, 2, 4, 1, 1, 3, 6, 4, 5, 2, 6, 5, 1,
  6, 6, 3, 4, 1, 2, 4, 4, 5, 6, 2, 3)

.h4_die <- function(value, angle=0, size=1) {
  dots <- list(5, c(1,9),c(1,5,9),c(1,3,7,9),c(1,3,5,7,9),c(1,3,4,6,7,9))[[value]]-1
  rs_at(0,0,rs_box(-19,-14,38,38,"#cfa77e",6),rs_box(-19,-19,38,38,"#fffdf3",6),
    rs_dots((dots%%3-1)*10,(dots%/%3-1)*10,3.35,if(value==6) "#ad352b" else "#142842"),
    rotate=angle,sx=size)
}

.h4_salon <- paste0(
  rs_box(0,0,800,318,"#18354b"),
  rs_p("M0 204L800 56V318H0Z","#214d5f"),
  rs_series(0:6,function(i) rs_at(12+i*124,0,
    rs_box(0,0,7,234,"#34576a"),rs_box(8,0,3,234,"#102840"))),
  rs_l("M0 14H800M0 187H800","#aa7453",5),
  rs_p("M22 208V90A82 82 0 0 1 186 90V208Z","#e9ac76"),
  rs_dots(74,114,25,"#ffe5ac"),
  rs_p("M22 144L55 120L72 134L102 118V90L110 52L119 92V121L151 108L186 131V213H22Z","#86616a"),
  rs_p("M22 169L64 144L87 161L137 131L186 152V218H22Z","#365475"),
  rs_l("M104 8V209M22 96H186M22 147H186","#502f32",7),
  rs_p("M0 0H82Q60 82 25 123L47 216H0ZM136 0H227L209 233L170 130Z","#8d3942"),
  rs_p("M12 0H54L18 99ZM153 0H187L174 96Z","#be5941"),
  rs_l("M0 116L29 124M170 127L218 113","#ffbd60",7))

.h4_player <- function(coat,shadow,hair,plume,mood) paste0(
  rs_p("M-47-51Q-60-17-52 8Q-84 47-49 57L3 25V-42Z",hair),
  rs_profile(coat,shadow,hair,mood=mood),
  rs_p("M-47-58Q-51-6-21 17Q-1 14-14-17L-18-54Z",hair),
  rs_p("M-26 5L-2 24L20 4L42 34L22 54L-4 33L-33 48L-45 33Z","#fff8df"),
  rs_p("M-58-53L-38-109Q-5-116 26-104L37-59Z",shadow),
  rs_p("M-49-75L32-82L36-66L-54-60Z","#da9156"),
  rs_p("M-98-60Q-24-48 83-77Q64-46-17-46Q-71-41-98-60Z","#101e31"),
  rs_p("M-27-67Q-71-142-152-87L-115-90L-131-78Q-82-96-27-67Z",plume),
  rs_p("M-47 57Q-12 35 14 82L78 91L75 119H-26Q-62 104-47 57Z",coat),
  rs_p("M64 82L84 86L87 117H71Z","#fff8df"),
  rs_p("M84 91Q106 81 116 96L126 109H85Z","#f7b77f"))

.h4_candle <- paste0(rs_dots(0,-95,64,"#ffbf57",.13),rs_dots(0,-95,39,"#ffbf57",.22),
  rs_p("M-27 4L-6-9V-31H-14V-40H14V-31H6V-9L27 4Z","#c18243"),
  rs_box(-8,-81,16,43,"#fff0bd"),rs_p("M0-80Q-21-91 4-122Q2-104 11-95Q12-82 0-80Z","#ffae43"),
  rs_p("M0-80Q-7-84 0-102Q11-85 0-80Z","#fffdf3"))

h4_story <- lc_story("Zakłady kawalera de Méré (1654)", list(
  list(name = "Zakład o jedną szóstkę",
    text = "We Francji XVII wieku popularny był zakład: w czterech rzutach kostką wypadnie co najmniej jedna szóstka. Kawaler de Méré, dworzanin i gracz, wiedział, że ten zakład się opłaca. W długiej serii gier wygrywał nieco częściej, niż przegrywał.",
    svg = rs_scene("h4-a", "Paryski salon przy świecach. Dwaj gracze w strojach z epoki siedzą przy stole, na suknie leżą cztery kostki, na jednej wypadła szóstka.",
      .h4_salon,
      rs_at(218,124,.h4_player("#b44c38","#712e32","#472733","#fff0bd","pleased"),sx=.96),
      rs_at(650,122,.h4_player("#537595","#213552","#844932","#ffb535","calm"),sx=-.98),
      rs_p("M0 265Q391 187 800 254V318H0Z","#a05a38"),
      rs_p("M0 276Q391 196 800 265V318H0Z","#216559"),
      rs_at(83,259,.h4_candle),rs_at(749,259,.h4_candle,sx=.79),
      rs_at(325,219,rs_p("M-19 0L-27-61H27L19 0Z","#853d29"),
        rs_oval(0,-61,27,8,"#402631"),rs_l("M-25-47H25M-20-10H20","#e8aa55",5),rotate=52),
      rs_series(1:4,function(i) rs_at(312+61*i,c(266,281,258,273)[i],
        .h4_die(c(2,4,6,3)[i],c(-12,10,5,-12)[i]))),
      rs_card(323,24,239,"Co najmniej jedna szóstka","w czterech rzutach kostką","plain"),
      tag="Paryż, połowa XVII wieku")),
  list(name = "Zakład o dwie szóstki",
    text = "Drugi zakład dotyczył pary kostek: w 24 rzutach co najmniej raz wypadną dwie szóstki naraz. De Méré rozumował proporcją: wyników jest sześć razy więcej, więc wystarczy sześć razy więcej rzutów. Według niego oba zakłady powinny być równie dobre.",
    svg = rs_scene("h4-b", "Stół do gry widziany z góry. Dwadzieścia cztery pary kostek leżą w trzech rzędach, w jednej parze są dwie szóstki.",
      rs_box(0,0,800,318,"#633232"),rs_box(11,10,778,298,"#1b514d",16),
      rs_box(18,18,764,282,"#27705f",10),
      data_layer = list(rs_series(0:23,function(i) rs_at(85+90*(i%%8),57+66*(i%/%8),
        rs_box(-40,-25,80,54,if(i==18) "#ffbd60" else "#185950",10),
        rs_at(-18,0,.h4_die(.h4_rolls[2*i+1],i%%7-4,.78)),
        rs_at(18,0,.h4_die(.h4_rolls[2*i+2],5-i%%9,.78)))),
      rs_card(262,230,282,"Co najmniej raz dwie szóstki","w 24 rzutach parą kostek","plain")),
      tag="Dwie kostki, 36 wyników")),
  list(name = "List do Fermata",
    text = "Rachunek nie chciał się zgodzić z proporcją i de Méré opowiedział o tym Blaise’owi Pascalowi. 29 lipca 1654 roku Pascal opisał sprawę w liście do Pierre’a de Fermata. Ich korespondencję uważa się za początek rachunku prawdopodobieństwa.",
    svg = rs_scene("h4-c", "Pascal pisze list gęsim piórem przy biurku pod oknem. Na biurku stoi jego maszyna do liczenia, obok zbliżenie listu do Fermata.",
      .h4_salon,rs_p("M46 96L166 96L515 260H146Z","#ffe19c",opacity=.15),
      rs_at(256,126,rs_p("M-33-62Q-90-12-49 38L0 28V-42Z","#482d32"),
        rs_profile("#365475","#142842","#482d32",mood="reading"),
        rs_p("M-29 1L4 22L19 5L39 35L8 52L-34 34Z","#fffdf3"),
        rs_p("M-53 54Q-20 27 9 77L75 100L66 119H-19Q-67 103-53 54Z","#517597"),
        rs_p("M58 90L82 98L78 120H53Z","#fffdf3"),sx=1.09),
      rs_box(0,245,800,73,"#743f31"),rs_box(0,245,800,19,"#bc7750"),
      rs_p("M331 237L490 230L524 258H302Z","#fff0bd"),
      rs_l("M402 239L465 236M408 246L486 242","#ae875a"),
      rs_p("M358 243Q396 154 477 128Q477 160 446 177L457 176Q414 218 376 226Z","#fffdf3"),
      rs_l("M361 248Q410 175 467 138","#7e9bad",2),
      rs_p("M339 235Q353 212 369 224L382 238L367 234L359 247H337Z","#f7b77f"),
      rs_at(100,245,.h4_candle),
      rs_p("M568 203L596 187H749L765 204V251H568Z","#c07b37"),
      rs_box(568,207,197,35,"#efb555"),rs_dots(seq(588,748,32),224,12,"#73432f"),
      rs_dots(seq(588,748,32),224,6,"#ffdb8d"),
      rs_lens("letter",604,98,84,"M483 235L559 165",
        rs_box(-84,-84,168,168,"#fff0bd"),rs_text(0,-38,"Paryż",17,"#142842",700),
        rs_text(0,-15,"29 lipca 1654",16),rs_l("M-55-3H58M-55 6H42","#bb956a"),
        rs_at(-22,36,.h4_die(6,5,.88)),rs_at(22,36,.h4_die(6,-6,.88)),line="#cfa77e"),
      tag="Paryż, 29 lipca 1654")),
  list(name = "Dwa zakłady policzone",
    text = "W pierwszym zakładzie szansa wygranej wynosi 0.518, w drugim 0.491. Różnica jest mała, ale rozstrzyga, kto w długiej serii zarabia. O wyniku nie decyduje proporcja, tylko liczba powtórzeń i szansa w pojedynczym rzucie, brane razem.",
    svg = rs_diagram("Dwa paski: szansa 0.518 leży powyżej granicy 0.5, szansa 0.491 poniżej.",
      local({
        x <- function(p) 245+820*p
        rs_at(0,0,
          rs_series(1:2,function(i) {
            p <- c(h4_p_one,h4_p_two)[i]
            rs_at(0,92+104*(i-1),rs_at(44,0,.h4_die(6)),
              if(i==2) rs_at(89,0,.h4_die(6)),
              rs_text(221,6,c("4 rzuty","24 rzuty")[i],18,weight=700,anchor="end"),
              rs_box(x(0),-17,x(p)-x(0),34,c("#347789","#ad4935")[i],3),
              rs_text(x(p)+16,6,sprintf("%.3f",p),20,weight=700,anchor="start"))
          }),
          rs_l("M655 48V238","#142842",2,`stroke-dasharray`="5 4"),
          rs_text(655,32,"granica 0.5",16),rs_text(421,282,"szansa wygranej w jednej grze",16))
      })))
))
