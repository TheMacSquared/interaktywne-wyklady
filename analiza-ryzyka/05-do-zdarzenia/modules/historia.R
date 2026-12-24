# Historia na otwarcie wykładu 05: numer 53 we włoskim lotto (rozdział 00).
# Narzędzia: shared/lc_story.R.
#
# Źródła faktów: 9Colonne i Quotidiano Nazionale (182 losowania bez numeru 53 na
# kole weneckim, powrót 9 lutego 2005); The Irish Times, luty 2005 (ostatnio
# w maju 2003, około 3.2 mld euro stawek w 18 miesięcy).

h5_p <- 5 / 90   # szansa numeru w jednym losowaniu: 5 kul z 90

.h5_ball <- function(n, scale=1) rs_at(0,0,
  rs_dots(0,0,26,if(n==53) "#ce7632" else "#a5c4d2"),
  rs_dots(-2,-3,23,if(n==53) "#ffce88" else "#fffdf3"),
  rs_text(-1,6,n,21,"#142842",700),sx=scale)

.h5_drum <- function(drawn=FALSE) {
  balls <- c(11,74,38,90,5,62,27,81,46,19,68,33,53,8,57,40,85,22)
  rs_at(0,0,rs_dots(0,0,102,"#c28a4f"),rs_dots(0,0,94,"#244a62"),
    rs_l("M-91 0H91M0-91V91M-66-66L66 66M66-66L-66 66","#7194a1",3),
    rs_series(seq_along(balls),function(i) {
      a <- 2.4*i
      if (drawn && balls[i]==53) return("")
      rs_at(cos(a)*18*sqrt(i),sin(a)*18*sqrt(i),.h5_ball(balls[i],.51))
    }),
    rs_p("M-81-32Q-64-83-9-85Q-46-76-81-32Z","#fffdf3"),
    rs_box(c(-113,96),-7,17,14,"#eec383"))
}
.h5_palace <- paste0(
  rs_box(0,-95,282,95,"#f1bc94"),rs_p("M282-95L340-66V0H282Z","#b66a52"),
  rs_series(0:13,function(i) rs_at(20*i,0,
    rs_p("M2 0V-22L10-32L18-22V0ZM4-39V-53L10-60L16-53V-39Z","#294960"),
    rs_p("M0-91L10-106L20-91ZM6-65L10-71L14-65L10-61Z","#fffdf3"))),
  rs_l("M0-36H282M0-92H282","#fff0d6",5),
  rs_series(0:5,function(i) rs_at(25+45*i,-75,rs_p("M-6 7V-4L0-11L6-4V7Z","#755052"))))

h5_story <- lc_story("Numer 53 w loterii weneckiej (2003–2005)", list(
  list(name = "Pięć kul z dziewięćdziesięciu",
    text = "We włoskim lotto na każdym kole losuje się 5 kul z 90. Na kole weneckim numer 53 padł w maju 2003 roku. Potem przyszło kolejne losowanie bez niego, i następne. Nikogo to jeszcze nie dziwiło.",
    svg = rs_scene("h5-a", "Wenecja od strony laguny: dzwonnica, pałac dożów, gondola. W zbliżeniu bęben z ponumerowanymi kulami.",
      rs_box(0,0,800,318,"#c5e5ea"), rs_dots(94,103,54,"#ffce88"),
      rs_cloud(86,137,1.4),rs_cloud(401,65,1.25),rs_gulls(273,44,.68),
      rs_p("M0 178L100 161L171 183L289 137L487 161L800 121V223H0Z","#83b2b7"),
      rs_series(0:2,function(i) rs_at(58+50*i,208,
        rs_box(-34,-61,68,61,"#f7e5c4"),rs_p("M-35-61Q-31-101 0-105Q34-98 35-61Z","#598594"),
        rs_p("M0-105Q34-98 35-61H12Z","#365475"),rs_box(-3,-119,6,16,"#365475"),
        rs_box(c(-21,-3,15),-47,7,28,"#365475"),sx=c(.69,1,.65)[i+1])),
      rs_at(268,208,.h5_palace),
      rs_p("M193 208V80H233V208Z","#cf6843"),rs_box(221,80,12,128,"#913933"),
      rs_l("M200 86V208M211 86V208","#ec9763",4),rs_box(189,57,48,25,"#fff0d6"),
      rs_box(seq(194,226,10),61,6,17,"#214d5f"),rs_p("M188 57L213 10L238 57Z","#347789"),
      rs_p("M213 10L238 57H219Z","#214d5f"),rs_sea(207),
      rs_ripples(173,210,60,55,"#e78b5c"),rs_ripples(272,213,268,22,"#ffe7b4"),
      rs_at(342,264,
        '<clipPath id="gondolier"><rect x="38" y="-110" width="100" height="110"/></clipPath>',
        '<g clip-path="url(#gondolier)">',
        rs_at(87,-39,rs_profile("#fffdf3","#aecbd8",mood="calm"),
          rs_l("M-58 40H38M-61 61H43","#ad4935",10),
          rs_p("M-72-54H71L35-67L26-91H-31L-40-68Z","#ffce88"),rs_l("M-40-68H36","#ad4935",9),sx=-.49),
        '</g>',
        rs_p("M-157-49Q-133-3-54-4H62Q134-5 161-51Q154 14 67 21H-65Q-137 19-157-49Z","#101e31"),
        rs_p("M-87-6L-66-30H-10L24-5Z","#a74335"),rs_l("M-158-57l8 24h15m-18-8h14m-17-8h14","#fffdf3",4),
        rs_l("M107-26L-8 43","#bc8654",6),rs_p("M104-36Q117-35 111-21L85-8L80-17Z","#fffdf3"),
        rs_oval(80,-11,6,5,"#f7b77f")),
      rs_series(0:2,function(i) rs_at(29+i*32,318,
        rs_box(-8,-88,16,92,"#fffdf3"),rs_p("M-8-76L8-88V-71L-8-59ZM-8-41L8-53V-36L-8-24Z","#ad4935"),sx=1-i*.15)),
      rs_lens("lottery",656,103,90,"M530 127L570 111",rs_at(0,0,.h5_drum(),sx=.86)),
      rs_card(555,211,213,"Padł numer 53","koło weneckie, maj 2003","plain"),tag="Wenecja, 2003")),
  list(name = "Kolejne losowania",
    text = "Mijały miesiące, a numer 53 nie wracał. Gazety liczyły losowania, a gracze nabierali przekonania, że 53 „musi” wreszcie wypaść. Każdy kolejny brak traktowali jak dowód, że wygrana jest bliżej.",
    svg = rs_diagram("Sto osiemdziesiąt dwie kartki, po jednej na każde losowanie bez numeru 53.",
      rs_series(0:181,function(i) rs_at(24+(i%%26)*21,27+(i%/%26)*34,
        rs_box(0,0,17,23,"#d6edf0",2),rs_box(0,0,17,6,"#365475",1),
        rs_l("M4 10l9 9M4 19l9-9","#ad4935",2))),
      rs_at(673,97,.h5_ball(53,2.25)),rs_badge(718,138,FALSE,16),
      rs_text(675,192,"182 losowania",21,weight=700),
      rs_text(675,218,"z rzędu bez numeru 53",16),
      rs_text(291,290,"jedna kartka to jedno losowanie",15))),
  list(name = "Pieniądze na jeden numer",
    text = "W ciągu półtora roku Włosi postawili na 53 ponad 3 miliardy euro. Niektórzy pożyczali na to pieniądze, bo wierzyli, że wygrana jest już pewna. Prasa opisywała bankructwa i rodzinne tragedie.",
    svg = rs_scene("h5-c", "Wenecka uliczka. Przed punktem lotto z plakatem numeru 53 stoi kolejka ludzi z banknotami.",
      rs_box(0,0,800,318,"#d6edf0"),
      rs_p("M0 0H213V240H0ZM244 150L333 95L472 142V240H244Z","#cd7650"),
      rs_box(285,147,195,100,"#f2bd8e"),rs_box(seq(300,430,33),155,18,40,"#35556a"),
      rs_l("M205 22Q295 116 425 16","#365475",3),
      rs_p("M244 51L272 62L260 100L233 91ZM312 64L361 51L368 89L327 97Z","#fffdf3"),
      rs_p("M398 0H800V318H398Z","#e8b786"),rs_box(427,32,340,222,"#763e32"),
      rs_box(440,45,314,192,"#203653"),rs_box(440,43,314,54,"#214d5f"),
      rs_text(594,80,"LOTTO",32,"#fff0bd",800),
      rs_p("M399 94H800V134H353Z","#fffdf3"),
      rs_series(0:6,function(i) rs_at(402+i*60,94,rs_p("M0 0H32L3 41H-29Z","#b44532"))),
      rs_box(602,145,131,95,"#fff0bd",4),rs_text(667,217,"53",71,"#aa352b",800),
      rs_at(540,204,rs_profile("#347789","#214d5f",mood="calm"),sx=-.68),
      rs_box(0,242,800,80,"#774632"),rs_box(0,241,800,14,"#d5975e"),
      rs_series(0:3,function(i) rs_at(35+i*108,219-i*6,
        rs_profile(c("#365475","#b75336","#467e78","#e2a04b")[i+1],"#203653",
          c("#13253b","#592d35","#b8bdbb","#573332")[i+1],glasses=i==2,skin=c("#d99064","#f7b77f","#efad74","#e7a069")[i+1],
          mood=c("curious","pleased","worried","smile")[i+1]),
          if(i==1) rs_p("M-8-50Q-3-13-33 11Q-44 34-65 14Q-41-1-51-34Q-64-69-22-75Z","#592d35"),
          if(i==2) rs_p("M-29-47Q-18-86 12-73L4-51L-10-24Z","#c0c6c6"),
          if(i==0) rs_p("M-39-56L-21-83L13-86L60-51Z","#326082"),
        rs_p("M-47 60Q-21 29 7 76L71 39L90 67L25 118Q-39 127-47 60Z","#365475"),
        rs_at(94,56,rs_box(0,-37,75,43,"#7db793"),rs_dots(38,-16,13,"#daebbf"),
          rs_l("M6-30H68V0H6Z","#376659",3),rotate=-19),
        rs_p("M70 45L95 16Q102 9 101 24L117 20Q132 42 85 61Z","#f7b77f"),sx=.96)),
      rs_card(32,23,259,"Ponad 3 miliardy euro","postawione na numer 53"),tag="Wenecja, 2004")),
  list(name = "9 lutego 2005",
    text = "Numer 53 wypadł dopiero po 182 losowaniach bez niego. W każdym losowaniu, także w ostatnim, jego szansa była taka sama: 5 na 90, czyli około 0.056. Kule nie wiedzą, jak długo ktoś na nie czeka. (Pozostałe numery na rysunku są przykładowe.)",
    svg = rs_scene("h5-d", "Sala losowania z kurtyną i reflektorami. Obok bębna stoi pięć wylosowanych kul, wśród nich numer 53.",
      rs_box(0,0,800,318,"#19344e"),
      rs_p("M160 0H222L353 289H48ZM535 0H577L768 289H370Z","#305573"),
      rs_p("M0 0H131Q119 113 34 172L84 318H0ZM800 0H691Q698 92 772 165L725 318H800Z","#943834"),
      rs_p("M0 0H83Q68 76 0 165ZM800 0H724L800 143Z","#cc5e3b"),
      rs_box(0,272,800,46,"#854730"),rs_box(0,272,800,8,"#d19358"),
      rs_p("M116 278L195 132H253L316 278Z","#c18243"),rs_at(224,137,.h5_drum(TRUE),sx=1.15),
      rs_box(375,204,367,75,"#142842"),rs_box(364,200,390,11,"#efbf75"),
      rs_text(560,254,"WENECJA",20,"#ffce88",700),
      rs_series(1:5,function(i) rs_at(347+i*71,if(i==3) 162 else 171,
        .h5_ball(c(42,71,53,12,86)[i],if(i==3) 1.48 else 1.12))),
      rs_card(421,38,275,sprintf("5 na 90, około %.3f",h5_p),"szansa w każdym losowaniu","plain"),tag="9 lutego 2005"))
))
