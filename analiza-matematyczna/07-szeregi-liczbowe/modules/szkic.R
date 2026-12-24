# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Szeregi liczbowe", list(

  list(title = "Suma nieskończenie wielu liczb", flow = list(
    "Upuszczasz piłkę. Po każdym odbiciu wraca na 3/4 poprzedniej wysokości, więc odbić jest nieskończenie wiele. Czy droga też jest nieskończona?",
    lc_draft_widget("Scena", "Odbicia piłki",
      see    = "Piłka, ślad jej drogi i licznik przebytych metrów.",
      action = "puszcza piłkę, dodaje odbicia i zmienia sprężystość.",
      point  = "Nieskończenie wiele odcinków może dać skończoną drogę.",
      similar = "Ryc. „Kwadrat dzielony na połowy” w tym rozdziale"),
    "Tę samą zasadę widać na kartce, bez żadnego ruchu.",
    lc_draft_widget("Pojęcie", "Kwadrat dzielony na połowy",
      see    = "Kwadrat o polu 1, w którym kolejno zamalowuje się połowę, ćwiartkę i ósmą część.",
      action = "zamalowuje kolejne części i patrzy na resztę.",
      point  = "Suma się nie kończy, ale nigdy nie wychodzi poza kwadrat, a reszta maleje do zera.",
      similar = "Ryc. „Odbicia piłki” w tym rozdziale"),
    lc_draft_formal("Suma częściowa \\(S_n\\), suma szeregu \\(S = \\lim S_n\\), szereg geometryczny \\(\\sum_{n=0}^{\\infty} aq^n = \\frac{a}{1-q}\\) dla \\(|q| < 1\\)."),
    "Ten sam rachunek rozstrzyga stary spór o 0.999…",
    lc_draft_widget("Przykłady", "Dziewiątki bez końca", weight = "A",
      see    = "Liczba 0.999… jako suma 0.9 + 0.09 + 0.009 + …",
      point  = "To nie jest liczba prawie równa 1, tylko inny zapis jedynki."),
    "A jeśli sumy częściowe nie chcą się ustalić?",
    lc_draft_widget("Galeria", "Plus jeden, minus jeden", weight = "A", moment = "przypadek brzegowy",
      see    = "Szereg 1 − 1 + 1 − 1 + … z trzema sposobami nawiasowania i z sumami częściowymi.",
      point  = "Bez granicy sum częściowych nie ma czego nawiasować.")
  )),

  list(title = "Wyrazy maleją, a suma rośnie", flow = list(
    "Układasz klocki na krawędzi stołu, każdy trochę wysunięty. Jak daleko poza stół może sięgnąć stos, zanim się przewróci?",
    lc_draft_widget("Scena", "Wychylony stos",
      see    = "Stos klocków przy krawędzi stołu i jego wychylenie.",
      action = "dokłada klocki i próbuje wysunąć stos dalej.",
      point  = "Przy odpowiedniej liczbie klocków stos sięgnie dowolnie daleko, choć każdy kolejny dodaje coraz mniej."),
    "Wychylenie to połowa sumy 1 + 1/2 + 1/3 + … (w długościach klocka). Dlaczego ta suma nie ma granicy?",
    lc_draft_widget("Pojęcie", "Paczki po co najmniej połowie",
      see    = "Wyrazy szeregu harmonicznego pogrupowane po 1, 2, 4 i 8.",
      action = "łączy wyrazy w paczki i porównuje każdą z 1/2.",
      point  = "Każda paczka dokłada co najmniej 1/2, więc suma przekroczy każdą liczbę."),
    lc_draft_formal("Szereg harmoniczny \\(\\sum\\frac{1}{n}\\) jest rozbieżny. Warunek \\(a_n \\to 0\\) jest konieczny, ale nie wystarcza."),
    "Odwrotności liczb dają sumę nieskończoną, a odwrotności kwadratów skończoną. Gdzie jest granica?",
    lc_draft_widget("Piaskownica", "Suwak wykładnika", weight = "A", moment = "przypadek brzegowy",
      see    = "Szereg o wyrazach 1/nᵖ i suwak wykładnika p wokół jedynki.",
      point  = "Próg leży dokładnie w p = 1, ale na oko go nie widać. Dowód przychodzi w wykładzie 11.")
  )),

  list(title = "Kryteria zbieżności", flow = list(
    "Większości szeregów nie umiemy zsumować. Zwykle wystarczy wiedzieć, czy suma w ogóle istnieje. Najprościej porównać szereg z takim, który już znamy.",
    lc_draft_widget("Piaskownica", "Większy i mniejszy",
      see    = "Słupki dwóch szeregów i ich sumy częściowe.",
      action = "wybiera szereg do porównania i sprawdza, czy słupki mieszczą się pod nim.",
      point  = "Szereg o wyrazach nieujemnych mniejszych niż w szeregu zbieżnym też jest zbieżny."),
    "Inny pomysł: sprawdzić, czy szereg z czasem zaczyna przypominać geometryczny.",
    lc_draft_widget("Pojęcie", "Prawie geometryczny",
      see    = "Ilorazy kolejnych wyrazów i linia na wysokości 1.",
      action = "zmienia szereg i patrzy, gdzie ustalają się ilorazy.",
      point  = "Gdy ilorazy zmierzają do liczby mniejszej od 1, wyrazy maleją jak w szeregu geometrycznym."),
    lc_draft_formal("Kryterium porównawcze, d’Alemberta \\(\\lim\\left|\\frac{a_{n+1}}{a_n}\\right|\\) i Cauchy’ego \\(\\lim\\sqrt[n]{|a_n|}\\). Granica równa 1 niczego nie rozstrzyga."),
    lc_draft_widget("Galeria", "Które kryterium?",
      see    = "Sześć szeregów: z silnią, z potęgą n-tą, wymierne i takie, w których iloraz dąży do 1.",
      action = "dobiera kryterium i sprawdza, czy dało odpowiedź.",
      point  = "Kształt wyrazu podpowiada, od czego zacząć.")
  )),

  list(title = "Szeregi o wyrazach dowolnego znaku", flow = list(
    "Krok w przód, mniejszy krok w tył, jeszcze mniejszy w przód. Dokąd dojdziesz?",
    lc_draft_widget("Piaskownica", "Krok w przód, krok w tył",
      see    = "Położenie na osi po kolejnych krokach szeregu 1 − 1/2 + 1/3 − 1/4 + …",
      action = "dodaje kroki i obserwuje odcinek, w którym leży cel.",
      point  = "Coraz mniejsze kroki na przemian zamykają cel w coraz krótszym odcinku."),
    lc_draft_formal("Kryterium Leibniza oraz zbieżność bezwzględna i warunkowa."),
    "Przy zwykłym dodawaniu kolejność nie ma znaczenia. Sprawdźmy, czy tutaj też.",
    lc_draft_widget("Piaskownica", "Ustaw sumę, jaką chcesz",
      see    = "Wyrazy dodatnie i ujemne tego samego szeregu w dwóch stosach oraz bieżąca suma.",
      action = "wybiera cel, a potem dokłada wyrazy z tego stosu, który do niego zbliża.",
      point  = "Te same liczby w innej kolejności mogą dać dowolną sumę, jeśli szereg jest zbieżny tylko warunkowo."),
    "Uporządkujmy szeregi według tego, co wytrzymują.",
    lc_draft_widget("Pojęcie", "Mapa zbieżności", weight = "B", moment = "domknięcie",
      see    = "Mapa: szeregi zbieżne bezwzględnie, zbieżne warunkowo i rozbieżne, z przykładem w każdym polu.",
      point  = "Zbieżność bezwzględna jest mocniejsza, bo znosi przestawianie wyrazów.")
  ))
), sketches = .szkice)
