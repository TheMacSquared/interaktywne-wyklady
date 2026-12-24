# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Liczby zespolone", list(

  list(title = "Skąd się wzięło i", flow = list(
    "Liczby już kilka razy okazywały się niewystarczające. Za każdym razem przybywało nowych.",
    lc_draft_widget("Pojęcie", "Równania bez rozwiązań", weight = "A", moment = "wprowadzenie",
      see    = "Równania x + 3 = 1, 2x = 1, x² = 2, x² = −1 i coraz większe zbiory liczb.",
      point  = "Każdy nowy rodzaj liczb powstał, bo jakieś równanie nie miało rozwiązania."),
    "Szesnasty wiek. Równanie x³ = 15x + 4 ma rozwiązanie x = 4, co łatwo sprawdzić. Mimo to znany wzór każe po drodze policzyć √(−121).",
    lc_draft_widget("Scena", "Bombelli nie rezygnuje",
      see    = "Kolejne kroki wzoru Cardana: pojawia się √(−121), rachunek trwa dalej, a na końcu kłopotliwe części się znoszą.",
      action = "przechodzi przez kroki i wskazuje miejsce, w którym można by się poddać.",
      point  = "Droga przez „niemożliwe” liczby prowadzi do zwykłej czwórki."),
    "Wystarczy umówić się, że i² = −1, a resztę liczyć jak na zwykłych wyrażeniach.",
    lc_draft_widget("Przykłady", "Rachunki na a + bi",
      see    = "Trzy działania: suma, iloczyn i iloraz, każde rozpisane w krokach.",
      action = "wybiera następny krok, a w ilorazie szuka mnożnika, który usunie i z mianownika.",
      point  = "Obowiązują zwykłe reguły rachunku i jedna nowa: i² = −1."),
    lc_draft_formal("Liczba zespolona \\(z = a + bi\\), sprzężenie \\(\\bar z = a - bi\\) i \\(z\\bar z = a^2 + b^2\\).")
  )),

  list(title = "Płaszczyzna zespolona", flow = list(
    "Liczby rzeczywiste leżą na osi. Dla liczby a + bi potrzeba drugiego kierunku, czyli całej płaszczyzny.",
    lc_draft_widget("Piaskownica", "Dodawanie to przesunięcie",
      see    = "Dwa punkty na płaszczyźnie i ich suma jako wierzchołek równoległoboku.",
      action = "przeciąga oba punkty.",
      point  = "Dodanie liczby zespolonej przesuwa punkt o wektor."),
    "Położenie punktu można podać na dwa sposoby: jak na mapie albo jak na radarze.",
    lc_draft_widget("Pojęcie", "Dwa adresy jednego punktu",
      see    = "Punkt z zaznaczonymi współrzędnymi a i b oraz z odległością i kątem.",
      action = "przeciąga punkt i przełącza opis.",
      point  = "Moduł i argument opisują ten sam punkt co część rzeczywista i urojona."),
    lc_draft_formal("Moduł \\(|z| = \\sqrt{a^2+b^2}\\) i argument, wyznaczony z dokładnością do \\(2\\pi\\) dla \\(z \\neq 0\\)."),
    "Zmiana znaku części urojonej też ma swój obraz.",
    lc_draft_widget("Pojęcie", "Lustro", weight = "B",
      see    = "Liczba i jej lustrzane odbicie w osi rzeczywistej, ich suma i iloczyn.",
      point  = "Sprzężenie to odbicie, a suma i iloczyn takiej pary są rzeczywiste.")
  )),

  list(title = "Mnożenie jako obrót", flow = list(
    "Mnożenie przez −1 przerzuca liczbę na drugą stronę zera, czyli obraca ją o 180°. Jakie mnożenie wykonane dwa razy daje taki sam skutek?",
    lc_draft_widget("Piaskownica", "Pół drogi do −1",
      see    = "Punkt na płaszczyźnie i jego kolejne położenia po mnożeniu przez i.",
      action = "mnoży przez i raz, dwa, trzy i cztery razy.",
      point  = "Mnożenie przez i to obrót o 90°, więc dwa takie obroty dają −1.",
      similar = "Ryc. „Iloczyn obraca i skaluje” w tym rozdziale"),
    "Skoro i obraca o 90°, sprawdźmy, co robi dowolna liczba.",
    lc_draft_widget("Piaskownica", "Iloczyn obraca i skaluje",
      see    = "Dwie liczby, ich moduły i kąty oraz iloczyn.",
      action = "przeciąga obie liczby i porównuje kąty.",
      point  = "Przy mnożeniu moduły się mnożą, a kąty dodają.",
      similar = "Ryc. „Pół drogi do −1” w tym rozdziale"),
    lc_draft_formal("Postać trygonometryczna \\(z = r(\\cos\\varphi + i\\sin\\varphi)\\) i wykładnicza \\(z = re^{i\\varphi}\\).")
  )),

  list(title = "Potęgi i pierwiastki", flow = list(
    "Jeśli jedno mnożenie obraca i skaluje, to potęgowanie powtarza ten sam ruch wiele razy.",
    lc_draft_widget("Piaskownica", "Spirala potęg",
      see    = "Punkt z i jego kolejne potęgi połączone linią.",
      action = "przesuwa z do środka okręgu jednostkowego, na okrąg i poza niego.",
      point  = "Moduł decyduje, czy potęgi zbiegają do zera, krążą po okręgu, czy uciekają."),
    "Skąd weźmie się kilka pierwiastków, skoro liczba jest jedna?",
    lc_draft_widget("Pojęcie", "Jeden punkt, wiele kątów", weight = "A",
      see    = "Jeden punkt opisany kątami φ, φ + 360°, φ + 720° i te kąty podzielone przez 3.",
      point  = "Ten sam punkt ma wiele kątów, a po podzieleniu dają one różne pierwiastki."),
    "Odwróćmy pytanie: które liczby po n takich ruchach trafiają w 1?",
    lc_draft_widget("Galeria", "Wierzchołki wielokąta",
      see    = "Rozwiązania równania \\(z^n = 1\\) dla n od 2 do 8.",
      action = "zmienia n, a potem liczbę po prawej stronie równania.",
      point  = "Pierwiastki n-tego stopnia są wierzchołkami n-kąta foremnego, dlatego jest ich n."),
    lc_draft_formal("Wzór de Moivre’a \\((\\cos\\varphi + i\\sin\\varphi)^n = \\cos n\\varphi + i\\sin n\\varphi\\) i wzór na pierwiastki n-tego stopnia.")
  )),

  list(title = "Równania i zasadnicze twierdzenie algebry", flow = list(
    "Równanie x² + 1 = 0 zmusiło nas do wprowadzenia i. Czy dla trudniejszych wielomianów trzeba będzie wymyślać kolejne liczby?",
    lc_draft_widget("Piaskownica", "Pętla wokół zera",
      see    = "Okrąg o promieniu r i jego obraz po podstawieniu do wielomianu, czyli zamknięta pętla.",
      action = "zwiększa promień od zera i patrzy, kiedy pętla przechodzi przez zero.",
      point  = "Mała pętla nie obejmuje zera (chyba że wyraz wolny jest zerem), a duża okrąża je n razy, więc po drodze musi przez nie przejść."),
    lc_draft_formal("Zasadnicze twierdzenie algebry: wielomian stopnia \\(n \\geq 1\\) ma pierwiastek zespolony, więc rozkłada się na n czynników liniowych."),
    lc_draft_widget("Przykłady", "Rozkład na czynniki",
      see    = "Trzy wielomiany o współczynnikach rzeczywistych i położenie ich pierwiastków na płaszczyźnie.",
      action = "szuka brakującego pierwiastka, znając pozostałe.",
      point  = "Przy współczynnikach rzeczywistych pierwiastki nierzeczywiste występują w sprzężonych parach.")
  )),

  list(title = "Nierówności i krzywe stożkowe", flow = list(
    "Ogrodnik wbija dwa kołki, zakłada na nie sznurek i prowadzi napiętą linię. Jaki kształt będzie miała rabata?",
    lc_draft_widget("Scena", "Dwa kołki i sznurek",
      see    = "Kołki, napięty sznurek i ślad, który zostawia.",
      action = "prowadzi sznurek, rozsuwa kołki i zmienia długość sznurka.",
      point  = "Elipsa to punkty, dla których suma odległości od dwóch kołków jest stała."),
    "Odległość od kołka to moduł różnicy liczb zespolonych. Cały opis rabaty mieści się w jednym równaniu.",
    lc_draft_widget("Galeria", "Warunek i kształt",
      see    = "Równania z modułami i krzywe, które opisują: okrąg, symetralna, elipsa, hiperbola oraz parabola jako punkty równo odległe od punktu i prostej.",
      action = "dopasowuje warunek do krzywej.",
      point  = "Jedno pytanie o odległość daje całą rodzinę krzywych."),
    "Po zamianie znaku równości na nierówność zostaje obszar zamiast linii.",
    lc_draft_widget("Piaskownica", "Od krzywej do obszaru",
      see    = "Krzywa i zaznaczony obszar po jednej z jej stron.",
      action = "zmienia znak nierówności i składa dwa warunki.",
      point  = "Krzywa jest granicą obszaru, a jeden punkt próbny mówi, po której stronie leżą rozwiązania."),
    lc_draft_formal("\\(|z-a| = r\\), \\(|z-a| + |z-b| = 2c\\), \\(\\big||z-a| - |z-b|\\big| = 2c\\) i odpowiadające im równania we współrzędnych."),
    "Zbierzmy wszystkie działania w jednym miejscu, tym razem jako ruchy.",
    lc_draft_widget("Galeria", "Działanie to ruch", weight = "B", moment = "domknięcie",
      see    = "Karty: dodawanie i przesunięcie, mnożenie i obrót ze skalowaniem, sprzężenie i odbicie, moduł różnicy i odległość.",
      point  = "Każde działanie na liczbach zespolonych to ruch na płaszczyźnie.")
  ))
), sketches = .szkice)
