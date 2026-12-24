# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Wartości własne", list(

  list(title = "Kierunki, które się nie obracają", flow = list(
    "Co miesiąc część klientów przechodzi od jednego operatora do drugiego, zawsze w tych samych proporcjach. Czy rynek kiedyś się ustali?",
    lc_draft_widget("Scena", "Dwaj operatorzy",
      see    = "Podział klientów miesiąc po miesiącu jako strzałka na płaszczyźnie.",
      action = "zmienia początkowy podział i przesuwa miesiące.",
      point  = "Niezależnie od startu strzałka zbliża się do tego samego kierunku, którego macierz już nie zmienia."),
    "Takich kierunków można szukać dla każdej macierzy.",
    lc_draft_widget("Piaskownica", "Znajdź strzałkę, która nie skręca",
      see    = "Wektor x i jego obraz Ax.",
      action = "obraca x, aż obie strzałki znajdą się na jednej prostej.",
      point  = "Na niektórych kierunkach macierz działa jak zwykłe mnożenie przez liczbę."),
    lc_draft_formal("Wektor własny i wartość własna: \\(A\\vec{x} = \\lambda\\vec{x}\\), \\(\\vec{x} \\neq \\vec{0}\\).")
  )),

  list(title = "Wielomian charakterystyczny", flow = list(
    "Obracanie strzałki to zgadywanie. Potrzebny jest sposób, który wskaże wartości własne od razu.",
    lc_draft_widget("Pojęcie", "Dla jakiego λ figura się zapada",
      see    = "Obraz kwadratu po przekształceniu A − λI i wykres jego wyznacznika w zależności od λ.",
      action = "przesuwa λ i czeka, aż pole spadnie do zera.",
      point  = "Wartości własne to te λ, dla których A − λI zgniata płaszczyznę."),
    lc_draft_formal("Równanie charakterystyczne \\(\\det(A - \\lambda I) = 0\\) i krotność pierwiastka."),
    "Równanie kwadratowe może mieć dwa pierwiastki, jeden podwójny albo żadnego rzeczywistego. Każdy przypadek wygląda inaczej.",
    lc_draft_widget("Galeria", "Trzy macierze, trzy wykresy",
      see    = "Rozciąganie, ścinanie i obrót, a obok ich wielomiany charakterystyczne.",
      action = "dopasowuje wykres do przekształcenia.",
      point  = "Obrót o kąt inny niż 0° i 180° nie ma rzeczywistych wartości własnych, bo skręca każdą strzałkę.")
  )),

  list(title = "Podprzestrzenie niezmiennicze i diagonalizacja", flow = list(
    "Globus obraca się wokół osi. Punkty na osi stoją, a płaszczyzna równika przechodzi na siebie.",
    lc_draft_widget("Pojęcie", "Oś i równik",
      see    = "Kula w obrocie, jej oś i płaszczyzna równika.",
      action = "obraca kulę i sprawdza, które proste i płaszczyzny zostają na miejscu.",
      point  = "Zbiór może zostać na miejscu jako całość, choć jego punkty się poruszają."),
    lc_draft_formal("Podprzestrzeń niezmiennicza: \\(A\\vec{x} \\in V\\) dla każdego \\(\\vec{x} \\in V\\)."),
    "Jeśli niezmienniczych kierunków jest dość, można ustawić wzdłuż nich osie.",
    lc_draft_widget("Piaskownica", "Ta sama macierz w lepszych osiach",
      see    = "Dwie siatki: zwykła i ułożona wzdłuż wektorów własnych.",
      action = "przełącza siatkę i patrzy na to samo przekształcenie.",
      point  = "W osiach własnych macierz tylko rozciąga, każdą oś osobno."),
    lc_draft_formal("\\(A = PDP^{-1}\\), więc \\(A^n = PD^nP^{-1}\\)."),
    lc_draft_widget("Piaskownica", "Setna potęga",
      see    = "Wektor po kolejnych zastosowaniach macierzy i jego składowe wzdłuż osi własnych.",
      action = "zmienia wektor początkowy i liczbę powtórzeń.",
      point  = "Po wielu krokach zwykle przeważa kierunek o największej co do modułu wartości własnej."),
    "Nie zawsze się to udaje. Ścinanie ma tylko jeden kierunek własny, więc osi nie wystarcza i diagonalizacja nie istnieje."
  )),

  list(title = "Rodzaje macierzy i rzut ortogonalny", flow = list(
    "W południe słońce świeci prosto z góry i rzuca cień na ziemię. Jaki cień ma cień?",
    lc_draft_widget("Scena", "Cień cienia",
      see    = "Przedmiot, jego cień na płaszczyźnie i drugi rzut tego cienia.",
      action = "zmienia przedmiot i powtarza rzut.",
      point  = "Powtórzony rzut niczego już nie zmienia."),
    "Cień jest też najbliższym punktem na płaszczyźnie, a to przydaje się daleko poza geometrią.",
    lc_draft_widget("Piaskownica", "Najbliższy punkt",
      see    = "Punkt, prosta i odcinek do wybranego miejsca na prostej.",
      action = "przesuwa miejsce na prostej, szukając najkrótszego odcinka.",
      point  = "Rzut ortogonalny daje najlepsze przybliżenie. Na tym opiera się regresja liniowa."),
    lc_draft_formal("Rzut ortogonalny: \\(P^2 = P = P^T\\)."),
    "Rzut to jeden z kilku rodzajów macierzy, które rozpoznaje się po wyglądzie i po działaniu.",
    lc_draft_widget("Galeria", "Rodzaje macierzy",
      see    = "Macierz diagonalna, symetryczna, ortogonalna i macierz rzutu, każda z siatką i osiami własnymi.",
      action = "dopasowuje zapis macierzy do jej działania.",
      point  = "Z budowy macierzy można przewidzieć, co zrobi z siatką."),
    lc_draft_formal("Macierz symetryczna rzeczywista ma prostopadłe osie własne, a ortogonalna (\\(Q^TQ = I\\)) zachowuje długości.")
  )),

  list(title = "Twierdzenie Cayleya–Hamiltona", flow = list(
    "Zastosuj macierz do wektora raz i drugi raz. Na płaszczyźnie trzecia strzałka zawsze daje się złożyć z dwóch poprzednich. Czy współczynniki zależą od wektora?",
    lc_draft_widget("Piaskownica", "Trzecia strzałka z dwóch",
      see    = "Wektory x, Ax i A²x oraz łamana złożona z dwóch pierwszych.",
      action = "zmienia wektor x i sprawdza, czy współczynniki zostają takie same.",
      point  = "Te same dwa współczynniki działają dla każdego wektora, a wyznacza je wielomian charakterystyczny."),
    lc_draft_formal("Każda macierz kwadratowa spełnia swój wielomian charakterystyczny. Dla 2×2: \\(A^2 - (\\mathrm{tr}\\,A)A + (\\det A)I = 0\\)."),
    "Zamiast mnożyć macierze, można więc podstawiać do gotowego wzoru.",
    lc_draft_widget("Przykłady", "Potęgi i odwrotność z jednego wzoru",
      see    = "Macierz 2×2 i kolejne przekształcenia wzoru: na \\(A^2\\), \\(A^3\\) oraz \\(A^{-1}\\).",
      action = "wybiera następny krok i sprawdza wynik zwykłym mnożeniem.",
      point  = "Każda potęga macierzy 2×2 to kombinacja A oraz I."),
    "Ten sam wzór można czytać jako wielomian, którego współczynniki są macierzami. Tak wygląda jego dowód.",
    lc_draft_widget("Pojęcie", "Wielomian z macierzy",
      see    = "Macierz, której wpisy zależą od λ, rozłożona na sumę: macierz przy λ², przy λ i wolna.",
      action = "rozkłada wpisy na składniki i składa je z powrotem.",
      point  = "Macierz z wielomianami i wielomian z macierzami to ten sam obiekt.")
  ))
))
