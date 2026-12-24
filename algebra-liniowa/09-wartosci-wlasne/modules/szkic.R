# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Wartości własne", list(
  list(title  = "Kierunki, które się nie obracają",
       start  = "Po rozciągnięciu obrazu niektóre strzałki zostają na swojej prostej",
       formal = "wektor własny, wartość własna",
       image  = "Piaskownica: szukanie takiego kierunku"),
  list(title  = "Wielomian charakterystyczny",
       start  = "Jak znaleźć te kierunki bez zgadywania?",
       formal = "det(A − λI) = 0, krotności, wartości zespolone",
       image  = "Pojęcie: figura zapada się dla właściwego λ"),
  list(title  = "Podprzestrzenie niezmiennicze i diagonalizacja",
       start  = "Setna potęga macierzy bez stu mnożeń",
       formal = "podprzestrzeń niezmiennicza, A = PDP⁻¹, kiedy się nie da",
       image  = "Piaskownica: ta sama macierz w dwóch układach współrzędnych"),
  list(title  = "Rodzaje macierzy i rzut ortogonalny",
       start  = "Cień: rzut drugi raz niczego nie zmienia",
       formal = "macierz diagonalna, symetryczna, ortogonalna; rzut P² = P = Pᵀ",
       image  = "Galeria: każdy rodzaj i jego działanie na siatkę"),
  list(title  = "Twierdzenie Cayleya–Hamiltona",
       start  = "Macierz podstawiona do własnego wielomianu daje zero",
       formal = "wielomian o współczynnikach macierzowych, twierdzenie, obliczanie potęg i odwrotności",
       image  = "Przykłady: rachunek krok po kroku")
))
