# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Liczby zespolone", list(
  list(title  = "Skąd się wzięło i",
       start  = "Równanie x³ = 15x + 4 ma pierwiastek 4, ale wzór prowadzi przez √(−121)",
       formal = "liczba zespolona, działania, sprzężenie",
       image  = "Scena: Bombelli i wzór Cardana"),
  list(title  = "Płaszczyzna zespolona",
       start  = "Liczba jako położenie, dodawanie jako przesunięcie",
       formal = "postać algebraiczna, moduł, argument",
       image  = "Piaskownica: dwa punkty i ich suma"),
  list(title  = "Mnożenie jako obrót",
       start  = "Co robi mnożenie przez i? Obrót o 90°",
       formal = "postać trygonometryczna i wykładnicza",
       image  = "Piaskownica: iloczyn obraca i skaluje"),
  list(title  = "Potęgi i pierwiastki",
       start  = "Ile rozwiązań ma zⁿ = 1?",
       formal = "wzór de Moivre’a, pierwiastki n-tego stopnia",
       image  = "Galeria: wierzchołki wielokątów foremnych"),
  list(title  = "Równania i zasadnicze twierdzenie algebry",
       start  = "Dlaczego wielomian zawsze ma pierwiastek zespolony?",
       formal = "zasadnicze twierdzenie algebry, rozkład na czynniki",
       image  = "Piaskownica: obraz okręgu przechodzi przez zero"),
  list(title  = "Nierówności i krzywe stożkowe",
       start  = "Ogrodnik wyznacza elipsę dwoma kołkami i sznurkiem",
       formal = "zbiory opisane modułem; okrąg, elipsa, hiperbola, parabola",
       image  = "Scena: sznurek; potem równanie z modułami")
))
