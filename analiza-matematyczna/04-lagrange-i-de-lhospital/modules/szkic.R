# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Twierdzenie Lagrange’a i reguła de L’Hospitala", list(
  list(title  = "Twierdzenie Lagrange’a",
       start  = "Odcinkowy pomiar prędkości: średnia 100 km/h, więc w pewnej chwili było dokładnie tyle",
       formal = "twierdzenie Rolle’a (dodatek) i Lagrange’a, założenia",
       image  = "Scena: dwie kamery; potem styczna równoległa do siecznej"),
  list(title  = "Znak pochodnej a monotoniczność",
       start  = "Z wykresu prędkości odczytaj, kiedy samochód się cofał",
       formal = "wniosek z twierdzenia Lagrange’a",
       image  = "Piaskownica: funkcja i pochodna jedna pod drugą"),
  list(title  = "Reguła de L’Hospitala",
       start  = "Dwie wielkości maleją do zera. Rozstrzyga ich tempo",
       formal = "reguła, założenia, przypadki, w których zawodzi",
       image  = "Pojęcie: iloraz funkcji a iloraz stycznych")
))
