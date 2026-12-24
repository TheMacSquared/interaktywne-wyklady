# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Granica funkcji i ciągłość", list(
  list(title  = "Granica w punkcie",
       start  = "Wzoru nie da się policzyć w x = 0, ale widać, do czego dąży",
       formal = "definicja Heinego i Cauchy’ego, granica sin x / x",
       image  = "Piaskownica: zbliżanie się do punktu"),
  list(title  = "Granice jednostronne i asymptoty",
       start  = "Koszt jednostkowy przy bardzo małej i bardzo dużej produkcji",
       formal = "granice jednostronne, niewłaściwe i w nieskończoności, asymptoty",
       image  = "Galeria: zachowania przy krańcach dziedziny"),
  list(title  = "Ciągłość",
       start  = "Cennik parkingu: minuta dłużej i skok opłaty",
       formal = "ciągłość, rodzaje nieciągłości",
       image  = "Scena: parking; potem galeria nieciągłości"),
  list(title  = "Własności funkcji ciągłych",
       start  = "Temperatura zmieniła się z −2 na 5 stopni, więc kiedyś było zero",
       formal = "twierdzenie Darboux i Weierstrassa (dodatek), metoda bisekcji",
       image  = "Piaskownica: połowienie przedziału")
))
