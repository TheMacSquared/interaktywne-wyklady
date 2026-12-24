# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Ciągi i szeregi funkcyjne, szeregi potęgowe", list(
  list(title  = "Ciągi funkcyjne",
       start  = "Funkcje xⁿ są ciągłe, a ich granica na [0, 1] już nie",
       formal = "zbieżność punktowa i jednostajna",
       image  = "Piaskownica: pas ε wokół całego wykresu"),
  list(title  = "Szeregi funkcyjne",
       start  = "Dźwięk złożony z prostych fal",
       formal = "zbieżność szeregu funkcyjnego, kryterium Weierstrassa",
       image  = "Piaskownica: dodawanie kolejnych fal"),
  list(title  = "Szeregi potęgowe",
       start  = "Dla jednych x suma się stabilizuje, dla innych ucieka",
       formal = "promień i przedział zbieżności",
       image  = "Piaskownica: sumy częściowe i granice przedziału"),
  list(title  = "Szereg Taylora",
       start  = "Funkcja 1/(1 + x²) jest gładka, a jej szereg działa tylko dla |x| < 1",
       formal = "rozwinięcie w szereg, różniczkowanie i całkowanie wyraz po wyrazie",
       image  = "Galeria: szereg zbieżny wszędzie i na przedziale")
))
