# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Pochodna", list(
  list(title  = "Od siecznej do stycznej",
       start  = "Skąd prędkościomierz zna prędkość w tej chwili?",
       formal = "iloraz różnicowy, pochodna, równanie stycznej",
       image  = "Piaskownica: h dąży do zera"),
  list(title  = "Reguły różniczkowania",
       start  = "Jak zmienia się pole prostokąta, gdy rosną oba boki?",
       formal = "pochodna sumy, iloczynu, ilorazu; pochodne funkcji podstawowych",
       image  = "Pojęcie: przyrost pola prostokąta"),
  list(title  = "Funkcja złożona i odwrotna",
       start  = "Przełożenia w rowerze: zmiana przechodzi przez kolejne koła",
       formal = "reguła łańcuchowa, pochodna funkcji odwrotnej",
       image  = "Scena: przekładnia"),
  list(title  = "Gdzie pochodnej nie ma",
       start  = "Pod lupą gładka krzywa staje się prostą, a ostrze zostaje ostrzem",
       formal = "różniczkowalność a ciągłość, pochodne jednostronne",
       image  = "Piaskownica: powiększanie wykresu")
))
