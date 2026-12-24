# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Szeregi liczbowe", list(
  list(title  = "Suma nieskończenie wielu liczb",
       start  = "Piłka odbija się coraz niżej. Czy przebędzie skończoną drogę?",
       formal = "suma częściowa, zbieżność, szereg geometryczny",
       image  = "Scena: odbicia piłki"),
  list(title  = "Wyrazy maleją, a suma rośnie",
       start  = "Stos wysuniętych klocków: jak daleko można go wychylić?",
       formal = "szereg harmoniczny, warunek konieczny zbieżności",
       image  = "Scena: wychylony stos"),
  list(title  = "Kryteria zbieżności",
       start  = "Porównaj nieznany szereg ze znanym",
       formal = "kryterium porównawcze, d’Alemberta, Cauchy’ego",
       image  = "Galeria: szeregi i kryterium, które rozstrzyga"),
  list(title  = "Szeregi o wyrazach dowolnego znaku",
       start  = "Te same liczby w innej kolejności dają inną sumę",
       formal = "kryterium Leibniza, zbieżność bezwzględna i warunkowa",
       image  = "Piaskownica: przestawianie wyrazów")
))
