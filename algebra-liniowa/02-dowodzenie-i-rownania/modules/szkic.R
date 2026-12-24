# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Dowodzenie i równania", list(
  list(title  = "Po co dowód",
       start  = "n² + n + 41 daje liczby pierwsze dla n = 0, 1, …, 39, a dla n = 40 już nie",
       formal = "twierdzenie, założenie, teza, kontrprzykład",
       image  = "Scena: kolejne sprawdzenia aż do porażki"),
  list(title  = "Dowód wprost i nie wprost",
       start  = "Czy √2 można zapisać jako ułamek?",
       formal = "dowód wprost, przez zaprzeczenie, przez kontrapozycję",
       image  = "Pojęcie: dowód krok po kroku"),
  list(title  = "Indukcja matematyczna",
       start  = "Przewracające się domino: co musi być prawdą, żeby upadły wszystkie?",
       formal = "zasada indukcji, krok bazowy i indukcyjny",
       image  = "Scena: domino, z którego można wyjąć klocek"),
  list(title  = "Równania i nierówności",
       start  = "Mnożenie nierówności przez wyrażenie o nieznanym znaku gubi rozwiązania",
       formal = "przekształcenia równoważne, dziedzina, wartość bezwzględna",
       image  = "Piaskownica: wykresy obu stron i zbiór rozwiązań")
))
