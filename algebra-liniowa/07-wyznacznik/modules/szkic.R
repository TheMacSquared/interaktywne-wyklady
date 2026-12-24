# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Wyznacznik i macierz odwrotna", list(
  list(title  = "Wyznacznik jako pole",
       start  = "Ile razy przekształcenie zmienia pole?",
       formal = "wyznacznik 2×2, znak a orientacja",
       image  = "Piaskownica: równoległobok"),
  list(title  = "Wyznacznik 3×3 i większy",
       start  = "To samo pytanie o objętość",
       formal = "reguła Sarrusa, rozwinięcie Laplace’a",
       image  = "Pojęcie: schemat przekątnych"),
  list(title  = "Własności wyznacznika",
       start  = "Które operacje na wierszach nie zmieniają pola?",
       formal = "wpływ operacji na wierszach, wyznacznik macierzy trójkątnej",
       image  = "Piaskownica: ścinanie zachowuje pole"),
  list(title  = "Twierdzenie Cauchy’ego",
       start  = "Dwa przekształcenia po kolei: co dzieje się z polem?",
       formal = "det(AB) = det A · det B",
       image  = "Piaskownica: pola po każdym kroku"),
  list(title  = "Macierz odwrotna i równania macierzowe",
       start  = "Cofnij przekształcenie. Kiedy się nie da?",
       formal = "A⁻¹, warunek det A ≠ 0, równania AX = B i XA = B",
       image  = "Piaskownica: przekształcenie i jego cofnięcie"),
  list(title  = "Wzory Cramera",
       start  = "Współrzędna rozwiązania jako stosunek dwóch pól",
       formal = "wzory Cramera i ich ograniczenia",
       image  = "Pojęcie: dwa równoległoboki")
))
