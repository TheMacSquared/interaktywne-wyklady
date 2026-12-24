# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Wzory Taylora i Maclaurina", list(
  list(title  = "Od stycznej do wielomianu",
       start  = "Jak policzyć √4,1 bez kalkulatora?",
       formal = "przybliżenie liniowe i kwadratowe",
       image  = "Piaskownica: styczna, potem parabola"),
  list(title  = "Wzór Taylora i Maclaurina",
       start  = "Każda kolejna pochodna poprawia dopasowanie",
       formal = "wzór Taylora, rozwinięcia eˣ, sin x, cos x, ln(1 + x)",
       image  = "Piaskownica: kolejne stopnie wielomianu"),
  list(title  = "Reszta i dokładność",
       start  = "Ile wyrazów wystarczy, żeby błąd był mniejszy od 0,001?",
       formal = "reszta w postaci Lagrange’a, szacowanie błędu",
       image  = "Przykłady: sytuacja, tolerancja, liczba wyrazów")
))
