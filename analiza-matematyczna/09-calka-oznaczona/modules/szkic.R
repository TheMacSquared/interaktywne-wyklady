# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Całka oznaczona", list(
  list(title  = "Od sumy do całki",
       start  = "Zapis prędkości co minutę: jaką drogę przejechał samochód?",
       formal = "suma Riemanna, całka oznaczona, własności",
       image  = "Scena: droga z prędkości; potem coraz węższe prostokąty"),
  list(title  = "Pole ze znakiem i średnia",
       start  = "Zużycie i produkcja prądu z paneli w ciągu dnia",
       formal = "pole między krzywymi, wartość średnia funkcji",
       image  = "Piaskownica: pola dodatnie i ujemne"),
  list(title  = "Wzór Newtona–Leibniza",
       start  = "Jak szybko przybywa pola, gdy przesuwam prawy koniec?",
       formal = "funkcja górnej granicy całkowania, funkcja pierwotna, F(b) − F(a)",
       image  = "Piaskownica: pole i jego tempo wzrostu")
))
