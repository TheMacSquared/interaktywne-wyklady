# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Ciągi i granica", list(
  list(title  = "Ciąg jako proces",
       start  = "Lek co dobę: 100 mg, a z poprzedniej ilości zostaje połowa. Ile leku będzie w organizmie po miesiącu?",
       formal = "ciąg, wzór ogólny i rekurencyjny, monotoniczność, ograniczoność",
       image  = "Scena: dawka po dawce"),
  list(title  = "Granica ciągu",
       start  = "Wyznacz dowolnie wąski pas. Od którego wyrazu ciąg z niego nie wychodzi?",
       formal = "definicja z ε i N",
       image  = "Piaskownica: pas ε i szukanie N"),
  list(title  = "Obliczanie granic",
       start  = "Licznik i mianownik rosną. Kto szybciej?",
       formal = "działania na granicach, symbole nieoznaczone",
       image  = "Galeria: ten sam symbol, różne granice"),
  list(title  = "Kiedy granica istnieje",
       start  = "Ciąg ściśnięty między dwoma innymi",
       formal = "twierdzenie o trzech ciągach, o ciągu monotonicznym i ograniczonym",
       image  = "Piaskownica: ciąg między dwoma ograniczeniami"),
  list(title  = "Liczba e",
       start  = "Odsetki dopisywane coraz częściej: czy zysk rośnie bez końca?",
       formal = "granica (1 + 1/n)ⁿ",
       image  = "Scena: kapitalizacja roczna, miesięczna, dzienna")
))
