# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Macierz jako przekształcenie", list(
  list(title  = "Macierz działa na wektor",
       start  = "Macierz jako przepis: wektor na wejściu, wektor na wyjściu",
       formal = "mnożenie macierzy przez wektor",
       image  = "Piaskownica: wektor i jego obraz"),
  list(title  = "Siatka i kolumny macierzy",
       start  = "Wystarczy wiedzieć, dokąd trafiają dwa wektory",
       formal = "macierz przekształcenia, wektory bazowe",
       image  = "Piaskownica: siatka i kwadrat"),
  list(title  = "Kiedy przekształcenie jest liniowe",
       start  = "Które filtry obrazu da się zapisać macierzą, a które nie?",
       formal = "addytywność, jednorodność, operator liniowy",
       image  = "Galeria: obrót, ścinanie, przesunięcie, wygięcie"),
  list(title  = "Składanie przekształceń",
       start  = "Najpierw obrót czy najpierw ścinanie?",
       formal = "mnożenie macierzy, brak przemienności",
       image  = "Piaskownica: dwie kolejności obok siebie"),
  list(title  = "Obrót o kąt",
       start  = "Obracanie zdjęcia w telefonie",
       formal = "macierz obrotu, związek z mnożeniem liczb zespolonych",
       image  = "Piaskownica: suwak kąta")
))
