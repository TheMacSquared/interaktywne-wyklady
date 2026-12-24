# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Granica funkcji i ciągłość", list(

  list(title = "Granica w punkcie", flow = list(
    "Wzoru sin x / x nie da się policzyć dla x = 0. Wykres wygląda jednak tak, jakby dokładnie wiedział, dokąd zmierza.",
    lc_draft_widget("Piaskownica", "Dziura w wykresie",
      see    = "Wykres \\(\\frac{\\sin x}{x}\\) z pustym punktem w zerze i tabela wartości.",
      action = "zbliża x do zera z obu stron.",
      point  = "Granica mówi, do czego funkcja się zbliża, a nie ile wynosi w samym punkcie."),
    "Tak jak przy ciągach, „zbliża się” trzeba umieć sprawdzić.",
    lc_draft_widget("Pojęcie", "Dwa pasy",
      see    = "Poziomy pas wokół granicy i pionowy wokół punktu, a w ich przecięciu fragment wykresu.",
      action = "zwęża poziomy pas i dobiera do niego pionowy.",
      point  = "Do każdego poziomego pasa musi się znaleźć odpowiednio wąski pionowy."),
    lc_draft_formal("\\(\\lim_{x\\to a} f(x) = g\\) według Cauchy’ego (ε i δ) oraz według Heinego (przez ciągi)."),
    "Definicja z ciągami jest wygodna, gdy trzeba pokazać, że granicy nie ma.",
    lc_draft_widget("Galeria", "Różne drogi do zera",
      see    = "Wykres \\(\\sin\\frac{1}{x}\\) i trzy ciągi punktów zbliżających się do zera.",
      action = "wybiera ciąg i patrzy, dokąd zmierzają wartości.",
      point  = "Dwie drogi z różnymi wynikami wystarczą, żeby wykluczyć granicę.")
  )),

  list(title = "Granice jednostronne i asymptoty", flow = list(
    "Drukarnia ma stały koszt uruchomienia maszyny i niewielki koszt każdej ulotki. Ile kosztuje jedna ulotka przy nakładzie 10 sztuk, a ile przy milionie?",
    lc_draft_widget("Scena", "Koszt jednej ulotki",
      see    = "Wykres kosztu jednostkowego w zależności od nakładu.",
      action = "przesuwa nakład od bardzo małego do bardzo dużego.",
      point  = "Przy małym nakładzie koszt ucieka w górę, przy dużym zbliża się do kosztu samej ulotki."),
    "Tak zachowuje się wiele funkcji przy krańcach dziedziny.",
    lc_draft_widget("Galeria", "Zachowania przy krańcach",
      see    = "Wykresy z asymptotą pionową jednostronną i obustronną, poziomą oraz ukośną.",
      action = "dopasowuje opis granicy do wykresu.",
      point  = "Każda asymptota to rysunek pewnej granicy."),
    "Ukośną asymptotę łatwo przeoczyć z bliska.",
    lc_draft_widget("Piaskownica", "Oddal wykres",
      see    = "Wykres \\(\\frac{x^2+1}{x}\\) w oknie, które można oddalać.",
      action = "oddala okno, aż wykres zleje się z prostą.",
      point  = "Z daleka funkcja wygląda jak swoja asymptota."),
    lc_draft_formal("Granice jednostronne, niewłaściwe i w nieskończoności. Asymptota ukośna \\(y = ax + b\\), gdzie \\(a = \\lim\\frac{f(x)}{x}\\), \\(b = \\lim(f(x) - ax)\\).")
  )),

  list(title = "Ciągłość", flow = list(
    "Parkujesz godzinę i płacisz za godzinę. Parkujesz minutę dłużej i płacisz za dwie.",
    lc_draft_widget("Scena", "Parking",
      see    = "Wykres opłaty w zależności od czasu i licznik parkometru.",
      action = "przesuwa czas przez pełną godzinę.",
      point  = "Mała zmiana czasu daje skok opłaty, a to właśnie znaczy, że funkcja nie jest ciągła."),
    "Skok to tylko jeden ze sposobów, w jaki wykres może się przerwać.",
    lc_draft_widget("Galeria", "Jak pęka wykres",
      see    = "Dziura, skok, ucieczka do nieskończoności i drgania bez końca.",
      action = "próbuje naprawić każdy wykres jednym punktem.",
      point  = "Naprawić da się tylko dziurę, bo tylko tam istnieje skończona granica."),
    "Czasem można dobrać funkcję tak, żeby przerwy nie było.",
    lc_draft_widget("Piaskownica", "Sklej dwa kawałki",
      see    = "Wykres złożony z dwóch wzorów, z których jeden zależy od parametru.",
      action = "zmienia parametr, aż kawałki się zejdą.",
      point  = "Ciągłość to równość granic z obu stron i wartości w punkcie."),
    lc_draft_formal("\\(f\\) jest ciągła w \\(a\\), gdy \\(\\lim_{x\\to a} f(x) = f(a)\\). Rodzaje nieciągłości.")
  )),

  list(title = "Własności funkcji ciągłych", flow = list(
    "Rano było −2°C, w południe 5°C. Nikt nie patrzył na termometr pomiędzy. Czy w pewnej chwili było dokładnie zero?",
    lc_draft_widget("Scena", "Brakujący zapis temperatury",
      see    = "Dwa pomiary i puste miejsce między nimi.",
      action = "rysuje własny przebieg temperatury i próbuje ominąć zero.",
      point  = "Bez oderwania ręki zera nie da się ominąć."),
    "Skoro zero na pewno gdzieś jest, można go szukać, dzieląc przedział na pół.",
    lc_draft_widget("Piaskownica", "Połowienie przedziału",
      see    = "Funkcja o różnych znakach na końcach i przedział, który się zwęża.",
      action = "wybiera połowę, w której znak się zmienia.",
      point  = "Każdy krok zmniejsza niepewność o połowę, więc kilkanaście kroków daje dokładne przybliżenie."),
    lc_draft_formal("Własność Darboux: funkcja ciągła na \\([a, b]\\) przyjmuje wszystkie wartości pośrednie."),
    "Ciągłość gwarantuje jeszcze jedno: wartość największą i najmniejszą. Trzeba jednak uważać na założenia.",
    lc_draft_widget("Galeria", "Gdzie znika maksimum",
      see    = "Trzy wykresy: na przedziale otwartym, ze skokiem i na przedziale nieskończonym.",
      action = "szuka najwyższego punktu.",
      point  = "Bez ciągłości albo bez domkniętego przedziału największej wartości może nie być."),
    lc_draft_formal("Twierdzenie Weierstrassa: funkcja ciągła na przedziale domkniętym \\([a, b]\\) osiąga wartość największą i najmniejszą.")
  ))
))
