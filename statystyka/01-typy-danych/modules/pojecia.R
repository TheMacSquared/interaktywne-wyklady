# Szuflada pojęć wykładu 01 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`.
# W statystyce nie ma numerowanych definicji ani wzorów, więc kotwicą jest id
# sekcji z lc_h2() (atrybut data-lc-section), w której pojęcie pada.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu; tam, gdzie
# hasło jest w statystyka/R/glossary.R, trzymamy się jego sformułowań.

typy_terms <- list(
  lc_term("ilosciowa", "Zmienna ilościowa", at = "ch1-taksonomia",
    def = "Wartości to liczby, na których działania arytmetyczne mają sens. Dyskretna przyjmuje wartości policzalne, zwykle całkowite (liczba kursów); ciągła dowolną wartość z przedziału (wzrost)."),
  lc_term("jakosciowa", "Zmienna jakościowa", at = "ch1-taksonomia",
    def = "Wartości to kategorie, nawet jeśli zapisano je cyframi. Porządkowa ma naturalną kolejność kategorii (zadowolenie), nominalna jej nie ma (grupa krwi)."),
  lc_term("czestosc", "Częstość względna", at = "ch2-tabela-czestosci", symbol = "f_i",
    def = "Liczebność kategorii \\(n_i\\) podzielona przez liczbę obserwacji \\(n\\); podawana jako ułamek albo procent.",
    tex = "f_i = \\frac{n_i}{n}, \\qquad p_i = f_i \\cdot 100\\%"),
  lc_term("dominanta", "Dominanta (moda)", at = "ch2-dominanta",
    def = "Kategoria albo wartość występująca najczęściej. Jedyna miara tendencji centralnej dla zmiennych nominalnych; podajemy ją z liczebnością albo procentem."),
  lc_term("srednia", "Średnia arytmetyczna", at = "ch3-srednia", symbol = "\\bar{x}",
    def = "Suma wartości podzielona przez ich liczbę; punkt równowagi danych. Każda wartość, także skrajna, ciągnie ją w swoją stronę.",
    tex = "\\bar{x} = \\frac{1}{n} \\sum_{i=1}^{n} x_i"),
  lc_term("mediana", "Mediana", at = "ch3-mediana", symbol = "\\text{Me}",
    def = "Wartość środkowa: po posortowaniu połowa obserwacji leży poniżej, połowa powyżej. Przy parzystym \\(n\\) średnia dwóch środkowych.",
    tex = "n \\text{ nieparzyste: } \\text{Me} = x_{((n+1)/2)}, \\qquad n \\text{ parzyste: } \\text{Me} = \\frac{x_{(n/2)} + x_{(n/2+1)}}{2}"),
  lc_term("odpornosc", "Odporność", at = "ch3-odpornosc",
    def = "Statystyka jest odporna, jeśli pojedyncze skrajne obserwacje nie zmieniają jej znacząco. Mediana jest odporna, średnia nie; średnia ucięta leży pomiędzy."),
  lc_term("kwantyl", "Percentyl, kwantyl, kwartyle", at = "ch3-percentyle", symbol = "Q_1,\\ Q_2,\\ Q_3",
    def = "Percentyl rzędu p to wartość, poniżej której leży p% obserwacji; kwantyl rzędu q to to samo z q od 0 do 1. Kwartyle Q1, Q2 (mediana) i Q3 dzielą dane na cztery równe części."),
  lc_term("iqr", "Rozstęp międzykwartylowy", at = "ch3-percentyle", symbol = "\\text{IQR}",
    def = "Rozrzut środkowych 50% obserwacji. Odporny na wartości odstające, z tego samego powodu co mediana.",
    tex = "\\text{IQR} = Q_3 - Q_1"),
  lc_term("sd", "Wariancja i odchylenie standardowe", at = "ch4-odchylenie", symbol = "s^2,\\ s",
    def = "Wariancja to suma kwadratów odchyleń od średniej podzielona przez \\(n - 1\\); ma jednostki do kwadratu. Odchylenie standardowe to jej pierwiastek: typowa odległość obserwacji od średniej.",
    tex = "s^2 = \\frac{1}{n - 1} \\sum_{i=1}^{n} (x_i - \\bar{x})^2, \\qquad s = \\sqrt{s^2}"),
  lc_term("regula", "Reguła 68–95–99.7", at = "ch4-regula",
    def = "Dla rozkładów symetrycznych o kształcie dzwonu około 68% obserwacji leży najwyżej 1 SD od średniej, 95% najwyżej 2 SD, a 99.7% najwyżej 3 SD."),
  lc_term("boxplot", "Wykres pudełkowy", at = "ch4-boxplot",
    def = "Pudełko od Q1 do Q3, kreska w środku to mediana. Wąsy sięgają do najdalszych obserwacji nie dalej niż 1.5 IQR od pudełka; punkty dalej to wartości odstające.",
    tex = "Q_1 - 1.5 \\cdot \\text{IQR}, \\qquad Q_3 + 1.5 \\cdot \\text{IQR}"),
  lc_term("cv", "Współczynnik zmienności", at = "ch4-cv", symbol = "\\text{CV}",
    def = "Odchylenie standardowe jako procent średniej; bez jednostek, więc pozwala porównać rozrzut zmiennych w różnych skalach. Ma sens dla skali ilorazowej z dodatnimi wartościami.",
    tex = "\\text{CV} = s \\, / \\, \\bar{x} \\cdot 100\\%"),
  lc_term("skosnosc", "Skośność", at = "ch5-skosnosc", symbol = "g_1",
    def = "Miara asymetrii: średnia trzecich potęg obserwacji standaryzowanych. Dodatnia oznacza dłuższy ogon w prawo (zwykle średnia > mediana), ujemna w lewo, około zera symetrię.",
    tex = "g_1 = \\frac{1}{n} \\sum_{i=1}^{n} \\left( \\frac{x_i - \\bar{x}}{s} \\right)^3"),
  lc_term("kurtoza", "Kurtoza", at = "ch5-kurtoza", symbol = "g_2",
    def = "Miara ciężkości ogonów, czyli skłonności do wartości skrajnych, a nie spłaszczenia szczytu. Kurtoza nadwyżkowa: dla rozkładu normalnego 0, dodatnia przy ciężkich ogonach.",
    tex = "g_2 = \\frac{1}{n} \\sum_{i=1}^{n} \\left( \\frac{x_i - \\bar{x}}{s} \\right)^4 - 3")
)

typy_drawer <- lc_drawer(typy_terms)
