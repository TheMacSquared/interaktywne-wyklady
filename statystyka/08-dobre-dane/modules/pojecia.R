# Szuflada pojęć wykładu 08 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`.
# Wykład nie ma numerowanych definicji ani wzorów, więc kotwicami są id sekcji
# z lc_h2() (atrybut data-lc-section), w której pojęcie pada po raz pierwszy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu; tam, gdzie
# pojęcie ma hasło w statystyka/R/glossary.R, trzymają się jego brzmienia.

jakosc_terms <- list(
  lc_term("se", "Błąd standardowy średniej", at = "ch1-sec-p1", symbol = "SE",
    def = "Mówi, jak bardzo średnia z próby może się mylić jako oszacowanie średniej w populacji. Maleje dopiero z pierwiastkiem z liczby obserwacji.",
    tex = "SE=\\frac{s}{\\sqrt{n}}"),
  lc_term("too_few", "Za mało danych", at = "ch1-sec-p1",
    def = "Oszacowania są tak niepewne, a moc testu tak niska, że prawdziwego efektu nie da się odróżnić od przypadku. Liczy się liczebność w każdej porównywanej grupie; po fakcie nie da się tego naprawić."),
  lc_term("no_var", "Brak zmienności", at = "ch1-sec-p2",
    def = "Zmienna prawie się nie zmienia: odchylenie standardowe bliskie zera albo niemal wszystkie obserwacje w jednej kategorii. Nie ma czego wyjaśniać; potrzebne są dane z szerszym zakresem."),
  lc_term("errors", "Błąd w danych a wartość odstająca", at = "ch1-sec-p3",
    def = "Błąd to wartość niemożliwa lub niewiarygodna, powstała przy wpisywaniu albo kopiowaniu (zgubione zero, zły znak). Wartość odstająca jest rzadka, ale możliwa, i zostaje w danych."),
  lc_term("bad_def", "Źle zdefiniowana zmienna", at = "ch1-sec-p4",
    def = "Zmienna bez ustalonej jednostki, skali lub listy odpowiedzi, więc odpowiedzi nie są porównywalne. Zapobiega się pytaniami zamkniętymi i jednostką podaną w treści pytania."),
  lc_term("na", "Braki danych", at = "ch1-sec-p5", symbol = "NA",
    def = "Komórki bez wartości. Zmniejszają n i moc, ale groźniejsze jest obciążenie, bo rzadko są losowe. Liczy się ich odsetek, liczbę kompletnych wierszy i przyczynę; imputacja to uzupełnienie braków oszacowaniami."),
  lc_term("indep", "Niezależność obserwacji", at = "ch1-sec-p6",
    def = "Wartość jednej obserwacji nie powinna nic mówić o innej. Łamią ją pomiary powtarzane w czasie, w przestrzeni i w grupach; wtedy błąd standardowy wychodzi za mały, a p-wartości za małe."),
  lc_term("autocorr", "Autokorelacja", at = "ch1-sec-p6",
    def = "Korelacja zmiennej z nią samą przesuniętą w czasie, np. temperatury z temperaturą dnia poprzedniego. Wysoka oznacza, że kolejne obserwacje są do siebie podobne."),
  lc_term("aggr", "Agregacja", at = "ch1-sec-p6",
    def = "Łączenie wielu obserwacji w jedną, np. średnia miesięczna. Zmniejsza zależność w obrębie jednostki, ale zmniejsza też n; to wybór z kosztem, a nie darmowa naprawa."),
  lc_term("unit", "Jednostka obserwacji", at = "ch1-sec-p7",
    def = "Obiekt, o którym chcemy wnioskować: osoba, firma, dzień. Zła struktura danych: wiersze opisują zdarzenia (np. wizyty), a pytanie dotyczy osób; wtedy przekształca się dane do właściwej jednostki."),
  lc_term("checklist", "Kryteria krytyczne i naprawialne", at = "ch1-sec-02",
    def = "Krytyczne: dopasowanie do pytania badawczego, liczebność, typy zmiennych, zmienność, struktura, niezależność. Naprawialne: braki, definicje zmiennych, błędy. Naprawialne nie rekompensują krytycznych."),
  lc_term("ci_width", "Szerokość przedziału ufności", at = "ch3-sec-03",
    def = "Precyzja oszacowania średniej zależy od rozrzutu danych i od liczby obserwacji. Przy kilku osobach w grupie przedział jest bardzo szeroki.",
    tex = "\\text{szerokość}=2\\cdot t^*_{\\alpha/2,\\,n-1}\\cdot\\frac{s}{\\sqrt{n}}"),
  lc_term("unbalanced", "Niezbalansowane grupy", at = "ch6-sec-04",
    def = "Grupy o bardzo różnej liczebności. Porównanie opiera się wtedy w małej grupie na garstce osób, a moc testu jest bardzo niska."),
  lc_term("iqr_rule", "Reguła 1.5 IQR", at = "ch9-sec-04", symbol = "1.5\\cdot IQR",
    def = "Wykres pudełkowy zaznacza jako punkty obserwacje dalej niż 1.5 IQR od kwartyli. Reguła nie odróżnia błędu od rzadkiej, ale prawdziwej wartości; to trzeba ocenić z wiedzy o zmiennej."),
  lc_term("spurious", "Korelacja pozorna", at = "ch11-sec-05",
    def = "Związek dwóch zmiennych, który nie wynika z ich wzajemnej zależności, lecz np. ze wspólnego przebiegu w czasie. W kawiarni czas (pora roku) działa jak zmienna zakłócająca.")
)

jakosc_drawer <- lc_drawer(jakosc_terms)
