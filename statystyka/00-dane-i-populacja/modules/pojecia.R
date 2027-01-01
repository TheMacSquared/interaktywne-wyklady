# Szuflada pojęć wykładu 00 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`.
# W statystyce nie ma numerowanych definicji ani wzorów, więc kotwicą jest id
# sekcji z lc_h2() (atrybut data-lc-section), w której pojęcie pada.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu; tam, gdzie
# hasło jest w statystyka/R/glossary.R, trzymamy się jego sformułowań.

dane_terms <- list(
  lc_term("obserwacja", "Obserwacja", at = "ch1-anatomia",
    def = "Wszystko, co zapisano o jednej jednostce badania: jeden wiersz tabeli danych. Liczbę obserwacji oznaczamy \\(n\\)."),
  lc_term("zmienna", "Zmienna", at = "ch1-anatomia",
    def = "Cecha zapisana dla każdej obserwacji, która może przyjmować różne wartości: jedna kolumna tabeli. Komórka to wartość zmiennej dla jednej obserwacji."),
  lc_term("jednostka", "Jednostka obserwacji", at = "ch1-anatomia",
    def = "To, czego dotyczy jeden wiersz: osoba, gospodarstwo, dzień. Od niej zależy, czym jest \\(n\\)."),
  lc_term("populacja", "Populacja", at = "ch2-definicje", symbol = "N",
    def = "Cały zbiór jednostek, o których chcemy wyciągnąć wniosek. Jej liczebność oznaczamy wielką literą \\(N\\)."),
  lc_term("proba", "Próba", at = "ch2-definicje", symbol = "n",
    def = "Ta część populacji, którą faktycznie zbadaliśmy. Jej liczebność oznaczamy małą literą \\(n\\)."),
  lc_term("operat", "Operat losowania", at = "ch2-definicje",
    def = "Lista jednostek populacji, z której losuje się próbę, np. wykaz studentów z dziekanatu. Kogo nie ma w operacie, ten nie trafi do próby."),
  lc_term("parametr", "Parametr", at = "ch3-definicje", symbol = "\\mu,\\ \\sigma,\\ p",
    def = "Liczba opisująca populację. Ma jedną, stałą wartość, ale zwykle jej nie znamy. Oznaczamy go zwykle literą grecką."),
  lc_term("statystyka", "Statystyka", at = "ch3-definicje", symbol = "\\bar{x},\\ s,\\ \\hat{p}",
    def = "Liczba policzona z próby tą samą formułą co parametr. Zawsze ją znamy, ale zmienia się od próby do próby."),
  lc_term("odsetek", "Odsetek (proporcja)", at = "ch3-definicje", symbol = "p,\\ \\hat{p}",
    def = "Liczba jednostek z daną cechą podzielona przez liczbę wszystkich jednostek: w populacji parametr \\(p\\), w próbie statystyka \\(\\hat{p}\\).",
    tex = "p = \\frac{K}{N} \\qquad\\qquad \\hat{p} = \\frac{k}{n}"),
  lc_term("zmiennosc", "Zmienność próbkowa", at = "ch3-zmiennosc",
    def = "Różnice wartości statystyki między kolejnymi próbami z tej samej populacji. Parametr się nie zmienia; większe \\(n\\) zmniejsza zmienność, ale jej nie usuwa."),
  lc_term("losowanie", "Losowanie proste", at = "ch3-obciazenie",
    def = "Dobór próby, w którym każda jednostka z operatu ma tę samą szansę trafienia do próby. W losowaniu warstwowym losuje się tak osobno w każdej grupie (warstwie)."),
  lc_term("wygodna", "Próba wygodna", at = "ch3-obciazenie",
    def = "Próba z jednostek najłatwiej dostępnych albo zgłaszających się samodzielnie, np. ankieta w bibliotece. Zwykle obciążona."),
  lc_term("obciazenie", "Obciążenie", at = "ch3-obciazenie",
    def = "Systematyczny błąd wyniku w jedną stronę, np. przez sposób doboru próby. Losowanie chroni przed obciążeniem; duże \\(n\\) go nie usuwa."),
  lc_term("opis", "Statystyka opisowa", at = "ch5-dwa-zadania",
    def = "Streszcza zebrane dane liczbami i wykresami. Jej wyniki dotyczą tylko zbadanych obserwacji."),
  lc_term("wnioskowanie", "Wnioskowanie statystyczne", at = "ch5-dwa-zadania",
    def = "Przenoszenie wyników z próby na populację. Zawsze niesie niepewność i zakłada, że próba nie faworyzuje żadnej grupy."),
  lc_term("wyliczona", "Zmienna wyliczona", at = "ch6-wyliczona",
    def = HTML("Nowa kolumna obliczona formułą z innych kolumn, osobno w każdym wierszu, np. <code>students / teachers</code>.")),
  lc_term("warunek", "Warunek", at = "ch7-warunki",
    def = HTML("Zapis, który w każdym wierszu jest prawdziwy albo fałszywy, np. <code>dojazd &gt; 30</code>. Równość sprawdza <code>==</code>, tekst stoi w cudzysłowie, warunki łączą <code>and</code> i <code>or</code>.")),
  lc_term("przeksztalcona", "Zmienna przekształcona", at = "ch7-przeksztalcona",
    def = "Nowa kolumna, w której wartości zmiennej źródłowej zamieniono na kategorie według reguł sprawdzanych od góry."),
  lc_term("filtr", "Filtr", at = "ch7-filtry",
    def = "Warunek, który ogranicza wszystkie analizy w pliku do spełniających go obserwacji. Zmienia \\(n\\).")
)

dane_drawer <- lc_drawer(dane_terms)
