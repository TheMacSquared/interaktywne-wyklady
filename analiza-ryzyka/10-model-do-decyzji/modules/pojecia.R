# Szuflada pojęć wykładu 10 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`:
# "def-10.N" to definicja 10.N, nazwa z lc_anchor() to miejsce w tekście,
# "wzor-10.N" to wzór (10.N), a "wzor-3.4" wzór (3.4) przywołany z wykładu 03. Wzory numerowane
# trafiają do szuflady same; `integracja_formula_names` daje im tylko krótkie
# podpisy. Definicje są skrótem przypominajki, nie kopią tekstu wykładu.

integracja_terms <- list(
  lc_term("zakres", "Zakres i założenia analizy", at = "zakres-analizy",
    def = "To, co spisujemy przed rachunkiem: definicje zdarzeń, jednostka i horyzont, stan początkowy, źródła danych i jawna lista braków. Każda liczba dostaje nazwę, jednostkę i pochodzenie."),
  lc_term("zdarzenia", "Definicja zdarzenia w analizie", at = "definicje-zdarzen",
    def = "Jednoznaczny opis, jednostka (jeden okres pracy) i warunek pomiaru. Każde prawdopodobieństwo jest albo bezwarunkowe względem jednostki, jak \\(P(I)\\), albo jawnie warunkowe, jak \\(P(D \\mid I)\\)."),
  lc_term("top", "Zdarzenie szczytowe przypadku", at = "zdarzenie-szczytowe", symbol = "\\mathrm{TOP}",
    def = "Komora się przegrzała \\(I\\) i (nie wykryto tego \\(D\\) lub chłodzenie nie wytrzymało \\(S\\)). Obie funkcje są wymagane.",
    tex = "\\mathrm{TOP}=I\\cap(D\\cup S)"),
  lc_term("alarm", "Wiarygodność alarmu", at = "wzor-3.4", symbol = "P(I\\mid \\text{alarm})",
    def = "Pytanie operatora: jak bardzo wierzyć alarmowi? Liczone wzorem Bayesa, zależy od FPR. Nie trafia do drzewa."),
  lc_term("przeoczenie", "Prawdopodobieństwo przeoczenia", at = "wzor-3.4", symbol = "P(D\\mid I)",
    def = "Pytanie analityka: jak często detektor milczy, gdy powinien alarmować? To liść drzewa; FPR go nie zmienia.",
    tex = "P(D\\mid I)=1-\\text{czułość}"),
  lc_term("zero", "Granica przy zerze zdarzeń", at = "wzor-4.8", symbol = "p_U",
    def = "Zero wad w \\(n\\) kontrolach daje oszacowanie punktowe 0, ale dodatnią górną granicę ufności. Reguła trzech: \\(p_U \\approx 3/n\\).",
    tex = "p_U=1-0.05^{1/n}"),
  lc_term("odnowa", "Polityka odnowy", at = "def-10.1",
    def = "Zasada, w jakim stanie element zaczyna każdy okres pracy: nowy albo używany z historią. Trzy okresy po 1000 h nowych urządzeń to \\(R(1000)^3\\), a nie \\(R(3000)\\)."),
  lc_term("warunkowa", "Niezawodność elementu używanego", at = "wzor-7.17", symbol = "R(t\\mid s)",
    def = "Szansa przetrwania kolejnych \\(t\\) godzin przez element, który przepracował już \\(s\\) godzin bez awarii.",
    tex = "R(t\\mid s)=\\frac{R(s+t)}{R(s)}"),
  lc_term("rsys", "Niezawodność układu chłodzenia", at = "wzor-8.4", symbol = "R_{sys}(t)",
    def = "Zasilanie \\(P\\) i sterownik \\(C\\) szeregowo, wentylatory \\(A\\) i \\(B\\) równolegle, wszystko na wspólny czas pracy. Daje liść drzewa \\(P(S \\mid I) = 1 - R_{sys}(t)\\)."),
  lc_term("prok", "Ryzyko roczne", at = "wzor-4.6", symbol = "P_{rok}",
    def = "Szansa co najmniej jednej utraty ochrony w trzech odnawianych okresach pracy. To nie jest \\(1 - R_{sys}^3\\), które odpowiada na inne pytanie.",
    tex = "P_{rok}=1-\\bigl(1-P(TOP)\\bigr)^{3}"),
  lc_term("e", "Skuteczność działania", at = "wzor-10.2", symbol = "e",
    def = "Założony ułamek, o który działanie obniża prawdopodobieństwo przeoczenia lub przegrzania; bazowo 0.5. To hipoteza do sprawdzenia w pilotażu, nie dana."),
  lc_term("rezydualne", "Ryzyko rezydualne", at = "def-10.2",
    def = "Ryzyko, które pozostaje po wdrożeniu działań. Tutaj: P(TOP) po wdrożeniu interwencji, przy tych samych definicjach, jednostce i horyzoncie co ryzyko bazowe. To ono, a nie sama redukcja, jest porównywane z kryterium."),
  lc_term("m", "Mnożnik scenariusza", at = "wzor-10.3", symbol = "m",
    def = "\\(m \\in \\{1-u,\\, 1,\\, 1+u\\}\\): scenariusz optymistyczny, bazowy i ostrożny. Skaluje \\(P(I)\\), przeoczenia i skumulowane hazardy, więc \\(R(t)\\) przechodzi w \\(R(t)^m\\)."),
  lc_term("odpornosc", "Odporność rekomendacji", at = "odpornosc-rekomendacji",
    def = "To samo działanie jest najlepsze wśród dopuszczalnych i spełnia kryterium w każdym rozpatrzonym scenariuszu. Dotyczy tylko zbadanego zestawu scenariuszy."),
  lc_term("notatka", "Notatka decyzyjna", at = "notatka-decyzyjna",
    def = "Jedna strona: wynik bazowy, rekomendacja z ryzykiem po działaniu, kryterium i rozstrzygnięcie, założenia i granice modelu, właściciel i termin kontroli. Ranking i kryterium to dwa osobne sprawdzenia.")
)

integracja_formula_names <- c(
  "3.4"  = "Wiarygodność alarmu (Bayes)",
  "4.8"  = "Granica przy zerze zdarzeń",
  "7.8"  = "Model wykładniczy wentylatora",
  "7.12" = "Model Weibulla wentylatora",
  "7.17" = "Niezawodność elementu używanego",
  "10.1" = "Przeliczenie na czas pracy",
  "8.4"  = "Niezawodność układu chłodzenia",
  "9.4"  = "P(TOP) z drzewa błędów",
  "4.6"  = "Ryzyko roczne",
  "10.2" = "Parametry po interwencji",
  "10.3" = "Scenariusze niepewności"
)

integracja_drawer <- lc_drawer(integracja_terms, integracja_formula_names)
