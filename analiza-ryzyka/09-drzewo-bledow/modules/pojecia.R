# Szuflada pojęć wykładu 09 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`:
# "def-9.N" to definicja 9.N, "wzor-9.N" to wzór (9.N). Wzory numerowane trafiają
# do szuflady same; `fta_formula_names` daje im tylko krótkie podpisy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu.

fta_terms <- list(
  lc_term("top", "Zdarzenie szczytowe", at = "def-9.1", symbol = "\\mathrm{TOP}",
    def = "Niepożądany stan, dla którego budujemy drzewo; korzeń drzewa. TOP od ang. top event, zdarzenie na szczycie drzewa. Definicja musi nazwać stan, granice systemu, horyzont i kryterium, po którym rozstrzygamy, że stan zaszedł."),
  lc_term("bazowe", "Zdarzenie bazowe", at = "def-9.2",
    def = "Liść drzewa: zdarzenie, którego w tej analizie nie rozkładamy dalej i któremu przypisujemy prawdopodobieństwo albo stan. Granica bazowości to decyzja analityka."),
  lc_term("posrednie", "Zdarzenie pośrednie", at = "def-9.2",
    def = "Wynik bramki logicznej łączącej zdarzenia niższego poziomu, np. „zabezpieczenia zawiodły” \\(= D \\cup S\\)."),
  lc_term("galaz", "Gałąź drzewa", at = "def-9.2",
    def = "Linia łącząca zdarzenie z bramką piętro wyżej. Drzewo rośnie od korzenia (zdarzenia szczytowego) w dół; droga od liścia do korzenia przechodzi przez kolejne gałęzie i bramki."),
  lc_term("wartosc", "Prawdopodobieństwo liścia i wartość bramki", at = "def-9.2",
    def = "Prawdopodobieństwo liścia wpisujemy z danych albo z oceny eksperta. Wartość bramki to prawdopodobieństwo zdarzenia nad nią, policzone z liczb piętro niżej."),
  lc_term("warunkowe", "Parametry barier przy zapłonie", at = "def-9.2", symbol = "P(D\\mid I),\\ P(S\\mid I)",
    def = "\\(P(D \\mid I)\\) i \\(P(S \\mid I)\\) opisują zachowanie detekcji i tłumienia w chwili, gdy pożar już się zaczął. Są warunkowe względem zapłonu \\(I\\)."),
  lc_term("and", "Bramka AND", at = "def-9.3", symbol = "\\cap",
    def = "Wyjście zachodzi, gdy zachodzą wszystkie wejścia. Przy niezależnych wejściach prawdopodobieństwa się mnożą.",
    tex = "P(A_1\\cap\\cdots\\cap A_n)=\\prod_{i=1}^{n}p_i"),
  lc_term("or", "Bramka OR", at = "def-9.3", symbol = "\\cup",
    def = "Wyjście zachodzi, gdy zachodzi co najmniej jedno wejście. Liczymy przez dopełnienie: OR nie zachodzi tylko wtedy, gdy nie zachodzi żadne wejście.",
    tex = "P(A_1\\cup\\cdots\\cup A_n)=1-\\prod_{i=1}^{n}(1-p_i)"),
  lc_term("dualnosc", "Dualność ze schematem blokowym", at = "wzor-9.3",
    def = "Układ szeregowy zawodzi przez OR awarii, układ równoległy przez AND awarii. Zamiana zdarzeń na dopełnienia i OR na AND (prawo de Morgana) daje drzewo sukcesu, czyli schemat blokowy."),
  lc_term("rzadkie", "Przybliżenie rzadkich zdarzeń", at = "wzor-9.7", symbol = "\\sum_i p_i",
    def = "Wynik bramki OR zastępujemy sumą prawdopodobieństw wejść. To górne oszacowanie; błąd jest mały, gdy prawdopodobieństwa wejść są małe."),
  lc_term("przekroj", "Minimalny przekrój", at = "def-9.4", symbol = "K_j",
    def = "Zbiór zdarzeń bazowych, których łączne zajście wystarcza do TOP, i z którego nie da się nic usunąć bez utraty tej własności. TOP jest sumą minimalnych przekrojów.",
    tex = "\\mathrm{TOP}=K_1\\cup\\cdots\\cup K_m"),
  lc_term("rzad", "Rząd przekroju", at = "def-9.4",
    def = "Liczba zdarzeń bazowych w przekroju. W drzewie Bananpolu oba minimalne przekroje \\(\\{I, D\\}\\) i \\(\\{I, S\\}\\) mają rząd 2."),
  lc_term("wspolna", "Wspólna przyczyna w drzewie", at = "wzor-9.8", symbol = "q",
    def = "Wspólna przyczyna \\(C\\) staje się osobnym zdarzeniem bazowym, a przekroje wyznaczamy od nowa. \\(q = P(C \\mid I)\\); \\(d_0\\) i \\(s_0\\) to lokalne niepowodzenia bez \\(C\\)."),
  lc_term("birnbaum", "Istotność Birnbauma", at = "wzor-9.9", symbol = "I_B(i)",
    def = "Różnica P(TOP) między światem, w którym liść \\(i\\) na pewno zachodzi, a tym, w którym na pewno nie zachodzi. Ta sama liczba co w definicji 8.8, w języku awarii."),
  lc_term("krytyczna", "Istotność krytyczna", at = "def-9.5", symbol = "I_{CR}(i)",
    def = "Względny spadek P(TOP) na względny spadek \\(p_i\\). Uwzględnia, jak duże jest samo \\(p_i\\), więc porządkuje liście przy tej samej względnej poprawie.",
    tex = "I_{CR}(i)=\\frac{p_i\\,I_B(i)}{P(\\mathrm{TOP})}")
)

fta_formula_names <- c(
  "9.1"  = "Bramka AND",
  "9.2"  = "Bramka OR",
  "9.3"  = "Dualność bramek i układów",
  "9.4"  = "P(TOP) drzewa Bananpolu",
  "9.5"  = "TOP jako suma przekrojów",
  "9.6"  = "P(TOP) z przekrojów: włączenia i wyłączenia",
  "9.7"  = "Przybliżenie rzadkich zdarzeń i oszacowania",
  "9.8"  = "Drzewo ze wspólną przyczyną",
  "9.9"  = "Istotność Birnbauma",
  "9.10" = "Istotność krytyczna"
)

fta_drawer <- lc_drawer(fta_terms, fta_formula_names)
