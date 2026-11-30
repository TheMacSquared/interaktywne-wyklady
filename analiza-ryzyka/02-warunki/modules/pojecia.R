# Szuflada pojęć wykładu 02 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`:
# "def-2.N" to definicja 2.N, "wzor-2.N" to wzór (2.N). Wzory numerowane trafiają
# do szuflady same; `warunki_formula_names` daje im tylko krótkie podpisy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu.

warunki_terms <- list(
  lc_term("cond", "Prawdopodobieństwo warunkowe", at = "def-2.1", symbol = "P(A\\mid B)",
    def = "Udział \\(A\\) liczony tylko wśród przypadków, w których zaszło \\(B\\): filtrujemy mianownik i liczymy jak zwykle. Wymaga \\(P(B)>0\\).",
    tex = "P(A\\mid B)=\\frac{P(A\\cap B)}{P(B)}"),
  lc_term("condition", "Warunek", at = "def-2.1", symbol = "B",
    def = "Zdarzenie, które zawęża zbiór przypadków. Poznanie warunku nie zmienia tego, co się wydarzyło, tylko grupę, do której odnosimy licznik."),
  lc_term("natfreq", "Naturalne częstości", at = "wzor-2.1",
    def = "Liczenie na konkretnych przypadkach zamiast na ułamkach, np. 12 incydentów na 100 zmian z przegrzaniem wśród 1000 zmian. Przy każdej liczbie widać jej mianownik."),
  lc_term("product", "Reguła iloczynu", at = "wzor-2.2",
    def = "Droga przez dwa filtry: najpierw wejście do grupy \\(B\\), potem zdarzenie \\(A\\) wewnątrz niej. Działa też w odwrotnej kolejności.",
    tex = "P(A\\cap B)=P(B)\\,P(A\\mid B)"),
  lc_term("chain", "Reguła łańcuchowa", at = "wzor-2.3",
    def = "Reguła iloczynu krok po kroku: każda kolejna gałąź jest warunkowa względem wszystkiego, co zaszło wcześniej na drodze, i ma coraz węższy mianownik."),
  lc_term("partition", "Układ zupełny zdarzeń", at = "def-2.2", symbol = "B_1,\\ldots,B_k",
    def = "Zdarzenia parami rozłączne, z których dokładnie jedno zawsze zachodzi. Najprostszy: \\(B\\) i \\(B^{c}\\)."),
  lc_term("total", "Prawdopodobieństwo całkowite", at = "wzor-2.4",
    def = "Ryzyko w każdym trybie razy udział trybu, zsumowane po wszystkich trybach układu zupełnego. Samych ryzyk warunkowych nie sumujemy.",
    tex = "P(A)=\\sum_{i} P(B_i)\\,P(A\\mid B_i)"),
  lc_term("indep", "Niezależność zdarzeń", at = "def-2.3",
    def = "Wiedza o \\(B\\) nie zmienia oceny \\(A\\): \\(P(A\\mid B)=P(A)\\). Relacja symetryczna; iloczynu wolno użyć dopiero po jej uzasadnieniu.",
    tex = "P(A\\cap B)=P(A)\\,P(B)"),
  lc_term("rd", "Różnica ryzyk", at = "wzor-2.6", symbol = "RD",
    def = "O ile większe jest ryzyko w grupie z warunkiem niż w grupie bez niego; w jednostkach prawdopodobieństwa.",
    tex = "RD=P(A\\mid B)-P(A\\mid B^{c})"),
  lc_term("rr", "Iloraz ryzyk (ryzyko względne)", at = "wzor-2.6", symbol = "RR",
    def = "Ile razy częściej zdarzenie występuje w grupie z warunkiem niż bez niego; bez jednostki. Silny sygnał to jeszcze nie przyczyna.",
    tex = "RR=\\frac{P(A\\mid B)}{P(A\\mid B^{c})}")
)

warunki_formula_names <- c(
  "2.1" = "Prawdopodobieństwo warunkowe",
  "2.2" = "Reguła iloczynu",
  "2.3" = "Reguła łańcuchowa",
  "2.4" = "Prawdopodobieństwo całkowite",
  "2.5" = "Niezależność zdarzeń",
  "2.6" = "Różnica i iloraz ryzyk"
)

warunki_drawer <- lc_drawer(warunki_terms, warunki_formula_names)
