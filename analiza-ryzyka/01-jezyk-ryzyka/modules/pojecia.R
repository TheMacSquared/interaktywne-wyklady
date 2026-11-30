# Szuflada pojęć wykładu 01 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`:
# "def-1.N" to definicja 1.N, "wzor-1.N" to wzór (1.N). Wzory numerowane trafiają
# do szuflady same; `jezyk_formula_names` daje im tylko krótkie podpisy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu.

jezyk_terms <- list(
  lc_term("hazard", "Zagrożenie", at = "def-1.1",
    def = "Źródło lub stan, który może spowodować szkodę. Samo zagrożenie nie ma prawdopodobieństwa; ma je dopiero konkretne zdarzenie."),
  lc_term("exposure", "Ekspozycja", at = "def-1.1",
    def = "Kontakt osób albo mienia z zagrożeniem w określonych warunkach i przez określony czas. Dopiero ona sprawia, że zdarzenie staje się możliwe."),
  lc_term("consequence", "Skutek", at = "def-1.1",
    def = "Następstwo zdarzenia, opisane rodzajem i dotkliwością. Zdarzenie to obserwowalny wynik, który w danym okresie zachodzi albo nie."),
  lc_term("barrier", "Zabezpieczenie (bariera)", at = "def-1.1",
    def = "Element, który przerywa drogę od zagrożenia do zdarzenia (np. sprzątanie) albo od zdarzenia do skutku (np. pierwsza pomoc)."),
  lc_term("freq", "Częstość empiryczna", at = "def-1.2", symbol = "\\widehat{p}_n",
    def = "Udział obserwacji, w których zdarzenie zaszło. Wynik konkretnej serii: inna seria da zwykle inną wartość, więc to oszacowanie, a nie parametr modelu.",
    tex = "\\widehat{p}_n=\\frac{n_A}{n}"),
  lc_term("omega", "Przestrzeń zdarzeń elementarnych", at = "def-1.3", symbol = "\\Omega",
    def = "Zbiór wszystkich niepodzielnych wyników \\(\\omega\\) doświadczenia losowego. Każdy przebieg kończy się dokładnie jednym elementem \\(\\Omega\\)."),
  lc_term("event", "Zdarzenie losowe", at = "def-1.4", symbol = "A\\subseteq\\Omega",
    def = "Zbiór wyników, przy których uznajemy, że coś zaszło. \\(\\Omega\\) to zdarzenie pewne, \\(\\emptyset\\) niemożliwe, a \\(|A|\\) to liczba elementów \\(A\\)."),
  lc_term("classic", "Klasyczna definicja prawdopodobieństwa", at = "def-1.5", symbol = "P(A)",
    def = "Gdy wyników jest skończenie wiele i są jednakowo możliwe: liczba wyników sprzyjających przez liczbę wszystkich.",
    tex = "P(A)=\\frac{|A|}{|\\Omega|}"),
  lc_term("ops", "Działania na zdarzeniach", at = "def-1.6", symbol = "\\cup,\\ \\cap,\\ A^{c}",
    def = "Suma \\(A\\cup B\\): zaszło A lub B (lub oba). Iloczyn \\(A\\cap B\\): oba naraz. Dopełnienie \\(A^{c}\\): A nie zaszło. Różnica \\(A\\setminus B = A\\cap B^{c}\\)."),
  lc_term("disjoint", "Zdarzenia rozłączne", at = "def-1.7", symbol = "A\\cap B=\\emptyset",
    def = "Nie mogą zajść jednocześnie. Tylko dla nich prawdopodobieństwa sumy dodaje się bez poprawki."),
  lc_term("complement", "Zdarzenie przeciwne", at = "wzor-1.4", symbol = "A^{c}",
    def = "A nie zaszło. Wygodne przy zdarzeniach typu „co najmniej jeden”: ich dopełnienie to „ani jeden”.",
    tex = "P(A^{c})=1-P(A)"),
  lc_term("union", "Prawdopodobieństwo sumy", at = "wzor-1.5", symbol = "P(A\\cup B)",
    def = "Dodajemy \\(P(A)\\) i \\(P(B)\\), a część wspólną odejmujemy raz, bo inaczej liczylibyśmy ją dwukrotnie.",
    tex = "P(A\\cup B)=P(A)+P(B)-P(A\\cap B)"),
  lc_term("axioms", "Aksjomaty Kołmogorowa", at = "def-1.8",
    def = "Każde sensowne przypisanie prawdopodobieństw: nieujemność, \\(P(\\Omega)=1\\) i addytywność dla zdarzeń parami rozłącznych. Własności wyprowadzone z aksjomatów obowiązują w każdym modelu.")
)

jezyk_formula_names <- c(
  "1.1" = "Częstość empiryczna",
  "1.2" = "Klasyczna definicja prawdopodobieństwa",
  "1.3" = "Podstawowe własności prawdopodobieństwa",
  "1.4" = "Zdarzenie przeciwne",
  "1.5" = "Prawdopodobieństwo sumy zdarzeń",
  "1.6" = "Prawa de Morgana",
  "1.7" = "Aksjomaty Kołmogorowa"
)

jezyk_drawer <- lc_drawer(jezyk_terms, jezyk_formula_names)
