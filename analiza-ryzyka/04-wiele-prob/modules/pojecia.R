# Szuflada pojęć wykładu 04 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`:
# "def-4.N" to definicja 4.N, "wzor-4.N" to wzór (4.N). Wzory numerowane trafiają
# do szuflady same; `proby_formula_names` daje im tylko krótkie podpisy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu.

proby_terms <- list(
  lc_term("bern", "Próba Bernoulliego", at = "def-4.1", symbol = "p",
    def = "Doświadczenie z dwoma wynikami: sukces (to, co liczymy) z szansą \\(p\\) i porażka z szansą \\(1 - p\\). Podział na dwa wyniki to decyzja analityka, zapisana przed kontrolą."),
  lc_term("schemat", "Schemat Bernoulliego", at = "def-4.2", symbol = "n,\\ p",
    def = "Ustalona z góry liczba \\(n\\) prób, w każdej to samo \\(p\\), wyniki niezależne. Szansa konkretnego ciągu to iloczyn: \\(p\\) za każdy sukces, \\(1 - p\\) za każdą porażkę."),
  lc_term("X", "Zmienna losowa", at = "def-4.3", symbol = "X",
    def = "Funkcja, która każdemu wynikowi doświadczenia przypisuje liczbę, np. ciągowi kontroli liczbę niesprawnych zaworów. Dyskretna, gdy jej wartości da się ponumerować."),
  lc_term("rozklad", "Rozkład zmiennej dyskretnej", at = "def-4.4", symbol = "P(X=x)",
    def = "Lista możliwych wartości \\(X\\) z ich prawdopodobieństwami; nieujemne, sumują się do 1. Znając rozkład, odpowiemy na każde pytanie o \\(X\\)."),
  lc_term("Xi", "Zmienna 0/1 jednej próby", at = "wzor-4.2", symbol = "X_i",
    def = "Wynik \\(i\\)-tej kontroli zapisany jako 1 (sukces) albo 0. Średnio daje \\(p\\); liczba sukcesów to suma \\(X = X_1 + \\ldots + X_n\\)."),
  lc_term("binom", "Rozkład dwumianowy", at = "def-4.5", symbol = "B(n,p)",
    def = "Liczba sukcesów w schemacie Bernoulliego z \\(n\\) próbami; wartości \\(0, 1, \\ldots, n\\). Czynnik \\({n\\choose k}\\) liczy ułożenia \\(k\\) sukcesów wśród \\(n\\) prób.",
    tex = "P(X=k)={n\\choose k}p^k(1-p)^{n-k}"),
  lc_term("F", "Dystrybuanta", at = "def-4.6", symbol = "F(k)",
    def = "Szansa, że \\(X\\) wyniesie co najwyżej \\(k\\): suma słupków od 0 do \\(k\\). „Co najmniej \\(k\\)” liczymy przez dopełnienie.",
    tex = "F(k)=P(X\\le k),\\qquad P(X\\ge k)=1-F(k-1)"),
  lc_term("ogon", "Ogon rozkładu", at = "def-4.6", symbol = "\\varepsilon",
    def = "Zakres wartości rzadkich na poziomie \\(\\varepsilon\\) ustalonym z góry (0.05 albo 0.01). Prawy: \\(P(X \\ge k) \\le \\varepsilon\\), lewy: \\(F(k) \\le \\varepsilon\\). Ogon danego rzędu może nie istnieć."),
  lc_term("EV", "Wartość oczekiwana i wariancja", at = "def-4.7", symbol = "E(X),\\ \\operatorname{Var}(X)",
    def = "\\(E(X)\\) to średnia wartości ważona prawdopodobieństwami: środek wielu porównywalnych partii, nie obietnica dla jednej. Wariancja mierzy rozrzut; jej pierwiastek to odchylenie standardowe.",
    tex = "E(X)=np,\\qquad \\operatorname{Var}(X)=np(1-p)"),
  lc_term("atleast", "Co najmniej jedno zdarzenie", at = "wzor-4.6", symbol = "P(X\\ge 1)",
    def = "Liczymy zdarzenie przeciwne, ani jednego zdarzenia, i odejmujemy od jedności. Nawet małe \\(p\\) przy dużym \\(n\\) daje niemal pewne zdarzenie.",
    tex = "P(X\\ge 1)=1-(1-p)^n"),
  lc_term("ekspozycja", "Ekspozycja i ryzyko skumulowane", at = "def-4.8", symbol = "n",
    def = "Ekspozycja: liczba \\(n\\) powtórzeń narażenia w przyjętym horyzoncie. Ryzyko skumulowane: szansa co najmniej jednego zdarzenia, \\(1 - (1 - p)^{n}\\). Skrót \\(n \\cdot p\\) działa tylko przy małym \\(np\\)."),
  lc_term("plan", "Plan odbioru (n, c)", at = "def-4.9", symbol = "(n,\\ c)",
    def = "Losujemy \\(n\\) elementów i przyjmujemy partię, gdy niesprawnych jest najwyżej \\(c\\). Szansa przyjęcia to \\(F(c)\\); jej wykres względem \\(p\\) to krzywa operacyjna planu."),
  lc_term("pU", "Górna granica po serii bez zdarzeń", at = "wzor-4.8", symbol = "p_U",
    def = "Największe \\(p\\), przy którym zero zdarzeń w \\(n\\) próbach ma jeszcze 5% szansy. Reguła trzech: \\(p_U \\approx 3/n\\). Zero wad nie znaczy, że ryzyka nie ma.",
    tex = "p_U=1-0.05^{1/n}\\approx \\frac{3}{n}")
)

proby_formula_names <- c(
  "4.1" = "Szansa konkretnego ciągu prób",
  "4.2" = "Zmienna 0/1 jednej próby",
  "4.3" = "Rozkład dwumianowy",
  "4.4" = "Dystrybuanta i dopełnienie",
  "4.5" = "Średnia i wariancja dwumianowego",
  "4.6" = "Co najmniej jedno zdarzenie",
  "4.7" = "Szansa przyjęcia partii",
  "4.8" = "Reguła trzech"
)

proby_drawer <- lc_drawer(proby_terms, proby_formula_names)
