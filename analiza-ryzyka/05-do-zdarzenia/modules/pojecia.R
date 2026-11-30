# Szuflada pojęć wykładu 05 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`:
# "def-5.N" to definicja 5.N, "wzor-5.N" to wzór (5.N). Wzory numerowane trafiają
# do szuflady same; `dozd_formula_names` daje im tylko krótkie podpisy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu.

dozd_terms <- list(
  lc_term("stop", "Reguła zatrzymania", at = "def-5.1",
    def = "Zasada, po której próbie kończymy serię. Stała liczba prób \\(n\\): losowa jest liczba sukcesów. Stała liczba sukcesów \\(r\\): losowa jest liczba prób."),
  lc_term("geom", "Rozkład geometryczny", at = "def-5.2", symbol = "p",
    def = "Numer próby, w której pojawia się pierwszy sukces; wartości 1, 2, 3, … Najpierw \\(x - 1\\) porażek, potem sukces.",
    tex = "P(X=x)=(1-p)^{x-1}p"),
  lc_term("tail", "Czekanie dłużej niż x prób", at = "wzor-5.2", symbol = "P(X>x)",
    def = "\\(X > x\\) znaczy tylko tyle, że pierwsze \\(x\\) prób nie dało sukcesu. Dopełnienie daje szansę zakończenia najpóźniej w \\(x\\)-tej próbie.",
    tex = "P(X>x)=(1-p)^{x}"),
  lc_term("geom_ev", "Średnie czekanie na pierwszy sukces", at = "wzor-5.3", symbol = "1/p",
    def = "Średnio czekamy \\(1/p\\) prób; to dyskretny odpowiednik MTTF. Rozrzut rośnie jak \\(1/p^{2}\\): rzadkie zdarzenia to długie i nieprzewidywalne czekanie.",
    tex = "E(X)=\\frac{1}{p},\\qquad \\operatorname{Var}(X)=\\frac{1-p}{p^{2}}"),
  lc_term("memoryless", "Brak pamięci", at = "wzor-5.4",
    def = "Po \\(s\\) próbach bez sukcesu dalsze czekanie ma ten sam rozkład co od początku. Seria bez wady nie zwiastuje bliskiego wykrycia."),
  lc_term("negbin", "Rozkład ujemny dwumianowy", at = "def-5.3", symbol = "r,\\ p",
    def = "Numer próby, w której pojawia się \\(r\\)-ty sukces; wartości \\(r, r + 1, \\ldots\\) Dla \\(r = 1\\) to rozkład geometryczny.",
    tex = "P(X=x)=\\binom{x-1}{r-1}p^{r}(1-p)^{x-r}"),
  lc_term("negbin_ev", "Średnie czekanie na r-ty sukces", at = "wzor-5.6", symbol = "r/p",
    def = "Czekanie na \\(r\\)-ty sukces to suma \\(r\\) niezależnych czekań geometrycznych, więc średnia i wariancja są \\(r\\) razy większe niż we wzorze (5.3).",
    tex = "E(X)=\\frac{r}{p},\\qquad \\operatorname{Var}(X)=r\\,\\frac{1-p}{p^{2}}"),
  lc_term("dual", "Dwie reguły, jedno zdarzenie", at = "wzor-5.7", symbol = "Y_n",
    def = "Skończyć w \\(n\\) próbach to to samo, co zobaczyć w pierwszych \\(n\\) próbach co najmniej \\(r\\) sukcesów. Pozwala liczyć szansę z rozkładu dwumianowego \\(Y_n \\sim B(n,p)\\).",
    tex = "P(X\\le n)=P(Y_n\\ge r)"),
  lc_term("limit", "Limit planistyczny", at = "def-5.4", symbol = "\\alpha",
    def = "Najmniejsza liczba prób \\(n\\), przy której \\(P(X \\le n) \\ge \\alpha\\): kwantyl rzędu \\(\\alpha\\). Plan buduje się na kwantylu, nie na średniej."),
  lc_term("zapas", "Zapas planistyczny", at = "def-5.4",
    def = "Różnica między limitem planistycznym a średnią. Wynika z kształtu rozkładu: im mniejsze \\(p\\), tym dłuższy ogon i większy zapas."),
  lc_term("rozrzut", "Rozrzut jakości dostawców", at = "def-5.5", symbol = "d",
    def = "Dwaj dostawcy po połowie partii, z \\(p - d\\) i \\(p + d\\). Średnie \\(p\\) się nie zmienia, ale średnie czekanie rośnie z \\(d^{2}\\); plan na średnim \\(p\\) przestaje wystarczać.",
    tex = "E(X)=\\frac{r\\,p}{p^{2}-d^{2}}")
)

dozd_formula_names <- c(
  "5.1" = "Rozkład geometryczny",
  "5.2" = "Czekanie dłużej niż x prób",
  "5.3" = "Średnia i wariancja geometrycznego",
  "5.4" = "Brak pamięci",
  "5.5" = "Rozkład ujemny dwumianowy",
  "5.6" = "Średnia i wariancja do r-tego sukcesu",
  "5.7" = "Związek z rozkładem dwumianowym",
  "5.8" = "Średni czas przy dwóch dostawcach"
)

dozd_drawer <- lc_drawer(dozd_terms, dozd_formula_names)
