# Szuflada pojęć wykładu 07 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`:
# "def-7.N" to definicja 7.N, "wzor-7.N" to wzór (7.N). Wzory numerowane trafiają
# do szuflady same; `zycie_formula_names` daje im tylko krótkie podpisy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu.

zycie_terms <- list(
  lc_term("T", "Czas życia", at = "def-7.1", symbol = "T",
    def = "Czas od ustalonego początku (uruchomienia, montażu, wymiany) do pierwszej awarii. Nieujemna zmienna losowa; trzeba ustalić start zegara, jednostkę i to, co jest awarią."),
  lc_term("R", "Funkcja niezawodności", at = "def-7.2", symbol = "R(t)",
    def = "Prawdopodobieństwo, że element działa jeszcze po czasie \\(t\\). Wśród wielu egzemplarzy: udział tych, które w chwili \\(t\\) wciąż działają.",
    tex = "R(t)=P(T>t)"),
  lc_term("mttf", "Średni czas do awarii", at = "def-7.3", symbol = "MTTF",
    def = "Wartość oczekiwana czasu życia, \\(MTTF = E(T)\\). Jedna liczba z całego rozkładu: ten sam MTTF nie wyznacza \\(R(t)\\). Równa polu pod krzywą \\(R(t)\\) (7.7)."),
  lc_term("cenzor", "Obserwacja cenzorowana", at = "def-7.4", symbol = "T>c",
    def = "Element działał do końca obserwacji \\(c\\). Zapisujemy (\\(c\\), cenzorowana) i wiemy tylko, że \\(T > c\\). Nie usuwamy go z danych: jego czas pracy niesie informację."),
  lc_term("lambda_hat", "Szacunek intensywności awarii", at = "wzor-7.2", symbol = "\\hat\\lambda",
    def = "Liczba awarii \\(d\\) przez łączny czas pracy wszystkich egzemplarzy, także działających. \\(1/\\hat\\lambda\\) szacuje MTTF, ale tylko przy stałym hazardzie."),
  lc_term("F", "Dystrybuanta", at = "def-7.5", symbol = "F(t)",
    def = "Prawdopodobieństwo awarii najpóźniej w chwili \\(t\\); dopełnienie niezawodności.",
    tex = "F(t)=P(T\\le t)=1-R(t)"),
  lc_term("f", "Gęstość czasu życia", at = "def-7.5", symbol = "f(t)",
    def = "Jak gęsto skupiają się awarie wokół chwili \\(t\\), liczone na wszystkie uruchomione elementy: \\(f(t)\\,\\Delta t\\) to w przybliżeniu szansa awarii w krótkim przedziale \\((t,\\,t+\\Delta t]\\)."),
  lc_term("h", "Hazard", at = "def-7.6", symbol = "h(t)",
    def = "Chwilowe tempo awarii wśród elementów, które jeszcze działają; jednostka 1/h. \\(h(t)\\,\\Delta t\\) to w przybliżeniu szansa, że działający element zawiedzie w najbliższej chwili.",
    tex = "h(t)=\\frac{f(t)}{R(t)}"),
  lc_term("H", "Skumulowany hazard", at = "wzor-7.6", symbol = "H(t)",
    def = "Hazard zsumowany od 0 do \\(t\\). Z hipotezy o hazardzie odtwarza niezawodność.",
    tex = "H(t)=\\int_0^t h(u)\\,du,\\qquad R(t)=e^{-H(t)}"),
  lc_term("exp", "Rozkład wykładniczy", at = "def-7.7", symbol = "\\lambda",
    def = "Stały hazard \\(h(t) = \\lambda\\). Cały rozkład wyznacza jedna liczba: \\(R(t) = e^{-\\lambda t}\\), \\(MTTF = 1/\\lambda\\)."),
  lc_term("memoryless", "Brak pamięci", at = "wzor-7.9",
    def = "Element, który przepracował \\(s\\) godzin, ma przed sobą ten sam rozkład dalszego życia co nowy. Własność tylko rozkładu wykładniczego (stały hazard)."),
  lc_term("gamma", "Rozkład gamma (Erlanga)", at = "def-7.8", symbol = "\\alpha,\\ \\lambda",
    def = "Kształt \\(\\alpha\\), intensywność \\(\\lambda\\). Dla całkowitego \\(\\alpha\\): czas do zdarzenia numer \\(\\alpha\\), czyli suma \\(\\alpha\\) niezależnych etapów wykładniczych. \\(E(T) = \\alpha/\\lambda\\); dla \\(\\alpha = 1\\) to rozkład wykładniczy."),
  lc_term("weibull", "Rozkład Weibulla", at = "def-7.9", symbol = "\\beta,\\ \\eta",
    def = "\\(\\beta > 1\\): hazard rośnie (zużycie); \\(\\beta = 1\\): stały (wykładniczy, \\(MTTF = \\eta\\)); \\(\\beta < 1\\): maleje (wczesne defekty). \\(\\eta\\) to skala czasu w godzinach.",
    tex = "R(t)=e^{-(t/\\eta)^\\beta}"),
  lc_term("aic", "AIC", at = "zycie-weibull-aic",
    def = "Liczba do porównywania modeli dopasowanych do tych samych danych: łączy dopasowanie i karę za liczbę parametrów. Mniejsze jest lepsze; różnica poniżej 2 nie ma znaczenia."),
  lc_term("bq", "Czas życia Bq", at = "def-7.10", symbol = "B_{10}",
    def = "Chwila, do której zawodzi \\(q\\)% elementów: \\(F(t) = q/100\\). \\(B_{10}\\) to czas, który przetrwa 90% egzemplarzy."),
  lc_term("cond", "Niezawodność warunkowa", at = "wzor-7.17", symbol = "R(t\\mid s)",
    def = "Szansa, że element w wieku \\(s\\) przetrwa jeszcze \\(t\\). Porównanie z \\(R(t)\\) nowego mówi, czy wymiana coś zmienia.",
    tex = "R(t\\mid s)=\\frac{R(s+t)}{R(s)}")
)

zycie_formula_names <- c(
  "7.1"  = "MTTF jako średnia ważona gęstością",
  "7.2"  = "Szacunek λ i MTTF z danych cenzorowanych",
  "7.3"  = "Niezawodność, dystrybuanta, gęstość",
  "7.4"  = "Hazard",
  "7.5"  = "Hazard jako ryzyko najbliższej chwili",
  "7.6"  = "Od hazardu do niezawodności",
  "7.7"  = "MTTF jako pole pod R(t)",
  "7.8"  = "Rozkład wykładniczy",
  "7.9"  = "Brak pamięci",
  "7.10" = "Rozkład gamma (Erlanga)",
  "7.11" = "Czas do zdarzenia numer α a Poisson",
  "7.12" = "Weibull: niezawodność",
  "7.13" = "Weibull: hazard",
  "7.14" = "Weibull: MTTF",
  "7.15" = "Kilka niezależnych mechanizmów awarii",
  "7.16" = "Termin przeglądu z wymaganej niezawodności",
  "7.17" = "Niezawodność warunkowa"
)

zycie_drawer <- lc_drawer(zycie_terms, zycie_formula_names)
