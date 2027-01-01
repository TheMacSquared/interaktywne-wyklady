# Szuflada pojęć wykładu 06 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`:
# "def-6.N" to definicja 6.N, "wzor-6.N" to wzór (6.N). Wzory numerowane trafiają
# do szuflady same; `prog_formula_names` daje im tylko krótkie podpisy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu.

prog_terms <- list(
  lc_term("f", "Gęstość", at = "def-6.1", symbol = "f(x)",
    def = "Wysokość krzywej mówi, jak gęsto wyniki skupiają się w okolicy \\(x\\); sama nie jest prawdopodobieństwem. Prawdopodobieństwo to pole pod krzywą nad przedziałem, a pojedynczy punkt ma szansę 0.",
    tex = "P(a<X\\le b)=\\int_a^b f(x)\\,dx"),
  lc_term("F", "Dystrybuanta", at = "def-6.2", symbol = "F(x)",
    def = "Pole pod gęstością na lewo od \\(x\\); rośnie od 0 do 1. Pole między \\(a\\) i \\(b\\) to różnica \\(F(b) - F(a)\\).",
    tex = "F(x)=P(X\\le x)"),
  lc_term("normal", "Rozkład normalny", at = "def-6.3", symbol = "N(\\mu,\\sigma)",
    def = "Symetryczna krzywa dzwonowa: \\(\\mu\\) to środek, \\(\\sigma\\) to szerokość (odchylenie standardowe). Około 68% wyników w \\(\\mu\\pm\\sigma\\), 95% w \\(\\mu\\pm 2\\sigma\\); poza \\(\\mu\\pm 3\\sigma\\) rzadko."),
  lc_term("z", "Standaryzacja", at = "def-6.4", symbol = "z",
    def = "Ile odchyleń standardowych dzieli \\(x\\) od średniej; liczba bez jednostki. Po standaryzacji zmienna normalna ma rozkład \\(N(0, 1)\\).",
    tex = "z=\\frac{x-\\mu}{\\sigma}"),
  lc_term("Phi", "Dystrybuanta N(0, 1)", at = "wzor-6.5", symbol = "\\Phi",
    def = "Pole na lewo od \\(z\\) pod standardową krzywą normalną; jedna funkcja wystarcza dla wszystkich rozkładów normalnych."),
  lc_term("exceed", "Prawdopodobieństwo przekroczenia", at = "def-6.5", symbol = "P(X>c)",
    def = "Pole pod gęstością na prawo od progu \\(c\\). Podajemy je jako naturalną częstość (ile na 1000) i zawsze z okresem odniesienia: na pomiar, na zmianę, na rok.",
    tex = "P(X>c)=1-\\Phi\\!\\left(\\frac{c-\\mu}{\\sigma}\\right)"),
  lc_term("quantile", "Kwantyl", at = "def-6.6", symbol = "x_\\alpha",
    def = "Próg, którego nie przekracza odsetek \\(\\alpha\\) wyników: \\(P(X \\le x_\\alpha) = \\alpha\\). Dla \\(N(0, 1)\\) oznaczamy go \\(z_\\alpha\\), np. \\(z_{0.95} \\approx 1.645\\).",
    tex = "x_\\alpha=\\mu+z_\\alpha\\,\\sigma"),
  lc_term("shift", "Przekroczenie w zmianie", at = "wzor-4.6", symbol = "n",
    def = "Pytanie o zmianę to nie pytanie o jeden pomiar. Przy \\(n\\) niezależnych pomiarach co najmniej jeden alarm ma szansę \\(1 - (1 - p)^{n}\\), gdzie \\(p\\) to szansa dla jednego pomiaru."),
  lc_term("LS", "Model obciążenie–wytrzymałość", at = "def-6.7", symbol = "L,\\ S",
    def = "Awaria, gdy losowe obciążenie \\(L\\) przekroczy losową wytrzymałość \\(S\\). Margines \\(D = S - L\\); awaria to \\(D < 0\\).",
    tex = "P(L>S)=P(D<0)"),
  lc_term("sigmaD", "Rozrzut marginesu", at = "wzor-6.8", symbol = "\\sigma_D",
    def = "Średnie się odejmują, wariancje niezależnych \\(L\\) i \\(S\\) się dodają: obie niepewności rozmywają margines.",
    tex = "\\mu_D=\\mu_S-\\mu_L,\\qquad \\sigma_D=\\sqrt{\\sigma_S^{2}+\\sigma_L^{2}}"),
  lc_term("beta", "Indeks niezawodności", at = "def-6.7", symbol = "\\beta",
    def = "O ile odchyleń standardowych zero leży poniżej średniego marginesu. Większe \\(\\beta\\) to mniejsze ryzyko awarii.",
    tex = "\\beta=\\frac{\\mu_D}{\\sigma_D}"),
  lc_term("qq", "Wykres kwantylowy (Q–Q)", at = "def-6.8",
    def = "Uporządkowane pomiary zestawione z kwantylami \\(N(0, 1)\\) tego samego rzędu. Dane normalne leżą blisko prostej; łuk oznacza skośność, rozciągnięte S ogony cięższe niż normalne.")
)

prog_formula_names <- c(
  "6.1"  = "Prawdopodobieństwo jako pole",
  "6.2"  = "Dystrybuanta i pola",
  "6.3"  = "Gęstość rozkładu normalnego",
  "6.4"  = "Standaryzacja",
  "6.5"  = "Przekroczenie progu",
  "6.6"  = "Kwantyl rozkładu normalnego",
  "4.6"  = "Co najmniej jedno przekroczenie",
  "6.7"  = "Awaria jako ujemny margines",
  "6.8"  = "Średnia i rozrzut marginesu",
  "6.9"  = "Ryzyko awarii z indeksu β",
  "6.10" = "Punkty wykresu kwantylowego"
)

prog_drawer <- lc_drawer(prog_terms, prog_formula_names)
