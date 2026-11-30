# Szuflada pojęć wykładu 03 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`.
# W statystyce nie ma numerowanych definicji ani wzorów, więc kotwicą jest id
# sekcji z lc_h2() (atrybut data-lc-section), w której pojęcie pada.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu; tam, gdzie
# hasło jest w statystyka/R/glossary.R, trzymamy się jego sformułowań.

rozklady_terms <- list(
  lc_term("X", "Zmienna losowa", at = "ch1-pwl", symbol = "X",
    def = "Zmienna, której wartość zależy od przypadku, np. wynik rzutu kostką. Przed doświadczeniem znamy tylko możliwe wyniki i ich prawdopodobieństwa \\(P(X = k)\\)."),
  lc_term("pwl", "Prawo wielkich liczb", at = "ch1-pwl",
    def = "Wraz ze wzrostem liczby prób częstość względna wyniku zbliża się do jego prawdopodobieństwa. Nie przez „wyrównywanie”: początkowe odchylenia toną w coraz większej liczbie prób."),
  lc_term("emp", "Rozkład empiryczny i teoretyczny", at = "ch1-rozklad-emp",
    def = "Empiryczny: jak często każda wartość pojawiła się w próbie (słupki, histogram). Teoretyczny: model, który każdej możliwej wartości przypisuje prawdopodobieństwo. Dane są niedoskonałym odbiciem modelu."),
  lc_term("rozklad", "Rozkład prawdopodobieństwa", at = "ch1-rozklad",
    def = "Kompletny opis możliwych wyników zmiennej losowej i ich prawdopodobieństw. Prawdopodobieństwa są nieujemne i sumują się do 1.",
    tex = "P(X = k) \\geq 0, \\qquad \\sum_{k} P(X = k) = 1"),
  lc_term("EX", "Wartość oczekiwana", at = "ch2-ev-intro", symbol = "E(X)",
    def = "Średnia wartości ważona prawdopodobieństwami; punkt równowagi rozkładu i „średnia w długim okresie”.",
    tex = "E(X) = \\sum_x x \\cdot P(X = x)"),
  lc_term("var", "Wariancja i odchylenie standardowe", at = "ch2-wariancja", symbol = "Var(X),\\ SD(X)",
    def = "Rozrzut wokół \\(E(X)\\): kwadraty odchyleń ważone prawdopodobieństwami. \\(SD(X)\\) ma te same jednostki co \\(X\\).",
    tex = "Var(X) = \\sum_x \\big(x - E(X)\\big)^2 \\cdot P(X = x), \\qquad SD(X) = \\sqrt{Var(X)}"),
  lc_term("binom", "Rozkład dwumianowy", at = "ch3-dwumianowy", symbol = "B(n, p)",
    def = "Liczba sukcesów w \\(n\\) niezależnych próbach Bernoulliego (sukces albo porażka) z tym samym prawdopodobieństwem sukcesu \\(p\\); \\(n\\) ustalone z góry.",
    tex = "P(X = k) = \\binom{n}{k} p^k (1-p)^{n-k}, \\quad E(X) = np, \\quad Var(X) = np(1-p)"),
  lc_term("pois", "Rozkład Poissona", at = "ch3-poisson", symbol = "Pois(\\lambda)",
    def = "Liczba zdarzeń w ustalonym przedziale czasu lub przestrzeni, gdy zachodzą niezależnie, pojedynczo i ze stałym średnim tempem. \\(\\lambda\\) to średnia liczba zdarzeń.",
    tex = "P(X = k) = \\frac{\\lambda^k e^{-\\lambda}}{k!}, \\quad E(X) = \\lambda, \\quad Var(X) = \\lambda"),
  lc_term("geom", "Rozkład geometryczny", at = "ch3-geometryczny", symbol = "Geom(p)",
    def = "Numer próby, w której pada pierwszy sukces w niezależnych próbach Bernoulliego ze stałym \\(p\\). Bezpamięciowy: dotychczasowe porażki nie zmieniają szans na dalsze próby.",
    tex = "P(X = k) = (1-p)^{k-1} \\cdot p, \\quad E(X) = \\frac{1}{p}, \\quad Var(X) = \\frac{1-p}{p^2}"),
  lc_term("f", "Funkcja gęstości", at = "ch4-pole", symbol = "f(x)",
    def = "Dla zmiennej ciągłej: pole pod krzywą nad przedziałem to prawdopodobieństwo wpadnięcia w ten przedział. \\(P(X = x) = 0\\), a sama wysokość \\(f(x)\\) nie jest prawdopodobieństwem i może przekraczać 1.",
    tex = "P(a \\le X \\le b) = \\int_a^b f(x) \\, dx, \\qquad \\int_{-\\infty}^{\\infty} f(x) \\, dx = 1"),
  lc_term("F", "Dystrybuanta", at = "ch4-dystrybuanta", symbol = "F(x)",
    def = "Prawdopodobieństwo, że zmienna przyjmie wartość nie większą niż \\(x\\): pole pod gęstością na lewo od \\(x\\).",
    tex = "F(x) = P(X \\le x), \\qquad P(a < X \\le b) = F(b) - F(a)"),
  lc_term("kwantyl", "Kwantyl", at = "ch4-dystrybuanta", symbol = "q",
    def = "Kwantyl rzędu \\(q\\) to takie \\(x\\), dla którego \\(F(x) = q\\). Mediana to kwantyl rzędu 0.5, percentyle to kwantyle wyrażone w procentach."),
  lc_term("exp", "Rozkład wykładniczy", at = "ch4-wykladniczy", symbol = "Exp(\\lambda)",
    def = "Czas oczekiwania na zdarzenie, gdy zdarzenia zachodzą niezależnie ze stałym tempem \\(\\lambda\\); druga strona procesu, którego liczby zdarzeń opisuje rozkład Poissona. Bezpamięciowy.",
    tex = "f(x) = \\lambda e^{-\\lambda x}, \\quad F(x) = 1 - e^{-\\lambda x}, \\quad E(X) = \\frac{1}{\\lambda}"),
  lc_term("normal", "Rozkład normalny", at = "ch5-intro", symbol = "N(\\mu, \\sigma)",
    def = "Rozkład ciągły o symetrycznej, dzwonowej gęstości. \\(\\mu\\) ustala położenie środka, \\(\\sigma\\) szerokość.",
    tex = "X \\sim N(\\mu, \\sigma), \\qquad E(X) = \\mu, \\qquad Var(X) = \\sigma^2"),
  lc_term("z", "Standaryzacja", at = "ch5-standaryzacja", symbol = "z",
    def = "Wynik \\(z\\) mówi, o ile odchyleń standardowych wartość leży od średniej; znak mówi, po której stronie. Standaryzowana zmienna normalna ma rozkład \\(N(0, 1)\\).",
    tex = "z = \\frac{x - \\mu}{\\sigma}, \\qquad X \\sim N(\\mu, \\sigma) \\;\\Rightarrow\\; Z \\sim N(0, 1)"),
  lc_term("t", "Rozkład t-Studenta", at = "ch5-z-normalnego", symbol = "t(df)",
    def = "Symetryczny rozkład podobny do normalnego, ale z cięższymi ogonami. Pojawia się, gdy średnią standaryzujemy odchyleniem standardowym z próby zamiast nieznanego \\(\\sigma\\); dla średniej z \\(n\\) obserwacji \\(df = n - 1\\). Im więcej stopni swobody, tym bliżej \\(N(0, 1)\\): przy \\(df = 3\\) środkowe 95% leży w ±3.18, przy \\(df = 30\\) w ±2.04.",
    tex = "T = \\frac{Z}{\\sqrt{V / df}}, \\qquad Z \\sim N(0, 1),\\; V \\sim \\chi^2(df)"),
  lc_term("se", "Rozkład próbkowy i błąd standardowy", at = "ch6-ctg", symbol = "SE",
    def = "Średnia z próby jest zmienną losową; jej rozkład w wielu próbach tej samej wielkości to rozkład próbkowy. Jego odchylenie standardowe, błąd standardowy, maleje jak \\(1/\\sqrt{n}\\).",
    tex = "E(\\bar{X}) = \\mu, \\qquad SE = SD(\\bar{X}) = \\frac{\\sigma}{\\sqrt{n}}"),
  lc_term("ctg", "Centralne twierdzenie graniczne", at = "ch6-ctg", symbol = "CTG",
    def = "Dla niezależnych obserwacji z jednego rozkładu o skończonej wariancji rozkład średniej z próby zbliża się do normalnego, gdy \\(n\\) rośnie, niezależnie od kształtu rozkładu populacji.",
    tex = "\\bar{X}_n \\xrightarrow{d} N\\left(\\mu, \\frac{\\sigma}{\\sqrt{n}}\\right) \\quad \\text{dla } n \\to \\infty")
)

rozklady_drawer <- lc_drawer(rozklady_terms)
