# Szuflada pojęć wykładu 06 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`.
# Wykład nie ma numerowanych definicji ani wzorów, więc kotwicami są id sekcji
# z lc_h2() (atrybut data-lc-section), w której pojęcie pada po raz pierwszy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu; tam, gdzie
# pojęcie ma hasło w statystyka/R/glossary.R, trzymają się jego brzmienia.

zal_terms <- list(
  lc_term("skew_mean", "Skośność średniej", at = "ch1-metody", symbol = "\\gamma_{\\bar{x}}",
    def = "Skośność rozkładu średniej z próby maleje jak skośność danych podzielona przez \\(\\sqrt{n}\\). Im bardziej skośne dane i im więcej wartości odstających, tym większej próby trzeba, żeby test t był wiarygodny.",
    tex = "\\gamma_{\\bar{x}}=\\frac{\\gamma}{\\sqrt{n}}"),
  lc_term("qq", "Wykres Q-Q", at = "ch1-wizualnie",
    def = "Zestawia kwantyle danych z kwantylami rozkładu normalnego; punkty blisko prostej oznaczają zgodność z normalnością. Łuk to skośność, litera S to ciężkie ogony, odwrócone S to lekkie ogony."),
  lc_term("shapiro", "Test Shapiro-Wilka", at = "ch1-testy-formalne", symbol = "W",
    def = "Test normalności; H₀: dane pochodzą z rozkładu normalnego. Przy małej próbie przeocza poważne odchylenia, przy dużej wykrywa nieistotne, więc jest tylko uzupełnieniem wykresu Q-Q."),
  lc_term("log", "Transformacja logarytmiczna", at = "ch1-naruszenia",
    def = "Zastąpienie wartości (dodatnich) ich logarytmami; skraca długi prawy ogon. Różnica średnich logarytmów odpowiada ilorazowi na skali wyjściowej, więc wynik czyta się jako zmianę względną."),
  lc_term("nonpar", "Test nieparametryczny", at = "ch1-naruszenia",
    def = "Test oparty na rangach, czyli pozycjach obserwacji po posortowaniu. Odpowiedniki: Wilcoxon (jedna próba, pary), Mann-Whitney (dwie grupy), Kruskal-Wallis (ANOVA), Spearman (Pearson). Porównują położenie rozkładów, nie średnie."),
  lc_term("homo", "Homoscedastyczność", at = "ch2-homoscedastycznosc", symbol = "\\sigma^2",
    def = "Równość wariancji: każda z porównywanych grup ma w populacji tę samą wariancję \\(\\sigma^2\\). Gdy wariancje się różnią, mówimy o heteroscedastyczności."),
  lc_term("pooled", "Wariancja wspólna", at = "ch2-homoscedastycznosc", symbol = "s_p^2",
    def = "Średnia wariancji z grup ważona ich stopniami swobody; używa jej test t Studenta. Ma sens tylko wtedy, gdy wariancje w populacji są równe.",
    tex = "s_p^2=\\frac{(n_1-1)\\,s_1^2+(n_2-1)\\,s_2^2}{n_1+n_2-2}"),
  lc_term("levene", "Test Levene'a i Bartletta", at = "ch2-testy",
    def = "Testy równości wariancji, H₀: \\(\\sigma_1^2 = \\ldots = \\sigma_k^2\\). Levene porównuje średnie odległości od środka grupy (w wersji odpornej od mediany); Bartlett jest wrażliwy na brak normalności."),
  lc_term("welch", "Test t Welcha", at = "ch2-nierowne",
    def = "Wersja testu t, która nie zakłada równych wariancji: każda grupa zachowuje własną wariancję, a stopnie swobody liczy wzór Welcha–Satterthwaite'a. Ten kurs używa go domyślnie.",
    tex = "SE=\\sqrt{\\frac{s_1^2}{n_1}+\\frac{s_2^2}{n_2}}"),
  lc_term("expected", "Liczebność oczekiwana", at = "ch3-zalozenia-chi", symbol = "E_{ij}",
    def = "Liczebność komórki tabeli, jakiej oczekiwalibyśmy przy niezależności zmiennych. Reguła orientacyjna dla testu χ²: co najmniej 5 w każdej komórce; liczą się oczekiwane, nie obserwowane.",
    tex = "E_{ij}=\\frac{n_{i\\cdot}\\cdot n_{\\cdot j}}{n}"),
  lc_term("indep", "Niezależność obserwacji", at = "ch3-zalozenia-chi",
    def = "Wartość jednej obserwacji nie niesie informacji o innej; każda jednostka trafia do analizy raz. Nie sprawdza się jej wykresem ani testem, wynika z projektu badania."),
  lc_term("conservative", "Test konserwatywny", at = "ch3-male-licznosci",
    def = "Test, którego rzeczywisty poziom istotności jest niższy od deklarowanego α: rzadko daje fałszywe alarmy, ale płaci za to mniejszą mocą."),
  lc_term("fisher", "Test dokładny Fishera", at = "ch3-kiedy",
    def = "Test niezależności dla tabeli kontyngencji liczący p-wartość dokładnie, bez przybliżenia rozkładem χ²; nie ma warunku na liczebności oczekiwane. Gdy część z nich jest mała, opieramy decyzję na nim."),
  lc_term("spearman", "Korelacja Spearmana", at = "ch3-korelacja",
    def = "Korelacja policzona na rangach; mierzy siłę związku monotonicznego, niekoniecznie liniowego. Pojedyncza wartość odstająca nie pociągnie jej dowolnie daleko."),
  lc_term("units", "Jednostka niezależna a pomiar", at = "ch4-kompletna-mapa",
    def = "O liczbie obserwacji w teście decyduje liczba niezależnych jednostek, którym przydzielono warunek (np. poletek), a nie liczba pomiarów. Sto roślin z czterech poletek to nie sto niezależnych informacji.")
)

zal_drawer <- lc_drawer(zal_terms)
