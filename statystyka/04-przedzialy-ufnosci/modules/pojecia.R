# Szuflada pojęć wykładu 04 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`.
# W statystyce nie ma numerowanych definicji ani wzorów, więc kotwicą jest id
# sekcji z lc_h2() (atrybut data-lc-section), w której pojęcie pada po raz
# pierwszy. Definicje są skrótem przypominajki, nie kopią tekstu wykładu;
# tam, gdzie się da, powtarzają słownik gloss() (R/glossary.R).

przedzialy_terms <- list(
  lc_term("parametr", "Parametr", at = "ch1-estymacja",
    def = "Liczbowa cecha opisująca populację, np. \\(\\mu\\), \\(\\sigma\\), \\(p\\). Ma jedną, stałą wartość, ale zwykle jej nie znamy."),
  lc_term("estymator", "Estymator", at = "ch1-estymacja",
    def = "Reguła, według której z danych z próby liczymy oszacowanie nieznanego parametru. Średnia z próby \\(\\bar{x}\\) jest estymatorem średniej populacji \\(\\mu\\)."),
  lc_term("estymata", "Estymata", at = "ch1-estymacja",
    def = "Liczba otrzymana z konkretnej próby, np. \\(\\bar{x} = 171.3\\) cm. Estymator to przepis, estymata to wynik zastosowania go do jednej próby."),
  lc_term("se", "Błąd standardowy", at = "ch1-estymator", symbol = "SE",
    def = "Odchylenie standardowe rozkładu próbkowego statystyki: mówi, jak bardzo estymata waha się z próby na próbę.",
    tex = "SE=\\frac{\\sigma}{\\sqrt{n}}"),
  lc_term("unbiased", "Nieobciążoność", at = "ch1-wlasnosci",
    def = "Estymator \\(\\hat{\\theta}\\) jest nieobciążony, gdy jego wartość oczekiwana równa się parametrowi: średnio, w wielu próbach, trafia w parametr, bez błędu systematycznego w jedną stronę.",
    tex = "E(\\hat{\\theta})=\\theta"),
  lc_term("efficiency", "Efektywność", at = "ch1-wlasnosci",
    def = "Spośród estymatorów nieobciążonych lepszy jest ten o mniejszej wariancji, bo w pojedynczej próbie częściej wypada blisko parametru. Przy rozkładzie normalnym średnia jest efektywniejsza od mediany."),
  lc_term("consistency", "Zgodność", at = "ch1-wlasnosci",
    def = "Wraz ze wzrostem próby estymator zbiega do parametru. Cena: SE maleje jak \\(1/\\sqrt{n}\\), więc dwa razy mniejszy SE wymaga czterokrotnie większej próby.",
    tex = "\\hat{\\theta}_n \\xrightarrow{p} \\theta \\quad \\text{gdy} \\quad n \\to \\infty"),
  lc_term("ci", "Przedział ufności", at = "ch2-czym-jest", symbol = "CI",
    def = "Zakres wartości wyznaczany metodą, która z prawdopodobieństwem równym poziomowi ufności daje przedział obejmujący nieznany parametr. Losowe są końce przedziału, a nie \\(\\mu\\).",
    tex = "\\bar{x} \\pm t_{\\alpha/2,\\,n-1} \\cdot \\frac{s}{\\sqrt{n}}"),
  lc_term("conf_level", "Poziom ufności", at = "ch2-czym-jest", symbol = "1-\\alpha",
    def = "Jak często metoda trafia w parametr w wielu próbach; typowo 95% (\\(\\alpha = 0.05\\)). To własność metody, nie konkretnego przedziału: o jednym przedziale mówimy o ufności, nie o prawdopodobieństwie."),
  lc_term("crit", "Wartość krytyczna", at = "ch2-czym-jest", symbol = "t^*",
    def = "Ile błędów standardowych odkładamy w każdą stronę od estymaty, żeby osiągnąć wybrany poziom ufności. Przy znanym \\(\\sigma\\): \\(z_{\\alpha/2}\\) (1.96 dla 95%); gdy SE liczymy z \\(s\\), nieco większe \\(t^* = t_{\\alpha/2,\\,n-1}\\) (2.06 przy n = 25)."),
  lc_term("t_dist", "Rozkład t-Studenta", at = "ch2-czym-jest", symbol = "t_{n-1}",
    def = "Rozkład średniej standaryzowanej przez \\(s\\) zamiast \\(\\sigma\\), z \\(n - 1\\) stopniami swobody. Symetryczny, podobny do normalnego, ale z cięższymi ogonami; im więcej stopni swobody, tym bliżej N(0, 1).",
    tex = "T=\\frac{\\bar{X}-\\mu}{s/\\sqrt{n}} \\sim t_{n-1}"),
  lc_term("coverage", "Pokrycie", at = "ch2-wiele-ci",
    def = "Odsetek przedziałów, które w wielu powtórzeniach obejmują prawdziwy parametr; w długiej serii zbliża się do poziomu ufności. Pojedynczy przedział albo trafił, albo nie."),
  lc_term("me", "Margines błędu", at = "ch3-wzor", symbol = "ME",
    def = "Połowa szerokości przedziału ufności: odległość od estymaty do każdej z granic. Wyznaczają go błąd standardowy i wartość krytyczna.",
    tex = "ME=t^* \\cdot SE"),
  lc_term("ci_diff_mean", "Przedział dla różnicy średnich", at = "ch3-roznica", symbol = "\\mu_1-\\mu_2",
    def = "Estymatą różnicy \\(\\mu_1 - \\mu_2\\) jest \\(\\bar{x}_1 - \\bar{x}_2\\). Dla niezależnych prób dodają się wariancje; każda grupa ma własne odchylenie standardowe (wersja Welcha).",
    tex = "(\\bar{x}_1-\\bar{x}_2) \\pm t^* \\cdot \\sqrt{\\frac{s_1^2}{n_1}+\\frac{s_2^2}{n_2}}"),
  lc_term("overlap", "Przedziały grup a przedział różnicy", at = "ch3-scenariusze",
    def = "Porównując dwie grupy, patrz na przedział różnicy. Rozłączne przedziały grup są mocnym sygnałem różnicy, ale nakładające się nie rozstrzygają niczego.",
    tex = "SE_{różnicy}=\\sqrt{SE_1^2+SE_2^2} \\;<\\; SE_1+SE_2"),
  lc_term("practical", "Istotność praktyczna", at = "ch3-case-studies",
    def = "Czy efekt jest na tyle duży, by miał znaczenie w praktyce; istotność statystyczna tego nie gwarantuje. Próg użytecznej zmiany ustala się przed badaniem."),
  lc_term("p_hat", "Proporcja z próby", at = "ch4-wzor", symbol = "\\hat{p}",
    def = "Liczba odpowiedzi TAK \\(x\\) podzielona przez liczebność próby \\(n\\); estymator proporcji \\(p\\) w populacji, \\(E(\\hat{p}) = p\\).",
    tex = "\\hat{p}=\\frac{x}{n}, \\qquad SE(\\hat{p})=\\sqrt{\\frac{p(1-p)}{n}}"),
  lc_term("wald", "Przedział Walda", at = "ch4-wzor",
    def = "Przedział ufności dla proporcji oparty na przybliżeniu normalnym: w SE zastępujemy nieznane \\(p\\) przez \\(\\hat{p}\\), a wartość krytyczna pochodzi z rozkładu normalnego.",
    tex = "\\hat{p} \\pm z^*_{\\alpha/2} \\cdot \\sqrt{\\frac{\\hat{p}(1-\\hat{p})}{n}}"),
  lc_term("wilson", "Przedział Wilsona", at = "ch4-wald-granice",
    def = "Przy małej próbie albo \\(\\hat{p}\\) blisko 0 lub 1 przedział Walda ma za niskie pokrycie, może wyjść poza zakres od 0 do 1 albo skurczyć się do punktu. Wilson poprawia wzór Walda; programy często podają też przedział Cloppera-Pearsona, oparty wprost na rozkładzie dwumianowym."),
  lc_term("ci_diff_prop", "Przedział dla różnicy proporcji", at = "ch4-roznica", symbol = "p_1-p_2",
    def = "Estymatą różnicy \\(p_1 - p_2\\) jest \\(\\hat{p}_1 - \\hat{p}_2\\). Dla niezależnych prób dodają się wariancje, więc SE różnicy jest mniejszy od sumy SE obu proporcji.",
    tex = "(\\hat{p}_1-\\hat{p}_2) \\pm z^* \\cdot \\sqrt{\\frac{\\hat{p}_1(1-\\hat{p}_1)}{n_1}+\\frac{\\hat{p}_2(1-\\hat{p}_2)}{n_2}}"),
  lc_term("width", "Czynniki szerokości przedziału", at = "ch5-czynniki",
    def = "Przedział zwężają większa próba \\(n\\), niższy poziom ufności (mniejsze \\(t^*\\)) i mniejszy rozrzut danych \\(s\\). Dwa razy węższy przedział wymaga czterokrotnie większej próby.",
    tex = "ME=t^* \\cdot \\frac{s}{\\sqrt{n}}"),
  lc_term("sample_size", "Planowanie wielkości próby", at = "ch5-planowanie", symbol = "n",
    def = "Rozwiązujemy wzór na margines błędu względem \\(n\\) i zaokrąglamy w górę. \\(s\\) zakładamy z pilotażu lub wcześniejszych badań; dla proporcji, bez wiedzy o \\(p\\), bierzemy \\(p = 0.5\\).",
    tex = "n=\\left(\\frac{z^* \\cdot s}{ME_{\\text{max}}}\\right)^2")
)

przedzialy_drawer <- lc_drawer(przedzialy_terms)
