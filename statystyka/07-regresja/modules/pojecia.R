# Szuflada pojęć wykładu 07 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`.
# Wykład nie ma numerowanych definicji ani wzorów, więc kotwicami są id sekcji
# z lc_h2() (atrybut data-lc-section), w której pojęcie pada po raz pierwszy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu; tam, gdzie
# pojęcie ma hasło w statystyka/R/glossary.R, trzymają się jego brzmienia.

regr_terms <- list(
  lc_term("model", "Model regresji prostej", at = "ch1-od-korelacji", symbol = "\\beta_0,\\ \\beta_1",
    def = "\\(\\beta_0\\): wyraz wolny, wysokość prostej przy \\(X = 0\\); \\(\\beta_1\\): nachylenie, o ile zmienia się średnie \\(Y\\), gdy \\(X\\) rośnie o jednostkę; \\(\\varepsilon\\): błąd losowy. Z próby liczymy estymatory \\(b_0\\) i \\(b_1\\).",
    tex = "Y=\\beta_0+\\beta_1X+\\varepsilon"),
  lc_term("from_r", "Prosta z korelacji", at = "ch1-korelacja-regresja", symbol = "b_1,\\ b_0",
    def = "Nachylenie to korelacja przeliczona na jednostki \\(X\\) i \\(Y\\); znak \\(b_1\\) jest taki jak znak \\(r\\). Prosta przechodzi przez punkt \\((\\bar{x}, \\bar{y})\\).",
    tex = "b_1=r\\cdot\\frac{s_Y}{s_X},\\qquad b_0=\\bar{y}-b_1\\bar{x}"),
  lc_term("rtm", "Regresja do średniej", at = "ch1-do-sredniej",
    def = "Przy \\(r < 1\\) prosta przewiduje dla obserwacji o skrajnym \\(X\\) wartość \\(Y\\) bliższą średniej. Najlepsi w pierwszym pomiarze wypadają w drugim przeciętnie słabiej, bo części z nich dopisało szczęście."),
  lc_term("ols", "Metoda najmniejszych kwadratów", at = "ch1-ols-krok", symbol = "SS_{res}",
    def = "MNK (OLS): spośród wszystkich prostych wybiera tę o najmniejszej sumie kwadratów pionowych odległości punktów od prostej.",
    tex = "SS_{res}=\\sum_{i=1}^{n}(y_i-\\hat{y}_i)^2\\;\\to\\;\\min"),
  lc_term("resid", "Reszta", at = "ch1-reszty", symbol = "e_i",
    def = "Różnica między wartością zaobserwowaną a przewidywaną przez model. Dodatnia: punkt nad prostą (model zaniżył), ujemna: pod prostą. Reszty prostej MNK sumują się do zera.",
    tex = "e_i=y_i-\\hat{y}_i"),
  lc_term("slope_test", "Test dla nachylenia", at = "ch1-pvalue", symbol = "t",
    def = "H₀: \\(\\beta_1 = 0\\). Statystyka mówi, ile błędów standardowych dzieli \\(b_1\\) od zera; przy prawdziwej H₀ ma rozkład t o \\(n - 2\\) stopniach swobody. Przedział ufności: \\(b_1 \\pm t^* \\cdot SE(b_1)\\).",
    tex = "t=\\frac{b_1}{SE(b_1)},\\qquad df=n-2"),
  lc_term("pred", "Wartość przewidywana", at = "ch1-predykcja", symbol = "\\hat{Y}",
    def = "Wartość \\(Y\\) z równania prostej dla danego \\(X\\). Szacuje średnie \\(Y\\) wśród obiektów o tym \\(X\\), a nie wynik pojedynczego obiektu.",
    tex = "\\hat{Y}=b_0+b_1X"),
  lc_term("r2", "Współczynnik determinacji", at = "ch2-r2", symbol = "R^2",
    def = "Jaką część zmienności \\(Y\\) wokół średniej model usunął; od 0 (nie lepiej niż średnia) do 1. W regresji prostej równy \\(r^2\\).",
    tex = "R^2=1-\\frac{SS_{res}}{SS_{tot}}"),
  lc_term("rmse", "RMSE", at = "ch2-rmse", symbol = "RMSE",
    def = "Pierwiastek ze średniego kwadratu reszt; typowa wielkość pomyłki w jednostkach \\(Y\\). Porównuje się go z odchyleniem standardowym \\(Y\\), czyli RMSE prognozy samą średnią.",
    tex = "RMSE=\\sqrt{\\frac{1}{n}\\sum_{i=1}^{n}(y_i-\\hat{y}_i)^2}"),
  lc_term("extrap", "Ekstrapolacja", at = "ch2-ekstrapolacja",
    def = "Prognoza dla \\(X\\) poza zakresem danych. Model nie wie, czy zależność jest tam nadal liniowa, a reszty, \\(R^2\\) i RMSE niczego tam nie sprawdzają."),
  lc_term("multi", "Regresja wieloraka", at = "ch3-wiele-predyktorow", symbol = "\\beta_j",
    def = "Regresja z wieloma predyktorami. \\(\\beta_j\\) mówi, o ile średnio zmienia się \\(Y\\), gdy \\(X_j\\) rośnie o jednostkę, a pozostałe predyktory mają te same wartości.",
    tex = "Y=\\beta_0+\\beta_1X_1+\\ldots+\\beta_kX_k+\\varepsilon"),
  lc_term("vif", "Współliniowość i VIF", at = "ch3-wspolliniowosc", symbol = "\\text{VIF}_j",
    def = "Współliniowość to silna korelacja między predyktorami. VIF liczy się z \\(R_j^2\\) modelu, w którym \\(X_j\\) przewidują pozostałe predyktory; \\(\\sqrt{\\text{VIF}}\\) mówi, ile razy rośnie błąd standardowy współczynnika.",
    tex = "\\text{VIF}_j=\\frac{1}{1-R_j^2}"),
  lc_term("dummy", "Zmienna wskaźnikowa", at = "ch3b-kategoria",
    def = "Zmienna 0/1 kodująca kategorię predyktora jakościowego; jej współczynnik porównuje tę kategorię z kategorią odniesienia (przy stałych pozostałych zmiennych). Przy \\(k\\) kategoriach potrzeba \\(k - 1\\) takich zmiennych."),
  lc_term("interact", "Interakcja", at = "ch3b-interakcja",
    def = "Związek jednego predyktora z \\(Y\\) zależy od wartości innego predyktora, np. każdy gatunek ma własne nachylenie. W równaniu zapisuje się ją jako iloczyn predyktora i zmiennej wskaźnikowej."),
  lc_term("penalty", "Kara za złożoność", at = "ch4-metryki", symbol = "R^2_{adj}",
    def = "R² nie spada po dodaniu predyktora, nawet gdy to czysty szum (przeuczenie). R² skorygowany, AIC i BIC pobierają opłatę za każdy parametr, BIC wyższą; AIC i BIC porównuje się tylko na tych samych obserwacjach, mniejsze jest lepsze.",
    tex = "R^2_{adj}=1-\\frac{(1-R^2)(n-1)}{n-k-1}"),
  lc_term("logit", "Regresja logistyczna", at = "ch5-krzywa", symbol = "\\text{logit}(p)",
    def = "Model dla zmiennej 0/1: liniowo od predyktora zależą log-szanse, a prawdopodobieństwo sukcesu daje sigmoida, zawsze między 0 a 1. Szanse to \\(p/(1 - p)\\).",
    tex = "\\text{logit}(p)=\\ln\\frac{p}{1-p}=\\beta_0+\\beta_1x"),
  lc_term("or", "Iloraz szans", at = "ch5-iloraz-szans", symbol = "OR",
    def = "Ile razy mnożą się szanse, gdy \\(x\\) rośnie o 1. OR = 1: brak związku, OR > 1: wzrost szans, OR < 1: spadek. Nie jest to zmiana prawdopodobieństwa.",
    tex = "OR=e^{\\beta_1}")
)

regr_drawer <- lc_drawer(regr_terms)
