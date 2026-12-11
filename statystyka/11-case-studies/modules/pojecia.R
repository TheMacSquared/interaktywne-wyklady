# Szuflada pojęć wykładu 11 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`.
# W statystyce nie ma numerowanych definicji ani wzorów, więc kotwicą jest id
# sekcji z lc_h2() (atrybut data-lc-section), w której pojęcie pada albo wraca.
# Wykład nie wprowadza nowych metod: karty przypominają narzędzia z wykładów
# 01–07, po które sięgają studia przypadku. Definicje są skrótem przypominajki,
# zgodnym z .GLOSSARY (statystyka/R/glossary.R), nie kopią tekstu wykładu.

studia_terms <- list(
  lc_term("karta", "Karta projektu", at = "sec-01",
    def = "Plan badania zapisany przed analizą w ośmiu polach: temat i cel, źródło danych, jednostka obserwacji, kluczowe zmienne, pytania, hipotezy, wstępny plan analizy, ograniczenia. Nie zawiera nazw testów ani wyników."),
  lc_term("unit", "Jednostka obserwacji", at = "sec-01",
    def = "To, czego dotyczy jeden wiersz danych; od niej zależy, czym jest n. W CASchools jest nią okręg, a nie uczeń ani klasa, więc wnioski dotyczą okręgów."),
  lc_term("observational", "Dane obserwacyjne", at = "sec-03",
    def = "Dane zebrane bez ingerencji badacza w przypisanie warunków: okręgi same ustalały, ilu zatrudnić nauczycieli. Pokazują współwystępowanie, nie przyczynę."),
  lc_term("spurious", "Korelacja pozorna", at = "sec-03",
    def = "Związek dwóch zmiennych, który nie wynika z ich wzajemnej zależności, lecz np. ze wspólnej zmiennej zakłócającej."),
  lc_term("confounder", "Zmienna zakłócająca", at = "sec-04",
    def = "Zmienna powiązana zarówno z predyktorem, jak i z wynikiem; może tworzyć albo maskować pozorny związek między nimi. Musi wiązać się z obiema zmiennymi."),
  lc_term("control", "Zmienna kontrolna", at = "sec-05",
    def = "Zmienna dodana do modelu, by oddzielić jej wpływ od związku, który nas interesuje. Wartość współczynnika przy STR zależy od tego, jakie zmienne kontrolujemy."),
  lc_term("multiple", "Regresja wieloraka", at = "sec-05",
    def = "Regresja z więcej niż jednym predyktorem. Każdy współczynnik mówi, o ile zmienia się przewidywany wynik, gdy predyktor rośnie o jednostkę, przy stałych pozostałych zmiennych."),
  lc_term("compare", "Porównanie modeli", at = "sec-05",
    def = "Skorygowany R² ocenia dopasowanie z karą za liczbę predyktorów (wyższy lepszy), AIC łączy dopasowanie i złożoność (niższy lepszy)."),
  lc_term("vif", "Współliniowość i VIF", at = "sec-06", symbol = "\\text{VIF}",
    def = "Silna korelacja między predyktorami utrudnia rozdzielenie ich wpływu i zawyża błędy standardowe. VIF mówi, ile razy rośnie wariancja współczynnika; im dalej od 1, tym mniej stabilne oszacowanie."),
  lc_term("omitted", "Zmienna pominięta", at = "sec-07",
    def = "Istotna zmienna nieuwzględniona w modelu, np. doświadczenie nauczycieli. Jeśli wiąże się z predyktorami, zniekształca ich oszacowania."),
  lc_term("welch", "ANOVA Welcha i test Games-Howella", at = "ch2-zalozenia",
    def = "Para do porównania średnich kilku grup, gdy wariancje są różne (test Levene'a je odrzuca), zwłaszcza przy różnych liczebnościach. Games-Howell to dopasowane do niej porównania par."),
  lc_term("nonsig", "Brak istotnej różnicy", at = "ch2-test",
    def = "Brak podstaw do odrzucenia hipotezy zerowej nie dowodzi, że średnie są równe. Przedział ufności pokazuje, jakie różnice są zgodne z danymi."),
  lc_term("chi2", "Test χ² niezależności i V Cramera", at = "ch3-chi2", symbol = "\\chi^2",
    def = "Test sprawdza, czy dwie zmienne jakościowe są niezależne; stwierdza związek, nie jego przyczynę. V Cramera mierzy siłę związku od 0 do 1."),
  lc_term("or", "Iloraz szans", at = "ch3-model", symbol = "\\text{OR}",
    def = "Ile razy szanse \\(p/(1-p)\\) w danej grupie są większe niż w grupie odniesienia przy tych samych wartościach pozostałych zmiennych. Szanse to nie prawdopodobieństwo.",
    tex = "\\text{OR}=\\frac{p_K/(1-p_K)}{p_M/(1-p_M)}")
)

studia_drawer <- lc_drawer(studia_terms)
