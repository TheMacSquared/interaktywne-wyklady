# Szuflada pojęć wykładu 10 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`.
# W statystyce nie ma numerowanych definicji ani wzorów, więc kotwicą jest id
# sekcji z lc_h2() (atrybut data-lc-section), w której pojęcie pada albo wraca.
# Definicje są skrótem przypominajki, zgodnym z .GLOSSARY
# (statystyka/R/glossary.R), nie kopią tekstu wykładu.

projekt_terms <- list(
  lc_term("unit", "Jednostka obserwacji", at = "ch1-sec-01",
    def = "To, czego dotyczy jeden wiersz danych; od niej zależy, czym jest n. Tu jest nią kurs, a nie prowadzący ani student."),
  lc_term("independence", "Niezależność obserwacji", at = "ch1-sec-01",
    def = "Założenie, że wartość jednej obserwacji nie niesie informacji o innej. Narusza je to, że cechy prowadzącego powtarzają się we wszystkich jego kursach."),
  lc_term("goal", "Cel badania", at = "ch1-sec-02",
    def = "Jedno zdanie, które mówi, czego chcemy się dowiedzieć i po co. Pojedyncze pytania badawcze porządkuje jako swoje części; nie odpowie na nie pojedynczy test."),
  lc_term("trop", "Trop", at = "ch1-sec-03",
    def = "Robocze przypuszczenie o jednym możliwym składniku oceny z ankiety. Żaden trop nie odpowiada na cel samodzielnie."),
  lc_term("bundle", "Wiązka tropów", at = "ch1-sec-03",
    def = "Zestaw tropów podporządkowanych wspólnemu celowi. Dopiero zestawienie kilku tropów pozwala powiedzieć coś o celu."),
  lc_term("board", "Tablica tropów", at = "ch1-sec-04",
    def = "Jedna tablica wyników: wiersz to trop z pytaniem, narzędziem, miarą efektu i werdyktem. Pytania zapisuje się w niej przed obejrzeniem wyników."),
  lc_term("hypothesis", "Hipoteza badawcza", at = "ch2-sec-01",
    def = "Robocze zdanie twierdzące o związku między konkretnymi zmiennymi, które dane mogą wesprzeć albo osłabić. Dotyczy zjawiska; na parę hipotez statystycznych zamienia się ją przy wyborze testu."),
  lc_term("alternative", "Alternatywne wyjaśnienie", at = "ch2-sec-02",
    def = "Konkurencyjny mechanizm, który dałby ten sam wynik co hipoteza. Jeśli dane nie pozwalają go odróżnić od głównego tropu, zapisujemy to jako ograniczenie."),
  lc_term("confounder", "Zmienna zakłócająca", at = "ch2-sec-02",
    def = "Zmienna powiązana zarówno z badaną cechą, jak i z wynikiem; może tworzyć albo maskować pozorny związek między nimi."),
  lc_term("measurement", "Od pojęcia do zmiennej", at = "ch3-sec-01",
    def = "Pojęcie z hipotezy przybliża wskaźnik, a wskaźnik konkretna zmienna w tabeli. Ograniczenie to część pojęcia, której zmienna nie obejmuje, i to, co mierzy przy okazji."),
  lc_term("multcomp", "Porównania wielokrotne", at = "ch4-sec-01",
    def = "Wiele testów naraz zwiększa ryzyko co najmniej jednego fałszywego alarmu. Dlatego pytania i sposób interpretacji zapisuje się przed obejrzeniem wyników."),
  lc_term("proposal", "Konspekt", at = "ch4-sec-01",
    def = "Plan badania napisany przed analizą, w czterech częściach: cel badania; zmienne, dane i pomiar; tropy i hipotezy; plan interpretacji. Nie zawiera testów ani wyników."),
  lc_term("observational", "Dane obserwacyjne", at = "ch4-sec-02",
    def = "Dane zebrane bez ingerencji badacza w przypisanie warunków; pokazują współwystępowanie, nie przyczynę. Niezależnie od wyników nie pozwolą stwierdzić, że cecha prowadzącego powoduje wyższe oceny."),
  lc_term("verdict", "Werdykt tropu", at = "ch5-sec-01",
    def = "Umowny podział na potrzeby tablicy: „wzmocniony”, gdy p-wartość jest mniejsza niż 0.05, „osłabiony”, gdy nie. Nie jest oceną tropu ani wnioskiem o przyczynie."),
  lc_term("effect", "Wielkość efektu", at = "ch5-sec-01",
    def = "Praktyczna wielkość różnicy lub związku, niezależna od istotności statystycznej. Przy 463 kursach nawet słaby związek daje małą p-wartość."),
  lc_term("control_model", "Model kontrolny", at = "ch7-sec-01",
    def = "Regresja wieloraka, w której pozostałe zmienne pełnią rolę zmiennych kontrolnych. Współczynnik przy beauty mówi, o ile średnio różnią się oceny kursów przy takich samych wartościach pozostałych zmiennych.",
    tex = "\\text{eval}=\\beta_0+\\beta_1\\,\\text{beauty}+\\beta_2\\,\\text{płeć}+\\ldots+\\varepsilon")
)

projekt_drawer <- lc_drawer(projekt_terms)
