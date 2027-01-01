# Szuflada pojęć wykładu 03 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`:
# "def-3.N" to definicja 3.N, "wzor-3.N" to wzór (3.N). Wzory numerowane trafiają
# do szuflady same; `alarm_formula_names` daje im tylko krótkie podpisy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu.

alarm_terms <- list(
  lc_term("table", "Tablica wyników detektora", at = "def-3.1", symbol = "TP,\\ FN,\\ FP,\\ TN",
    def = "Tablica 2×2: wiersze to stan (\\(A\\) albo \\(A^{c}\\)), kolumny to wynik detektora (alarm albo cisza). TP i TN to trafienia, FN to przeoczone awarie, FP to fałszywe alarmy."),
  lc_term("sens", "Czułość", at = "def-3.2", symbol = "P(\\text{alarm}\\mid A)",
    def = "Szansa alarmu, gdy awaria naprawdę jest. Czytana wierszem \\(A\\) tablicy; opisuje detektor, nie halę.",
    tex = "\\text{czułość}=\\frac{TP}{TP+FN}"),
  lc_term("spec", "Swoistość", at = "def-3.2", symbol = "P(\\text{cisza}\\mid A^{c})",
    def = "Szansa ciszy, gdy awarii nie ma. Czytana wierszem \\(A^{c}\\) tablicy; opisuje detektor, nie halę.",
    tex = "\\text{swoistość}=\\frac{TN}{TN+FP}"),
  lc_term("fpr", "Odsetek fałszywych alarmów", at = "wzor-3.2", symbol = "\\text{FPR}",
    def = "Szansa alarmu bez awarii, czyli dopełnienie swoistości. Przy rzadkich awariach to on decyduje o wiarygodności alarmu.",
    tex = "\\text{FPR}=P(\\text{alarm}\\mid A^{c})=1-\\text{swoistość}"),
  lc_term("base", "Częstość bazowa", at = "def-3.3", symbol = "P(A)",
    def = "Jak często zdarzenie występuje w danej populacji, zanim poznamy wynik detektora (prawdopodobieństwo a priori). Opisuje miejsce, nie detektor."),
  lc_term("ppv", "Wartość predykcyjna dodatnia", at = "def-3.4", symbol = "\\text{PPV}",
    def = "Wiarygodność alarmu: udział prawdziwych alarmów wśród wszystkich alarmów. Czytana kolumną „alarm”; zależy od częstości bazowej.",
    tex = "\\text{PPV}=P(A\\mid \\text{alarm})=\\frac{TP}{TP+FP}"),
  lc_term("npv", "Wartość predykcyjna ujemna", at = "def-3.4", symbol = "\\text{NPV}",
    def = "Szansa, że awarii nie ma, gdy detektor milczy. Czytana kolumną „cisza”; też zależy od częstości bazowej.",
    tex = "\\text{NPV}=P(A^{c}\\mid \\text{cisza})=\\frac{TN}{TN+FN}"),
  lc_term("bayes", "Wzór Bayesa", at = "wzor-3.4",
    def = "Droga przez awarię podzielona przez sumę wszystkich dróg kończących się alarmem. Mianownik to prawdopodobieństwo całkowite (3.3)."),
  lc_term("trap", "Pułapka częstości bazowej", at = "def-3.5",
    def = "Ocena wyniku detektora bez uwzględnienia, jak częste jest zdarzenie; najczęściej mylenie czułości \\(P(\\text{alarm}\\mid A)\\) z wiarygodnością alarmu \\(P(A\\mid \\text{alarm})\\)."),
  lc_term("odds", "Szanse", at = "def-3.6", symbol = "\\frac{P(A)}{P(A^{c})}",
    def = "Iloraz prawdopodobieństwa zdarzenia i jego braku: częstość 0.01 to szanse 1 : 99. Szanse a priori przed obserwacją, a posteriori po niej."),
  lc_term("lr", "Iloraz wiarygodności", at = "def-3.6", symbol = "\\mathrm{LR}_{+}",
    def = "Ile razy częściej alarm pojawia się przy awarii niż bez niej. Szanse po alarmie = szanse przed alarmem · LR₊.",
    tex = "\\mathrm{LR}_{+}=\\frac{\\text{czułość}}{\\text{FPR}}"),
  lc_term("condindep", "Warunkowa niezależność detektorów", at = "def-3.7",
    def = "Przy ustalonym stanie hali drugi detektor nie wie, co pokazał pierwszy. Wtedy ilorazy wiarygodności się mnożą, a posterior po pierwszej informacji jest a priori dla drugiej."),
  lc_term("threshold", "Próg reakcji", at = "def-3.8", symbol = "p^{*}",
    def = "Posterior, przy którym oczekiwane koszty reakcji i jej braku są równe. Zależy od kosztów, a nie od detektora: reaguj, gdy \\(P(A\\mid \\text{alarm})>p^{*}\\).",
    tex = "p^{*}=\\frac{c}{L}")
)

alarm_formula_names <- c(
  "3.1" = "Czułość i swoistość",
  "3.2" = "Odsetek fałszywych alarmów",
  "3.3" = "Prawdopodobieństwo alarmu",
  "3.4" = "Wzór Bayesa dla alarmu",
  "3.5" = "Wartość predykcyjna ujemna",
  "3.6" = "Wzór Bayesa dla k stanów",
  "3.7" = "Bayes w szansach",
  "3.8" = "Dwa warunkowo niezależne alarmy",
  "3.9" = "Próg reakcji"
)

alarm_drawer <- lc_drawer(alarm_terms, alarm_formula_names)
