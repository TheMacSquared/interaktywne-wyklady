# Szuflada pojęć wykładu 08 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`:
# "def-8.N" to definicja 8.N, "wzor-8.N" to wzór (8.N). Wzory numerowane trafiają
# do szuflady same; `system_formula_names` daje im tylko krótkie podpisy.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu.

system_terms <- list(
  lc_term("Rs", "Niezawodność systemu", at = "def-8.1", symbol = "R_s(t)",
    def = "Prawdopodobieństwo, że system realizuje zdefiniowaną funkcję nieprzerwanie przez wymagany czas pracy \\(t\\). Wymaga opisu funkcji, horyzontu \\(t\\) i warunków pracy.",
    tex = "R_s(t)=P(T_s>t)"),
  lc_term("horyzont", "Wspólny czas pracy", at = "def-8.1", symbol = "t",
    def = "Do jednego rachunku wchodzą tylko niezawodności elementów liczone dla tego samego \\(t\\). Liczb podanych dla różnych horyzontów nie wolno mnożyć."),
  lc_term("rbd", "Schemat blokowy niezawodności", at = "def-8.2", symbol = "RBD",
    def = "Graf bloków od wejścia do wyjścia. System działa, gdy istnieje droga przechodząca wyłącznie przez działające bloki; schemat zapisuje logikę sukcesu, nie fizyczne połączenia."),
  lc_term("szereg", "Układ szeregowy", at = "def-8.3", symbol = "T_s=\\min_i T_i",
    def = "Działa tylko wtedy, gdy działają wszystkie elementy; awaria dowolnego to awaria systemu. Przy niezależności niezawodności się mnożą, więc długi szereg szybko traci \\(R\\).",
    tex = "R_s=\\prod_{i=1}^{n} R_i"),
  lc_term("rownolegly", "Układ równoległy (redundancja czynna)", at = "def-8.4", symbol = "T_s=\\max_i T_i",
    def = "Działa, dopóki działa co najmniej jedna gałąź; wszystkie gałęzie pracują od początku. Mnożymy zawodności: szereg to iloczyn \\(R\\), układ równoległy to iloczyn \\(1-R\\).",
    tex = "R_p=1-\\prod_{i=1}^{n}(1-R_i)"),
  lc_term("gardlo", "Wąskie gardło", at = "wzor-8.4",
    def = "Element leżący samotnie na każdej drodze sukcesu, jak sterownik \\(C\\) w układzie mieszanym. Redundancja innych bloków go nie dotyczy, więc skupia większość pozostałego ryzyka."),
  lc_term("phi", "Funkcja struktury", at = "def-8.5", symbol = "\\varphi(x)",
    def = "Przypisuje wektorowi stanów elementów \\(x = (x_1, \\ldots, x_n)\\), \\(x_i \\in \\{0, 1\\}\\), stan systemu: 1 działa, 0 nie działa. Zapisuje architekturę bez prawdopodobieństw.",
    tex = "R_s=E\\big[\\varphi(X)\\big]"),
  lc_term("koherentny", "System koherentny", at = "def-8.6",
    def = "Funkcja struktury jest monotoniczna (naprawa elementu nie pogarsza systemu) i każdy element jest istotny. Taki system leży między szeregiem a układem równoległym tych samych elementów."),
  lc_term("ccf", "Awaria ze wspólnej przyczyny", at = "def-8.7", symbol = "q",
    def = "Jedno zdarzenie (wspólne zasilanie, środowisko, błąd ludzki), które naraz wyłącza kilka elementów, zwykle redundantnych. W schemacie to dodatkowy blok szeregowy przed układem równoległym.",
    tex = "R=(1-q)R_{bez\\ wspólnej\\ awarii}"),
  lc_term("beta", "Model beta-factor", at = "wzor-8.11", symbol = "\\beta",
    def = "Udział awarii wspólnych w całkowitej intensywności awarii elementu: \\(\\lambda_W = \\beta\\lambda\\) wyłącza całą grupę, \\(\\lambda_N = (1-\\beta)\\lambda\\) tylko jeden element. Zwykle \\(\\beta\\) od około 0.01 do 0.1."),
  lc_term("nasycenie", "Malejąca korzyść redundancji", at = "wzor-8.13", symbol = "1-r",
    def = "Każda kolejna gałąź mnoży ryzyko przez ten sam czynnik \\(1-r\\), więc bezwzględny zysk maleje geometrycznie. Przy wspólnej przyczynie \\(R\\) nie przekroczy \\(1-q\\)."),
  lc_term("birnbaum", "Istotność Birnbauma", at = "def-8.8", symbol = "I_B(i)",
    def = "O ile rośnie \\(R_s\\), gdy element \\(i\\) zmienia się z pewnie zepsutego w pewnie działający. Równoważnie: prawdopodobieństwo, że element \\(i\\) jest krytyczny.",
    tex = "I_B(i)=R_s(1_i)-R_s(0_i)")
)

system_formula_names <- c(
  "8.1"  = "Niezawodność systemu",
  "8.2"  = "Układ szeregowy",
  "8.3"  = "Układ równoległy",
  "8.4"  = "Sterownik i dwa wentylatory",
  "8.5"  = "Szereg elementów wykładniczych",
  "8.6"  = "Dwie gałęzie wykładnicze równolegle",
  "8.7"  = "Funkcja struktury: szereg i równoległy",
  "8.8"  = "Niezawodność z funkcji struktury",
  "8.9"  = "Oszacowanie systemu koherentnego",
  "8.10" = "Wspólna przyczyna",
  "8.11" = "Model beta-factor",
  "8.12" = "Dwie gałęzie z beta-factor",
  "8.13" = "n jednakowych gałęzi",
  "8.14" = "Liczba gałęzi do celu",
  "8.15" = "Istotność Birnbauma"
)

system_drawer <- lc_drawer(system_terms, system_formula_names)
