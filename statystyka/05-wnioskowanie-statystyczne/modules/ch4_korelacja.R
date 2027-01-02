# ============================================================================
# CHAPTER 6: Dwie zmienne ilościowe (korelacja Pearsona)
# ============================================================================

# Wzór na r ze znacznikami (ten sam w rozdziałach 06 i 10).
ch4_r_formula <- function() {
  lc_formula_steps(
    "⟦1|r⟧ = \\frac{⟦2|\\sum⟧ (⟦3|x_i⟧ - \\bar{x})(⟦4|y_i⟧ - \\bar{y})}{\\sqrt{\\sum(x_i-\\bar{x})^2 \\cdot \\sum(y_i-\\bar{y})^2}}",
    notes  = list("korelacja z próby", "suma", "i-ta obserwacja x", "i-ta obserwacja y"),
    colors = c("accent", "bursztyn", "niebo", "wrzos")
  )
}

.ch4_cas <- read.csv(file.path(app_dir, "dane", "caschools.csv"),
                     stringsAsFactors = FALSE)

# ============================================================================
# SERVER
# ============================================================================

# Test korelacji Pearsona do rozwiązań ćwiczeń (dawniej pomocnik wewnątrz serwera).
.cas_cor <- function(x, y) {
  ok <- complete.cases(x, y); x <- x[ok]; y <- y[ok]
  n <- length(x); r <- cor(x, y)
  t_val <- r * sqrt((n - 2) / (1 - r^2)); df <- n - 2
  p_val <- 2 * pt(-abs(t_val), df)
  list(r = r, t = t_val, df = df, p = p_val, n = n, r2 = r^2)
}

# Treść stała (dawniej output$cas_ch4_sol3 na serwerze): składana przy budowaniu strony.
cas_ch4_sol3_ui <- function() {
  r <- .cas_cor(.ch4_cas$read, .ch4_cas$math)
  tagList(
    tags$ul(
      tags$li(sprintf("r = %.3f, t(%d) = %.3f, p %s %s",
        r$r, r$df, r$t,
        if (r$p < 0.001) "<" else "=",
        if (r$p < 0.001) "0.001" else format(round(r$p, 4), nsmall = 4))),
      tags$li(sprintf("R² = %.3f → czytanie wyjaśnia %.1f%% wariancji wyników z matematyki",
                      r$r2, 100 * r$r2))
    ),
    lc_verdict(tags$strong("Odrzucamy H₀"), type = "danger"),
    p(tags$b("Interpretacja:"), " ",
      sprintf("r = %.3f — korelacja silnie dodatnia.
        Okręgi z lepszymi wynikami z czytania osiągają też wyższe wyniki z matematyki
        (%.1f%% wspólnej wariancji). Obie zmienne mierzą ogólny poziom edukacji.",
        r$r, 100 * r$r2))
  )
}

# Treść stała (dawniej output$cas_ch4_sol4 na serwerze): składana przy budowaniu strony.
cas_ch4_sol4_ui <- function() {
  r <- .cas_cor(.ch4_cas$income, .ch4_cas$read)
  tagList(
    tags$ul(
      tags$li(sprintf("r = %.3f, t(%d) = %.3f, p %s %s",
        r$r, r$df, r$t,
        if (r$p < 0.001) "<" else "=",
        if (r$p < 0.001) "0.001" else format(round(r$p, 4), nsmall = 4))),
      tags$li(sprintf("R² = %.3f — dochód wyjaśnia %.1f%% wariancji wyników",
                      r$r2, 100 * r$r2))
    ),
    lc_verdict(tags$strong("Odrzucamy H₀"), type = "danger"),
    p(tags$b("Korelacja ≠ przyczynowość:"),
      " Korelacja jest istotna i dodatnia — bogatsze okręgi mają wyższe wyniki.
      Jednak nie możemy stwierdzić, że dochód ", tags$em("powoduje"),
      " lepsze wyniki. Trzecia zmienna (jakość nauczycieli, kapitał kulturowy rodziny)
      może tłumaczyć obie. Potrzeba badania eksperymentalnego lub quasi-eksperymentalnego.")
  )
}

# Treść stała (dawniej output$cas_ch4_sol5 na serwerze): składana przy budowaniu strony.
cas_ch4_sol5_ui <- function() {
  r <- .cas_cor(.ch4_cas$student_teacher_ratio, .ch4_cas$read)
  tagList(
    tags$ul(
      tags$li(sprintf("r = %.3f, t(%d) = %.3f, p %s %s",
        r$r, r$df, r$t,
        if (r$p < 0.001) "<" else "=",
        if (r$p < 0.001) "0.001" else format(round(r$p, 4), nsmall = 4))),
      tags$li(sprintf("R² = %.3f — STR wyjaśnia %.1f%% wariancji wyników",
                      r$r2, 100 * r$r2))
    ),
    lc_verdict(tags$strong("Odrzucamy H₀"), type = "danger"),
    p(tags$b("Interpretacja:"), " ",
      sprintf("r = %.3f — korelacja ujemna: wyższy STR (więcej uczniów na nauczyciela)
        wiąże się z niższymi wynikami z czytania. STR wyjaśnia tylko %.1f%%
        wariancji. STR często odzwierciedla zamożność okręgu, więc dochód może
        być zmienną zakłócającą tej zależności.",
        r$r, 100 * r$r2))
  )
}

# Scenariusze testu korelacji („Test korelacji — krok po kroku”, „Test korelacji jednostronny”): parametry losowania i teksty hipotez.
ch4_scenario_params <- list(
  sleep_grade = list(
    r_true = 0.45, xlab = "Godziny snu", ylab = "Ocena z egzaminu",
    x_mean = 7,   x_sd = 1.5,
    y_mean = 70,  y_sd = 12,
    title = "Sen a ocena",
    question = "Czy istnieje związek między ilością snu a oceną z egzaminu?",
    h0_text = "\\(H_0: \\rho = 0\\) (brak związku liniowego)",
    h1_text = "\\(H_a: \\rho \\neq 0\\) (jest związek)",
    question_1s = "Czy więcej snu wiąże się z wyższą oceną?",
    h0_text_1s = "\\(H_0: \\rho \\leq 0\\)",
    h1_text_1s = "\\(H_a: \\rho > 0\\)",
    alt_1s = "greater"),
  nitrate_dist = list(
    r_true = 0.55, xlab = "Odległość od źródła (km)", ylab = "Stężenie azotanów (mg/l)",
    x_mean = 15,  x_sd = 8,
    y_mean = 30,  y_sd = 12,
    title = "Azotany wzdłuż rzeki",
    question = "Czy stężenie azotanów jest powiązane z odległością od źródła?",
    h0_text = "\\(H_0: \\rho = 0\\) (brak związku)",
    h1_text = "\\(H_a: \\rho \\neq 0\\) (jest związek)",
    question_1s = "Czy stężenie azotanów rośnie z odległością od źródła?",
    h0_text_1s = "\\(H_0: \\rho \\leq 0\\)",
    h1_text_1s = "\\(H_a: \\rho > 0\\)",
    alt_1s = "greater"),
  irrigation_yield = list(
    r_true = 0.60, xlab = "Nawadnianie (mm/tydzień)", ylab = "Plon (t/ha)",
    x_mean = 25,  x_sd = 10,
    y_mean = 6,   y_sd = 1.5,
    title = "Nawadnianie a plon",
    question = "Czy ilość nawadniania jest powiązana z plonem?",
    h0_text = "\\(H_0: \\rho = 0\\) (brak związku)",
    h1_text = "\\(H_a: \\rho \\neq 0\\) (jest związek)",
    question_1s = "Czy większe nawadnianie daje wyższe plony?",
    h0_text_1s = "\\(H_0: \\rho \\leq 0\\)",
    h1_text_1s = "\\(H_a: \\rho > 0\\)",
    alt_1s = "greater"),
  preserv_shelf = list(
    r_true = 0.50, xlab = "Stężenie konserwantu (mg/kg)", ylab = "Trwałość (dni)",
    x_mean = 200, x_sd = 60,
    y_mean = 30,  y_sd = 8,
    title = "Konserwant a trwałość",
    question = "Czy stężenie konserwantu wpływa na trwałość produktu?",
    h0_text = "\\(H_0: \\rho = 0\\) (brak związku)",
    h1_text = "\\(H_a: \\rho \\neq 0\\) (jest związek)",
    question_1s = "Czy większe stężenie konserwantu wydłuża trwałość?",
    h0_text_1s = "\\(H_0: \\rho \\leq 0\\)",
    h1_text_1s = "\\(H_a: \\rho > 0\\)",
    alt_1s = "greater"),
  training_accidents = list(
    r_true = -0.55,
    xlab = "Godziny szkolenia BHP / rok",
    ylab = "Liczba wypadków / 100 prac. / rok",
    x_mean = 20,  x_sd = 7,
    y_mean = 8,   y_sd = 3,
    title = "Szkolenie BHP a wypadki",
    question = "Czy liczba godzin szkolenia BHP wiąże się z liczbą wypadków?",
    h0_text = "\\(H_0: \\rho = 0\\) (brak związku)",
    h1_text = "\\(H_a: \\rho \\neq 0\\) (jest związek)",
    question_1s = "Czy więcej godzin szkolenia BHP wiąże się z mniejszą liczbą wypadków?",
    h0_text_1s = "\\(H_0: \\rho \\geq 0\\)",
    h1_text_1s = "\\(H_a: \\rho < 0\\)",
    alt_1s = "less"),
  # Scenariusz kierunkowy (IDSiK): NDVI to wskaźnik zieleni od 0 do 1 liczony ze zdjęcia
  # satelitarnego; x_digits = 2, bo zaokrąglenie do 0.1 zlałoby wartości w kilka kolumn.
  ndvi_yield = list(
    r_true = 0.60, xlab = "Zieleń pola z satelity (NDVI, od 0 do 1)", ylab = "Plon pszenicy (t/ha)",
    x_mean = 0.65, x_sd = 0.08, x_digits = 2,
    y_mean = 6,    y_sd = 1.2,
    title = "Zieleń pola a plon",
    question = "Czy zieleń pola widziana z satelity (wskaźnik NDVI) jest powiązana z plonem?",
    h0_text = "\\(H_0: \\rho = 0\\) (brak związku)",
    h1_text = "\\(H_a: \\rho \\neq 0\\) (jest związek)",
    question_1s = "Czy bardziej zielone pola dają wyższy plon?",
    h0_text_1s = "\\(H_0: \\rho \\leq 0\\)",
    h1_text_1s = "\\(H_a: \\rho > 0\\)",
    alt_1s = "greater")
)

# Dane dla rycin s05_r1 i s05_r1b (modules/figures.js).
# x_digits: liczba miejsc po przecinku wartości x (domyślnie 1).
ch4_r1_config <- list(scenarios = lapply(ch4_scenario_params, function(par) {
  c(par[c("r_true", "xlab", "ylab", "x_mean", "x_sd", "y_mean", "y_sd", "alt_1s")],
    list(x_digits = if (is.null(par$x_digits)) 1 else par$x_digits))
}))

ch4_ui <- list(
  id = "ch-korelacja", num = "06", title = "Test korelacji Pearsona",
  content = tagList(

    # --- Chapter hero ---
    lc_chapter_hero(
      kicker = "Rozdział 06 · Testowanie hipotez",
      num    = "06",
      title  = "Test korelacji Pearsona",
      lead   = "Więcej snu, lepsza ocena; cieplejszy dzień, więcej sprzedanych lodów.
                Współczynnik korelacji z wykładu 02 streszcza taki związek
                w próbie jedną liczbą. Test mówi, czy da się go odróżnić
                od przypadku."
    ),

    lc_p("Dotąd każdy test dotyczył jednej zmiennej: w rozdziale 4 średniej,
      w rozdziale 5 proporcji. Hipoteza zerowa wskazywała konkretną wartość
      parametru, a test sprawdzał, czy próba do niej pasuje. Od tego rozdziału
      pytamy o związek dwóch zmiennych mierzonych na tych samych obiektach:
      czy studenci, którzy śpią dłużej, mają lepsze oceny, czy plon rośnie
      z ilością nawadniania. Zaczynamy od sytuacji, w której obie zmienne
      są ilościowe. Jak taki związek opisać, wiemy z wykładu 02; tutaj pytamy,
      co opis z próby mówi o populacji."),

    # ========================================================================
    # Przypomnienie: współczynnik korelacji (wykład 02)
    # ========================================================================
    lc_h2("ch4-pearson", "Współczynnik korelacji Pearsona"),

    lc_p("Związek dwóch ", gloss("zmienna ilościowa", "zmiennych ilościowych"),
      " opisuje współczynnik ", gloss("korelacja Pearsona", "korelacji Pearsona"),
      " \\(r\\), który poznaliśmy w wykładzie 02:"),

    ch4_r_formula(),

    lc_p("Znak \\(r\\) mówi o kierunku związku liniowego, a \\(|r|\\) o tym,
      jak ciasno punkty na wykresie rozrzutu trzymają się prostej. Wartości
      leżą między -1 a +1, a 0 oznacza brak związku liniowego. Wszystkie
      wartości \\(r\\) w wykładzie 02 opisywały próbę. Następne pytanie jest
      takie samo jak w poprzednich rozdziałach: co wynik z próby mówi
      o populacji."),

    # ========================================================================
    # Od współczynnika do testu
    # ========================================================================
    lc_h2("ch4-test", "Od współczynnika do testu"),

    lc_p("Współczynnik \\(r\\) z próby jest ", gloss("estymator", "estymatorem"), " korelacji w populacji,
      oznaczanej grecką literą \\(\\rho\\) (ro). Jak każda statystyka z próby,
      \\(r\\) zmienia się od próby do próby. Nawet gdy w populacji związku nie ma
      (\\(\\rho = 0\\)), \\(r\\) z próby prawie nigdy nie wychodzi dokładnie zero.
      Przy 40 parach obserwacji wartości od -0.31 do 0.31 pojawiają się wtedy
      w 95% prób. Test korelacji rozstrzyga, czy obserwowane \\(r\\) leży na tyle
      daleko od zera, że trudno je wytłumaczyć samym losowaniem próby."),

    lc_p(gloss("hipoteza zerowa", "Hipoteza zerowa"), " mówi, że w populacji nie
      ma związku liniowego. ", gloss("hipoteza alternatywna", "Hipoteza alternatywna"),
      " zależy od pytania, tak samo jak w teście t i w teście proporcji:"),

    lc_formula_box(withMathJax(
      "$$\\begin{aligned}
        &\\text{dwustronna:}   &&H_0: \\rho = 0    &&H_a: \\rho \\neq 0 \\\\
        &\\text{prawostronna:} &&H_0: \\rho \\leq 0 &&H_a: \\rho > 0 \\\\
        &\\text{lewostronna:}  &&H_0: \\rho \\geq 0 &&H_a: \\rho < 0
      \\end{aligned}$$"
    )),

    lc_p("Wariant dwustronny pyta o jakikolwiek związek, jednostronne o związek
      w określonym kierunku: dodatni, gdy obie zmienne rosną razem, albo ujemny,
      gdy jedna rośnie, a druga maleje. We wszystkich trzech ",
      gloss("statystyka testowa", "statystyka testowa"), " jest ta sama:
      \\(r\\) przeliczone na skalę rozkładu t."),

    # Statystyka t testu korelacji ze znacznikami
    lc_formula_steps(
      "⟦1|t⟧ = \\frac{⟦2|r⟧\\sqrt{⟦3|n⟧-2}}{\\sqrt{1-r^2}}, \\qquad ⟦4|df⟧ = n - 2",
      notes  = list("statystyka t", "korelacja z próby", "liczba par", "stopnie swobody"),
      colors = c("indygo", "accent", "szalwia", "szalwia")
    ),

    lc_p("Gdy H₀: \\(\\rho = 0\\) jest prawdziwa, statystyka \\(t\\) ma ",
      gloss("rozkład t-Studenta"), " o \\(n - 2\\) ",
      gloss("stopnie swobody", "stopniach swobody"), ". Wzór łączy dwa składniki.
      Im większe \\(|r|\\), tym większe \\(|t|\\). Przy tym samym \\(r\\) statystyka
      rośnie razem z pierwiastkiem z liczebności próby. Ta sama korelacja 0.3
      przy 15 parach obserwacji jest zgodna z przypadkiem, a przy 100 parach
      już nie."),

    lc_p("Dalej postępujemy jak w każdym teście. ", gloss("p-wartość", "P-wartość"),
      " to prawdopodobieństwo, że przy prawdziwej H₀ statystyka \\(t\\) wypadnie
      co najmniej tak daleko od zera jak obserwowana. Jeśli jest mniejsza od ",
      gloss("poziom istotności", "poziomu istotności"), " α = 0.05, ustalonego
      przed zebraniem danych, odrzucamy H₀. Oprócz \\(r\\), \\(t\\)
      i p-wartości warto podać ", gloss("przedział ufności"),
      " dla \\(\\rho\\). Jak w wykładzie 04, przedział mówi więcej
      niż sama decyzja, bo pokazuje, jak silny może być związek w populacji.
      Przedział, który nie obejmuje zera, w praktyce idzie w parze z odrzuceniem
      H₀ w teście dwustronnym. Oba wyniki liczy się jednak innymi przybliżeniami,
      więc w przypadkach granicznych mogą się rozminąć."),

    lc_p("Test zakłada, że pary obserwacji są od siebie niezależne, związek jest
      liniowy, a obie zmienne mają rozkład zbliżony do normalnego, bez silnych
      wartości odstających. Sprawdzaniem założeń zajmuje się wykład 06. Pojawi
      się tam też ", gloss("korelacja Spearmana"), ", stosowana, gdy te warunki
      nie są spełnione. Co się dzieje przy związku nieliniowym albo przy
      wartości odstającej, widzieliśmy w pułapkach korelacji w wykładzie 02.
      Test ich nie wykrywa: 50 punktów bez żadnego związku z jedną dopisaną
      wartością odstającą daje typowo \\(r \\approx 0.52\\) i p-wartość około
      0.0001, więc test wskazuje związek, którego w populacji nie ma. Przed
      testem trzeba obejrzeć wykres rozrzutu."),

    # ========================================================================
    # Ćwiczenie: sformułuj hipotezy
    # ========================================================================
    lc_h2("ch4-cwiczenie", "Ćwiczenie: sformułuj hipotezy"),

    lc_p("Zanim przeprowadzimy test na danych, przećwicz pierwszy krok:
      zamianę pytania na parę hipotez. Najważniejsze jest to, czy pytanie
      wskazuje kierunek związku. Dla każdej sytuacji zapisz H₀ i Hₐ, a potem
      porównaj swoją odpowiedź z rozwiązaniem."),

    hypothesis_practice("ch4", list(
      list(
        question = "Producent lodów podejrzewa, że sprzedaż rośnie wraz
                    ze średnią temperaturą dnia. Zbiera dane z 60 dni.",
        h0 = "\\(H_0: \\rho \\leq 0\\) (brak dodatniego związku)",
        ha = "\\(H_a: \\rho > 0\\) (wyższa temperatura → wyższa sprzedaż)",
        note = "Jednostronny — pytanie jest kierunkowe („rośnie wraz z”)."
      ),
      list(
        question = "Czy istnieje jakikolwiek związek między liczbą godzin snu
                    a oceną z egzaminu?",
        h0 = "\\(H_0: \\rho = 0\\) (brak związku liniowego)",
        ha = "\\(H_a: \\rho \\neq 0\\) (jest związek)",
        note = "Dwustronny — pytamy neutralnie, bez zakładania kierunku."
      ),
      list(
        question = "Inżynier bada, czy większe stężenie dodatku X skraca
                    trwałość produktu na półce.",
        h0 = "\\(H_0: \\rho \\geq 0\\)",
        ha = "\\(H_a: \\rho < 0\\) (więcej dodatku → krótsza trwałość)",
        note = "Jednostronny (lewostronny) — hipoteza kierunkowa ujemna."
      )
    )),

    lc_p("W każdej z tych sytuacji kierunek hipotezy alternatywnej wynika ze słów
      pytania, a nie z danych. Ustala się go, zanim ktokolwiek zobaczy wykres
      rozrzutu."),

    # ========================================================================
    # WIDGET 1: Test korelacji dwustronny (krokowy)
    # ========================================================================
    lc_h2("ch4-krok", "Test korelacji — krok po kroku"),

    lc_p("Panel przeprowadza ", gloss("test dwustronny"), " na danych symulowanych. Każdy
      scenariusz losuje pary obserwacji z populacji o zadanej korelacji: od 0.45
      (sen a ocena) do 0.6 (nawadnianie a plon), a w scenariuszu szkoleń BHP
      -0.55. Kolejne kroki prowadzą od wykresu rozrzutu przez \\(r\\)
      i statystykę \\(t\\) do decyzji."),

    figure_panel(
      label = "Ćwiczenie",
      title = "Test korelacji — krok po kroku",
      # Losowanie, wykresy kroków i opisy liczy przeglądarka (modules/figures.js, rycina s05_r1).
      lc_sf_figure("s05_r1", bare = TRUE, config = ch4_r1_config, body = tagList(
        s05_hypothesis_panel(ch4_scenario_params, "ch4_scenario"),
        lc_step_widget("ch4_test",
          steps = c("Dane (wykres rozrzutu)", "Korelacja z próby",
                    "Statystyka testowa", "p-wartość i decyzja"),
          toolbar = lc_toolbar(
            lc_sf_ctl(selectInput("ch4_scenario", "Scenariusz", selectize = FALSE,
              choices = c(
                "Sen a ocena z egzaminu" = "sleep_grade",
                "Azotany a odległość od źródła" = "nitrate_dist",
                "Nawadnianie a plon" = "irrigation_yield",
                "Stężenie konserwantu a trwałość" = "preserv_shelf",
                "Szkolenie BHP a wypadki (IB)" = "training_accidents",
                "Zieleń pola z satelity a plon (IDSiK)" = "ndvi_yield"
              ),
              selected = "sleep_grade"
            )),
            lc_sf_slider("ch4_n", "Wielkość próby (n)", 15, 100, 40, 5),
            lc_sf_action("new", "ch4_new_sample", "Losuj próbę", icon = "shuffle", variant = "solid")
          ),
          body = lc_sf_chart(0, "2.5/1", "380px")
        )
      ))
    ),

    lc_p("W scenariuszu domyślnym (\\(\\rho = 0.45\\), \\(n = 40\\)) wartość
      krytyczna statystyki \\(t\\) wynosi 2.02, co odpowiada \\(|r|\\) około 0.31.
      Próba, w której \\(r\\) wyszłoby dokładnie 0.45, dałaby \\(t = 3.11\\)
      i p-wartość 0.004, a więc odrzucenie H₀. Wylosowane \\(r\\) rozrzuca się
      jednak wokół 0.45: w 90% prób leży między 0.24 a 0.63. Test odrzuca H₀
      w około 87% prób. W pozostałych związek w populacji istnieje, ale próba
      nie wystarcza, żeby go wykazać. To ",
      gloss("błąd drugiego rodzaju"), " z rozdziału 3. Przy \\(n = 15\\) test
      odrzuca H₀ tylko w około 42% prób, przy \\(n = 100\\) praktycznie zawsze."),

    lc_p("Wynik nieistotny zapisujemy więc jako brak podstaw do odrzucenia H₀,
      a nie jako dowód, że korelacji nie ma. Przy \\(n = 15\\) i \\(\\rho = 0.45\\)
      taki wynik pojawia się częściej niż w co drugiej próbie. Odrzucenie H₀
      też mówi niewiele o samej korelacji: tylko tyle, że tak dużego \\(|r|\\)
      trudno się spodziewać, gdy w populacji \\(\\rho = 0\\). Ile wynosi
      \\(\\rho\\), lepiej pokazuje przedział ufności."),

    # ========================================================================
    # WIDGET 2: Test jednostronny (te same dane)
    # ========================================================================
    lc_h2("ch4-jednostronny", "A jeśli znamy kierunek?"),

    lc_p(gloss("pytanie badawcze", "Pytanie badawcze"), " często wskazuje kierunek: nie „czy sen ma związek
      z oceną?”, tylko „czy więcej snu wiąże się z wyższą oceną?”. Wtedy
      stosujemy ", gloss("test jednostronny"), ". Hipoteza alternatywna obejmuje
      tylko jeden kierunek, a ", gloss("obszar odrzucenia"), " leży w całości w jednym ogonie
      rozkładu t. Panel poniżej używa tej samej próby co test dwustronny powyżej,
      zmienia się tylko para hipotez."),

    figure_panel(
      label = "Ćwiczenie",
      title = "Test korelacji jednostronny",
      lc_sf_figure("s05_r1b", bare = TRUE, config = ch4_r1_config, body = tagList(
        s05_hypothesis_panel(ch4_scenario_params, "ch4_scenario", one_sided = TRUE),
        lc_step_widget("ch4b_test",
          steps = c("Dane", "Korelacja z próby", "Statystyka testowa",
                    "p-wartość i decyzja"),
          toolbar = lc_toolbar(
            lc_caption("Dane: te same co w teście dwustronnym powyżej.")
          ),
          body = lc_sf_chart(0, "2.5/1", "380px")
        )
      ))
    ),

    lc_p("Wartości \\(r\\) i \\(t\\) są w obu panelach identyczne, bo zależą tylko
      od danych. Zmienia się p-wartość. Gdy \\(r\\) ma znak zgodny z Hₐ,
      jednostronna p-wartość jest połową dwustronnej: dla \\(r = 0.45\\)
      i \\(n = 40\\) wynosi 0.002 zamiast 0.004. ", gloss("wartość krytyczna", "Wartość krytyczna"), " spada z 2.02
      do 1.69, więc do odrzucenia H₀ wystarcza \\(|r|\\) około 0.26 zamiast 0.31."),

    lc_p("Ceną jest ślepota na drugi kierunek. Jeśli próba pokaże korelację
      przeciwnego znaku, nawet silną, jednostronna p-wartość przekroczy 0.5
      i H₀ nie odrzucimy. Dlatego kierunek wybiera się przed zebraniem danych,
      na podstawie pytania badawczego. Wybranie go po obejrzeniu wykresu
      dzieliłoby p-wartość na pół bez żadnego uzasadnienia."),

    los_stat_guide("test-korelacji"),

    lc_h2("ch4-cas", "Ćwiczenia", "CASchools — korelacja Pearsona"),

    lc_p("Na koniec trzy zadania na prawdziwych danych o szkołach w Kalifornii.
      W każdym zadaniu przed odsłonięciem rozwiązania przewidź znak i siłę
      korelacji, a potem przeprowadź test."),

    lc_note("Dane",
      p("420 okręgów szkolnych Kalifornii (1998–1999). Plik: ",
        tags$code("dane/caschools.csv"), "."),
      p("Zmienne w zadaniach: ", tags$code("read"), " i ", tags$code("math"),
        " (wyniki testów), ", tags$code("income"),
        " (dochód okręgu, tys. USD), ", tags$code("student_teacher_ratio"),
        " (liczba uczniów na nauczyciela)."),
      los_stat_exercise_hint(
        los_stat_str_hint(),
        "Kroki testu pokazuje poradnik ",
        los_stat_link("test-korelacji"), ".")
    ),

    figure_panel(label = "Ćwiczenie",
      h4("Jak silnie czytanie i matematyka idą w parze?"),
      p("Oblicz korelację Pearsona między ", tags$code("read"), " i ", tags$code("math"),
        ". Przed odsłonięciem rozwiązania: jakiej korelacji się spodziewać, dodatniej czy ujemnej?
        Silnej czy słabej? Zanotuj przewidywanie i sprawdź wynik."),
      lc_more("Rozwiązanie", cas_ch4_sol3_ui())
    ),

    figure_panel(label = "Ćwiczenie",
      h4("Czy zamożniejsze okręgi uczą się lepiej?"),
      p("Oblicz korelację Pearsona między ", tags$code("income"), " a ", tags$code("read"),
        ". Jaki znak ma r? Czy korelacja jest istotna? Czy można wyciągnąć wniosek
        przyczynowy — że wyższy dochód ", tags$em("powoduje"), " lepsze wyniki?"),
      lc_more("Rozwiązanie", cas_ch4_sol4_ui())
    ),

    figure_panel(label = "Ćwiczenie", ref = "przeladowane-klasy",
      h4("Czy przeładowane klasy szkodzą wynikom?"),
      p("Oblicz korelację Pearsona między ", tags$code("student_teacher_ratio"),
        " (STR) a ", tags$code("read"),
        ". Dlaczego korelacja jest ujemna? Czy jest istotna statystycznie?
        Czy silna praktycznie? Pomyśl, co może być zmienną zakłócającą."),
      lc_more("Rozwiązanie", cas_ch4_sol5_ui())
    ),

    lc_p("Trzy korelacje z tych samych danych pokazują trzy różne sytuacje. Przy
      420 okręgach nawet słaba korelacja daje bardzo małą p-wartość, dlatego
      obok p-wartości zawsze podaje się samo \\(r\\), najlepiej z przedziałem
      ufności. Jak opisywać siłę efektu, pokazuje rozdział 10."),

    lc_p("Korelacja wymaga dwóch zmiennych ilościowych. Gdy obie zmienne są
      jakościowe, na przykład płeć i wybrany kierunek studiów, nie ma czego
      wstawić do wzoru na \\(r\\). Związek opisuje wtedy ", gloss("tabela kontyngencji"), ",
      a sprawdza go test χ² z następnego rozdziału."),

    lc_chapter_next(
      num       = "07",
      title     = "Test χ² niezależności",
      lead      = "związek między dwiema zmiennymi jakościowymi.",
      target_id = "ch-dwie-jakosciowe"
    )
  )
)
