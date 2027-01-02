# Karta projektu dla zbioru ocen zajęć: te same osiem pól co w wykładzie
# „Projekt grupowy I” (08-projekt-grupowy-1/modules/helpers.R, pg_karta_fields).
proj_karta_fields <- c(
  temat        = "Temat i cel badania",
  zrodlo       = "Źródło danych",
  jednostka    = "Jednostka obserwacji i liczba obserwacji",
  zmienne      = "Kluczowe zmienne",
  pytania      = "Pytania badawcze",
  hipotezy     = "Hipotezy badawcze",
  plan         = "Wstępny plan analizy",
  ograniczenia = "Ograniczenia i ryzyka"
)

# Treść stała: składana przy budowaniu strony. Pytania i hipotezy pochodzą
# z tr_tropy (helpers.R), żeby karta nie rozjechała się z resztą wykładu.
ch4_karta_ui <- function() {
  plain <- function(x) gsub("`", "", x, fixed = TRUE)
  questions <- vapply(tr_trop_order, function(id) tr_tropy[[id]]$question, character(1))
  hypotheses <- vapply(tr_trop_order, function(id) plain(tr_tropy[[id]]$hypothesis), character(1))
  values <- c(
    temat = "Czy ocena kursu z ankiety studenckiej mierzy jakość nauczania, czy także cechy prowadzącego i okoliczności kursu, które z jakością zajęć nie mają oczywistego związku.",
    zrodlo = "Zbiór TeachingRatings z pakietu AER w R; dane z badania D. Hamermesha i A. Parker (2005) o ocenach zajęć na University of Texas at Austin z lat 2000–2002.",
    jednostka = "Kurs (463 kursy prowadzone przez 94 osoby). Ocena kursu jest średnią z ankiet osób, które ją wypełniły.",
    zmienne = "Zmienna zależna: eval, ocena kursu w skali od 1 do 5 (ilościowa). Predyktory: beauty (ilościowa), gender, native i minority (jakościowe, po dwie kategorie), response.rate (ilościowa, w %). Zmienne kontrolne: age, division, credits, allstudents. Identyfikator prowadzącego: prof.",
    pytania = paste(paste0(seq_along(questions), ". ", questions), collapse = " "),
    hipotezy = paste(paste0("H", seq_along(hypotheses), ": ", hypotheses), collapse = " "),
    plan = "H1 i H5: związek dwóch zmiennych ilościowych (beauty i eval, response.rate i eval), wykres rozrzutu. H2, H3 i H4: różnica oceny kursu między dwiema grupami prowadzących, wykresy pudełkowe. Na końcu zestawienie wszystkich wyników obok siebie.",
    ograniczenia = "Dane obserwacyjne z jednego uniwersytetu. Kursy tego samego prowadzącego nie są niezależne. Małe grupy: 28 kursów osób, dla których angielski nie jest językiem ojczystym, i 64 kursy osób z mniejszości. Zmienna eval nie mierzy bezpośrednio jakości nauczania. W zbiorze nie ma trudności kursu, stylu prowadzenia ani efektów uczenia się. Związek oceny z wyglądem albo płcią może wynikać z wieku prowadzącego lub typu kursu."
  )
  keys <- names(proj_karta_fields)
  lc_table(
    data.frame(
      pole  = unname(proj_karta_fields[keys]),
      tresc = unname(values[keys]),
      stringsAsFactors = FALSE
    ),
    cols = list(
      lc_col("pole", "Pole karty", "row"),
      lc_col("tresc", "Treść", "text")
    ),
    narrow = "cards", prose = TRUE, label = "Karta projektu: oceny zajęć"
  )
}

ch4_ui <- lecture_chapter(id = "ch4", num = "4", title = "Karta projektu i plan interpretacji", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 04 · Oceny zajęć",
    num = "04",
    title = "Karta projektu i plan interpretacji",
    lead = "Karta projektu zapisana przed analizą wiąże zbiór, zmienne,
            pytania i hipotezy z celem badania i z góry ustala, jak będą
            czytane wyniki."
  ),

  proj_stage_map(current = 4),  # Pasek etapów

  lc_h2("ch4-sec-01", "Karta projektu przed analizą"),

  lc_p("Rozdziały 1–3 dały trzy elementy projektu: cel badania, pytania
    badawcze z hipotezami i opis tego, co naprawdę mierzą zmienne. Zapisujemy
    je teraz w karcie projektu, czyli w tym samym dokumencie o ośmiu polach,
    który opisuje wykład „Projekt grupowy I”. Karta powstaje przed analizą.
    Nie jest raportem ani listą testów. Ma pozwolić szybko i konkretnie
    zacząć projekt: po jej przeczytaniu wiadomo, co dokładnie będzie
    sprawdzane w danych."),

  lc_p("Kolejność ma znaczenie. Gdy pytania i hipotezy zapisuje się przed
    obejrzeniem wyników, trudniej ulec pokusie, żeby po fakcie wybrać te
    porównania, które akurat wyszły. Przy wielu hipotezach sprawdzanych
    naraz łatwo bowiem o przypadkowo istotny wynik: to problem ",
    gloss("porównania wielokrotne", "porównań wielokrotnych"), " znany
    z wykładu 05 (rozdział 9)."),

  lc_h2("ch4-sec-02", "Karta projektu dla ocen zajęć"),

  lc_p("Tak wygląda karta naszego projektu. Pola o źródle, jednostce
    obserwacji i zmiennych zbierają ustalenia z rozdziałów 1 i 3, a pola
    z pytaniami i hipotezami powtarzają zestaw z rozdziału 2."),

  figure_panel(
    label = "Karta projektu",
    title = "Karta projektu",
    ch4_karta_ui()
  ),

  lc_p("W karcie nie ma nazw testów ani żadnych wyników. Nie ma ich
    celowo: wstępny plan analizy mówi tylko, które zmienne zestawiamy
    i jakim wykresem to pokażemy, a test dobiera się do typu zmiennych
    i do pytania dopiero w rozdziale 5. Pole z ograniczeniami zbiera to,
    co ustaliły rozdziały 1–3: zależne obserwacje, małe grupy, zmienne,
    których w zbiorze nie ma, i alternatywne wyjaśnienia."),

  lc_h2("ch4-sec-03", "Plan interpretacji"),

  lc_p("Zanim pojawią się wyniki, warto ustalić jeszcze jedno: w jakiej
    kolejności będziemy je czytać i jak daleko sięgnie wniosek. W naszym
    projekcie plan ma pięć kroków."),

  tags$ol(
    tags$li("Najpierw opiszemy zmienną zależną i najważniejsze predyktory."),
    tags$li("Następnie sprawdzimy każdą hipotezę osobno: czy dane wskazują na związek z ", tags$code("eval"), "."),
    tags$li("Przy każdym wyniku wrócimy do alternatywnych wyjaśnień i sprawdzimy, czy mamy dane, żeby je uwzględnić."),
    tags$li("Na końcu zestawimy wyniki razem, żeby ocenić, co mówią o celu."),
    tags$li("Wniosek sformułujemy ostrożnie: dane obserwacyjne wspierają interpretację, ale nie dowodzą przyczynowości.")
  ),

  lc_p("Ostatni punkt przesądza o formie wniosku. Mamy ",
    gloss("dane obserwacyjne", "dane obserwacyjne"), ", więc niezależnie
    od wyników nie pozwolą one stwierdzić, że któraś cecha prowadzącego
    powoduje wyższe oceny. Plan interpretacji chroni przed wnioskami
    mocniejszymi, niż pozwalają dane."),

  lc_chapter_next("05", "Istotność statystyczna i wielkość efektu",
    "Dopiero teraz wybieramy testy i wykresy, bo wiadomo już, czego mają szukać.",
    "ch5")
  )
)
