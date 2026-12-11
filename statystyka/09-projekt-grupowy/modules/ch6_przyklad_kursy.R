# ============================================================================
# Rozdział 6: Przykład B — kursanci i kursy szkoły językowej (zbiór wymyślony)
# ============================================================================

# Trzy możliwe jednostki obserwacji (Ryc. 6.1).
ch6_levels <- list(
  kursant = list(
    n = "1 240", rows = "kursant",
    plus = "Najwięcej obserwacji. Można pytać jednocześnie o cechy kursanta (cel nauki, test wstępny, obecność) i cechy kursu (tryb, liczebność grupy).",
    minus = "Kursanci z jednej grupy mają tego samego lektora i te same zajęcia, więc nie są od siebie całkiem niezależni."
  ),
  kurs = list(
    n = "96", rows = "kurs (grupa)",
    plus = "Każdy kurs występuje raz. Dobra jednostka do pytań o cechy kursu, na przykład o tryb albo liczebność grupy.",
    minus = "O kursantach zostają tylko podsumowania, na przykład odsetek osób, które ukończyły kurs. Cel nauki i test wstępny konkretnej osoby znikają."
  ),
  jezyk = list(
    n = "4", rows = "język",
    plus = "Prosty obraz różnic między językami.",
    minus = "Cztery obserwacje to za mało na jakąkolwiek analizę statystyczną; średnia dla języka ukrywa różnice między kursami."
  )
)

# Tabele przed połączeniem i po nim (Ryc. 6.2). Wszystko wymyślone.
ch6_students <- data.frame(
  id_kursanta       = c("K0101", "K0102", "K0103", "K0104", "K0105", "K0106", "K0107", "K0108"),
  kod_kursu         = c("ANG-B1-03", "ANG-B1-03", "ANG-B2-01", "NIE-A2-02", "HIS-A1-01", "ANG-B1-05", "ANG-B1-05", "IND-07"),
  wiek              = c(24, 31, 19, 45, 22, 28, 36, 41),
  cel_nauki         = c("praca", "praca", "egzamin", "podróże", "studia", "praca", "egzamin", "praca"),
  test_wstepny      = c(52, 61, 74, 38, 15, 47, 58, 66),
  obecnosc_proc     = c(88, 70, 95, 64, 92, 51, 83, 97),
  prace_domowe_proc = c(80, 45, 100, 60, 90, 30, 75, 100),
  test_koncowy      = c("71", "64", "86", "brak", "48", "brak", "73", "84"),
  ukonczyl          = c("tak", "tak", "tak", "nie", "tak", "nie", "tak", "tak"),
  ocena_kursu       = c("5", "4", "5", "brak", "4", "brak", "4", "5"),
  stringsAsFactors = FALSE
)

ch6_courses <- data.frame(
  kod_kursu        = c("ANG-B1-03", "ANG-B1-05", "ANG-B2-01", "HIS-A1-01", "NIE-A2-02"),
  jezyk            = c("angielski", "angielski", "angielski", "hiszpański", "niemiecki"),
  poziom           = c("B1", "B1", "B2", "A1", "A2"),
  tryb             = c("stacjonarny", "online", "stacjonarny", "stacjonarny", "online"),
  pora_zajec       = c("wieczór", "wieczór", "weekend", "rano", "wieczór"),
  liczba_godzin    = c(60, 60, 90, 48, 60),
  liczebnosc_grupy = c(12, 16, 9, 8, 14),
  lektor_native    = c("nie", "nie", "tak", "tak", "nie"),
  cena_zl          = c(1450, 1190, 2100, 1350, 1190),
  stringsAsFactors = FALSE
)

ch6_merged <- local({
  m <- ch6_courses[match(ch6_students$kod_kursu, ch6_courses$kod_kursu), -1]
  m[] <- lapply(m, function(v) ifelse(is.na(v), "brak", as.character(v)))
  rownames(m) <- NULL
  cbind(ch6_students, m, stringsAsFactors = FALSE)
})

ch6_student_cols <- list(
  lc_col("id_kursanta", "id_kursanta", "row"),
  lc_col("kod_kursu", "kod_kursu", "text"),
  lc_col("wiek", "wiek"),
  lc_col("cel_nauki", "cel_nauki", "text"),
  lc_col("test_wstepny", "test_wstepny"),
  lc_col("obecnosc_proc", "obecnosc_proc"),
  lc_col("prace_domowe_proc", "prace_domowe_proc"),
  lc_col("test_koncowy", "test_koncowy", "text"),
  lc_col("ukonczyl", "ukonczyl", "text"),
  lc_col("ocena_kursu", "ocena_kursu", "text")
)

ch6_course_cols <- list(
  lc_col("jezyk", "jezyk", "text"),
  lc_col("poziom", "poziom", "text"),
  lc_col("tryb", "tryb", "text"),
  lc_col("pora_zajec", "pora_zajec", "text"),
  lc_col("liczba_godzin", "liczba_godzin", "text"),
  lc_col("liczebnosc_grupy", "liczebnosc_grupy", "text"),
  lc_col("lektor_native", "lektor_native", "text"),
  lc_col("cena_zl", "cena_zl", "text")
)

ch6_merge_views <- list(
  kursanci = tagList(
    lc_table(ch6_students, cols = ch6_student_cols, scroll = TRUE, sticky_first = TRUE,
             label = "Tabela kursantów"),
    lc_caption("Tabela 1. Wiersz to kursant. Kolumna kod_kursu mówi, do której grupy należy. Osoby, które nie ukończyły kursu, nie mają wyniku testu końcowego.")
  ),
  kursy = tagList(
    lc_table(ch6_courses, cols = c(list(lc_col("kod_kursu", "kod_kursu", "row")), ch6_course_cols),
             scroll = TRUE, sticky_first = TRUE, label = "Tabela kursów"),
    lc_caption("Tabela 2. Wiersz to kurs, czyli jedna grupa z jednym lektorem. Kursów indywidualnych (kody IND) w tej tabeli nie ma.")
  ),
  polaczone = tagList(
    lc_table(ch6_merged, cols = c(ch6_student_cols, ch6_course_cols),
             scroll = TRUE, sticky_first = TRUE, label = "Zbiór po połączeniu"),
    lc_caption("Po połączeniu po kodzie kursu: wiersz to nadal kursant, a cechy kursu powtarzają się u wszystkich osób z tej samej grupy. Kursant K0108 z kursu indywidualnego nie ma dopasowania, więc cechy kursu to braki danych.")
  )
)

ch6_level_view <- function(x) {
  tagList(
    lc_readouts(
      lc_readout("wiersz to", x$rows),
      lc_readout("obserwacje (n)", x$n, color = upwr_accent)
    ),
    lc_note("Co zyskujemy", p(x$plus)),
    lc_note("Co tracimy", p(x$minus))
  )
}

ch6_ui <- lecture_chapter(id = "ch6", num = "6", title = "Łączenie tabel, klucz i jednostka obserwacji", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 06 · Przykład B · Kursanci i kursy szkoły językowej",
    num    = "06",
    title  = "Łączenie tabel, klucz i jednostka obserwacji",
    lead   = "Zbiór złożony z dwóch tabel łączymy po kluczu, który w obu
              znaczy to samo. Gdy jedna tabela opisuje osoby, a druga grupy,
              do których należą, po połączeniu cechy grupy powtarzają się
              u każdej osoby, a osoby z jednej grupy nie są od siebie
              całkiem niezależne."
  ),

  lc_h2("ch6-sec-01", "Pomysł grupy i dwie tabele"),

  lc_p("Ten przykład również jest wymyślony: szkoła, tabele i wartości nie
    istnieją."),

  lc_p("Druga grupa uczy się języków i zastanawia się, dlaczego część osób
    kończy kurs z dobrym wynikiem, a część rezygnuje w połowie. Szkoła
    językowa, w której jedna z osób pracuje jako recepcjonistka,
    udostępnia grupie dwie zanonimizowane tabele z systemu zapisów za rok
    szkolny 2023/24. Pierwsza opisuje kursantów: wiek, cel nauki, wynik
    testu wstępnego, obecność, prace domowe, wynik testu końcowego
    i ocenę kursu. Druga opisuje kursy: język, poziom, tryb, porę zajęć,
    liczbę godzin, liczebność grupy, lektora i cenę."),

  lc_h2("ch6-sec-02", "Wspólna jednostka obserwacji"),

  lc_p("Tabele opisują różne obiekty: osoby i grupy. Zanim grupa je połączy,
    musi zdecydować, co będzie jednym wierszem zbioru. Wybór ",
    gloss("jednostka obserwacji", "jednostki obserwacji"), " zmienia
    liczbę obserwacji i to, o co można pytać."),

  figure_panel(
    label = "Ryc. 6.1",
    title = "Trzy możliwe jednostki obserwacji",
    lc_toolbar(
      lc_segmented("ch6_level", "Wiersz to", choices = c(
        "Kursant" = "kursant",
        "Kurs"    = "kurs",
        "Język"   = "jezyk"
      ), selected = "kursant")
    ),
    lc_variants("ch6_level", lapply(ch6_levels, ch6_level_view), selected = "kursant")
  ),

  lc_p("Grupa wybiera kursanta, bo większość jej pytań dotyczy osób: ich
    celu nauki, obecności i wyników. Cechy kursu dołącza do każdego
    kursanta z drugiej tabeli."),

  lc_h2("ch6-sec-03", "Tabele przed połączeniem i po nim"),

  lc_p("Przełącznik pokazuje obie tabele i zbiór wynikowy."),

  figure_panel(
    label = "Ryc. 6.2",
    title = "Od dwóch tabel do jednego zbioru",
    lc_toolbar(
      lc_segmented("ch6_merge", "Tabela", choices = c(
        "Kursanci"      = "kursanci",
        "Kursy"         = "kursy",
        "Po połączeniu" = "polaczone"
      ), selected = "kursanci")
    ),
    lc_variants("ch6_merge", ch6_merge_views)
  ),

  lc_p("Połączenie wymaga trzech decyzji. Każdą z nich trzeba zapisać
    w skrypcie albo w opisie przygotowania danych."),

  tags$ol(
    tags$li(b_("Wspólny klucz."), " Tabele łączymy po kolumnie, która w obu znaczy to samo. Tu jest to kod kursu: w tabeli kursantów wskazuje grupę osoby, a w tabeli kursów jednoznacznie opisuje kurs."),
    tags$li(b_("Łączenie."), " Zaczynamy od tabeli kursantów i dołączamy do niej cechy kursów. Jeden kurs pasuje do wielu kursantów, więc jego cechy powtarzają się w kilku wierszach. Kursant bez dopasowania zostaje w zbiorze z brakami danych, zamiast zniknąć bez śladu."),
    tags$li(b_("Kontrola."), " Po połączeniu liczba wierszy powinna być równa liczbie kursantów. Wypisujemy osoby bez dopasowania i decydujemy, co z nimi zrobić.")
  ),

  lc_warn("Pułapka",
    "Jeśli w tabeli kursów ten sam kod występuje dwa razy, na przykład
     dlatego, że kurs prowadziło dwóch lektorów, każdy kursant tej grupy
     pojawi się po połączeniu dwa razy. Dlatego przed łączeniem
     sprawdzamy, czy klucz jest w tabeli kursów jednoznaczny."
  ),

  lc_p("Braki w wyniku testu końcowego nie są przypadkowe: nie mają go osoby,
    które zrezygnowały. Porównanie wyników końcowych dotyczy więc tylko
    tych, którzy dotrwali do końca, a pytanie o rezygnację trzeba zadać
    osobno, na zmiennej ukonczyl."),

  lc_h2("ch6-sec-04", "Zmienna kontrolna i obserwacje zależne"),

  lc_p("Pierwsze pytanie grupy dotyczy obecności: czy osoby, które częściej
    chodzą na zajęcia, osiągają lepsze wyniki? Wykres pokazuje, czego
    trzeba przy tym pilnować."),

  pg_fig_courses,

  lc_note("Zasada", rule = TRUE,
    "Gdy osoby należą do grup, cechy grupy powtarzają się u każdej osoby,
     a wyniki osób z jednej grupy są do siebie podobne. Pytania o cechy
     grupy, na przykład o tryb kursu, sprawdzamy z pamięcią, że niezależnych
     grup jest znacznie mniej niż osób."
  ),

  lc_h2("ch6-sec-05", "Karta projektu"),

  figure_panel(
    label = "Ryc. 6.4",
    title = "Karta projektu: wyniki kursów językowych",
    pg_karta(c(
      temat        = "Co wiąże się z wynikiem i ukończeniem kursu językowego: cechy kursanta czy cechy kursu.",
      zrodlo       = "Dwie zanonimizowane tabele z systemu zapisów szkoły językowej za rok 2023/24, udostępnione grupie przez szkołę (zbiory wymyślone na potrzeby wykładu); zgoda i data przekazania do wpisania.",
      jednostka    = "Kursant kursu grupowego (ok. 1240 osób w 96 kursach). Kursanci kursów indywidualnych opisani osobno.",
      zmienne      = "Wszystkie kolumny obu tabel z Ryc. 6.2. Zmienne zależne: wynik testu końcowego (ilościowa, 0–100) i ukończenie kursu (jakościowa, tak lub nie). Cechy kursanta: wiek, cel nauki, wynik testu wstępnego, obecność, prace domowe, ocena kursu. Cechy kursu: język, poziom, tryb, pora zajęć, liczba godzin, liczebność grupy, lektor, cena.",
      pytania      = "1. Czy wyższa obecność wiąże się z wyższym wynikiem końcowym przy podobnym teście wstępnym? 2. Czy kursanci kursów online rzadziej kończą kurs? 3. Czy w mniejszych grupach wyniki końcowe są wyższe? 4. Czy cel nauki różnicuje ukończenie kursu? 5. Czy kursy wieczorne i weekendowe różnią się odsetkiem ukończeń? 6. Czy ocena kursu wiąże się z przyrostem wyniku między testem wstępnym a końcowym?",
      hipotezy     = "H1: wyższa obecność współwystępuje z wyższym wynikiem końcowym, także przy podobnym wyniku testu wstępnego. H2: odsetek ukończeń jest niższy w kursach online. H3: w mniejszych grupach przyrost wyniku jest większy. H4: osoby uczące się do egzaminu częściej kończą kurs niż osoby uczące się dla podróży. H5: wyższa ocena kursu współwystępuje z większym przyrostem wyniku.",
      plan         = "H1: związek obecności z wynikiem końcowym, osobno dla osób o podobnym teście wstępnym; wykres rozrzutu. H2, H4: związek trybu i celu nauki z ukończeniem kursu, porównania w obrębie celu nauki; wykresy słupkowe procentów. H3: na poziomie kursów: związek liczebności grupy ze średnim przyrostem wyniku; wykres rozrzutu. H5: związek oceny kursu z przyrostem wyniku. Pytanie 5: odsetek ukończeń według pory zajęć.",
      ograniczenia = "Jedna szkoła i jeden rok; kursanci z jednej grupy nie są niezależni; wynik końcowy tylko dla osób, które ukończyły kurs; kursanci sami wybierają tryb i porę zajęć, więc porównania trybów mieszają tryb z tym, kto go wybiera."
    ), label = "Karta projektu: wyniki kursów językowych")
  ),

  lc_p("Pytanie 3 dotyczy cechy kursu, więc grupa sprawdza je na poziomie
    kursów, a nie kursantów. Jeden zbiór pozwala więc na analizy na dwóch
    poziomach, ale każdą trzeba prowadzić na właściwym."),

  lc_chapter_next("07", "Polecenie dla modelu językowego i weryfikacja źródeł",
    "Jak korzystać ze sztucznej inteligencji przy szukaniu danych.",
    "ch7")
))
