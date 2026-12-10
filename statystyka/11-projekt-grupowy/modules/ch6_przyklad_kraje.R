# ============================================================================
# Rozdział 6: Przykład B — kraje świata (zbiór z dwóch źródeł, dane przekrojowe)
# ============================================================================

# Trzy możliwe jednostki obserwacji (Ryc. 6.1).
ch6_levels <- list(
  kraj_rok = list(
    n = "ok. 17 000", rows = "kraj w jednym roku, wszystkie lata",
    plus = "Tak wyglądają pliki źródłowe: każdy kraj ma wiersz dla każdego roku od 1960.",
    minus = "Ten sam kraj występuje kilkadziesiąt razy, więc obserwacje nie są niezależne. Analiza zmian w czasie wykracza poza ten przedmiot."
  ),
  kraj = list(
    n = "ok. 185", rows = "kraj w 2019 roku",
    plus = "Jeden wiersz na kraj, obserwacje przekrojowe. Wystarczająco dużo, by porównywać grupy krajów i liczyć korelacje.",
    minus = "Trzeba wybrać jeden rok i pogodzić się z tym, że wnioski dotyczą krajów, a nie mieszkańców."
  ),
  region = list(
    n = "7", rows = "region świata",
    plus = "Prosty obraz różnic między częściami świata.",
    minus = "Siedem obserwacji to za mało na jakąkolwiek analizę statystyczną; średnia regionu ukrywa ogromne różnice między krajami."
  )
)

# Tabele przed połączeniem i po nim (Ryc. 6.2). Wartości wymyślone,
# układ kolumn wzorowany na eksporcie z DataBank Banku Światowego i z WHO GHO.
ch6_wb_raw <- data.frame(
  country_name = c("Poland", "Poland", "Czechia", "Czechia", "Korea, Rep.", "Korea, Rep.",
                   "Kosovo", "Kosovo", "Euro area", "World"),
  country_code = c("POL", "POL", "CZE", "CZE", "KOR", "KOR", "XKX", "XKX", "EMU", "WLD"),
  series_name  = rep(c("GDP per capita, PPP (current international $)",
                       "Current health expenditure per capita, PPP (current international $)"), 5),
  yr2018       = c("31 520", "2 210", "40 850", "3 120", "42 960", "3 290", "11 380", "..", "47 610", "16 640"),
  yr2019       = c("33 840", "2 330", "43 270", "3 310", "44 690", "3 450", "12 150", "..", "49 380", "17 550"),
  stringsAsFactors = FALSE
)

ch6_who_raw <- data.frame(
  IndicatorCode       = rep("WHOSIS_000001", 9),
  ParentLocation      = c(rep("Europe", 6), rep("Western Pacific", 3)),
  Location            = c(rep("Poland", 3), rep("Czechia", 3), rep("Republic of Korea", 3)),
  SpatialDimValueCode = c(rep("POL", 3), rep("CZE", 3), rep("KOR", 3)),
  Period              = rep(2019, 9),
  Dim1                = rep(c("Both sexes", "Male", "Female"), 3),
  FactValueNumeric    = c(78.3, 74.5, 82.1, 79.4, 76.4, 82.3, 83.2, 80.2, 86.1),
  stringsAsFactors = FALSE
)

ch6_wb_wide <- data.frame(
  iso3                 = c("CZE", "KOR", "NGA", "POL", "USA", "XKX"),
  kraj                 = c("Czechia", "Korea, Rep.", "Nigeria", "Poland", "United States", "Kosovo"),
  region               = c("Europa i Azja Środkowa", "Azja Wschodnia i Pacyfik", "Afryka Subsaharyjska",
                           "Europa i Azja Środkowa", "Ameryka Północna", "Europa i Azja Środkowa"),
  grupa_dochodowa      = c("wysoki", "wysoki", "niższy średni", "wysoki", "wysoki", "wyższy średni"),
  pkb_pc_ppp           = c(43270, 44690, 5340, 33840, 65120, 12150),
  wydatki_zdrowie_pc   = c("3 310", "3 450", "210", "2 330", "10 920", "brak"),
  ludnosc_miejska_proc = c(74.1, 81.4, 51.2, 60.0, 82.5, 58.3),
  woda_pitna_proc      = c(99.6, 99.9, 20.0, 99.2, 97.6, 81.0),
  stringsAsFactors = FALSE
)

ch6_merged <- data.frame(
  iso3                   = ch6_wb_wide$iso3,
  kraj                   = ch6_wb_wide$kraj,
  region                 = ch6_wb_wide$region,
  grupa_dochodowa        = ch6_wb_wide$grupa_dochodowa,
  pkb_pc_ppp             = ch6_wb_wide$pkb_pc_ppp,
  wydatki_zdrowie_pc     = ch6_wb_wide$wydatki_zdrowie_pc,
  ludnosc_miejska_proc   = ch6_wb_wide$ludnosc_miejska_proc,
  woda_pitna_proc        = ch6_wb_wide$woda_pitna_proc,
  dlugosc_zycia          = c("79,4", "83,2", "62,6", "78,3", "78,5", "brak"),
  lekarze_10tys          = c("41,2", "24,8", "3,8", "33,7", "26,1", "brak"),
  szczepienia_dtp3_proc  = c("96", "98", "57", "90", "94", "brak"),
  umieralnosc_niemowlat  = c("2,4", "2,7", "74,2", "3,8", "5,6", "brak"),
  stringsAsFactors = FALSE
)

ch6_merge_views <- list(
  bank = tagList(
    lc_table(ch6_wb_raw, cols = list(
      lc_col("country_name", "Country Name", "row"),
      lc_col("country_code", "Country Code", "text"),
      lc_col("series_name", "Series Name", "text"),
      lc_col("yr2018", "2018 [YR2018]", "text"),
      lc_col("yr2019", "2019 [YR2019]", "text")
    ), scroll = TRUE, sticky_first = TRUE, label = "Bank Światowy: plik pobrany z DataBank"),
    lc_caption("Źródło 1. Wiersz to kraj i wskaźnik, a lata są w kolumnach. Brak wartości zapisano jako „..”. Wśród krajów są agregaty: „Euro area” i „World” nie są krajami.")
  ),
  who = tagList(
    lc_table(ch6_who_raw, cols = list(
      lc_col("Location", "Location", "row"),
      lc_col("IndicatorCode", "IndicatorCode", "text"),
      lc_col("ParentLocation", "ParentLocation", "text"),
      lc_col("SpatialDimValueCode", "SpatialDimValueCode", "text"),
      lc_col("Period", "Period", "text"),
      lc_col("Dim1", "Dim1", "text"),
      lc_col("FactValueNumeric", "FactValueNumeric", digits = 1)
    ), scroll = TRUE, sticky_first = TRUE, label = "WHO: oczekiwana długość życia"),
    lc_caption("Źródło 2. Wiersz to kraj, rok i płeć: każdy kraj ma trzy wiersze. Nazwy krajów różnią się od nazw Banku Światowego („Republic of Korea” i „Korea, Rep.”), ale kody ISO są te same.")
  ),
  bank_szeroki = tagList(
    lc_table(ch6_wb_wide, cols = list(
      lc_col("iso3", "iso3", "row"),
      lc_col("kraj", "kraj", "text"),
      lc_col("region", "region", "text"),
      lc_col("grupa_dochodowa", "grupa_dochodowa", "text"),
      lc_col("pkb_pc_ppp", "pkb_pc_ppp", digits = 0),
      lc_col("wydatki_zdrowie_pc", "wydatki_zdrowie_pc", "text"),
      lc_col("ludnosc_miejska_proc", "ludnosc_miejska_proc", digits = 1),
      lc_col("woda_pitna_proc", "woda_pitna_proc", digits = 1)
    ), scroll = TRUE, sticky_first = TRUE, label = "Bank Światowy po przekształceniu"),
    lc_caption("Po przekształceniu: wiersz to kraj w 2019 roku, wskaźniki w kolumnach, agregaty usunięte, „..” zamienione na brak. Region i grupę dochodową dołączono z pliku z opisem krajów.")
  ),
  polaczone = tagList(
    lc_table(ch6_merged, cols = list(
      lc_col("iso3", "iso3", "row"),
      lc_col("kraj", "kraj", "text"),
      lc_col("region", "region", "text"),
      lc_col("grupa_dochodowa", "grupa_dochodowa", "text"),
      lc_col("pkb_pc_ppp", "pkb_pc_ppp", digits = 0),
      lc_col("wydatki_zdrowie_pc", "wydatki_zdrowie_pc", "text"),
      lc_col("ludnosc_miejska_proc", "ludnosc_miejska_proc", digits = 1),
      lc_col("woda_pitna_proc", "woda_pitna_proc", digits = 1),
      lc_col("dlugosc_zycia", "dlugosc_zycia", "text"),
      lc_col("lekarze_10tys", "lekarze_10tys", "text"),
      lc_col("szczepienia_dtp3_proc", "szczepienia_dtp3_proc", "text"),
      lc_col("umieralnosc_niemowlat", "umieralnosc_niemowlat", "text")
    ), scroll = TRUE, sticky_first = TRUE, label = "Zbiór po połączeniu"),
    lc_caption("Po połączeniu po kodzie ISO: wiersz to kraj, kolumny z obu źródeł. Kosowa nie ma w danych WHO, więc jego wskaźniki zdrowotne to braki danych.")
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

ch6_ui <- lecture_chapter(id = "ch6", num = "6", title = "Przykład B: kraje świata", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 06 · Przykład B · Kraje świata",
    num    = "06",
    title  = "Łączenie źródeł danych, klucz i jednostka obserwacji",
    lead   = "Zbiór złożony z dwóch źródeł łączymy po kluczu, który w obu
              tabelach znaczy to samo, a wcześniej sprowadzamy oba źródła do
              tej samej jednostki obserwacji. Gdy jednostką jest kraj, wnioski
              dotyczą krajów, a nie ich mieszkańców."
  ),

  lc_h2("ch6-sec-01", "Pomysł grupy i dwa źródła"),

  lc_p("Druga wymyślona grupa interesuje się zdrowiem publicznym. Zastanawia
    ją, dlaczego w niektórych krajach ludzie żyją przeciętnie o kilkanaście
    lat dłużej niż w innych i czy wyjaśnia to sama zamożność. Gotowego
    zbioru ze wszystkimi potrzebnymi zmiennymi nie ma, więc grupa składa go
    z dwóch źródeł."),

  lc_p("Pierwsze to World Development Indicators Banku Światowego: produkt
    krajowy brutto na mieszkańca, wydatki na zdrowie, odsetek ludności
    miejskiej, dostęp do wody pitnej, a w osobnym pliku region i grupa
    dochodowa kraju. Drugie to Global Health Observatory WHO: oczekiwana
    długość życia, liczba lekarzy, odsetek dzieci zaszczepionych,
    umieralność niemowląt."),

  lc_p("To także statystyka publiczna, ale w postaci, którą da się
    przygotować bez nadmiernej pracy: oba źródła pozwalają pobrać jedną
    tabelę z wieloma krajami, a każdy kraj ma stały kod ISO. Ostrzeżenie
    z rozdziału 2 nadal obowiązuje. Część wartości to szacunki, a nie
    pomiary, i warto to sprawdzić w opisie każdego wskaźnika."),

  lc_h2("ch6-sec-02", "Wspólna jednostka obserwacji"),

  lc_p("Oba źródła publikują dane dla wielu lat. Grupa musi zdecydować, co
    będzie jednym wierszem zbioru, i sprowadzić do tego oba źródła. Wybór ",
    gloss("jednostka obserwacji", "jednostki obserwacji"), " zmienia
    liczbę obserwacji i to, o co można pytać."),

  figure_panel(
    label = "Ryc. 6.1",
    title = "Trzy możliwe jednostki obserwacji",
    lc_toolbar(
      lc_segmented("ch6_level", "Wiersz to", choices = c(
        "Kraj i rok" = "kraj_rok",
        "Kraj"       = "kraj",
        "Region"     = "region"
      ), selected = "kraj")
    ),
    lc_variants("ch6_level", lapply(ch6_levels, ch6_level_view), selected = "kraj")
  ),

  lc_p("Grupa wybiera kraj w 2019 roku. Rok jest ostatnim przed pandemią,
    która w kolejnych latach wyraźnie zmieniła długość życia w wielu
    krajach. Wybór roku jest decyzją merytoryczną i trzeba go uzasadnić
    w karcie projektu."),

  lc_h2("ch6-sec-03", "Tabele przed połączeniem i po nim"),

  lc_p("Przełącznik pokazuje oba pliki w postaci, w jakiej trafiają do grupy,
    tabelę Banku Światowego po przekształceniu i zbiór wynikowy. Wartości
    są wymyślone, ale układ kolumn odpowiada plikom pobranym z obu źródeł."),

  figure_panel(
    label = "Ryc. 6.2",
    title = "Od dwóch plików do jednego zbioru",
    lc_toolbar(
      lc_segmented("ch6_merge", "Tabela", choices = c(
        "Bank Światowy (plik)"   = "bank",
        "WHO (plik)"             = "who",
        "Bank Światowy (kraje)"  = "bank_szeroki",
        "Po połączeniu"          = "polaczone"
      ), selected = "bank")
    ),
    lc_variants("ch6_merge", ch6_merge_views)
  ),

  lc_p("Między plikami źródłowymi a zbiorem wynikowym są cztery kroki. Każdy
    z nich trzeba zapisać w skrypcie albo w opisie przygotowania danych."),

  tags$ol(
    tags$li(b_("Przekształcenie."), " W pliku Banku Światowego wskaźniki są w wierszach, a lata w kolumnach. Wybieramy rok 2019 i przenosimy każdy wskaźnik do osobnej kolumny, tak by wierszem był kraj. Wartości „..” zamieniamy na braki danych."),
    tags$li(b_("Agregaty."), " Usuwamy wiersze, które nie są krajami: świat, regiony, grupy dochodowe, strefę euro. Rozpoznamy je po tym, że w pliku z opisem krajów nie mają przypisanego regionu."),
    tags$li(b_("Wspólny klucz."), " Tabele łączymy po kolumnie, która w obu znaczy to samo. Nazwy krajów się różnią („Korea, Rep.” i „Republic of Korea”), dlatego kluczem jest trzyliterowy kod ISO."),
    tags$li(b_("Łączenie i kontrola."), " Zaczynamy od listy krajów z Banku Światowego i dołączamy do niej dane WHO. Po połączeniu sprawdzamy liczbę wierszy, wypisujemy kraje bez dopasowania i sprawdzamy, czy brakuje ich losowo.")
  ),

  lc_warn("Pułapka",
    "W pliku WHO każdy kraj ma trzy wiersze: dla obu płci łącznie, dla
     mężczyzn i dla kobiet. Jeśli grupa połączy tabele bez wybrania
     wiersza „Both sexes”, każdy kraj pojawi się w zbiorze trzy razy,
     a średnie i korelacje będą liczone na potrojonych danych. Dlatego
     przed łączeniem sprawdzamy, czy klucz jest w każdej tabeli
     jednoznaczny."
  ),

  lc_p("Braki danych po połączeniu nie rozkładają się losowo. Częściej
    brakuje ich w małych i biednych krajach, w których statystyka
    publiczna jest słabsza. Usunięcie takich krajów przesuwa zbiór
    w stronę bogatszych, więc liczbę i listę usuniętych krajów trzeba
    podać w raporcie."),

  lc_h2("ch6-sec-04", "Kraj jako jednostka obserwacji"),

  lc_p("Pierwsze pytanie grupy dotyczy związku zamożności z długością życia.
    Wykres pokazuje, jak taki związek wygląda w danych o krajach i czego
    trzeba pilnować przy jego interpretacji."),

  pg_fig_countries,

  lc_p("Zamożność jest też ", gloss("zmienna zakłócająca", "zmienną zakłócającą"),
    " dla kolejnych pytań. Bogatsze kraje więcej wydają na zdrowie, mają
    więcej lekarzy i wyższy odsetek szczepień, więc każda z tych zmiennych
    będzie skorelowana z długością życia choćby przez sam PKB. Pytanie
    o wydatki na zdrowie ma sens dopiero przy porównaniu krajów o podobnej
    zamożności albo z PKB jako ", gloss("zmienna kontrolna", "zmienną kontrolną"), "."),

  lc_note("Zasada", rule = TRUE,
    "Gdy wierszem jest kraj, wnioski dotyczą krajów. To, że w bogatszych
     krajach ludzie żyją dłużej, nie mówi, że w obrębie jednego kraju
     zamożniejsze osoby żyją dłużej. Przeniesienie wniosku z krajów na
     osoby to błąd ekologiczny."
  ),

  lc_h2("ch6-sec-05", "Karta projektu"),

  figure_panel(
    label = "Ryc. 6.4",
    title = "Karta projektu: zdrowie i zamożność krajów",
    pg_karta(c(
      temat        = "Dlaczego oczekiwana długość życia różni się między krajami i jaką rolę obok zamożności odgrywają wydatki na zdrowie, dostęp do lekarzy i szczepienia.",
      zrodlo       = "World Development Indicators Banku Światowego (databank.worldbank.org) i Global Health Observatory WHO (who.int/data/gho). Licencje i data pobrania do wpisania.",
      jednostka    = "Kraj w 2019 roku. Państwa obecne w obu źródłach, ok. 185 po usunięciu agregatów i krajów bez dopasowania; lista usuniętych w aneksie.",
      zmienne      = "Wszystkie kolumny tabeli z Ryc. 6.2. Zmienna zależna: oczekiwana długość życia (lata). Zamożność: PKB na mieszkańca (dolary według parytetu siły nabywczej), grupa dochodowa. Zdrowie: wydatki na zdrowie na mieszkańca, lekarze na 10 tys. mieszkańców, odsetek dzieci zaszczepionych DTP3, umieralność niemowląt (na 1000 urodzeń). Inne: region, odsetek ludności miejskiej, dostęp do wody pitnej.",
      pytania      = "1. Jak silnie długość życia wiąże się z PKB na mieszkańca? 2. Czy wśród krajów o podobnym PKB te, które więcej wydają na zdrowie, mają dłuższe życie? 3. Czy związek z liczbą lekarzy utrzymuje się po uwzględnieniu PKB? 4. Czy regiony różnią się długością życia przy podobnej grupie dochodowej? 5. Czy wyższy odsetek szczepień współwystępuje z niższą umieralnością niemowląt?",
      hipotezy     = "H1: długość życia rośnie z PKB, najszybciej wśród krajów biednych. H2: przy podobnym PKB kraje z wyższymi wydatkami na zdrowie mają dłuższe życie. H3: związek długości życia z liczbą lekarzy słabnie po uwzględnieniu PKB. H4: wyższy odsetek szczepień współwystępuje z niższą umieralnością niemowląt.",
      plan         = "H1: wykres rozrzutu z PKB na skali logarytmicznej, korelacja Spearmana. H2 i H3: porównanie w obrębie grup dochodowych, regresja z logarytmem PKB jako zmienną kontrolną. H4: wykres rozrzutu, korelacja Spearmana. Pytanie 4: wykresy pudełkowe według regionów w obrębie grup dochodowych.",
      ograniczenia = "Dane o krajach: wniosków nie przenosimy na osoby. Część wartości WHO to szacunki modelowe. Braki częściej w małych i biednych krajach. Jeden rok: nie badamy zmian w czasie. Każdy kraj liczy się tak samo, niezależnie od liczby mieszkańców."
    ), label = "Karta projektu: zdrowie i zamożność krajów")
  ),

  lc_p("Pytania 2 i 3 wymagają zmiennej kontrolnej, czyli metody z rozdziału 4.
    Jeśli regresja okaże się zbyt trudna, grupa może porównać kraje
    w obrębie grup dochodowych. Taką decyzję warto przewidzieć w karcie
    jako ryzyko."),

  lc_chapter_next("07", "Polecenie dla modelu językowego i weryfikacja źródeł",
    "Jak korzystać ze sztucznej inteligencji przy szukaniu tematu i danych.",
    "ch7")
))
