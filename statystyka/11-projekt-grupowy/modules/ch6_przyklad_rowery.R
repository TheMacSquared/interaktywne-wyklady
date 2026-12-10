# ============================================================================
# Rozdział 6: Przykład B — ruch rowerowy i pogoda (zbiór z dwóch źródeł)
# ============================================================================

# Poziomy agregacji dla trzech lat pomiarów (2022–2024: 1096 dni).
ch6_levels <- list(
  godzina = list(
    n = "26 304", rows = "godzina na jednym liczniku",
    plus = "Widać szczyty poranne i popołudniowe, czyli dojazdy do pracy i szkoły.",
    minus = "Dane pogodowe ze stacji synoptycznej są dostępne co godzinę, ale bliskie godziny są niemal identyczne; obserwacje są silnie zależne, a pora dnia zakłóca wszystkie porównania."
  ),
  dzien = list(
    n = "1 096", rows = "dzień",
    plus = "Jednostka wspólna dla obu źródeł: suma przejazdów z dnia i dobowa temperatura, opad i wiatr.",
    minus = "Kolejne dni są do siebie podobne (autokorelacja), a dzień tygodnia i pora roku muszą trafić do analizy jako zmienne kontrolne."
  ),
  miesiac = list(
    n = "36", rows = "miesiąc",
    plus = "Wyraźny obraz sezonowości.",
    minus = "Za mało obserwacji, a średnia miesięczna temperatura i liczba przejazdów zmieniają się razem z porą roku, więc nie da się oddzielić pogody od sezonu."
  )
)

# Tabele przed połączeniem i po nim (Ryc. 6.2). Wartości wymyślone,
# kolumny wzorowane na plikach z liczników i na danych dobowych IMGW.
ch6_counters_hourly <- data.frame(
  licznik   = rep(c("L01", "L02", "L03"), 3),
  data_czas = rep(c("2023-05-02 07:00", "2023-05-02 08:00", "2023-05-02 17:00"), each = 3),
  przejazdy = c(184, 96, 141, 263, 131, 198, 241, 122, 207),
  stringsAsFactors = FALSE
)

ch6_days <- c("2023-04-30", "2023-05-01", "2023-05-02", "2023-05-03",
              "2023-05-04", "2023-05-05", "2023-05-06")

ch6_counters_daily <- data.frame(
  data             = ch6_days,
  liczniki_aktywne = c(3, 3, 3, 3, 3, 2, 3),
  przejazdy        = c(3912, 3410, 7845, 2960, 8120, 5230, 4315),
  stringsAsFactors = FALSE
)

ch6_weather <- data.frame(
  nazwa_stacji     = rep("GDAŃSK-ŚWIBNO", 7),
  rok              = rep(2023, 7),
  miesiac          = c(4, 5, 5, 5, 5, 5, 5),
  dzien            = c(30, 1, 2, 3, 4, 5, 6),
  tmax             = c(14.2, 11.0, 15.6, 12.1, 17.3, 18.9, 16.4),
  tmin             = c(3.1, 5.2, 4.0, 6.3, 5.5, 7.8, 8.1),
  tsr              = c(8.4, 7.9, 9.7, 8.8, 11.4, 13.0, 12.2),
  opad_mm          = c(0.0, 6.4, 0.0, 2.1, 0.0, 0.3, 0.0),
  rodzaj_opadu     = c("", "deszcz", "", "deszcz", "", "deszcz", ""),
  wiatr_ms         = c(3.2, 5.8, 2.9, 4.4, 2.6, 3.1, 4.0),
  zachmurzenie_okt = c(4.1, 7.6, 3.0, 6.8, 2.2, 5.0, 4.8),
  uslonecznienie_h = c(9.8, 0.4, 11.2, 2.5, 12.6, 7.4, 8.9),
  stringsAsFactors = FALSE
)

ch6_calendar <- data.frame(
  data          = ch6_days,
  dzien_tygodnia = c("niedziela", "poniedziałek", "wtorek", "środa", "czwartek", "piątek", "sobota"),
  dzien_wolny   = c("tak", "tak", "nie", "tak", "nie", "nie", "tak"),
  powod         = c("weekend", "Święto Pracy", "", "Święto Konstytucji 3 Maja", "", "", "weekend"),
  stringsAsFactors = FALSE
)

ch6_merged <- data.frame(
  data             = ch6_days,
  miesiac          = c(4, 5, 5, 5, 5, 5, 5),
  dzien_tygodnia   = ch6_calendar$dzien_tygodnia,
  dzien_wolny      = ch6_calendar$dzien_wolny,
  przejazdy        = c("3912", "3410", "7845", "2960", "8120", "brak", "4315"),
  tsr              = ch6_weather$tsr,
  tmax             = ch6_weather$tmax,
  opad_mm          = ch6_weather$opad_mm,
  dzien_z_opadem   = ifelse(ch6_weather$opad_mm > 0, "tak", "nie"),
  wiatr_ms         = ch6_weather$wiatr_ms,
  zachmurzenie_okt = ch6_weather$zachmurzenie_okt,
  uslonecznienie_h = ch6_weather$uslonecznienie_h,
  stringsAsFactors = FALSE
)

ch6_merge_views <- list(
  liczniki_h = tagList(
    lc_table(ch6_counters_hourly, cols = list(
      lc_col("licznik", "licznik", "row"),
      lc_col("data_czas", "data_czas", "text"),
      lc_col("przejazdy", "przejazdy")
    ), label = "Liczniki: pomiary godzinowe"),
    lc_caption("Źródło 1. Wiersz to godzina na jednym liczniku; pełny plik ma 3 × 24 × 1096 = 78 912 wierszy.")
  ),
  liczniki_d = tagList(
    lc_table(ch6_counters_daily, cols = list(
      lc_col("data", "data", "row"),
      lc_col("liczniki_aktywne", "liczniki_aktywne"),
      lc_col("przejazdy", "przejazdy")
    ), label = "Liczniki po agregacji do dni"),
    lc_caption("Po agregacji: suma przejazdów z dnia i liczba liczników, które działały. 5 maja jeden licznik nie działał.")
  ),
  pogoda = tagList(
    lc_table(ch6_weather, cols = list(
      lc_col("nazwa_stacji", "nazwa_stacji", "row"),
      lc_col("rok", "rok"), lc_col("miesiac", "miesiac"), lc_col("dzien", "dzien"),
      lc_col("tmax", "tmax", digits = 1), lc_col("tmin", "tmin", digits = 1),
      lc_col("tsr", "tsr", digits = 1), lc_col("opad_mm", "opad_mm", digits = 1),
      lc_col("rodzaj_opadu", "rodzaj_opadu", "text"),
      lc_col("wiatr_ms", "wiatr_ms", digits = 1),
      lc_col("zachmurzenie_okt", "zachmurzenie_okt", digits = 1),
      lc_col("uslonecznienie_h", "uslonecznienie_h", digits = 1)
    ), scroll = TRUE, sticky_first = TRUE, label = "Dane dobowe IMGW"),
    lc_caption("Źródło 2. Wiersz to dzień na jednej stacji; data jest zapisana w trzech osobnych kolumnach.")
  ),
  kalendarz = tagList(
    lc_table(ch6_calendar, cols = list(
      lc_col("data", "data", "row"),
      lc_col("dzien_tygodnia", "dzien_tygodnia", "text"),
      lc_col("dzien_wolny", "dzien_wolny", "text"),
      lc_col("powod", "powod", "text")
    ), label = "Kalendarz dni wolnych"),
    lc_caption("Źródło 3, przygotowane przez grupę: dzień tygodnia, weekendy i święta.")
  ),
  polaczone = tagList(
    lc_table(ch6_merged, cols = list(
      lc_col("data", "data", "row"),
      lc_col("miesiac", "miesiac"),
      lc_col("dzien_tygodnia", "dzien_tygodnia", "text"),
      lc_col("dzien_wolny", "dzien_wolny", "text"),
      lc_col("przejazdy", "przejazdy", "text"),
      lc_col("tsr", "tsr", digits = 1), lc_col("tmax", "tmax", digits = 1),
      lc_col("opad_mm", "opad_mm", digits = 1),
      lc_col("dzien_z_opadem", "dzien_z_opadem", "text"),
      lc_col("wiatr_ms", "wiatr_ms", digits = 1),
      lc_col("zachmurzenie_okt", "zachmurzenie_okt", digits = 1),
      lc_col("uslonecznienie_h", "uslonecznienie_h", digits = 1)
    ), scroll = TRUE, sticky_first = TRUE, label = "Zbiór po połączeniu"),
    lc_caption("Po połączeniu po dacie: wiersz to dzień, kolumny z trzech źródeł. 5 maja przejazdy oznaczono jako brak danych.")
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

ch6_ui <- lecture_chapter(id = "ch6", num = "6", title = "Przykład B: rowery i pogoda", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 06 · Przykład B · Ruch rowerowy i pogoda",
    num    = "06",
    title  = "Łączenie źródeł danych, agregacja i sezonowość",
    lead   = "Zbiór złożony z dwóch źródeł wymaga wspólnej jednostki obserwacji,
              do której oba źródła trzeba sprowadzić przez agregację. Przy
              danych zebranych w czasie hipoteza o pogodzie łatwo staje się
              hipotezą o porze roku, jeśli nie uwzględnimy sezonowości."
  ),

  lc_h2("ch6-sec-01", "Pomysł grupy i dwa źródła"),

  lc_p("Druga wymyślona grupa jeździ na rowerze i chce sprawdzić, jak pogoda
    zmienia liczbę przejazdów w mieście. Gotowego zbioru nie ma, więc grupa
    buduje go sama z dwóch źródeł. Pierwsze to dane z automatycznych
    liczników rowerowych, które część miast publikuje w portalach otwartych
    danych, zwykle z podziałem na godziny. Drugie to dane meteorologiczne
    IMGW ze stacji synoptycznej najbliższej miastu: temperatura, suma opadu,
    prędkość wiatru."),

  lc_p("Wyszukiwanie pokazuje, że w repozytorium Most Wiedzy Politechniki
    Gdańskiej jest już zbiór łączący ruch rowerowy w Gdańsku z danymi
    o pogodzie i jakości powietrza. To dobry moment na decyzję z rozdziału 2:
    grupa może skorzystać z gotowego połączenia (i sprawdzić, jak je
    wykonano) albo złożyć zbiór samodzielnie dla innego miasta i porównać
    wyniki. Obie decyzje są poprawne, ale trzeba je zapisać w karcie. Samodzielne
    łączenie jest tu rozsądne, bo oba źródła publikują już tabele z jednym
    pomiarem w wierszu; łączenie dziesięciu zestawień o różnej strukturze
    zajęłoby czas, który powinien pójść na analizę."),

  lc_h2("ch6-sec-02", "Wspólna jednostka obserwacji"),

  lc_p("Liczniki podają przejazdy co godzinę, a stacja pogodowa podaje
    wartości dobowe albo godzinowe. Zanim tabele zostaną połączone, grupa
    musi wybrać jedną jednostkę obserwacji i sprowadzić do niej oba źródła.
    Takie sumowanie albo uśrednianie wartości do większej jednostki to ",
    gloss("agregacja", "agregacja"), ". Wybór poziomu agregacji zmienia
    zarówno liczbę obserwacji, jak i to, co da się z danych odczytać."),

  figure_panel(
    label = "Ryc. 6.1",
    title = "Trzy poziomy agregacji dla trzech lat pomiarów",
    lc_toolbar(
      lc_segmented("ch6_level", "Wiersz to", choices = c(
        "Godzina" = "godzina",
        "Dzień"   = "dzien",
        "Miesiąc" = "miesiac"
      ), selected = "dzien")
    ),
    lc_variants("ch6_level", lapply(ch6_levels, ch6_level_view), selected = "dzien")
  ),

  lc_p("Grupa wybiera dzień. Po połączeniu tabel po dacie sprawdza liczbę
    wierszy: dla lat 2022–2024 powinno ich być 1096. Każdy brakujący dzień
    trzeba wyjaśnić. Osobnej uwagi wymagają dni z zerową liczbą przejazdów:
    zero w lutową zamieć jest możliwe, ale zero w słoneczny czerwcowy dzień
    oznacza raczej awarię licznika niż brak rowerzystów. Takie dni są ",
    gloss("braki danych", "brakami danych"), ", a nie obserwacjami."),

  lc_h2("ch6-sec-03", "Tabele przed połączeniem i po nim"),

  lc_p("Grupa łączy trzy tabele. Dwie pobiera: pomiary z liczników i dane
    dobowe IMGW. Trzecią, kalendarz dni wolnych, przygotowuje sama, bo
    żadne z tych źródeł nie mówi, który dzień był świętem. Przełącznik
    pokazuje każdą tabelę w postaci, w jakiej trafia do grupy, i tabelę
    wynikową. Wartości są wymyślone, ale układ kolumn odpowiada typowym
    plikom z liczników i z IMGW."),

  figure_panel(
    label = "Ryc. 6.2",
    title = "Od trzech tabel do jednego zbioru (pierwszy tydzień maja 2023)",
    lc_toolbar(
      lc_segmented("ch6_merge", "Tabela", choices = c(
        "Liczniki (godziny)" = "liczniki_h",
        "Liczniki (dni)"     = "liczniki_d",
        "Pogoda IMGW"        = "pogoda",
        "Kalendarz"          = "kalendarz",
        "Po połączeniu"      = "polaczone"
      ), selected = "liczniki_h")
    ),
    lc_variants("ch6_merge", ch6_merge_views)
  ),

  lc_p("Między tabelami źródłowymi a wynikową są cztery kroki. Każdy z nich
    trzeba zapisać w skrypcie albo w opisie przygotowania danych."),

  tags$ol(
    tags$li(b_("Agregacja."), " Pomiary godzinowe z liczników sumujemy do dni. Obok sumy zapisujemy, ile liczników działało, bo dzień z jednym niedziałającym licznikiem nie jest porównywalny z pozostałymi."),
    tags$li(b_("Wspólny klucz."), " Tabele łączymy po kolumnie, która w każdej z nich znaczy to samo. Tu jest to data, ale w danych IMGW trzeba ją najpierw złożyć z kolumn rok, miesiąc i dzień."),
    tags$li(b_("Łączenie."), " Zaczynamy od pełnej listy dni z badanego okresu i dołączamy do niej kolejne tabele. Dzięki temu dzień, którego brakuje w jednym ze źródeł, zostaje w zbiorze z brakiem danych, zamiast zniknąć bez śladu."),
    tags$li(b_("Kontrola."), " Po połączeniu sprawdzamy liczbę wierszy (1096 dni), liczbę braków w każdej kolumnie i kilka wierszy porównujemy ręcznie z plikami źródłowymi.")
  ),

  lc_warn("Pułapka",
    "Połączenie dwóch tabel po kluczu, który nie jest jednoznaczny, mnoży
     wiersze. Gdyby grupa połączyła pomiary godzinowe z danymi dobowymi
     przed agregacją, każdy dzień pogody powtórzyłby się 72 razy, a średnia
     temperatura liczona z takiego zbioru wyglądałaby poprawnie, choć
     zbiór byłby zły. Dlatego najpierw agregujemy, a potem łączymy."
  ),

  lc_h2("ch6-sec-04", "Sezonowość i kalendarz"),

  lc_p("Robocza hipoteza grupy brzmi: „w cieplejsze dni jeździ więcej osób”.
    Na danych z całego roku potwierdzi się niemal na pewno, ale nie
    z powodu samej temperatury. Latem jest ciepło, dzień jest długi,
    trwają wakacje i sezon turystyczny; zimą jest odwrotnie. Regularne
    powtarzanie się wzorca w tym samym okresie roku to ",
    gloss("sezonowość", "sezonowość"), ". Pora roku wiąże się zarówno
    z temperaturą, jak i z liczbą przejazdów, więc jest zmienną
    zakłócającą."),

  pg_fig_season,

  lc_p("Drugim źródłem zakłóceń jest kalendarz. W dni robocze rowerem dojeżdża
    się do pracy i na uczelnię, w weekendy jeździ się rekreacyjnie. Jeśli
    w zbiorze jest więcej deszczowych sobót niż deszczowych wtorków,
    porównanie dni deszczowych z suchymi pomiesza wpływ deszczu z wpływem
    dnia tygodnia. Dlatego w połączonej tabeli z Ryc. 6.2 są trzy zmienne
    kalendarzowe: miesiąc, dzień tygodnia i informacja, czy dzień był wolny
    od pracy. Tydzień majowy w podglądzie pokazuje, dlaczego to ważne:
    cztery z siedmiu dni były wolne, a liczba przejazdów w te dni była
    o połowę niższa niż we wtorek i czwartek."),

  lc_note("Zasada", rule = TRUE,
    "W danych zebranych w czasie hipotezę o czynniku zmieniającym się
     z dnia na dzień (pogoda) sprawdzamy, porównując dni podobne pod
     względem pory roku i kalendarza."
  ),

  lc_h2("ch6-sec-05", "Karta projektu"),

  figure_panel(
    label = "Ryc. 6.4",
    title = "Karta projektu: ruch rowerowy i pogoda",
    pg_karta(c(
      temat        = "Jak opad, temperatura i wiatr wiążą się z dzienną liczbą przejazdów rowerowych w mieście, po uwzględnieniu pory roku i kalendarza.",
      zrodlo       = "Dane z liczników rowerowych z miejskiego portalu otwartych danych (adres, licencja i data pobrania do wpisania); dane dobowe IMGW ze stacji synoptycznej (danepubliczne.imgw.pl).",
      jednostka    = "Dzień w latach 2022–2024 (1096 dni przed usunięciem dni z awarią liczników).",
      zmienne      = "Wszystkie kolumny tabeli z Ryc. 6.2. Zmienna zależna: przejazdy (ilościowa, suma dzienna) i liczba aktywnych liczników (do kontroli braków). Pogoda: temperatura średnia i maksymalna (°C), opad (mm oraz dzień z opadem lub bez), wiatr (m/s), zachmurzenie (oktanty), usłonecznienie (h). Kalendarz: miesiąc, dzień tygodnia, dzień wolny, powód dnia wolnego.",
      pytania      = "1. Czy w dni z opadem jest mniej przejazdów? 2. Czy związek z temperaturą utrzymuje się w obrębie miesięcy? 3. Czy spadek ruchu w dni z opadem jest większy w weekendy niż w dni robocze?",
      hipotezy     = "H1: w dni z opadem liczba przejazdów jest niższa niż w dni bez opadu, także w porównaniu dni roboczych z tego samego miesiąca. H2: wyższa temperatura współwystępuje z większą liczbą przejazdów w obrębie miesięcy. H3: spadek liczby przejazdów w dni z opadem jest procentowo większy w weekendy niż w dni robocze.",
      plan         = "H1: wykres pudełkowy w podziale na miesiące, test Manna-Whitneya w obrębie pór roku, regresja z miesiącem i dniem tygodnia. H2: wykres rozrzutu z kolorem miesiąca, regresja wieloraka. H3: regresja z interakcją opadu i dnia wolnego.",
      ograniczenia = "Kolejne dni nie są niezależne (autokorelacja); liczniki stoją w wybranych miejscach i nie mierzą całego ruchu; pogoda z jednej stacji; zmiany infrastruktury w czasie (nowe drogi rowerowe)."
    ), label = "Karta projektu: ruch rowerowy i pogoda")
  ),

  lc_p("Pytanie 3 wymaga ", gloss("interakcja", "interakcji"), " i jest
    najtrudniejsze. Jeśli analiza okaże się zbyt złożona, grupa może z niego
    zrezygnować bez utraty spójności projektu, bo pytania 1 i 2 odpowiadają
    na cel samodzielnie. Taką decyzję warto przewidzieć w karcie jako
    ryzyko."),

  lc_chapter_next("07", "Polecenie dla modelu językowego i weryfikacja źródeł",
    "Jak korzystać ze sztucznej inteligencji przy szukaniu tematu i danych.",
    "ch7")
))
