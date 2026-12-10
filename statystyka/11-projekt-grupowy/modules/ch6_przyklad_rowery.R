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

  lc_h2("ch6-sec-03", "Sezonowość i kalendarz"),

  lc_p("Robocza hipoteza grupy brzmi: „w cieplejsze dni jeździ więcej osób”.
    Na danych z całego roku potwierdzi się niemal na pewno, ale nie
    z powodu samej temperatury. Latem jest ciepło, dzień jest długi,
    trwają wakacje i sezon turystyczny; zimą jest odwrotnie. Regularne
    powtarzanie się wzorca w tym samym okresie roku to ",
    gloss("sezonowość", "sezonowość"), ". Pora roku wiąże się zarówno
    z temperaturą, jak i z liczbą przejazdów, więc jest zmienną
    zakłócającą."),

  lc_p("Drugim źródłem zakłóceń jest kalendarz. W dni robocze rowerem dojeżdża
    się do pracy i na uczelnię, w weekendy jeździ się rekreacyjnie. Jeśli
    w zbiorze jest więcej deszczowych sobót niż deszczowych wtorków,
    porównanie dni deszczowych z suchymi pomiesza wpływ deszczu z wpływem
    dnia tygodnia. Grupa dodaje więc do zbioru trzy zmienne: miesiąc, dzień
    tygodnia i informację, czy dzień był wolny od pracy."),

  lc_note("Zasada", rule = TRUE,
    "W danych zebranych w czasie hipotezę o czynniku zmieniającym się
     z dnia na dzień (pogoda) sprawdzamy, porównując dni podobne pod
     względem pory roku i kalendarza."
  ),

  lc_h2("ch6-sec-04", "Karta projektu"),

  figure_panel(
    label = "Ryc. 6.2",
    title = "Karta projektu: ruch rowerowy i pogoda",
    pg_karta(c(
      temat        = "Jak opad, temperatura i wiatr wiążą się z dzienną liczbą przejazdów rowerowych w mieście, po uwzględnieniu pory roku i kalendarza.",
      zrodlo       = "Dane z liczników rowerowych z miejskiego portalu otwartych danych (adres, licencja i data pobrania do wpisania); dane dobowe IMGW ze stacji synoptycznej (danepubliczne.imgw.pl).",
      jednostka    = "Dzień w latach 2022–2024 (1096 dni przed usunięciem dni z awarią liczników).",
      zmienne      = "przejazdy (ilościowa, suma dzienna z liczników działających przez cały okres), temperatura średnia (ilościowa, °C), opad (ilościowa, mm, i jakościowa: dzień z opadem lub bez), wiatr (ilościowa, m/s), miesiąc, dzień tygodnia, dzień wolny (jakościowe).",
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
