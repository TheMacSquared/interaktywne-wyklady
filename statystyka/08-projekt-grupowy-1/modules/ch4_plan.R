# ============================================================================
# Rozdział 4: Wstępny plan analizy
# ============================================================================

ch4_map <- data.frame(
  porownanie = c(
    "Różnica między grupami",
    "Związek dwóch zmiennych ilościowych",
    "Związek dwóch cech jakościowych"
  ),
  zmienne = c(
    "zmienna ilościowa i zmienna jakościowa, która dzieli obserwacje na grupy",
    "dwie zmienne ilościowe",
    "dwie zmienne jakościowe"
  ),
  przyklad = c(
    "czas do adopcji psów małych, średnich i dużych",
    "wiek psa i czas do adopcji",
    "tryb kursu i to, czy kursant go ukończył"
  ),
  wykres = c("wykres pudełkowy", "wykres rozrzutu", "wykres słupkowy procentów"),
  stringsAsFactors = FALSE
)

ch4_ui <- lecture_chapter(id = "ch4", num = "4", title = "Wstępny plan analizy", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 04 · Plan",
    num    = "04",
    title  = "Wstępny plan analizy",
    lead   = "Wstępny plan analizy mówi ogólnie, jak grupa chce odpowiedzieć na
              swoje pytania: które zmienne zestawi, co z czym porówna i jak to
              pokaże. Powstaje razem z hipotezami, gdy z ogólnego pytania
              wyrasta kilka konkretnych. Wybór metod przychodzi później, przy
              analizie."
  ),

  pg_stage_map(current = 3),

  lc_h2("ch4-sec-01", "Pytanie ogólne i hipotezy szczegółowe"),

  lc_p("Projekt zwykle zaczyna się od jednego ogólnego pytania, na przykład
    „od czego zależy, jak długo pies czeka na adopcję?”. Na tak postawione
    pytanie nie da się odpowiedzieć jednym porównaniem. Zespół rozkłada je
    więc na kilka hipotez, z których każda wskazuje konkretne zmienne.
    Pomaga w tym znajomość tematu: kto rozumie zjawisko, ten widzi, że na
    czas oczekiwania mogą wpływać cechy samego psa, jego ogłoszenie i jego
    historia, i do każdej z tych stron stawia osobne przypuszczenie."),

  pg_fig_hypotheses,

  lc_p("Hipotez nie musi być dokładnie tyle co na rycinie. Ich liczba zależy
    od tematu i od tego, ile zespół zauważy w danych. Ważne, żeby każda była
    konkretna: wskazywała zmienne, które naprawdę są w zbiorze, i dało się
    ją sprawdzić jednym porównaniem."),

  lc_h2("ch4-sec-02", "Co zapisujemy w planie"),

  lc_p("Na tym etapie plan jest ogólny. Przy każdej hipotezie zapisujemy
    trzy rzeczy: które zmienne zestawiamy, jakiego rodzaju jest to
    porównanie i jakim wykresem je pokażemy. Rodzaj porównania wynika
    z typów zmiennych (wykład 01). Testy i miary dobierzecie przy analizie,
    gdy zobaczycie dane."),

  figure_panel(
    label = "Ryc. 4.2",
    title = "Trzy rodzaje porównań",
    lc_table(
      ch4_map,
      cols = list(
        lc_col("porownanie", "Porównanie", "row"),
        lc_col("zmienne", "Zmienne", "text"),
        lc_col("przyklad", "Przykład", "text"),
        lc_col("wykres", "Wykres", "text")
      ),
      narrow = "cards", prose = TRUE, label = "Trzy rodzaje porównań"
    )
  ),

  lc_p("W planie warto też zapisać, co jeszcze może tłumaczyć oczekiwany
    wynik. Jeśli duże psy w schronisku są częściej starsze, to różnica
    w czasie oczekiwania między psami dużymi i małymi może być w części
    różnicą wieku. Taką zmienną porównujemy wtedy w obrębie grup, na
    przykład zestawiając psy duże i małe w tym samym wieku."),

  lc_h2("ch4-sec-03", "Ograniczenia i ryzyka"),

  lc_p("Ostatnie pole karty zbiera to, czego analiza nie rozstrzygnie. Nie
    jest to przyznanie się do porażki, tylko informacja, jak czytać wyniki.
    Typowe ograniczenia to: zmienne, które mierzą pojęcie tylko pośrednio,
    braki danych w części obserwacji, brak ważnej zmiennej kontrolnej, mała
    liczba obserwacji w niektórych grupach i dane obserwacyjne, które nie
    pozwalają na wnioski przyczynowe."),

  lc_p("Ryzyko to z kolei coś, co może uniemożliwić realizację projektu:
    dane, których jeszcze nie pobraliście, łączenie tabel, które może się
    nie udać, zmienna, która okaże się prawie stała. Ryzyko warto opisać
    razem z planem awaryjnym, na przykład innym zbiorem albo inną
    jednostką obserwacji."),

  lc_recap(
    "Każda pozycja karty jest wypełniona i nie zawiera ogólników.",
    "Zbiór danych jest pobrany i otwarty, a liczba obserwacji sprawdzona.",
    "Ogólne pytanie jest rozłożone na konkretne hipotezy, a każda wskazuje zmienne z danych.",
    "Przy każdej hipotezie jest zapisane, co z czym porównujemy i jakim wykresem to pokażemy.",
    "Ograniczenia i ryzyka są zapisane.",
    label = "Lista kontrolna przed oddaniem karty"
  ),

  pgw_ch4,

  lc_chapter_next("05", "Słownik zmiennych i definicja zmiennej zależnej",
    "Kolejny przykład: projekt o adopcjach psów w schronisku.",
    "ch5")
))
