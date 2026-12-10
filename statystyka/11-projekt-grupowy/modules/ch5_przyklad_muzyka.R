# ============================================================================
# Rozdział 5: Przykład A — popularność utworów (gotowy zbiór z agregatora)
# ============================================================================

# Podgląd zbioru (wiersze wymyślone, kolumny jak w oryginale): wszystkie
# 20 kolumn, żeby było widać, ile informacji niesie jeden wiersz.
ch5_preview <- data.frame(
  track_id         = c("id_0417", "id_0417", "id_0417", "id_7734", "id_2093", "id_3388", "id_5012", "id_6120"),
  artists          = c("Mira Vale", "Mira Vale", "Mira Vale", "Mira Vale", "Szare Pola", "Anka Lis", "DJ Kolo", "Lato Trio"),
  album_name       = c("Nocne miasto", "Nocne miasto", "Nocne miasto", "Nocne miasto (wersja rozszerzona)",
                       "Szare Pola", "Cisza", "Kolo EP", "Wieczory"),
  track_name       = c("Utwór A", "Utwór A", "Utwór A", "Utwór A", "Utwór B", "Utwór C", "Utwór D", "Utwór E"),
  popularity       = c(82, 82, 82, 34, 41, 23, 57, 0),
  duration_ms      = c(201480, 201480, 201480, 201480, 268900, 334120, 175300, 245000),
  explicit         = c("False", "False", "False", "False", "False", "False", "True", "False"),
  danceability     = c(0.781, 0.781, 0.781, 0.781, 0.412, 0.268, 0.856, 0.534),
  energy           = c(0.712, 0.712, 0.712, 0.712, 0.884, 0.091, 0.640, 0.367),
  key              = c(5, 5, 5, 5, 2, 9, 1, 7),
  loudness         = c(-5.42, -5.42, -5.42, -5.42, -4.11, -21.37, -6.80, -11.20),
  mode             = c(1, 1, 1, 1, 1, 0, 1, 0),
  speechiness      = c(0.046, 0.046, 0.046, 0.046, 0.061, 0.038, 0.284, 0.031),
  acousticness     = c(0.083, 0.083, 0.083, 0.083, 0.002, 0.962, 0.155, 0.712),
  instrumentalness = c(0.000, 0.000, 0.000, 0.000, 0.004, 0.874, 0.000, 0.000),
  liveness         = c(0.114, 0.114, 0.114, 0.114, 0.327, 0.097, 0.088, 0.142),
  valence          = c(0.642, 0.642, 0.642, 0.642, 0.401, 0.081, 0.512, 0.388),
  tempo            = c(122.03, 122.03, 122.03, 122.03, 148.96, 71.42, 94.01, 104.55),
  time_signature   = c(4, 4, 4, 4, 4, 3, 4, 4),
  track_genre      = c("dance", "pop", "electro", "dance", "rock", "classical", "hip-hop", "jazz"),
  stringsAsFactors = FALSE
)

ch5_preview_cols <- list(
  lc_col("track_id", "track_id", "row"),
  lc_col("artists", "artists", "text"),
  lc_col("album_name", "album_name", "text"),
  lc_col("track_name", "track_name", "text"),
  lc_col("popularity", "popularity"),
  lc_col("duration_ms", "duration_ms"),
  lc_col("explicit", "explicit", "text"),
  lc_col("danceability", "danceability", digits = 3),
  lc_col("energy", "energy", digits = 3),
  lc_col("key", "key"),
  lc_col("loudness", "loudness", digits = 2),
  lc_col("mode", "mode"),
  lc_col("speechiness", "speechiness", digits = 3),
  lc_col("acousticness", "acousticness", digits = 3),
  lc_col("instrumentalness", "instrumentalness", digits = 3),
  lc_col("liveness", "liveness", digits = 3),
  lc_col("valence", "valence", digits = 3),
  lc_col("tempo", "tempo", digits = 2),
  lc_col("time_signature", "time_signature"),
  lc_col("track_genre", "track_genre", "text")
)

# Słownik zmiennych zbioru: rola w projekcie.
ch5_dictionary <- data.frame(
  grupa = c("Identyfikacja", "Popularność", "Opis nagrania", "Cechy dźwiękowe",
            "Cechy muzyczne", "Klasyfikacja"),
  kolumny = c(
    "track_id, artists, album_name, track_name",
    "popularity",
    "duration_ms, explicit",
    "danceability, energy, loudness, speechiness, acousticness, instrumentalness, liveness, valence",
    "key, mode, tempo, time_signature",
    "track_genre"
  ),
  opis = c(
    "Identyfikator utworu w serwisie, wykonawcy, album, tytuł.",
    "Wskaźnik 0–100 liczony przez algorytm serwisu z liczby i świeżości odtworzeń.",
    "Czas trwania w milisekundach; oznaczenie treści dla dorosłych (prawda/fałsz).",
    "Wartości 0–1 wyliczone z nagrania (głośność w dB): taneczność, energia, udział mowy, brzmienie akustyczne, udział partii instrumentalnych, nagranie na żywo, pozytywny nastrój.",
    "Tonacja (0–11), tryb (1 dur, 0 moll), tempo (uderzenia na minutę), metrum.",
    "Gatunek przypisany przez autora zbioru; ponad sto kategorii."
  ),
  rola = c(
    "Wykrywanie powtórzeń, opis próby (ilu wykonawców, ile albumów).",
    "Zmienna zależna we wszystkich hipotezach.",
    "Predyktory (H2, H3) i zmienne kontrolne.",
    "Predyktory (H1, H4), zmienne kontrolne, materiał na kolejne pytania.",
    "Predyktor (H5), opis próby.",
    "Główna zmienna kontrolna; porównania wewnątrz gatunków."
  ),
  stringsAsFactors = FALSE
)

# Ilustracja (wiersze wymyślone): ten sam utwór w kilku wierszach zbioru.
ch5_dup_rows <- data.frame(
  track_id    = c("id_0417", "id_0417", "id_0417", "id_2093"),
  track_name  = c("Utwór A", "Utwór A", "Utwór A", "Utwór B"),
  track_genre = c("dance", "pop", "electro", "rock"),
  popularity  = c(82, 82, 82, 41),
  stringsAsFactors = FALSE
)

ch5_ui <- lecture_chapter(id = "ch5", num = "5", title = "Przykład A: popularność utworów", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 05 · Przykład A · Popularność utworów na Spotify",
    num    = "05",
    title  = "Jednostka obserwacji i definicja zmiennej",
    lead   = "W gotowym zbiorze z agregatora najpierw ustalamy, co jest jednym
              wierszem i jak zdefiniowano kluczową zmienną. W zbiorze utworów
              z serwisu Spotify oba ustalenia zmieniają hipotezy, zanim
              policzymy cokolwiek."
  ),

  lc_h2("ch5-sec-01", "Pomysł grupy"),

  lc_p("Wymyślona grupa chce sprawdzić, czy muzyka, przy której łatwo
    tańczyć, jest popularniejsza. Znajduje na Kaggle i Hugging Face zbiór
    „Spotify Tracks Dataset”: ponad sto tysięcy wierszy, ponad sto gatunków
    muzycznych i około dwudziestu kolumn. Są w nim między innymi
    popularność utworu (od 0 do 100), cechy dźwiękowe policzone przez
    serwis (taneczność, energia, nastrój, tempo, każda w ustalonej skali),
    czas trwania, oznaczenie treści dla dorosłych i gatunek."),

  figure_panel(
    label = "Ryc. 5.1",
    title = "Podgląd zbioru: wszystkie kolumny, kilka wierszy (ilustracja)",
    lc_table(ch5_preview, cols = ch5_preview_cols, scroll = TRUE, sticky_first = TRUE,
             label = "Podgląd zbioru utworów")
  ),

  lc_p("Wartości w podglądzie są wymyślone, ale kolumny odpowiadają
    oryginałowi. Jeden wiersz niesie dwadzieścia informacji i każda z nich
    może się w projekcie przydać. Zanim grupa wybierze hipotezy, porządkuje
    kolumny w słowniku zmiennych i zapisuje, do czego każda grupa kolumn
    może posłużyć."),

  figure_panel(
    label = "Ryc. 5.2",
    title = "Słownik zmiennych i ich rola w projekcie",
    lc_table(
      ch5_dictionary,
      cols = list(
        lc_col("grupa", "Grupa", "row"),
        lc_col("kolumny", "Kolumny", "text"),
        lc_col("opis", "Co opisują", "text"),
        lc_col("rola", "Rola w projekcie", "text")
      ),
      narrow = "cards", prose = TRUE, label = "Słownik zmiennych"
    )
  ),

  lc_p("Zmienne, które nie trafią do żadnej hipotezy, nie są zbędne. Służą
    do opisu próby (ilu wykonawców, jakie gatunki, jak długie utwory), jako
    zmienne kontrolne przy sprawdzaniu alternatywnych wyjaśnień i jako
    materiał na pytania, które pojawią się w trakcie analizy."),

  lc_p("Zbiór spełnia na pierwszy rzut oka wszystkie kryteria z rozdziału 2:
    ma opis kolumn, dużo obserwacji i zmienne różnych typów. Grupa zaczyna
    więc od roboczej hipotezy: „taneczne utwory są popularniejsze”. Zanim
    trafi ona do karty, trzeba przeczytać dokumentację."),

  lc_h2("ch5-sec-02", "Co jest jednym wierszem"),

  lc_p("Dokumentacja wyjaśnia, że ten sam utwór może wystąpić w zbiorze
    kilka razy, na przykład jako singiel i jako utwór z albumu, a do tego
    każdy wiersz jest przypisany do jednego gatunku. Jeden popularny utwór
    może więc pojawić się w kilku gatunkach naraz. W podglądzie z Ryc. 5.1
    utwór A występuje cztery razy: trzy razy z tym samym track_id w różnych
    gatunkach i raz z innym track_id jako utwór z wersji rozszerzonej albumu,
    z inną popularnością. Tabela poniżej wybiera z podglądu tylko kolumny
    potrzebne do zauważenia problemu."),

  figure_panel(
    label = "Ryc. 5.3",
    title = "Ten sam utwór w kilku wierszach (ilustracja)",
    lc_table(
      ch5_dup_rows,
      cols = list(
        lc_col("track_id", "track_id", "row"),
        lc_col("track_name", "Utwór", "text"),
        lc_col("track_genre", "Gatunek", "text"),
        lc_col("popularity", "Popularność")
      ),
      label = "Powtórzone wiersze"
    )
  ),

  lc_p("Gdyby grupa policzyła średnią popularność bez usunięcia powtórzeń,
    utwór A liczyłby się trzy razy. Popularne utwory, które często trafiają
    do kilku gatunków, zawyżyłyby średnią, a obserwacje nie byłyby od siebie
    niezależne. Grupa musi zdecydować, co jest ",
    gloss("jednostka obserwacji", "jednostką obserwacji"), ": utwór (wtedy
    każdy track_id zostaje raz, a gatunek trzeba przypisać według reguły)
    czy utwór w gatunku (wtedy porównujemy wyłącznie wewnątrz gatunków)."),

  lc_h2("ch5-sec-03", "Co mierzy popularność"),

  lc_p("Popularność nie jest liczbą odtworzeń. Według dokumentacji to wskaźnik
    od 0 do 100 liczony przez algorytm serwisu głównie na podstawie liczby
    odtworzeń i tego, jak niedawno miały miejsce. Utwór, który był
    przebojem dziesięć lat temu, może mieć dziś niską popularność. Podobnie
    taneczność nie jest oceną ludzi, tylko wartością policzoną przez
    algorytm z nagrania."),

  lc_p("Hipoteza musi więc mówić o tym, co zmienne naprawdę mierzą. Zamiast
    „taneczne utwory są popularniejsze” grupa pisze o bieżącej popularności
    w serwisie i o tanecznej cesze wyznaczonej przez algorytm. To nie jest
    kosmetyka: wniosek o „przebojowości” byłby wnioskiem o pojęciu, którego
    zbiór nie mierzy."),

  lc_warn("Pułapka",
    "Dokumentacja nie opisuje dokładnie, w jaki sposób wybrano utwory do
     zbioru. Zbiór nie jest losową próbą wszystkich utworów w serwisie,
     a liczebności gatunków nie odpowiadają ich udziałowi w słuchaniu.
     Wyniki dotyczą więc utworów w tym zbiorze, a to ograniczenie trzeba
     zapisać w karcie."
  ),

  lc_h2("ch5-sec-04", "Karta projektu"),

  lc_p("Po przeczytaniu dokumentacji grupa wypełnia kartę. Każda hipoteza
    ma to samo alternatywne wyjaśnienie: gatunek. Muzyka pop jest zarazem
    taneczna i popularna, więc związek taneczności z popularnością w całym
    zbiorze może być w dużej części różnicą między gatunkami."),

  figure_panel(
    label = "Ryc. 5.4",
    title = "Karta projektu: popularność utworów",
    pg_karta(c(
      temat        = "Jakie cechy utworu współwystępują z jego bieżącą popularnością w serwisie Spotify.",
      zrodlo       = "Spotify Tracks Dataset (Kaggle, Hugging Face), dane pobrane z interfejsu serwisu przez autora zbioru; licencja i data pobrania do wpisania.",
      jednostka    = "Utwór (po usunięciu powtórzeń track_id); liczba utworów do ustalenia po czyszczeniu.",
      zmienne      = "Wszystkie 20 kolumn opisane w słowniku zmiennych (Ryc. 5.2). Zmienna zależna: popularność (ilościowa, 0–100). Predyktory: taneczność, energia, akustyczność, nastrój (ilościowe, 0–1), czas trwania (ilościowa, s), oznaczenie explicit (jakościowa, 2 kategorie), tryb dur/moll (jakościowa, 2 kategorie). Zmienne kontrolne: gatunek (jakościowa, ponad sto kategorii), czas trwania, energia. Opis próby: wykonawcy, albumy, tonacja, tempo, metrum.",
      pytania      = "1. Czy taneczność wiąże się z popularnością? 2. Czy utwory z oznaczeniem explicit są popularniejsze? 3. Czy długie utwory są mniej popularne? 4. Czy utwory akustyczne są mniej popularne od elektronicznych w tych samych gatunkach? 5. Czy utwory w tonacji durowej różnią się popularnością od utworów w tonacji molowej? 6. Które cechy dźwiękowe razem najlepiej przewidują popularność?",
      hipotezy     = "H1: wyższa taneczność współwystępuje z wyższą popularnością, także w obrębie gatunków. H2: utwory z oznaczeniem explicit mają wyższą medianę popularności. H3: utwory dłuższe niż 5 minut mają niższą popularność niż pozostałe. H4: wyższa akustyczność współwystępuje z niższą popularnością w obrębie gatunków. H5: utwory w tonacji durowej mają wyższą medianę popularności niż utwory w tonacji molowej. H6: w modelu z gatunkiem taneczność i energia pozostają związane z popularnością.",
      plan         = "H1: wykres rozrzutu, korelacja Spearmana, regresja z gatunkiem jako zmienną kontrolną. H2: wykres pudełkowy, test Manna-Whitneya. H3: wykres pudełkowy, test Manna-Whitneya albo t Welcha. H4: wykres rozrzutu w podziale na gatunki, korelacja Spearmana wewnątrz gatunków. H5: wykres pudełkowy, test Manna-Whitneya, wielkość efektu. H6: regresja wieloraka z gatunkiem, porównanie współczynników.",
      ograniczenia = "Popularność to wskaźnik algorytmu zależny od czasu; cechy dźwiękowe są wyliczone, nie ocenione przez słuchaczy; sposób wyboru utworów nieopisany; gatunek przypisany przez autora zbioru."
    ), label = "Karta projektu: popularność utworów")
  ),

  lc_more("Dlaczego H1 mówi o związku „także w obrębie gatunków”",
    lc_p("Bez tego dopisku hipoteza potwierdziłaby się nawet wtedy, gdyby
      w każdym gatunku z osobna związku nie było, a cały efekt wynikał
      z tego, że gatunki taneczne są średnio popularniejsze. Dopisek
      zmusza do analizy, która rozdziela oba wyjaśnienia: porównania
      wewnątrz gatunków albo modelu z gatunkiem jako zmienną kontrolną
      (wykład 07).")
  ),

  lc_chapter_next("06", "Łączenie źródeł danych, klucz i jednostka obserwacji",
    "Drugi przykład: projekt, który sam buduje zbiór z dwóch źródeł.",
    "ch6")
))
