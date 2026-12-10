# ============================================================================
# Rozdział 5: Przykład A — popularność utworów (gotowy zbiór z agregatora)
# ============================================================================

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

  lc_p("Zbiór spełnia na pierwszy rzut oka wszystkie kryteria z rozdziału 2:
    ma opis kolumn, dużo obserwacji i zmienne różnych typów. Grupa zaczyna
    więc od roboczej hipotezy: „taneczne utwory są popularniejsze”. Zanim
    trafi ona do karty, trzeba przeczytać dokumentację."),

  lc_h2("ch5-sec-02", "Co jest jednym wierszem"),

  lc_p("Dokumentacja wyjaśnia, że ten sam utwór może wystąpić w zbiorze
    kilka razy, na przykład jako singiel i jako utwór z albumu, a do tego
    każdy wiersz jest przypisany do jednego gatunku. Jeden popularny utwór
    może więc pojawić się w kilku gatunkach naraz. Tabela pokazuje, jak
    wygląda taki przypadek (wiersze są wymyślone)."),

  figure_panel(
    label = "Ryc. 5.1",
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
    label = "Ryc. 5.2",
    title = "Karta projektu: popularność utworów",
    pg_karta(c(
      temat        = "Jakie cechy utworu współwystępują z jego bieżącą popularnością w serwisie Spotify.",
      zrodlo       = "Spotify Tracks Dataset (Kaggle, Hugging Face), dane pobrane z interfejsu serwisu przez autora zbioru; licencja i data pobrania do wpisania.",
      jednostka    = "Utwór (po usunięciu powtórzeń track_id); liczba utworów do ustalenia po czyszczeniu.",
      zmienne      = "popularność (ilościowa, 0–100), taneczność (ilościowa, 0–1), oznaczenie explicit (jakościowa, 2 kategorie), czas trwania (ilościowa, s), gatunek (jakościowa, wiele kategorii).",
      pytania      = "1. Czy taneczność wiąże się z popularnością? 2. Czy utwory z oznaczeniem explicit są popularniejsze? 3. Czy długie utwory są mniej popularne?",
      hipotezy     = "H1: wyższa taneczność współwystępuje z wyższą popularnością, także w obrębie gatunków. H2: utwory z oznaczeniem explicit mają wyższą medianę popularności. H3: utwory dłuższe niż 5 minut mają niższą popularność niż pozostałe.",
      plan         = "H1: wykres rozrzutu, korelacja Spearmana, regresja z gatunkiem jako zmienną kontrolną. H2: wykres pudełkowy, test Manna-Whitneya. H3: wykres pudełkowy, test Manna-Whitneya albo t Welcha.",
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

  lc_chapter_next("06", "Łączenie źródeł danych, agregacja i sezonowość",
    "Drugi przykład: projekt, który sam buduje zbiór z dwóch źródeł.",
    "ch6")
))
