# ============================================================================
# Rozdział 4: Wstępny plan analizy
# ============================================================================

ch4_map <- data.frame(
  zmienne = c(
    "Ilościowa i jakościowa o dwóch kategoriach",
    "Ilościowa i jakościowa o trzech lub więcej kategoriach",
    "Dwie jakościowe",
    "Dwie ilościowe",
    "Ilościowa zależna i kilka predyktorów",
    "Zależna o wartościach 0/1 i kilka predyktorów"
  ),
  porownanie = c(
    "różnica średnich albo median",
    "różnice średnich między grupami",
    "tabela krzyżowa, procenty wierszowe",
    "kierunek i siła związku",
    "związek z uwzględnieniem innych zmiennych",
    "szanse zdarzenia w grupach"
  ),
  wykres = c(
    "wykres pudełkowy",
    "wykres pudełkowy",
    "wykres słupkowy procentów",
    "wykres rozrzutu",
    "wykres rozrzutu, wykres współczynników",
    "wykres słupkowy odsetków"
  ),
  metoda = c(
    "test t Welcha albo test Manna-Whitneya; d Cohena",
    "ANOVA Welcha albo test Kruskala-Wallisa; test post hoc",
    "test χ² niezależności; V Craméra",
    "korelacja Pearsona albo Spearmana; regresja prosta",
    "regresja wieloraka",
    "regresja logistyczna; iloraz szans"
  ),
  wyklad = c("02, 05, 06", "05, 06, 09", "02, 05, 09", "02, 07", "07, 09", "09"),
  stringsAsFactors = FALSE
)

ch4_ui <- lecture_chapter(id = "ch4", num = "4", title = "Wstępny plan analizy", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 04 · Plan",
    num    = "04",
    title  = "Wstępny plan analizy",
    lead   = "Wstępny plan analizy przypisuje każdej hipotezie zmienne,
              porównanie, wykres i metodę. O wyborze metody decydują typy
              zmiennych, więc dobry plan powstaje dopiero wtedy, gdy wiadomo,
              co dokładnie jest w danych."
  ),

  pg_stage_map(current = 3),

  lc_h2("ch4-sec-01", "Typy zmiennych wyznaczają metodę"),

  lc_p("Plan nie musi być ostateczny, ale musi być konkretny. Dla każdej
    hipotezy wskazujemy ", gloss("zmienna zależna", "zmienną zależną"),
    ", zmienną, z którą ją porównujemy, ich typy, sposób pokazania związku
    na wykresie i metodę, która pozwoli ocenić, czy różnica lub związek
    nie wynikają z przypadku. Tabela zbiera najczęstsze sytuacje
    i wskazuje wykłady, w których te narzędzia omawialiśmy."),

  figure_panel(
    label = "Ryc. 4.1",
    title = "Od typów zmiennych do metody",
    lc_table(
      ch4_map,
      cols = list(
        lc_col("zmienne", "Zmienne", "row"),
        lc_col("porownanie", "Co porównujemy", "text"),
        lc_col("wykres", "Wykres", "text"),
        lc_col("metoda", "Metoda", "text"),
        lc_col("wyklad", "Wykład", "text")
      ),
      narrow = "cards", prose = TRUE, label = "Od typów zmiennych do metody"
    )
  ),

  lc_p("Wybór między wersją parametryczną a nieparametryczną (na przykład
    między testem t Welcha a testem Manna-Whitneya) zależy od rozkładu
    danych i można go odłożyć do analizy. W planie wystarczy zapisać obie
    możliwości i kryterium wyboru (wykład 06)."),

  lc_h2("ch4-sec-02", "Plan dla jednej hipotezy"),

  lc_p("Każda hipoteza z karty dostaje w planie pięć elementów. Na przykład
    dla hipotezy z rozdziału 3 o lekarzach i zgonach niemowląt w powiatach:"),

  lc_table(
    data.frame(
      element = c("Hipoteza", "Zmienne", "Porównanie i wykres", "Metoda", "Zmienne kontrolne"),
      tresc = c(
        "Powiaty z większą liczbą lekarzy na 10 tys. mieszkańców mają niższy współczynnik zgonów niemowląt.",
        "Liczba lekarzy na 10 tys. mieszkańców (ilościowa) i zgony niemowląt na 1000 urodzeń żywych (ilościowa).",
        "Kierunek i siła związku; wykres rozrzutu z rozróżnieniem powiatów ziemskich i grodzkich.",
        "Korelacja Spearmana, bo rozkład zgonów niemowląt w małych powiatach jest silnie skośny; potem regresja wieloraka.",
        "Typ powiatu (w miastach na prawach powiatu jest więcej lekarzy, bo są tam szpitale), wynagrodzenie."
      ),
      stringsAsFactors = FALSE
    ),
    cols = list(
      lc_col("element", "Element planu", "row"),
      lc_col("tresc", "Treść", "text")
    ),
    narrow = "cards", prose = TRUE, label = "Plan dla jednej hipotezy"
  ),

  lc_p("Ostatni wiersz jest najważniejszy. Lekarze pracują tam, gdzie są
    szpitale, a szpitale są głównie w miastach. Jeśli w miastach z innych
    powodów, na przykład z powodu wyższych dochodów, zgonów niemowląt jest
    mniej, prosta korelacja pokaże związek, który w części albo w całości
    wynika z typu powiatu. Ten mechanizm
    znamy z przykładu szkół w Kalifornii (wykład 09, rozdział 1)."),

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
    razem z planem awaryjnym, na przykład innym rokiem danych albo innym
    poziomem agregacji."),

  lc_recap(
    "Każda pozycja karty jest wypełniona i nie zawiera ogólników.",
    "Zbiór danych jest pobrany i otwarty, a liczba obserwacji sprawdzona.",
    "Każde pytanie jest konkretne, a każda hipoteza wskazuje zmienne z danych i ma alternatywne wyjaśnienie.",
    "Każda hipoteza ma przypisany wykres i metodę.",
    "Ograniczenia i ryzyka są zapisane.",
    label = "Lista kontrolna przed oddaniem karty"
  ),

  lc_chapter_next("05", "Jednostka obserwacji i definicja zmiennej",
    "Pierwszy przykład: projekt o popularności utworów muzycznych.",
    "ch5")
))
