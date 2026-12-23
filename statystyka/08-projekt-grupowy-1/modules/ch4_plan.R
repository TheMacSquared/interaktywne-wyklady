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
  przyklad = if (in_a) c(
    "masa pingwinów trzech gatunków",
    "długość płetwy i masa",
    "gatunek i wyspa"
  ) else c(
    "współczynnik zgonów w powiatach ziemskich i grodzkich",
    "liczba lekarzy i współczynnik zgonów",
    "typ powiatu i to, czy działa w nim szpital"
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

  if (in_a) lc_p("Projekt zwykle zaczyna się od jednego ogólnego pytania,
    u nas: „od czego zależy, ile waży pingwin?”. Na tak postawione pytanie
    nie da się odpowiedzieć jednym porównaniem, dlatego zespół rozłożył je
    na pięć hipotez. Teraz do każdej dopisuje zmienne, porównanie i wykres."),

  if (in_a) pg_fig_hypotheses(ryc(4), "pingwiny"),

  if (in_b) lc_p("Projekt zwykle zaczyna się od jednego ogólnego pytania, na
    przykład „od czego zależy stan zdrowia mieszkańców powiatów?”. Na tak
    postawione pytanie nie da się odpowiedzieć jednym porównaniem. Zespół
    rozkłada je więc na kilka hipotez, z których każda wskazuje konkretne
    zmienne. Pomaga w tym znajomość tematu: kto rozumie zjawisko, ten widzi,
    że znaczenie mogą mieć lekarze, wiek mieszkańców i ich zarobki, i do
    każdej z tych stron stawia osobne przypuszczenie."),

  lc_p("Liczba hipotez zależy od tematu i od tego, ile zespół zauważy
    w danych. Ważne, żeby każda była konkretna: wskazywała zmienne, które
    naprawdę są w zbiorze, i dało się ją sprawdzić jednym porównaniem."),

  lc_h2("ch4-sec-02", "Co zapisujemy w planie"),

  lc_p("Na tym etapie plan jest ogólny. Przy każdej hipotezie zapisujemy
    trzy rzeczy: które zmienne zestawiamy, jakiego rodzaju jest to
    porównanie i jakim wykresem je pokażemy. Rodzaj porównania wynika
    z typów zmiennych (wykład 01). Testy i miary dobierzecie przy analizie,
    gdy zobaczycie dane."),

  figure_panel(
    label = ryc(4),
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

  if (in_a) tagList(
    lc_p("W planie warto też zapisać, co jeszcze może tłumaczyć oczekiwany
      wynik. Zespół podejrzewał, że na wyspach mogą żyć różne gatunki.
      Sprawdza to w zbiorze, jeszcze bez patrzenia na masę."),
    pgw_fig_islands(ryc(4)),
    lc_p("Podejrzenie było słuszne. Jeśli wyspy różnią się masą ptaków, to może
      to być różnica gatunków. Zespół zapisuje więc w planie, że porówna
      wyspy także w obrębie jednego gatunku.")
  ),

  if (in_b) lc_p("W planie warto też zapisać, co jeszcze może tłumaczyć oczekiwany
    wynik. Jeśli powiaty z dużą liczbą lekarzy to częściej duże miasta, to
    różnica między powiatami może być w części różnicą między miastem i wsią.
    Taką zmienną uwzględniamy, porównując powiaty w obrębie grup, na przykład
    osobno grodzkie i osobno ziemskie."),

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

  if (in_a) tagList(
    lc_p("Zespół dopisuje do karty dwa ostatnie pola. Karta jest gotowa, mieści
      się na jednej stronie i nie zawiera żadnego wyniku. Z tą kartą zespół
      wróci w wykładzie „Projekt grupowy II”."),
    figure_panel(label = ryc(4), title = "Gotowa karta projektu o pingwinach",
      pg_karta(pgw_karta_values, label = "Karta projektu: pingwiny Palmera"))
  ),

  lc_recap(
    "Każda pozycja karty jest wypełniona i nie zawiera ogólników.",
    "Zbiór danych jest pobrany i otwarty, a liczba obserwacji sprawdzona.",
    "Ogólne pytanie jest rozłożone na konkretne hipotezy, a każda wskazuje zmienne z danych.",
    "Przy każdej hipotezie jest zapisane, co z czym porównujemy i jakim wykresem to pokażemy.",
    "Ograniczenia i ryzyka są zapisane.",
    label = "Lista kontrolna przed oddaniem karty"
  ),

  if (in_a) lc_chapter_next("05", "Definicja zmiennej zależnej i łączenie tabel",
    "Dwa kłopoty z danymi, na które trafiły inne zespoły.", "ch5")
  else lc_chapter_next("05", "Predyktory i alternatywne wyjaśnienie",
    "Pierwszy z trzech projektów: pingwiny Palmera.", "ch5")
))
