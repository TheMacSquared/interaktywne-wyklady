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
    "masa pingwinów trzech gatunków",
    "długość płetwy i masa",
    "gatunek i wyspa"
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

  lc_p("Projekt zwykle zaczyna się od jednego ogólnego pytania,
    u nas: „od czego zależy, ile waży pingwin?”. Na tak postawione pytanie
    nie da się odpowiedzieć jednym porównaniem, dlatego zespół rozłożył je
    na pięć hipotez. Teraz do każdej dopisuje zmienne, porównanie i wykres."),

  pg_compare("4.1", "Rycina", pg_fig_hypotheses),

  lc_p("Liczba hipotez zależy od tematu i od tego, ile zespół zauważy
    w danych. Ważne, żeby każda była konkretna: wskazywała zmienne, które
    naprawdę są w zbiorze, i dało się ją sprawdzić jednym porównaniem."),

  lc_h2("ch4-sec-02", "Co zapisujemy w planie"),

  lc_p("Na tym etapie plan jest ogólny. Przy każdej hipotezie zapisujemy
    trzy rzeczy: które zmienne zestawiamy, jakiego rodzaju jest to
    porównanie i jakim wykresem je pokażemy. Rodzaj porównania wynika
    z typów zmiennych (wykład 01). Testy i miary dobierzecie przy analizie,
    gdy zobaczycie dane."),

  pg_compare("4.2", "Rycina", function(label, variant) figure_panel(
      label = label,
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
    )),

  lc_p("W planie warto też zapisać, co jeszcze może tłumaczyć oczekiwany
    wynik. Zespół podejrzewał, że na wyspach mogą żyć różne gatunki.
    Sprawdza to w zbiorze, jeszcze bez patrzenia na masę."),
  pg_compare("4.3", "Rycina", pgw_fig_islands),
  lc_p("Podejrzenie było słuszne. Jeśli wyspy różnią się masą ptaków, to może
    to być różnica gatunków. Zespół zapisuje więc w planie, że porówna
    wyspy także w obrębie jednego gatunku."),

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

  lc_p("Zespół dopisuje do karty dwa ostatnie pola. Karta jest gotowa, mieści
    się na jednej stronie i nie zawiera żadnego wyniku. Z tą kartą zespół
    wróci w wykładzie „Projekt grupowy II”."),
  pg_compare("4.4", "Karta projektu", function(label, variant) figure_panel(label = label, title = "Gotowa karta projektu o pingwinach",
      if (variant == "B") pg_fold_card(pgw_karta_values, 4) else
        pg_karta(pgw_karta_values, label = "Karta projektu: pingwiny Palmera"))),

  lc_recap(
    "Każda pozycja karty jest wypełniona i nie zawiera ogólników.",
    "Zbiór danych jest pobrany i otwarty, a liczba obserwacji sprawdzona.",
    "Ogólne pytanie jest rozłożone na konkretne hipotezy, a każda wskazuje zmienne z danych.",
    "Przy każdej hipotezie jest zapisane, co z czym porównujemy i jakim wykresem to pokażemy.",
    "Ograniczenia i ryzyka są zapisane.",
    label = "Lista kontrolna przed oddaniem karty"
  ),

  lc_chapter_next("05", "Definicja zmiennej zależnej i łączenie tabel",
    "Dwa kłopoty z danymi, na które trafiły inne zespoły.", "ch5")
))
