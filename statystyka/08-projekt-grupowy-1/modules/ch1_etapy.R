# ============================================================================
# Rozdział 1: Etapy projektu grupowego i karta projektu
# ============================================================================

ch1_ui <- lecture_chapter(id = "ch1", num = "1", title = "Etapy projektu i karta projektu", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 01 · Projekt grupowy",
    num    = "01",
    title  = "Etapy projektu grupowego i karta projektu",
    lead   = "O jakości projektu w dużej mierze decyduje jego pierwsza część:
              wybór tematu, który zespół rozumie, zbioru danych i hipotez. Jej wynikiem jest karta
              projektu, czyli jedna strona, która mówi, co badamy, na jakich
              danych i jak zamierzamy to sprawdzić."
  ),

  lc_h2("ch1-sec-01", "Sześć etapów projektu"),

  lc_p("Zacznijmy od końca. Na ostatnich zajęciach każda grupa pokazuje
    wyniki i odpowiada na pytania prowadzącego. Oto jedno z takich pytań,
    z obrony projektu o pingwinach z Antarktydy."),

  pg_fig_defense(ryc(1)),

  lc_p("Na to pytanie nie odpowiada ani test, ani wykres. Odpowiada wiedza
    o zjawisku, którą grupa zdobywa, zanim zacznie liczyć: przy wyborze
    tematu i danych. Dlatego pierwsza część projektu jest najważniejsza."),

  lc_p("Konkretne pytanie o wyspę jest dobrym punktem wyjścia, ale nie
    całym projektem. Za nim stoi pytanie ogólniejsze: od czego właściwie
    zależy masa pingwina? Gatunek, płeć, budowa ciała i pożywienie to
    kolejne aspekty tego samego zjawiska. Projekt, który sprawdza dwa albo
    trzy takie porównania bez tego szerszego obrazu, odpowiada na pytania,
    ale nie wyjaśnia zjawiska."),

  if (in_a) lc_p("Cofnijmy się teraz do początku pracy tego zespołu. Będziemy
    mu towarzyszyć od pierwszego pomysłu do gotowej karty projektu. Które
    z jego przypuszczeń się potwierdziły, pokaże wykład „Projekt grupowy II”."),

  lc_p("Projekt grupowy przechodzi tę samą drogę co każda analiza danych,
    z jedną różnicą: pytanie i dane wybieracie sami. Grupa wybiera temat,
    znajduje zbiór danych, formułuje hipotezy, wykonuje
    analizę, przygotowuje prezentację, a na ostatnich zajęciach broni
    wyników przed prowadzącym i resztą roku."),

  figure_panel(
    label = ryc(1),
    title = "Etapy projektu grupowego",
    pg_stage_map()
  ),

  lc_p("Ten wykład dotyczy wyłącznie trzech pierwszych etapów. Analiza
    i prezentacja korzystają z narzędzi, które już znacie: opisu danych
    (wykład 01), związków dwóch zmiennych (wykład 02), testów (wykład 05)
    i regresji (wykład 07). Tych narzędzi nie da się jednak sensownie użyć,
    jeśli temat jest zbyt ogólny, dane nie zawierają potrzebnych zmiennych
    albo hipotezy powstały dopiero po obejrzeniu wyników."),

  lc_h2("ch1-sec-02", "Karta projektu"),

  lc_p("Wynikiem pierwszej części jest karta projektu. To krótki dokument,
    w którym grupa zapisuje decyzje, zanim zacznie liczyć. Karta pełni dwie
    funkcje. Po pierwsze, pozwala prowadzącemu wcześnie wychwycić temat,
    którego nie da się zrealizować na wybranych danych. Po drugie, chroni
    grupę przed dopasowywaniem pytań do wyników: hipotezy zapisane przed
    analizą są później punktem odniesienia na obronie."),

  figure_panel(
    label = ryc(1),
    title = "Pola karty projektu",
    tags$div(class = "pg-karta-hover",
    pg_karta(c(
      temat        = "Krótko: jakie zjawisko badamy i czego chcemy się dowiedzieć.",
      zrodlo       = "Kto zebrał dane, gdzie są dostępne (adres), na jakiej licencji, z jakiego okresu.",
      jednostka    = "Co jest jednym wierszem tabeli i ile jest wierszy.",
      zmienne      = "Zmienne potrzebne do hipotez, z typem (wykład 01) i jednostką pomiaru.",
      pytania      = "Pytania podporządkowane celowi; ich liczba zależy od tematu i od tego, co zespół zauważy w danych.",
      hipotezy     = "Do każdego pytania badawczego hipotezy, które planujecie sprawdzić, by móc odpowiedzieć na to pytanie; wystarczy zwykłe zdanie, które wskazuje konkretne zmienne.",
      plan         = "Dla każdej hipotezy: które zmienne zestawiamy, co z czym porównujemy i jakim wykresem to pokażemy.",
      ograniczenia = "Czego dane nie mierzą, jakie są braki i alternatywne wyjaśnienia."
    ))),
    pg_download("karta-projektu.docx", "Pobierz kartę projektu (Word)")
  ),

  if (in_a) lc_p("W kolejnych rozdziałach zespół od pingwinów wypełnia tę
    kartę pole po polu. W rozdziale 2 wybiera temat i zbiór danych,
    w rozdziale 3 zapisuje pytania i hipotezy, w rozdziale 4 plan
    i ograniczenia. Rozdział 5 pokazuje dwa kłopoty z danymi, których ten
    zespół nie miał, a które zdarzają się często. Rozdział 6 opisuje, jak
    korzystać z modelu językowego przy szukaniu danych."),

  if (in_b) lc_p("Rozdziały 2–4 omawiają pola karty po kolei: temat i źródło
    danych, pytania i hipotezy, plan i ograniczenia. Rozdziały 5–7 pokazują
    trzy projekty, każdy opowiedziany w tej samej kolejności: pomysł, dane,
    trudność, pytania i hipotezy, karta. Rozdział 8 opisuje, jak korzystać
    z modelu językowego przy szukaniu danych."),

  lc_note("Zasada", rule = TRUE,
    "Najpierw karta, potem analiza. Zmiana hipotezy po obejrzeniu danych
     jest dopuszczalna, ale trzeba ją zapisać i uzasadnić."
  ),

  lc_chapter_next("02", "Temat projektu i kryteria wyboru zbioru danych",
    "Jak wybrać temat, który zespół rozumie, i po czym poznać, że zbiór nadaje się do projektu.",
    "ch2")
))
