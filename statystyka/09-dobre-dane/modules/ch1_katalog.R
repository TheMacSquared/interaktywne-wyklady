# Tab 1: Katalog — 7 typowych problemów w danych z wizualizacjami

# Wykresy i tabele dawnego serwera, składane przy budowaniu strony.
cat1_plot_gg <- function(view = NULL) {
  ggplot(cat_small, aes(x = oceny)) +
    geom_histogram(bins = 4, fill = data_bad, color = "white", alpha = 0.8) +
    geom_vline(xintercept = mean(cat_small$oceny), linetype = "dashed", color = data_reference, linewidth = 1) +
    annotate("text", x = mean(cat_small$oceny) + 0.15, y = 2.2,
             label = paste0("M = ", round(mean(cat_small$oceny), 2)), hjust = 0, size = 4.5) +
    scale_y_continuous(breaks = 0:3) +
    labs(x = "Średnia ocen", y = "Liczebność") +
    theme_upwr(base_size = 14)
}

cat2_plot_zadowolenie_gg <- function(view = NULL) {
  ggplot(cat_novar, aes(x = factor(zadowolenie))) +
    geom_bar(fill = data_bad, alpha = 0.85) +
    scale_x_discrete(limits = c("1","2","3","4","5")) +
    labs(x = "Ocena (1–5)", y = "Liczba") +
    theme_upwr(base_size = 13)
}

cat2_plot_gg <- function(view = NULL) {
  ggplot(cat_novar, aes(x = staz, y = wynagrodzenie)) +
    geom_point(size = 3, alpha = 0.6, color = data_bad) +
    scale_x_continuous(limits = c(1, 10)) +
    labs(x = "Staż pracy (lata)", y = "Wynagrodzenie (PLN)") +
    theme_upwr(base_size = 13)
}

cat3_plot_gg <- function(view = NULL) {
  if (view == "raw") {
    d <- cat_errors
    col <- data_bad
  } else {
    d <- cat_errors_clean
    col <- data_good
  }
  ggplot(d, aes(x = powierzchnia, y = cena)) +
    geom_point(size = 3, alpha = 0.7, color = data_reference) +
    geom_smooth(method = "lm", color = col, se = TRUE) +
    scale_y_continuous(labels = scales::label_number(big.mark = " ")) +
    labs(x = "Powierzchnia (m²)", y = "Cena (PLN)") +
    theme_upwr(base_size = 14)
}

cat4_plot_gg <- function(view = NULL) {
  if (view == "raw") {
    nums <- suppressWarnings(as.numeric(cat_messy$czas_nauki))
    n_ok <- sum(!is.na(nums))
    n_fail <- sum(is.na(nums))
    df <- data.frame(
      status = c("Rozpoznane\njako liczba", "Nie da się\nprzeczytać"),
      n = c(n_ok, n_fail)
    )
    ggplot(df, aes(x = status, y = n, fill = status)) +
      geom_col(width = 0.6) +
      scale_fill_manual(values = c(data_good, data_bad)) +
      geom_text(aes(label = n), vjust = -0.5, size = 6, fontface = "bold") +
      labs(x = NULL, y = "Liczba odpowiedzi") +
      theme_upwr(base_size = 14) +
      theme(legend.position = "none") +
      ylim(0, max(df$n) + 1)
  } else {
    d <- cat_messy_clean[!is.na(cat_messy_clean$czas_nauki_h), ]
    ggplot(d, aes(x = czas_nauki_h)) +
      geom_histogram(bins = 5, fill = data_good, color = "white", alpha = 0.8) +
      labs(
           
           x = "Godziny nauki/tydzień", y = "Liczebność") +
      theme_upwr(base_size = 14)
  }
}

cat5_plot_gg <- function(view = NULL) {
  miss_pct <- sapply(cat_missing[, -1], function(x) mean(is.na(x)) * 100)
  df_miss <- data.frame(variable = names(miss_pct), pct = miss_pct)

  ggplot(df_miss, aes(x = reorder(variable, -pct), y = pct)) +
    geom_col(width = 0.6, fill = data_bad) +
    geom_text(aes(label = paste0(round(pct), "%")), vjust = -0.5, size = 5, fontface = "bold") +
    labs(x = NULL, y = "% braków (NA)") +
    theme_upwr(base_size = 14) +
    ylim(0, 35)
}

cat5_matrix_gg <- function(view = NULL) dd_missing_matrix_plot(cat_missing)

cat6_plot_gg <- function(view = NULL) {
  book_colors <- c("nowy" = data_bad, "dotychczasowy" = data_primary)
  if (view == "students") {
    ggplot(cat_classes, aes(x = klasa, y = wynik, color = podrecznik)) +
      geom_jitter(width = 0.18, height = 0, size = 2, alpha = 0.7) +
      scale_color_manual(values = book_colors) +
      labs(x = "Klasa", y = "Wynik testu (pkt)", color = "Podręcznik") +
      theme_upwr(base_size = 14)
  } else {
    ggplot(cat_classes_agg, aes(x = klasa, y = sredni_wynik, color = podrecznik)) +
      geom_point(size = 5) +
      geom_text(aes(label = sprintf("%.1f", sredni_wynik)), vjust = -1.2, size = 4.5,
                fontface = "bold", show.legend = FALSE) +
      scale_color_manual(values = book_colors) +
      scale_y_continuous(limits = range(cat_classes$wynik)) +
      labs(x = "Klasa", y = "Średni wynik klasy (pkt)", color = "Podręcznik") +
      theme_upwr(base_size = 14)
  }
}

cat7_plot_gg <- function(view = NULL) {
  if (view == "events") {
    df <- data.frame(label = "Wiersze\nw tabeli", n = nrow(cat_patients_visits))
    ggplot(df, aes(x = label, y = n)) +
      geom_col(fill = data_mixed, width = 0.4) +
      geom_text(aes(label = paste0("n = ", n)), vjust = -0.5, size = 7, fontface = "bold") +
      labs(x = NULL, y = NULL) +
      ylim(0, ceiling(nrow(cat_patients_visits) * 1.15)) +
      theme_upwr(base_size = 14) +
      theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  } else {
    df <- data.frame(label = "Pacjenci\n(obserwacje)", n = nrow(cat_patients_agg))
    ggplot(df, aes(x = label, y = n)) +
      geom_col(fill = data_bad, width = 0.4) +
      geom_text(aes(label = paste0("n = ", n)), vjust = -0.5, size = 7, fontface = "bold",
                color = data_bad) +
      labs(x = NULL, y = NULL) +
      ylim(0, 40) +
      theme_upwr(base_size = 14) +
      theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  }
}

cat1_table_html <- function(view = NULL) {
  dd_data_table(cat_small,
    types = c("id", "nominalna", "ciągła", "porządkowa", "ciągła"))
}

cat2_table_html <- function(view = NULL) {
  dd_data_table(cat_novar,
    types = c("id", "porządkowa", "ciągła", "ciągła", "nominalna"))
}

cat3_table_html <- function(view = NULL) {
  raw <- view == "raw"
  d <- if (raw) cat_errors else cat_errors_clean
  # Podświetlenie podejrzanych wartości tylko w surowych danych.
  errors <- if (raw) list(
    cena = ifelse(d$cena <= 0 | d$cena > 1000000, "is-target", NA),
    powierzchnia = ifelse(d$powierzchnia > 500, "is-target", NA),
    pokoje = ifelse(d$pokoje > 10, "is-target", NA)
  )
  dd_data_table(d,
    types = c("id", "ciągła", "ciągła", "dyskretna", "nominalna"),
    cell_class = errors)
}

cat4_table_html <- function(view = NULL) {
  if (view == "raw") {
    dd_data_table(cat_messy,
      types = c("id", "tekst?!", "tekst?!", "tekst?!"))
  } else {
    dd_data_table(cat_messy_clean,
      types = c("id", "ciągła", "ciągła", "ciągła"))
  }
}

cat5_table_html <- function(view = NULL) {
  dd_data_table(cat_missing,
    types = c("id", "ciągła", "porządkowa", "ciągła", "nominalna"))
}

cat6_table_html <- function(view = NULL) {
  if (view == "students") {
    dd_data_table(cat_classes, page_size = 10,
      types = c("id", "nominalna", "nominalna", "dyskretna"))
  } else {
    dd_data_table(cat_classes_agg,
      types = c("nominalna", "nominalna", "ciągła", "dyskretna"))
  }
}

cat7_table_html <- function(view = NULL) {
  if (view == "events") {
    df_show <- cat_patients_visits
    df_show$data_wizyty <- format(df_show$data_wizyty, "%Y-%m-%d")
    dd_data_table(df_show, page_size = 10,
      types = c("id", "nominalna", "data", "ciągła"))
  } else {
    dd_data_table(cat_patients_agg, page_size = 10,
      types = c("id", "nominalna", "ciągła", "dyskretna"))
  }
}

ch1_ui <- lecture_chapter(id = "ch1", num = "1", title = "Problemy jakości danych", content = tagList(

  lc_chapter_hero(
    kicker = "Rozdział 01 · Co czyni dobry zbiór danych?",
    num    = "01",
    title  = "Problemy jakości danych",
    lead   = "Część problemów z danymi da się naprawić, ale zbyt mała próba albo
              brak zmienności przekreślają zbiór niezależnie od metody. Siedem
              typowych usterek, które potrafią zepsuć analizę: za mało danych,
              brak zmienności, błędy, niejasne zmienne, braki, brak
              niezależności i zła struktura."
  ),

  lc_h2("ch1-sec-01", "Katalog problemów w danych"),

  lc_p("Metody z wykładów 01–07 zakładały milcząco, że dane są w porządku:
    obserwacji jest dość, zmienne mają ustalone znaczenie, wartości są
    wpisane poprawnie, a każdy wiersz to osobna, niezależna obserwacja.
    W prawdziwych zbiorach każde z tych założeń może zawieść. Ten rozdział
    zbiera siedem najczęstszych problemów w jeden katalog, do którego
    będziemy się odwoływać przy ocenie ośmiu zbiorów w rozdziałach 2–9."),

  lc_p("Każdy problem opisujemy w tym samym porządku. Najpierw definicja,
    potem mały przykład pokazany na dwa sposoby: jako tabela, tak jak
    wygląda w arkuszu albo programie statystycznym, i jako wykres. Dalej
    pytamy, czym problem grozi w analizie i co można z nim zrobić. Przy
    kilku problemach przełącznik nad panelem pokazuje te same dane przed
    naprawą i po niej."),

  lc_p("Problemy nie są równie groźne. Za mało danych, brak zmienności,
    brak niezależności i zła struktura zwykle dyskwalifikują zbiór albo
    wymagają innych metod niż te z kursu. Błędy, niejasne zmienne i braki
    danych da się często naprawić, choć naprawa kosztuje czas i część
    informacji."),

  # Siedem problemów w dwóch grupach (kafelki prowadzą do sekcji)
  figure_panel(
    label = "Rycina", art = "survey",
    title = "Siedem problemów w danych",
    width_mode = "text",
    dd_problem_map()
  ),

  # --- Problem 1: Za mało danych ---
  lc_h2("ch1-sec-p1", "1", "Za mało danych"),

  lc_p("Każda statystyka policzona z próby jest tylko oszacowaniem wartości
    w populacji. Jak bardzo to oszacowanie może się mylić, mówi ",
    gloss("błąd standardowy"), ". Dla średniej jest to:"),

  # Błąd standardowy ze znacznikami
  lc_formula_steps(
    "⟦1|SE⟧ = \\frac{⟦2|s⟧}{\\sqrt{⟦3|n⟧}}",
    notes  = list("błąd standardowy", "odchylenie standardowe", "liczba obserwacji"),
    colors = c("wrzos", "wrzos", "szalwia")
  ),

  lc_p("Błąd standardowy maleje dopiero z pierwiastkiem z liczby obserwacji.
    Przy małym \\(n\\) oszacowania są tak niepewne, że prawdziwego efektu
    nie da się odróżnić od przypadkowych wahań. O zbiorze z za małą liczbą
    obserwacji mówimy, że ma za mało danych do planowanej analizy."),

  lc_p("Przykład: kolega przepytał sześcioro znajomych (cztery kobiety
    i dwóch mężczyzn) i chce ", gloss("test t", "testem t"), " sprawdzić, czy kobiety i mężczyźni
    różnią się średnią ocen. Panel pokazuje jego dane i ", gloss("histogram", "histogram"), " średnich ocen."),

  figure_panel(
    label = "Rycina",
    title = "Sześć ankiet",
    lc_linked_views(cat1_table_html(),
      lc_sf_ggplot(cat1_plot_gg(), aria = "Histogram średnich ocen sześciu ankietowanych.",
        body = lc_sf_chart(0, "1.4/1", "280px")),
      cat_small$oceny, "Wybierz wiersz lub słupek, aby wyróżnić osoby z tego samego przedziału ocen.")
  ),

  lc_p("Histogram z sześciu wartości ma cztery słupki o wysokości jednej
    do trzech obserwacji. Nie da się z niego odczytać kształtu rozkładu,
    więc nie da się też ocenić normalności, o której była mowa w wykładzie 06.
    Średnia ocen wynosi 3.92, ale 95% ", gloss("przedział ufności"), " dla niej
    rozciąga się od 3.30 do 4.53, czyli obejmuje ponad jeden pełny stopień
    oceny."),

  lc_p("Jeszcze gorzej wygląda porównanie grup. Przy czterech kobietach
    i dwóch mężczyznach ", gloss("moc testu"), " t dla średniego efektu
    (", gloss("d Cohena", "d Cohena"), " = 0.5) wynosi około 7%, a dla dużego (d = 0.8) około 11%. Nawet
    jeśli różnica w populacji istnieje, test przeoczy ją w zdecydowanej
    większości takich badań i popełni ",
    gloss("błąd drugiego rodzaju"), ". Wynik nieistotny przy tak małej
    próbie nie jest dowodem, że różnicy nie ma."),

  lc_p("Za mało danych nie da się naprawić po fakcie. Jedyne lekarstwo to
    więcej obserwacji, a ile ich potrzeba, warto oszacować przed badaniem
    na podstawie spodziewanej ", gloss("wielkość efektu", "wielkości efektu"),
    ". Dla ilustracji: żeby test t wykrył duży efekt z mocą 80%, potrzeba
    około 26 osób w każdej grupie, a dla średniego efektu około 64.
    Liczy się liczebność w każdej porównywanej grupie, nie w całym zbiorze."),

  # --- Problem 2: Brak zmienności ---
  lc_h2("ch1-sec-p2", "2", "Brak zmienności"),

  lc_p("Statystyka zajmuje się zmiennością. Korelacja i regresja pytają,
    czy różnice w jednej zmiennej idą w parze z różnicami w drugiej, a testy
    porównują grupy. Zmienna, która prawie się nie zmienia, nie niesie
    takiej informacji: jej ", gloss("odchylenie standardowe"), " jest bliskie
    zera albo niemal wszystkie obserwacje trafiają do jednej kategorii.
    Taki stan nazywamy brakiem zmienności."),

  lc_p("Przykład: firma przeprowadziła wśród pracowników działu IT ankietę
    zadowolenia, a wszyscy wiedzieli, że odpowiedzi czyta szef. W tym samym
    pliku zapisano staż pracy i wynagrodzenie. Panel pokazuje rozkład ocen
    zadowolenia i wykres rozrzutu stażu i wynagrodzenia."),

  figure_panel(
    label = "Rycina",
    title = "Ankieta zadowolenia w dziale IT",
    s08_cat2_figure()
  ),

  lc_p("Wszystkie 12 ocen zadowolenia to 4 albo 5 (trzy czwórki i dziewięć
    piątek), a niższe wartości skali nie pojawiają się wcale. Nie da się
    więc sprawdzić, co różni zadowolonych od niezadowolonych, bo tych
    drugich w danych nie ma. Podobnie ze stażem: wszyscy pracują od 2.8 do
    3.2 roku, odchylenie standardowe wynosi 0.12 roku. Wynagrodzenia
    różnią się mocno, od 3200 do 7500 PLN, ale na wykresie punkty tworzą
    pionowy pas. Korelacja stażu z wynagrodzeniem wynosi 0.20, tyle że
    opiera się na różnicach stażu rzędu kilku miesięcy i nic nie mówi
    o pracownikach z rocznym czy dziesięcioletnim stażem. Dział ma jedną
    wartość, IT, więc działów też nie porównamy."),

  lc_p("Brak zmienności grozi dwojako. Albo analiza nic nie wykaże, bo
    nie ma czego wyjaśniać, albo pokaże coś przypadkowego: nachylenie
    prostej regresji (wykład 07) szacowane na bardzo wąskim zakresie
    \\(X\\) ma ogromny błąd standardowy i łatwo je przenieść poza zakres
    danych, gdzie nie ma żadnego uzasadnienia. Tego problemu nie naprawi
    żadna metoda. Potrzebne są dane z szerszym zakresem wartości, a przy
    ankietach także warunki, w których respondenci mogą odpowiadać
    szczerze, na przykład anonimowość. Przed analizą warto sprawdzić
    zakres i odchylenie standardowe każdej zmiennej ilościowej oraz
    liczebności kategorii każdej zmiennej jakościowej."),

  # --- Problem 3: Błędy i literówki ---
  lc_h2("ch1-sec-p3", "3", "Błędy i literówki w danych"),

  lc_p("Jeśli zakres zmiennej jest szeroki, warto zapytać, czy wszystkie
    wartości są prawdziwe. Błędy i literówki w danych to wartości
    niemożliwe albo niewiarygodne, które powstały przy wpisywaniu lub
    kopiowaniu: brakujące lub nadmiarowe zera, zły znak, przesunięty
    przecinek, sklejone cyfry. Trzeba je odróżniać od prawdziwych ",
    gloss("wartość odstająca", "wartości odstających"), ", czyli obserwacji
    rzadkich, ale możliwych. Do tego rozróżnienia wrócimy w rozdziale 8."),

  lc_p("Przykład: dwanaście ogłoszeń z portalu nieruchomości skopiowanych
    do arkusza. Na pierwszy rzut oka wszystko wygląda dobrze. W surowych
    danych podejrzane komórki są podświetlone, a przełącznik pokazuje
    tabelę i wykres ceny względem powierzchni przed poprawkami i po nich."),

  figure_panel(
    label = "Rycina", art = "house",
    title = "Ogłoszenia mieszkań",
    s08_view_figure(lc_segmented("cat3_view", NULL,
        choices = c("Surowe" = "raw", "Oczyszczone" = "clean")),
      plots = list(raw = cat3_plot_gg("raw"), clean = cat3_plot_gg("clean")),
      tables = list(raw = cat3_table_html("raw"), clean = cat3_table_html("clean")),
      aria = "Cena mieszkania a powierzchnia z prostą regresji.")
  ),

  lc_p("W czterech wierszach jest pięć błędów: cena 45 PLN zamiast 450 000
    (zgubione zera), cena -300 000 (zły znak), cena 5 500 000 zamiast
    550 000 (nadmiarowe zero), powierzchnia 1200 m² zamiast 120 m²
    i 42 pokoje zamiast 4. Średnia cena w surowych danych wynosi około
    727 500 PLN, a ", gloss("mediana", "mediana"), " 375 000 PLN. Po poprawkach średnia spada do
    402 500 PLN i niemal zrównuje się z medianą (405 000 PLN). Na
    regresję błędy działają jeszcze mocniej: w surowych danych
    nachylenie prostej jest ujemne (około -270 PLN za metr kwadratowy),
    jakby większe mieszkania były tańsze. Po poprawkach nachylenie wynosi
    około +1190 PLN za metr kwadratowy. Związek pozostaje słaby
    (R² = 0.09), bo dwanaście mieszkań z różnych dzielnic to mało danych,
    ale jego kierunek jest wreszcie sensowny."),

  lc_p("Takie błędy psują wszystko, co liczy się z sumy wartości: średnią
    i odchylenie standardowe (wykład 01), korelację i regresję (wykłady
    02 i 07). Pojedynczy punkt daleko od reszty potrafi odwrócić kierunek
    prostej. Błąd można poprawić tylko wtedy, gdy wiadomo, jaka jest
    prawdziwa wartość, na przykład ze źródła danych. W przeciwnym razie
    bezpieczniej oznaczyć ją jako brak. Każdą poprawkę warto zapisać, żeby
    analizę dało się odtworzyć."),

  lc_note("Zasada", rule = TRUE,
    "Przed rozpoczęciem analizy sprawdź minimum i maksimum każdej zmiennej
    ilościowej i zapytaj, czy takie wartości są w ogóle możliwe."
  ),

  # --- Problem 4: Źle zdefiniowane zmienne ---
  lc_h2("ch1-sec-p4", "4", "Źle zdefiniowane zmienne"),

  lc_p("Żeby sprawdzić zakres zmiennej, trzeba najpierw wiedzieć, co ona
    mierzy i w jakich jednostkach. W wykładzie 01 każda zmienna miała
    jasny typ: ilościowa albo jakościowa, z ustaloną jednostką lub listą
    kategorii. Zmienna jest źle zdefiniowana, gdy tego brakuje: respondent
    sam decyduje o jednostce, skali i sposobie zapisu, więc odpowiedzi nie
    są ze sobą porównywalne."),

  lc_p("Przykład: student przygotował ankietę z pytaniami otwartymi
    o czas nauki, ocenę kursu i aktywność fizyczną. Każdy odpowiedział
    po swojemu. W surowych danych wykres pokazuje, ile odpowiedzi
    o czas nauki program statystyczny rozpozna jako liczbę, a po
    oczyszczeniu — histogram odzyskanych wartości."),

  figure_panel(
    label = "Rycina",
    title = "Ankieta z pytaniami otwartymi",
    s08_view_figure(lc_segmented("cat4_view", NULL,
        choices = c("Surowe" = "raw", "Oczyszczone" = "clean")),
      plots = list(raw = cat4_plot_gg("raw"), clean = cat4_plot_gg("clean")),
      tables = list(raw = cat4_table_html("raw"), clean = cat4_table_html("clean")),
      aria = "Odpowiedzi o czasie nauki przed i po uporządkowaniu.")
  ),

  lc_p("Z dziesięciu odpowiedzi o czas nauki tylko dwie („5” i „3”) są
    liczbami. Pozostałe to tekst: „3-4h”, „ok. 2 godziny”, „cały dzień”,
    „weekendy”. Program statystyczny nie wie, co z nimi zrobić, więc
    zmienna, która miała być ilościowa, staje się tekstowa. Ręczne
    czyszczenie odzyskuje po pięć wartości w każdej z trzech zmiennych,
    czyli połowa odpowiedzi zamienia się w braki danych. Każda decyzja
    przy czyszczeniu jest przy tym arbitralna: czy „3-4h” to 3.5 godziny?
    Czy „6h dziennie” to 6, czy 42 godziny tygodniowo? Czy ocena „4” jest
    w skali od 1 do 5, czy od 1 do 10?"),

  lc_p("Źle zdefiniowana zmienna grozi utratą danych i wynikami, które
    zależą bardziej od decyzji osoby czyszczącej niż od odpowiedzi
    respondentów. Część takich zmiennych da się uratować, sprowadzając
    odpowiedzi do kilku kategorii (wrócimy do tego w rozdziale 7), ale
    wtedy zmienna ilościowa staje się jakościowa i traci część informacji.
    Najskuteczniej zapobiegać: zadawać pytania zamknięte, podawać jednostkę
    w treści pytania i używać spójnych skal, na przykład ",
    gloss("skala Likerta", "skali Likerta"), "."),

  lc_note("Zasada", rule = TRUE,
    "Jednostkę, skalę i listę odpowiedzi ustal przed zbieraniem danych
    i sprawdź je w pilotażu ankiety na kilku osobach."
  ),

  # --- Problem 5: Braki danych ---
  lc_h2("ch1-sec-p5", "5", "Braki danych (NA)"),

  lc_p("Czyszczenie z poprzedniego przykładu zostawiło puste komórki.
    W prawdziwych danych pojawiają się one także dlatego, że ktoś pominął
    pytanie, przyrząd się zepsuł albo pomiaru nie dało się wykonać. ",
    gloss("braki danych", "Braki danych"), " to komórki bez wartości;
    programy statystyczne oznaczają je zwykle jako NA. Przy ocenie liczą
    się dwie rzeczy: ile ich jest i dlaczego się pojawiły."),

  lc_p("Przykład: ankieta wśród dwunastu studentów, w której nie każdy
    odpowiedział na wszystkie pytania. Wykres pokazuje odsetek braków
    w każdej zmiennej."),

  figure_panel(
    label = "Rycina",
    title = "Ankieta z pominiętymi pytaniami",
    s08_static_figure(cat5_plot_gg(), cat5_table_html(), "Odsetek braków w każdej zmiennej.")
  ),

  lc_p("W wieku i kierunku brakuje po 3 z 12 wartości (25%), w stresie
    i ocenach po 4 (33%). Każda zmienna osobno wygląda na uszkodzoną,
    ale nie zniszczoną. Braki leżą jednak w różnych wierszach, więc
    komplet odpowiedzi mają tylko 2 z 12 osób. Gdybyśmy usunęli każdy
    wiersz z jakimkolwiek brakiem, z dwunastu ankiet zostałyby dwie."),

  # Mapa braków wiersz × zmienna, ostatnia kolumna = komplet
  figure_panel(
    label = "Rycina", art = "matrix",
    title = "Gdzie leżą braki",
    width_mode = "text",
    lc_sf_ggplot(cat5_matrix_gg(), aria = "Mapa braków: osoby w wierszach, zmienne w kolumnach, ostatnia kolumna to komplet odpowiedzi.",
      ratio = "1.3/1", max_height = "380px")
  ),

  lc_p("Braki zmniejszają liczebność próby, a więc i moc testu (wykład 05).
    Groźniejsze jest jednak ", gloss("obciążenie", "obciążenie"), ". Braki rzadko pojawiają się
    losowo: jeśli o swoje oceny nie chcą mówić głównie osoby ze słabymi
    wynikami, średnia z pozostałych będzie zawyżona i żadne zwiększenie
    próby tego nie naprawi. Dlatego przed analizą warto policzyć braki
    w każdej zmiennej i liczbę kompletnych wierszy, a potem zastanowić się
    nad ich przyczyną. Gdy braków jest niewiele i nie widać powodu, by
    dotyczyły konkretnej grupy, usunięcie niepełnych wierszy jest zwykle
    bezpieczne. Przy większym odsetku można rozważyć ",
    gloss("imputacja", "imputację"), ", czyli uzupełnienie braków
    oszacowanymi wartościami, albo zrezygnować z najbardziej dziurawej
    zmiennej. Braki bywają też ukryte pod liczbą, na przykład zerem albo
    999 wpisanym zamiast pustej komórki. Taki przypadek zobaczymy
    w rozdziale 8."),

  los_stat_guide("braki-skrajne"),

  lc_p("Wieku 5555 lat nie umiemy poprawić, bo nie znamy prawdziwej
    wartości. Zgodnie z zasadą opisaną przy błędach w danych oznaczamy
    ją jako brak."),

  los_stat_guide("blad-jako-brak"),

  # --- Problem 6: Brak niezależności ---
  lc_h2("ch1-sec-p6", "6", "Brak niezależności obserwacji"),

  lc_p("Dotąd zakładaliśmy, że każdy wiersz to nowa, osobna informacja.
    Testy z wykładów 05 i 06, korelacja i regresja wymagają ",
    gloss("niezależność obserwacji", "niezależności obserwacji"), ":
    wartość jednej obserwacji nie powinna nic mówić o wartości innej.
    Założenie to łamią obserwacje zebrane w grupach (uczniowie z tej samej
    klasy, pracownicy tej samej firmy), w sąsiedztwie (sąsiednie działki)
    i wielokrotnie u tej samej jednostki. Takie dane mają w tabeli wiele
    wierszy, ale mniej niezależnej informacji, niż wskazuje liczba wierszy."),

  lc_p("Przykład: wyniki testu z matematyki ", cat_classes_stats$n_students,
    " uczniów z sześciu klas. Trzy klasy uczyły się z nowego podręcznika,
    trzy z dotychczasowego, a o podręczniku decydowano dla całej klasy.
    W tabeli dane wyglądają zwyczajnie: jeden uczeń w jednym wierszu.
    Przełącznik zamienia uczniów na średnie klas."),

  figure_panel(
    label = "Rycina", art = "school",
    title = "Wyniki testu w sześciu klasach",
    s08_view_figure(lc_segmented("cat6_view", NULL,
        choices = c("Uczniowie (surowe)" = "students", "Klasy (agregat)" = "classes")),
      plots = list(students = cat6_plot_gg("students"), classes = cat6_plot_gg("classes")),
      tables = list(students = cat6_table_html("students"), classes = cat6_table_html("classes")),
      aria = "Wyniki testu uczniów w sześciu klasach albo średnie klas.")
  ),

  lc_p("Punkty układają się w sześć skupisk. Średni wynik klasy wynosi od ",
    cat_classes_stats$class_min, " do ", cat_classes_stats$class_max,
    " punktów, a przynależność do klasy odpowiada za ",
    cat_classes_stats$share_between, " zmienności wyników. Uczniowie jednej
    klasy mają tego samego nauczyciela, ten sam plan i tę samą salę, więc
    są do siebie podobni. Znając wynik kilku osób z klasy, dość dobrze
    przewidzimy wynik kolejnej."),

  lc_p("Uczniowie z nowym podręcznikiem uzyskali średnio ",
    cat_classes_stats$mean_new, " punktu, pozostali ",
    cat_classes_stats$mean_old, ". Test t, który traktuje ",
    cat_classes_stats$n_students, " uczniów jak ", cat_classes_stats$n_students,
    " niezależnych obserwacji, daje ", cat_classes_stats$p_students,
    ". Zakłada on jednak więcej informacji, niż jest w danych: błąd standardowy
    wychodzi za mały, przedziały ufności za wąskie, a p-wartość za mała,
    więc łatwo o fałszywe odkrycie. Podręcznik przypisano klasom, a klas
    jest sześć. Jednym wyjściem jest ", gloss("agregacja", "agregacja"),
    " do poziomu, na którym obserwacje są niezależne. Po przejściu na
    średnie klas zostaje sześć obserwacji, po trzy na podręcznik, i ten sam
    test daje ", cat_classes_stats$p_classes, ". Agregacja jest więc wyborem
    z kosztem, a nie darmową naprawą: usuwa zależność, ale zostawia bardzo
    małą próbę. Drugim wyjściem są metody dla danych pogrupowanych, które
    wykraczają poza ten kurs."),

  lc_note("Przykład", title = "Ten sam problem w danych satelitarnych",
    " sąsiednie piksele często mają podobną temperaturę, wilgotność czy NDVI.
      Obraz z milionem pikseli nie musi więc zawierać miliona niezależnych
      informacji."
  ),

  # --- Problem 7: Zła struktura ---
  lc_h2("ch1-sec-p7", "7", "Zła struktura danych"),

  lc_p("Szczególnie częsty przypadek zależności powstaje wtedy, gdy wiersz
    tabeli nie odpowiada temu, o co pyta analiza. ",
    gloss("jednostka obserwacji", "Jednostką obserwacji"), " nazywamy
    obiekt, o którym chcemy wnioskować: osobę, firmę, okręg szkolny.
    Zła struktura danych oznacza, że wiersze opisują coś innego, najczęściej
    zdarzenia (wizyty, transakcje, wypowiedzi), a pytanie dotyczy osób
    albo obiektów, do których te zdarzenia należą."),

  lc_p("Przykład: pomiary ciśnienia skurczowego u 30 pacjentów, z których
    każdy był na kilku wizytach. Każdy wiersz to jedna wizyta, a nie jeden
    pacjent. Przełącznik zamienia tabelę wizyt na tabelę pacjentów, a wykres
    pokazuje, ile obserwacji mamy w każdej z wersji."),

  figure_panel(
    label = "Rycina", art = "lab",
    title = "Wizyty pacjentów",
    s08_view_figure(lc_segmented("cat7_view", NULL,
        choices = c("Wizyty (surowe)" = "events", "Pacjenci (agregat)" = "agg")),
      plots = list(events = cat7_plot_gg("events"), agg = cat7_plot_gg("agg")),
      tables = list(events = cat7_table_html("events"), agg = cat7_table_html("agg")),
      aria = "Liczba wierszy tabeli wizyt i liczba pacjentów.")
  ),

  lc_p("Tabela ma ", nrow(cat_patients_visits), " wierszy, ale opisują one
    tylko ", nrow(cat_patients_agg), " pacjentów: każdy był na 3–6 wizytach.
    Jeśli pytamy o różnicę ciśnienia między kobietami a mężczyznami,
    jednostką obserwacji jest pacjent. Na poziomie wizyt porównalibyśmy
    83 wiersze kobiet z 45 wierszami mężczyzn, choć w rzeczywistości to
    20 kobiet i 10 mężczyzn. Test t na wizytach traktowałby każdą kolejną
    wizytę tej samej osoby jak nowego pacjenta i dawałby wynik pewniejszy,
    niż uzasadniają dane. To ten sam brak niezależności co w klasach
    szkolnych, tylko ukryty w strukturze tabeli."),

  lc_p("Rozwiązaniem jest przekształcenie danych do właściwej jednostki
    obserwacji, na przykład policzenie średniego ciśnienia każdego
    pacjenta. Po takiej agregacji mamy n = ", nrow(cat_patients_agg),
    ", a nie ", nrow(cat_patients_visits), ". Jeśli po przekształceniu
    zostaje zbyt mało obserwacji, wracamy do problemu nr 1. Tak będzie
    z filmami Tarantino w rozdziale 5."),

  lc_note("Zasada", rule = TRUE,
    "Przed analizą odpowiedz, co jest jednostką obserwacji: osoba, firma
    czy zdarzenie. Wiersz w tabeli nie zawsze jest obserwacją."
  ),

  # --- Podsumowanie: lista kontrolna ---
  lc_h2("ch1-sec-02", "Podsumowanie: lista kontrolna jakości danych"),

  lc_p("Siedem problemów z katalogu da się zamienić w listę pytań, które
    warto zadać każdemu zbiorowi, zanim zacznie się analizę. Lista ma dwie
    części. Kryteria krytyczne obejmują dopasowanie danych do ", gloss("pytanie badawcze", "pytania badawczego"), ", liczebność, typy zmiennych, zmienność, strukturę
    i niezależność obserwacji. Jeśli zbiór ich nie spełnia, lepiej szukać
    innego. Kryteria naprawialne dotyczą braków danych, definicji zmiennych
    i błędów: wymagają pracy, ale da się je spełnić po oczyszczeniu."),

  lc_p("Panel poniżej pozwala przejść przez listę dla dowolnego zbioru.
    Pasek pod listą podsumowuje zaznaczone kryteria. Jeśli którekolwiek
    kryterium krytyczne nie jest spełnione, werdykt jest negatywny bez
    względu na kryteria naprawialne."),

  figure_panel(
    label = "Lista kontrolna",
    title = "Jakość danych",
    s08_checklist(
    tags$p(lc_verdict(tags$strong("Krytyczne:"), type = "danger"),
      " jeśli zbiór ich nie spełnia, poszukaj innego"),
    checkboxGroupInput("intro_critical", NULL,
      choices = c(
        "Dane odpowiadają hipotezie badawczej (mierzą badane zjawisko)" = "hyp",
        "Wystarczająca liczba obserwacji w każdej porównywanej grupie" = "n",
        "Różne typy zmiennych (ilościowe i jakościowe)" = "mix",
        "Zmienność w danych (nie wszystko takie samo)" = "var",
        "Struktura danych pasuje do planowanych analiz" = "fit",
        "Niezależność obserwacji (albo możliwość agregacji)" = "indep"
      )
    ),
    tags$p(lc_verdict(tags$strong("Naprawialne:"), type = "warning"),
      " wymagają pracy, ale się da"),
    checkboxGroupInput("intro_fixable", NULL,
      choices = c(
        "Niewiele braków danych" = "missing",
        "Jednoznaczne definicje zmiennych" = "def",
        "Brak błędów i podejrzanych wartości" = "errors"
      )
    ),
    tags$div(`data-role` = "thermo"))
  ),

  lc_p("Kryteria naprawialne nie rekompensują krytycznych. Zbiór bez
    braków i błędów, ale z sześcioma obserwacjami albo z jedną wartością
    w kluczowej zmiennej, nadal nie odpowie na pytanie badawcze. W kolejnych
    ośmiu rozdziałach tę samą listę przyłożymy do konkretnych zbiorów
    danych."),

  lc_chapter_next(
    num = "02",
    title = "Kryteria krytyczne i kryteria naprawialne",
    lead = "Katalog sprawdzimy na ośmiu zbiorach danych, zaczynając od wzorcowego.",
    target_id = "ch2"
  )
))
