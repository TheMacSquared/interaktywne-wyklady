# Treść stała (dawniej output$ch1_tropy_bundle na serwerze): składana przy budowaniu strony.
ch1_tropy_bundle_ui <- function() {
  tags$ul(lapply(tr_trop_order, function(id) {
    tr <- tr_tropy[[id]]
    tags$li(b_(paste0(tr$short, ":")), " ", tr$question)
  }))
}

# Treść stała (dawniej output$ch1_extra_tropy na serwerze): składana przy budowaniu strony.
ch1_extra_tropy_ui <- function() {
  extra <- list(
    c("Wielkość kursu", "Czy bardzo duże grupy są oceniane inaczej niż kameralne?"),
    c("Pora i dzień zajęć", "Czy zajęcia o poranku albo w piątek dostają niższe oceny?"),
    c("Trudność i obciążenie", "Czy łatwiejsze kursy dostają wyższe oceny niezależnie od jakości?"),
    c("Dyscyplina / wydział", "Czy kursy ścisłe są oceniane surowiej niż humanistyczne?"),
    c("Powtarzalność prowadzącego", "Czy ten sam prowadzący dostaje podobne oceny na różnych kursach?")
  )
  lc_table(
    data.frame(
      trop = vapply(extra, `[[`, character(1), 1),
      question = vapply(extra, `[[`, character(1), 2),
      stringsAsFactors = FALSE
    ),
    cols = list(
      lc_col("trop", "Temat", "row"),
      lc_col("question", "Przykładowe pytanie", "text")
    ),
    narrow = "stack-last"
  )
}

ch1_ui <- lecture_chapter(id = "ch1", num = "1", title = "Cel badania i pytania badawcze", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 01 · Oceny zajęć",
    num = "01",
    title = "Cel badania i pytania badawcze",
    lead = "Projekt badawczy zaczyna się przed pierwszym testem: od celu
            i od kilku pytań badawczych, które razem pozwalają ten cel
            ocenić."
  ),

  lc_h2("ch1-sec-01", "Zaczynamy od sytuacji, nie od metody"),

  lc_p("W zadaniach z wcześniejszych wykładów pytanie było dane z góry.
    We własnym projekcie trzeba je postawić samodzielnie i to ten etap,
    a nie wybór testu, najczęściej decyduje o tym, czy z analizy wyjdzie
    coś sensownego. Jak dojść do tematu, zbioru i hipotez, opisuje wykład
    „Projekt grupowy I”. Tutaj przechodzimy całą drogę, od celu do wniosku,
    na gotowym przykładzie."),

  lc_p("Ten wykład pokazuje całą drogę na jednym zbiorze danych. Opisuje on
    463 kursy prowadzone w latach 2000–2002 na University of Texas at
    Austin przez 94 wykładowców. Dla każdego kursu mamy ocenę z ankiety
    studenckiej, kilka cech prowadzącego (płeć, wiek, ocenę wyglądu,
    język ojczysty) i kilka informacji o samym kursie. To nie jest jeszcze
    projekt badawczy. To materiał, z którego da się zbudować wiele różnych
    historii, i pierwszym zadaniem jest wybrać jedną."),

  lc_p("Kolejne rozdziały idą w tej samej kolejności, w jakiej powstaje
    prawdziwy projekt. W tym rozdziale ustalamy cel badania i pytania
    badawcze. W rozdziale 2 każde pytanie dostaje ",
    gloss("hipoteza badawcza", "hipotezę badawczą"), ", w rozdziale 3
    sprawdzamy, co naprawdę mierzą zmienne, a w rozdziale 4 zapisujemy
    całość w karcie projektu. Dopiero rozdział 5 sięga po testy. Rozdziały
    6 i 7 sprawdzają, czy pierwsze wyniki nie są zasługą innych zmiennych,
    a rozdział 8 kończy projekt wnioskiem. Cztery pierwsze etapy
    odpowiadają temu, co w projekcie grupowym kończy się kartą projektu,
    a cztery kolejne rozwijają etap analizy."),

  # Etapy projektu jako mapa całego wykładu
  figure_panel(
    label = "Ryc. 1.1",
    title = "Etapy projektu badawczego",
    proj_stage_map()
  ),

  lc_p("Zanim sformułujemy jakiekolwiek pytanie, warto obejrzeć samą tabelę
    i ustalić, co jest w niej jedną ",
    gloss("jednostka obserwacji", "jednostką obserwacji"), ", jakiego typu
    są zmienne (wykład 01) i czego w danych nie ma. Panel pokazuje po
    dziesięć wierszy; pod tabelą jest opis wszystkich kolumn."),

  figure_panel(
    label = "Ryc. 1.2",
    title = "Podgląd danych",
    # Cała tabela jest w dokumencie; sortowanie, okno wierszy i zakres kolumn obsługuje
    # przeglądarka (modules/figures.js, rycina s10_data).
    tags$div(class = "lc-sf s10-data is-key", `data-fig` = "s10_data", `data-lc-nochart` = NA,
      `data-config` = as.character(jsonlite::toJSON(s10_data_config, auto_unbox = TRUE, digits = NA)),
      lc_toolbar(
        lc_sf_ctl(numericInput("ch1_row_from", "Pokaż od wiersza", value = 1,
                     min = 1, max = nrow(tr_data), step = 10)),
        lc_sf_ctl(selectInput("ch1_col_view", "Zakres kolumn", selectize = FALSE,
            choices = c("Kluczowe zmienne" = "key", "Wszystkie zmienne" = "all"),
            selected = "key")),
        lc_sf_ctl(selectInput("ch1_sort_var", "Sortuj wg", selectize = FALSE,
            choices = setNames(
              c("none", "eval", "beauty", "response.rate", "age"),
              c("bez sortowania", tr_labels[c("eval", "beauty", "response.rate", "age")])
            ),
            selected = "none"))
      ),
      s10_data_table()
    ),
    lc_table(
      data.frame(
        var = c("eval", "beauty", "gender, age", "minority", "native, tenure", "division, credits", "students, allstudents", "response.rate", "prof"),
        desc = c(
        "ocena kursu z ankiety studenckiej, uśredniona po osobach, które ją wypełniły; skala od 1 (bardzo źle) do 5 (znakomicie)",
        "ocena wyglądu prowadzącego wystawiona przez panel sześciu studentów, uśredniona i przesunięta tak, by średnia w zbiorze wynosiła 0",
        "płeć i wiek prowadzącego",
        "czy prowadzący należy do mniejszości (w oryginalnym opisie danych: osoba niebiała)",
        "czy angielski jest językiem ojczystym prowadzącego; czy prowadzący jest na ścieżce stałego zatrudnienia (tenure track)",
        "poziom kursu (niższy to głównie duże kursy pierwszych lat) i czy jest to jednopunktowy kurs fakultatywny, np. joga albo taniec",
        "liczba osób, które wypełniły ankietę, i liczba osób zapisanych na kurs",
        "odsetek zapisanych, którzy wypełnili ankietę (w %); policzony z dwóch poprzednich kolumn",
        "identyfikator prowadzącego; ta sama osoba prowadzi zwykle kilka kursów"
        )
      ),
      cols = list(
        lc_col("var", "Kolumna", "row"),
        lc_col("desc", "Co opisuje", "text")
      ),
      narrow = "cards", prose = TRUE
    )
  ),

  lc_p("Jednym wierszem jest kurs, a nie prowadzący ani student. Ma to dwie
    konsekwencje. Po pierwsze, eval jest już podsumowaniem: średnią z ankiet
    wszystkich osób, które odpowiedziały. Po drugie, 94 prowadzących
    rozkłada się na 463 kursy nierówno, od jednego do trzynastu kursów na
    osobę, przy ", gloss("mediana", "medianie"), " 4. Cechy prowadzącego, w tym ocena wyglądu i wiek,
    powtarzają się więc identycznie we wszystkich jego kursach. Wiersze nie
    są w pełni niezależne, a to problem, który wykład o jakości danych
    opisuje jako brak niezależności obserwacji."),

  lc_p("Posortowanie tabeli po ocenie kursu pokazuje, że studenci korzystają
    głównie z górnej części skali. Średnia eval wynosi 4.00, mediana 4.0, a wartości leżą między 2.1 a 5.0.
    Tylko 18 kursów dostało ocenę niższą niż 3, a 56% kursów co najmniej 4.
    Wśród zmiennych opisujących prowadzącego większość ma tylko dwie
    kategorie i są to kategorie bardzo nierówne: 64 kursy prowadzą osoby
    z mniejszości, a 28 kursów osoby, dla których angielski nie jest językiem
    ojczystym. Te liczby wrócą, gdy będziemy porównywać grupy."),

  lc_h2("ch1-sec-02", "Cel badania"),

  lc_p("Tabela podsuwa wiele pytań naraz: czy atrakcyjni prowadzący dostają
    lepsze oceny, czy kobiety są oceniane surowiej, czy w dużych kursach
    ankietę wypełniają tylko niezadowoleni. Każde z nich może stać się ",
    gloss("pytanie badawcze", "pytaniem badawczym"), ", ale samo w sobie
    nie jest jeszcze celem badania. Cel to jedno zdanie, które mówi, czego
    chcemy się dowiedzieć i po co, a pojedyncze pytania porządkuje jako
    swoje części. Wykład „Projekt grupowy I” układa tę drogę w cztery poziomy
    ogólności: obszar badawczy, cel badania, pytanie badawcze i hipoteza.
    Tutaj obszarem są oceny zajęć wystawiane przez studentów, a cel może
    brzmieć następująco."),

  lc_note("Cel badania", p(tags$em(tr_goal))),

  lc_p("Na tak postawione pytanie nie odpowie pojedynczy test, bo w danych
    nie ma osobnej miary jakości nauczania, z którą można by porównać eval.
    Da się natomiast sprawdzić, czy ocena zależy od rzeczy, które z jakością
    zajęć nie powinny mieć nic wspólnego: od wyglądu prowadzącego, jego płci,
    języka ojczystego, przynależności do mniejszości albo od tego, jaka
    część grupy wypełniła ankietę. Jeśli zależy, to ocena miesza jakość
    z czymś innym. Każde takie podejrzenie zapisujemy jako osobne pytanie
    badawcze."),

  lc_h2("ch1-sec-03", "Pytania badawcze podporządkowane celowi"),

  lc_p("Każde pytanie badawcze dotyczy jednego możliwego składnika oceny
    z ankiety. Żadne nie odpowiada na cel samodzielnie: wynik dla wyglądu
    mówi tylko o wyglądzie. Dopiero zestawienie kilku pytań pozwala
    powiedzieć coś o tym, co mierzy eval. W naszym projekcie pytań jest
    pięć."),

  ch1_tropy_bundle_ui(),

  lc_p("Cztery pierwsze pytania dotyczą cech prowadzącego, za które nie
    powinien być ani nagradzany, ani karany. Piąte jest innego rodzaju:
    dotyczy samego pomiaru, czyli tego, czy ankieta wypełniona przez część
    grupy mówi coś o całej grupie. Na tym etapie żadne pytanie nie ma
    jeszcze przypisanego testu. Metodę dobierzemy w rozdziale 5, gdy będzie
    wiadomo, jakiego typu są zmienne i jakie porównanie odpowiada na
    pytanie."),

  lc_note("Zasada", rule = TRUE,
    "Najpierw cel i pytania, potem metoda. Test jest narzędziem do
     sprawdzenia hipotezy, a nie punktem wyjścia badania."
  ),

  lc_h2("ch1-sec-04", "Zestawienie wyników"),

  lc_p("Wyniki będziemy zbierać w jednym zestawieniu, do którego wraca cały
    wykład. Każdy wiersz to jedno pytanie badawcze. Kolumny z narzędziem,
    miarą efektu i werdyktem są na razie puste, bo nie mieliśmy jeszcze
    kontaktu z danymi."),

  figure_panel(
    label = "Ryc. 1.3",
    title = "Zestawienie wyników (stan początkowy)",
    tr_board_ui(reveal = character(0), show_verdict = TRUE)
  ),

  lc_p("Zestawienie zapełni się w rozdziale 5, po pierwszych testach.
    W rozdziale 6 odczytamy je w całości i zapytamy, co wszystkie wyniki
    razem mówią o celu, a w rozdziale 8 wróci jako podsumowanie projektu.
    Puste pola mają też znaczenie same w sobie: pytania zostały zapisane,
    zanim zobaczyliśmy jakikolwiek wynik, więc nie da się ich później
    dopasować do tego, co akurat wyszło."),

  lc_h2("ch1-sec-05", "Pytania poza naszym zestawem"),

  lc_p("Pięć pytań to wybór na potrzeby tego wykładu, a nie pełna lista.
    Ten sam cel można badać wieloma innymi pytaniami. Kilka przykładów
    zebrano w tabeli."),

  ch1_extra_tropy_ui(),

  lc_p("Na część z tych pytań da się odpowiedzieć na naszych danych:
    wielkość kursu opisuje liczba zapisanych (od 8 do 581 osób),
    a identyfikator prowadzącego pozwala porównać oceny tej samej osoby na
    różnych kursach. Pory zajęć, trudności kursu ani dyscypliny w tabeli
    nie ma; poziom kursu to co innego niż wydział. W projekcie warto dążyć
    do tego, żeby pytania obejmowały możliwie wszystkie rozsądne
    wyjaśnienia, a te, których nie da się sprawdzić, zapisać jako
    ograniczenia."),

  lc_chapter_next("02", "Hipoteza badawcza i alternatywne wyjaśnienie",
    "Mamy cel i pytania. Teraz każde pytanie dostaje hipotezę badawczą i alternatywne wyjaśnienia.",
    "ch2")
  )
)
