# ============================================================================
# Rozdział 2: Źródła danych i kryteria wyboru zbioru
# ============================================================================

ch2_sources <- data.frame(
  zrodlo = c(
    "Bank Danych Lokalnych GUS (bdl.stat.gov.pl)",
    "Portal dane.gov.pl",
    "Eurostat, OECD Data, Bank Światowy",
    "Our World in Data",
    "European Social Survey",
    "WHO Global Health Observatory (who.int/data/gho)",
    "Repozytoria uczelni (np. RepOD, Most Wiedzy), Zenodo",
    "TidyTuesday, UCI Machine Learning Repository",
    "Kaggle, Hugging Face",
    "Google Dataset Search"
  ),
  co = c(
    "Statystyka publiczna dla województw, powiatów i gmin: ludność, rynek pracy, edukacja, ochrona zdrowia, środowisko.",
    "Zbiory urzędów i samorządów: transport, budżety, rejestry, dane miejskie.",
    "Porównania krajów: gospodarka, zdrowie, edukacja, środowisko.",
    "Opracowane wskaźniki dla krajów świata, z opisem źródła każdej zmiennej.",
    "Ankieta wśród mieszkańców Europy: postawy, zaufanie, wartości; wiersz to osoba.",
    "Wskaźniki zdrowia dla krajów świata: długość życia, umieralność, szczepienia, kadry medyczne.",
    "Dane z badań naukowych z opisem metody zbierania.",
    "Gotowe, opisane zbiory do ćwiczeń; dobre na start, ale często dobrze znane.",
    "Bardzo wiele zbiorów o różnej jakości; trzeba sprawdzić pochodzenie.",
    "Wyszukiwarka zbiorów z wielu repozytoriów naraz."
  ),
  uwagi = c(
    "Dane już zagregowane i rozbite na wiele tabel; zbudowanie z nich bazy do analizy bywa bardzo pracochłonne.",
    "Jakość, format i dokumentacja bardzo różne; często są to zestawienia, a nie bazy do analizy.",
    "Zestawienia wymagające przekształceń (lata w kolumnach, agregaty wśród krajów); krajów jest ok. 200, w Europie kilkadziesiąt.",
    "Dobre do pierwszego rozpoznania tematu.",
    "Wymaga bezpłatnej rejestracji; dane trzeba ważyć zgodnie z dokumentacją.",
    "Część wartości to szacunki modelowe; osobne wiersze dla płci i lat trzeba odfiltrować.",
    "Sprawdzić licencję i plik z opisem (README).",
    "Warto znaleźć pytanie, którego nikt jeszcze nie zadał.",
    "Część zbiorów to dane syntetyczne albo kopie bez źródła.",
    "Wynik wyszukiwania to dopiero trop, nie gotowe źródło."
  ),
  stringsAsFactors = FALSE
)

# Trzy zbiory kandydujące do oceny według czterech pytań.
ch2_candidates <- list(
  wiki = list(
    label = "Tabela z Wikipedii",
    opis  = "Tabela z artykułu o gospodarce: PKB na mieszkańca i oczekiwana długość życia dla 27 krajów Unii Europejskiej w jednym roku.",
    ocena = c(
      "Skąd jest: z tabeli w artykule; trzeba dotrzeć do źródła, z którego pochodzi.",
      "Co jest wierszem: kraj; tylko 27 wierszy, za mało, by porównywać grupy krajów.",
      "Czy mierzy to, o co pytam: dwie zmienne liczbowe, brak zmiennych grupujących i kontrolnych.",
      "Ile pracy: mało, ale z takiej tabeli niewiele wyniknie."
    ),
    werdykt = "Nie w tej postaci. Ten sam temat da się zrealizować na danych Eurostatu dla regionów (NUTS 2), z kilkoma dodatkowymi zmiennymi.",
    type = "warning"
  ),
  bdl = list(
    label = "Powiaty z BDL",
    opis  = "Zbiór, który grupa musi zbudować sama z kilku tabel Banku Danych Lokalnych: dla każdego z 380 powiatów stopa bezrobocia, wynagrodzenie, odsetek osób w wieku poprodukcyjnym, liczba lekarzy na 10 tys. mieszkańców, typ powiatu (ziemski albo grodzki).",
    ocena = c(
      "Skąd jest: statystyka publiczna, definicje zmiennych w BDL.",
      "Co jest wierszem: powiat w jednym roku; 380 wierszy, wystarczy.",
      "Czy mierzy to, o co pytam: kilka zmiennych liczbowych i jedna jakościowa; da się porównać grupy i zbudować model.",
      "Ile pracy: dużo; każda zmienna to osobna tabela, często z innego roku, do połączenia po kodzie TERYT."
    ),
    werdykt = "Nadaje się, ale kosztem dużej pracy przed analizą. Przed wyborem warto oszacować, ile czasu zajmie zbudowanie bazy, i sprawdzić, czy podobny zbiór nie istnieje już w gotowej postaci.",
    type = "warning"
  ),
  kaggle = list(
    label = "Zbiór z Kaggle bez opisu",
    opis  = "Plik student_performance.csv: 10 000 studentów, godziny nauki, sen, obecność, wynik egzaminu. Opis zbioru ma dwa zdania i nie podaje, kto zebrał dane.",
    ocena = c(
      "Skąd jest: nie wiadomo; brak informacji o sposobie zebrania danych.",
      "Co jest wierszem: student; 10 000 wierszy, ale okrągła liczba i brak braków danych są podejrzane.",
      "Czy mierzy to, o co pytam: zmienne atrakcyjne, ale nie wiadomo, czy są pomiarami, czy zostały wygenerowane.",
      "Ile pracy: mało, i właśnie dlatego łatwo się skusić."
    ),
    werdykt = "Nie bez sprawdzenia pochodzenia. Wiele takich zbiorów to dane syntetyczne: zależności zostały w nie wpisane przez autora, więc ich testowanie niczego nie mówi o studentach.",
    type = "danger"
  )
)

ch2_candidate_view <- function(x) {
  tagList(
    lc_p(x$opis),
    tags$ul(lapply(x$ocena, tags$li)),
    lc_status(lc_verdict(x$werdykt, type = x$type), live = FALSE)
  )
}

ch2_ui <- lecture_chapter(id = "ch2", num = "2", title = "Temat i wybór zbioru danych", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 02 · Temat i zbiór danych",
    num    = "02",
    title  = "Temat projektu i kryteria wyboru zbioru danych",
    lead   = "Zbiór, który technicznie nadaje się do analizy, znaleźć łatwo;
              o jakości projektu decyduje temat, który zespół rozumie i który
              go ciekawi. Dopiero do takiego tematu dobieramy zbiór
              z udokumentowanym pochodzeniem, jasną jednostką obserwacji
              i zmiennymi, które odpowiadają na pytania."
  ),

  pg_stage_map(current = 2),

  lc_h2("ch2-sec-01", "Temat, który zespół rozumie"),

  lc_p("Znalezienie zbioru, który ma dość obserwacji i zmienne różnych typów,
    zajmuje zwykle jeden wieczór. Znacznie trudniej o temat, który zespół
    naprawdę rozumie. Różnica wychodzi na obronie. Pytania dotyczą tam nie
    tylko metod, ale przede wszystkim znaczenia wyników: dlaczego wynik
    jest taki, a nie inny, czego się spodziewaliście, co mogło go zakłócić,
    co sprawdzilibyście w następnej kolejności. Grupa, która wybrała zbiór
    tylko dlatego, że się nadawał, odpowiada na takie pytania ogólnikami.
    Wróćmy do pytania z obrony z rozdziału 1."),

  pg_compare("2.1", "Scena", pg_fig_answers),

  lc_p("Zespół zainteresowany tematem ma przewagę na każdym etapie. Łatwiej
    stawia pytania, bo zna zjawisko i wie, o co warto zapytać. Szybciej
    zauważa wynik zaskakujący albo podejrzany. Potrafi dyskutować
    z wynikami, które nie potwierdziły hipotezy, i bronić swoich decyzji
    w rozmowie z prowadzącym. Dlatego wybór tematu zaczynamy od
    zainteresowań zespołu, a nie od listy gotowych zbiorów."),

  lc_p("Przy szukaniu tematu pomagają pytania do samych siebie."),

  pg_compare("2.2", "Rycina", pg_fig_topic),

  lc_p("W zespole, który obserwujemy, jedna osoba od lat podgląda ptaki.
    W opisie trzech gatunków pingwinów znajduje zdanie, że Gentoo jest
    z nich największy. Od tego zdania zaczyna się projekt."),
  pg_compare("2.3", "Scena", pgw_fig_question),
  lc_p("Zespół szybko zauważa, że gatunek to tylko jedna z możliwości.
    Pyta więc szerzej: od czego zależy, ile waży pingwin?"),

  lc_note("Zasada", rule = TRUE,
    "Wybieramy temat, o którym zespół potrafi rozmawiać i chce się czegoś
     dowiedzieć. Zbiór, który tylko nadaje się do analizy, nie wystarczy."
  ),

  lc_p("Do tematu można dojść dwiema drogami. Pierwsza prowadzi od pytania
    do danych: grupa ma pomysł („czy w powiatach z większą liczbą lekarzy
    ludzie żyją dłużej?”) i szuka danych, które pozwolą go sprawdzić. Druga
    prowadzi od danych do pytania: grupa znajduje zbiór z dziedziny, którą
    zna, siada nad nim i zaczyna dostrzegać kolejne pytania. Obie drogi są
    poprawne, jeśli prowadzą do zjawiska, które zespół rozumie."),

  pg_compare("2.4", "Rycina", pg_fig_routes),

  lc_p("Zespół od pingwinów idzie pierwszą drogą: ma pytanie i szuka
    do niego danych."),

  lc_p("Pierwszy pomysł to zwykle obszar badawczy, na przykład „ceny mieszkań”
    albo „muzyka w serwisach strumieniowych”. To dobry punkt wyjścia do
    szukania danych. W rozdziale 3 pokażemy, jak z obszaru zrobić cel
    badania, pytania i hipotezy."),

  lc_h2("ch2-sec-02", "Gdzie szukać danych"),

  lc_p("Źródła różnią się nie tylko wiarygodnością, ale też tym, ile pracy
    wymagają, zanim powstanie z nich baza do analizy. Agregatory w rodzaju
    Kaggle dają szybki dostęp do gotowych tabel, ale ich jakość jest bardzo
    różna. Rycina zestawia trzy rodzaje źródeł według tego, ile pracy
    dzieli je od analizy."),

  pg_compare("2.5", "Rycina", pg_fig_sources),

  lc_p("Tabela poniżej wymienia konkretne źródła. Nie jest wyczerpująca;
    jest punktem wyjścia."),

  pg_compare("2.6", "Rycina", function(label, variant) figure_panel(
      label = label,
      title = "Wybrane źródła danych",
      lc_table(
        ch2_sources,
        cols = list(
          lc_col("zrodlo", "Źródło", "row"),
          lc_col("co", "Co zawiera", "text"),
          lc_col("uwagi", "Na co uważać", "text")
        ),
        narrow = "cards", prose = TRUE, label = "Wybrane źródła danych"
      )
    )),

  lc_warn("Pułapka",
    "Statystyka publiczna (GUS, Eurostat, portale urzędów) jest wiarygodna,
     ale publikuje głównie zestawienia, czyli dane już przetworzone:
     zagregowane, rozbite na wiele tabel, często z różnymi latami
     i definicjami. Zbudowanie z nich jednej bazy może zająć więcej czasu
     niż sama analiza, a to analiza jest głównym celem projektu. Takie
     źródła można wybrać, ale dopiero po oszacowaniu, ile pracy wymagają."
  ),

  lc_p("Najmniej pracy wymagają zbiory, w których jeden wiersz to jedna
    obserwacja i które mają słownik zmiennych: dane z badań ankietowych,
    zbiory z repozytoriów naukowych, opracowane zbiory do analiz."),

  lc_p("Zanim zaczniecie łączyć dane samodzielnie, sprawdźcie, czy ktoś nie
    zrobił tego wcześniej. Repozytoria uczelni zawierają zbiory przygotowane
    do konkretnych badań, razem z opisem metody. Taki zbiór jest dobrym
    punktem wyjścia, o ile pytanie projektu różni się od pytania jego
    autorów."),

  lc_p("Tak trafia na swój zbiór zespół od pingwinów. Pomiary zebrali
    badacze ze stacji Palmer na Antarktydzie, a dane opracowano i udostępniono
    razem z opisem zmiennych."),

  lc_h2("ch2-sec-03", "Kryteria wyboru zbioru"),

  lc_p("Przed wpisaniem zbioru do karty projektu warto odpowiedzieć na
    cztery pytania. Odpowiedź „nie wiem” na którekolwiek z nich oznacza, że
    trzeba wrócić do dokumentacji albo poszukać innego źródła."),

  pg_compare("2.7", "Rycina", pg_fig_criteria),

  lc_p("Odpowiedzi zespołu są dobre, ale nie idealne. W zbiorze nie ma
    wieku ptaków, więc tego czynnika nie sprawdzi. Zapisze to
    w ograniczeniach."),

  lc_p("Za każdym pytaniem stoi kilka bardziej szczegółowych. Problemy
    samej tabeli, takie jak braki, błędy, mała zmienność czy zależne
    obserwacje, omawia z listą kontrolną wykład „Co czyni dobry zbiór
    danych?”."),

  tags$ol(
    tags$li(b_("Pochodzenie."), " Kto zebrał dane, kiedy i w jaki sposób? Czy jest opis zmiennych z jednostkami?"),
    tags$li(b_("Jednostka obserwacji."), " Co jest jednym wierszem: osoba, gmina, mecz, pies, kurs? Czy każdy obiekt występuje raz?"),
    tags$li(b_("Liczba obserwacji."), " Czy wierszy jest dość, by porównywać grupy? Orientacyjnie co najmniej sto, a w każdej porównywanej grupie co najmniej kilkadziesiąt."),
    tags$li(b_("Zmienne."), " Czy są zmienne ilościowe i jakościowe, a wśród nich takie, które mogą pełnić rolę zmiennych kontrolnych?"),
    tags$li(b_("Zgodność z pytaniem."), " Czy zmienne mierzą to, o co pytamy, czy tylko coś podobnego?"),
    tags$li(b_("Dostępność."), " Czy dane można pobrać bezpłatnie, wykorzystać w projekcie i podać ich źródło?"),
    tags$li(b_("Nakład pracy."), " Czy dane są już jedną tabelą gotową do analizy? Jeśli nie, zebranie ich w całość nie powinno zająć więcej czasu niż sama analiza.")
  ),

  lc_p("Kryterium jednostki obserwacji wymaga szczególnej uwagi. W wykładzie
    00 widzieliśmy, że te same pomiary można zapisać w tabeli, w której
    wierszem jest osoba, albo w takiej, w której wierszem jest pojedynczy
    przejazd. Od ", gloss("jednostka obserwacji", "jednostki obserwacji"),
    " zależy, co oznacza średnia i czy wiersze są od siebie niezależne."),

  lc_p("Zbiór o pingwinach przechodzi tę próbę bez większych kłopotów.
    Częściej bywa inaczej. Rycina pokazuje te same cztery pytania zadane
    trzem słabszym kandydatom."),

  pg_compare("2.8", "Ćwiczenie", function(label, variant) figure_panel(
      label = label,
      title = "Ocena trzech zbiorów kandydujących według czterech pytań",
      lc_toolbar(
        lc_segmented(paste0("ch2_candidate", variant), "Zbiór", choices = c(
          "Tabela z Wikipedii"       = "wiki",
          "Powiaty z BDL"            = "bdl",
          "Zbiór z Kaggle bez opisu" = "kaggle"
        ), selected = "wiki")
      ),
      lc_variants(paste0("ch2_candidate", variant), lapply(ch2_candidates, ch2_candidate_view))
    )),

  lc_warn("Pułapka",
    "Dane syntetyczne wyglądają jak prawdziwe: mają realistyczne nazwy
     kolumn, dużą liczbę wierszy i wyraźne zależności. Sygnały ostrzegawcze
     to brak informacji o sposobie zebrania danych, okrągła liczba wierszy,
     zupełny brak braków danych i zależności zbyt silne jak na zjawiska
     społeczne. Takiego zbioru nie wybieramy do projektu."
  ),

  lc_h2("ch2-sec-04", "Role zmiennych w projekcie"),
  lc_p("Gdy zbiór jest wybrany, zespół przegląda wszystkie zmienne i ustala,
    do czego każda może posłużyć."),
  pg_compare("2.9", "Rycina", pgw_fig_dict),
  lc_p("Z siedemnastu zmiennych do hipotez trafi sześć. To zwykła proporcja:
    część kolumn porządkuje zbiór, część opisuje próbę, a dwie mają we
    wszystkich wierszach tę samą wartość. Zmienna, która się nie zmienia,
    nie może niczego wyjaśnić."),
  lc_p("Po tym kroku zespół wypełnia w karcie trzy pola."),
  pg_compare("2.10", "Karta projektu", function(label, variant) figure_panel(label = label, title = "Karta zespołu po wyborze zbioru",
      if (variant == "B") pg_fold_card(pgw_karta_values, 2) else pgw_karta(2))),
  pgw_note_own_data(),

  lc_recap(
    "Temat wybieramy według zainteresowań zespołu; to zrozumienie tematu decyduje o jakości pytań i obrony.",
    "Statystyka publiczna to głównie zestawienia; zbudowanie z nich bazy bywa pracochłonne.",
    "Zbiór musi mieć udokumentowane pochodzenie i jasną jednostkę obserwacji.",
    "Zbiór bez informacji o sposobie zebrania danych może być syntetyczny; takiego nie wybieramy."
  ),

  lc_chapter_next("03", "Obszar badawczy, cel badania, pytanie i hipoteza badawcza",
    "Mamy temat i dane. Teraz zamieniamy temat na pytania i hipotezy.",
    "ch3")
))
