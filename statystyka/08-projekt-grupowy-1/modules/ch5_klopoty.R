# ============================================================================
# Rozdział 5: Definicja zmiennej zależnej i łączenie tabel
# ============================================================================
# Dwa kłopoty z danymi w tym samym schemacie: sytuacja, kłopot, decyzja.

ch5_ui <- lecture_chapter(id = "ch5", num = "5", title = "Dwa częste kłopoty z danymi", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 05 · Dwa częste kłopoty z danymi",
    num    = "05",
    title  = "Definicja zmiennej zależnej i łączenie tabel",
    lead   = "Zmienna zależna musi u wszystkich obserwacji znaczyć to samo,
              a wiersz tabeli musi być tym, o co pytamy. Gdy kolumna miesza
              kilka znaczeń, trzeba ją zdefiniować na nowo. Gdy dane są
              w dwóch tabelach, trzeba najpierw wybrać jednostkę obserwacji,
              a potem połączyć je po wspólnym kluczu."
  ),

  lc_p("Zespół od pingwinów miał szczęście: jedna gotowa tabela i masa, która
    dla każdego ptaka znaczy to samo. Dwa inne zespoły trafiły na kłopoty,
    które w projektach zdarzają się często. Oba przykłady i ich dane są
    wymyślone."),

  lc_h2("ch5-sec-01", "Kolumna, która znaczy różne rzeczy"),
  lc_h3("Sytuacja"),
  lc_p("Dwie osoby z zespołu są wolontariuszami w schronisku dla psów. Widzą,
    że niektóre psy znajdują dom po kilku dniach, a inne czekają miesiącami.
    Schronisko udostępnia im rejestr z 2023 roku: około 1200 psów
    i 21 kolumn."),
  pg_compare("5.1", "Scena", sch_fig_question),
  lc_h3("Kłopot"),
  sch_problem(),
  lc_h3("Decyzja"),
  sch_decision(),
  lc_more("Rejestr i gotowa karta tego zespołu",
    pg_compare("5.3", "Dane", sch_fig_preview),
    sch_karta()),

  lc_h2("ch5-sec-02", "Dane w dwóch tabelach"),
  lc_h3("Sytuacja"),
  lc_p("Drugi zespół zna eksperyment z telefonem z wykładu o testowaniu
    hipotez: 80 studentów, połowa z telefonem na biurku, połowa z telefonem
    w plecaku, na końcu test koncentracji. Zespół pyta szerzej, od czego
    zależy koncentracja, więc oprócz wyników testu chce wykorzystać ankietę
    o śnie i nawykach."),
  pg_compare("5.4", "Scena", tel_fig_question),
  lc_h3("Kłopot"),
  tel_problem(),
  lc_h3("Decyzja"),
  tel_decision(),
  lc_more("Gotowa karta tego zespołu", tel_karta()),

  lc_recap(
    "Zanim kolumna zostanie zmienną zależną, sprawdzamy, czy u wszystkich obserwacji znaczy to samo.",
    "Jednostkę obserwacji wybieramy według pytania, zanim połączymy tabele.",
    "Kilka pomiarów tej samej osoby nie zastąpi pomiarów kilku osób.",
    "Po połączeniu liczymy wiersze i sprawdzamy, kto nie ma dopasowania."
  ),

  lc_chapter_next("06", "Polecenie dla modelu językowego i weryfikacja źródeł",
    "Jak korzystać ze sztucznej inteligencji przy szukaniu danych.", "ch6")
))
