# Tab 0: Wprowadzenie — wstęp do wykładu o jakości danych

ch0_ui <- lecture_chapter(id = "ch0", num = "0", title = "Pytanie badawcze a dane", content = tagList(

  lc_chapter_hero(
    kicker = "Rozdział 00 · Co czyni dobry zbiór danych?",
    num    = "00",
    title  = "Pytanie badawcze a dane",
    lead   = "Dobra analiza zaczyna się przed pierwszym testem: od sprawdzenia,
              czy dane naprawdę odpowiadają na pytanie badawcze i czy da się
              je sensownie analizować."
  ),

  lc_p("Zaczniemy od błędu, który trafił do setek prac naukowych, chociaż nikt
    się nie pomylił w obliczeniach."),

  h_genes,

  lc_p("Dane mogą być błędne, nawet gdy wyglądają porządnie i nic nie zgłasza
    błędu. Jeśli usterkę zauważymy przed analizą, często da się ją naprawić.
    Jeśli po analizie, trzeba liczyć od nowa, a jeśli wcale, zostanie we
    wnioskach."),

  lc_h2("ch0-sec-01", "Problemy dyskwalifikujące i naprawialne"),

  lc_p("W dotychczasowych wykładach dane były gotowe: ankieta studentów, okręgi
    szkolne z Kalifornii, pingwiny z Antarktydy. Wiedzieliśmy, które zmienne
    są ilościowe, a które jakościowe, i mogliśmy od razu liczyć średnie,
    ", gloss("przedział ufności", "przedziały ufności"), ", testy i regresję.
    We własnej analizie tabelę trzeba najpierw ocenić: nie każdy zbiór
    odpowiada na pytanie badawcze i nie na każdym da się wiarygodnie liczyć.
    Jak dojść do tematu, pytań i hipotez oraz gdzie szukać danych, omawia
    wykład „Projekt grupowy I”. Tutaj zakładamy, że pytanie już jest,
    a oceniamy sam zbiór."),

  lc_p("Jedne problemy dyskwalifikują dane od razu i żadna metoda ich nie
    naprawi. Inne wymagają pracy, ale po oczyszczeniu dane nadal są
    użyteczne. Ten wykład uczy odróżniać jedne od drugich. Przed przejściem
    dalej zastanów się przez chwilę, co warto sprawdzić najpierw po otwarciu
    nieznanego zbioru danych i co może w nim pójść nie tak. Porównaj potem
    swoją listę z katalogiem z następnego rozdziału."),

  lc_h2("ch0-sec-02", "Plan wykładu"),

  lc_p("Rozdział 1 to katalog siedmiu typowych problemów z listą kontrolną na
    końcu. Rozdziały 2–9 to osiem zbiorów danych do samodzielnej oceny. Każdy
    ma ten sam układ: opis zbioru, podgląd danych, eksploracja i werdykt.
    Najwięcej daje ocena zbioru według listy kontrolnej przed przeczytaniem
    werdyktu."),

  lc_map_table(
    questions = c(
      "Co może pójść nie tak w tabeli z danymi?",
      "Które usterki przekreślają zbiór, a które da się naprawić?",
      "Czy kilka osób w grupie wystarczy?",
      "Ile braków to już za dużo?",
      "Czy dwa tysiące wierszy to dwa tysiące obserwacji?",
      "Co, jeśli prawie wszyscy odpowiedzieli tak samo?",
      "Co zrobić z odpowiedziami wpisanymi na dowolny sposób?",
      "Czy nietypowa wartość to błąd?",
      "Jak wygląda ankieta, którą można analizować od razu?"),
    chapters = c(
      "Problemy jakości danych",
      "Kryteria krytyczne i kryteria naprawialne",
      "Liczba obserwacji, precyzja oszacowania i moc testu",
      "Odsetek braków danych i kompletne obserwacje",
      "Jednostka obserwacji i agregacja",
      "Zmienność zmiennej i niezbalansowane grupy",
      "Przekodowanie i standaryzacja odpowiedzi",
      "Błąd w danych a wartość odstająca",
      "Spójne kodowanie odpowiedzi"),
    tools = c(
      "katalog problemów, lista kontrolna",
      "szkoły w Kalifornii",
      "ankieta na grupie",
      "pingwiny z Antarktydy",
      "filmy Tarantino",
      "oceny hotelu boutique",
      "formularz rejestracyjny",
      "badania laboratoryjne",
      "ankieta studencka"),
    caption = "Dziewięć pytań do zbioru danych", tool_label = "Na czym to zobaczymy"
  ),

  lc_chapter_next(
    num = "01",
    title = "Problemy jakości danych",
    lead = "Siedem typowych problemów w danych i to, jak rozpoznać je w tabeli i na wykresie.",
    target_id = "ch1"
  )
))
