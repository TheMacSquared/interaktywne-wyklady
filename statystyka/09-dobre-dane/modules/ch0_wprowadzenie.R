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

  lc_p("Rozdział 1 to katalog siedmiu typowych problemów w danych. Każdy
    pokazujemy na małym przykładzie: jak wygląda w tabeli, jak na wykresie,
    czym grozi w analizie i co można z nim zrobić. Katalog kończy lista
    kontrolna, która zbiera wszystkie kryteria w jednym miejscu."),

  lc_p("Rozdziały 2–9 to osiem zbiorów danych do samodzielnej oceny.
    Każdy ma ten sam układ: opis zbioru, podgląd danych, eksploracja
    i werdykt. Część zbiorów jest wzorcowa, część ma usterki do naprawienia,
    a część nie nadaje się do klasycznej analizy statystycznej. Najwięcej
    daje samodzielna ocena zbioru według listy kontrolnej przed
    przeczytaniem werdyktu."),

  lc_chapter_next(
    num = "01",
    title = "Problemy jakości danych",
    lead = "Siedem typowych problemów w danych i to, jak rozpoznać je w tabeli i na wykresie.",
    target_id = "ch1"
  )
))
