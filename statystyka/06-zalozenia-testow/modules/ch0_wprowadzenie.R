# ============================================================================
# CHAPTER 0: Wprowadzenie — historia, pytanie, plan wykładu
# Rysunki i źródła faktów: modules/historia.R. Nazwy rozdziałów w planie są takie
# same jak ich tytuły; po zmianie tytułu popraw plan.
# ============================================================================

ch0_ui <- lecture_chapter(
  id = "ch-wprowadzenie", num = "00", title = "Wprowadzenie",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 00 · Założenia testów",
      num    = "00",
      title  = "Wprowadzenie",
      lead   = "Poprawny rachunek oparty na złym założeniu daje zły wynik i nic w
                samym rachunku tego nie pokaże."
    ),

    lc_p("Każda metoda przyjmuje coś o danych, które dostaje. Zaczniemy od sondy
      kosmicznej, w której jedno takie założenie okazało się fałszywe."),

    h_mco,

    lc_p("Program statystyczny zachowuje się podobnie. Policzy test t dla dowolnych
      danych, zawsze poda p-wartość i nie zapyta, czy dane pasują do metody. Jeśli
      założenia są spełnione, wynikowi można zaufać. Jeśli nie są, trzeba ocenić,
      czy naruszenie naprawdę szkodzi wnioskowi, i w razie potrzeby wybrać inną
      metodę."),

    lc_h2("ch0-plan", "Plan wykładu"),

    lc_p("Trzy pierwsze rozdziały omawiają najczęstsze założenia, a ostatni zbiera
      wszystko w jednym miejscu."),

    lc_map_table(
      questions = c(
        "Czy kształt danych może zepsuć wniosek?",
        "Co, jeśli grupy mają różny rozrzut?",
        "Co, jeśli w tabeli jest mało obserwacji?",
        "Czym zastąpić test, który nie pasuje do danych?"),
      chapters = c(
        "Założenie normalności i wykres Q-Q",
        "Jednorodność wariancji i test Welcha",
        "Założenia testu χ², testu Fishera i korelacji",
        "Testy parametryczne i nieparametryczne"),
      tools = c(
        "wykres Q-Q",
        "test Welcha",
        "liczebności oczekiwane, test Fishera",
        "mapa: metoda, założenia, alternatywa"),
      caption = "Cztery pytania przed zaufaniem wynikowi"
    ),

    lc_h2("ch0-umiemy", "Co już umiemy"),

    lc_p("Każdy test z „Testowania hipotez” kończył się krótką listą założeń: rozkład
      zbliżony do normalnego, równe wariancje w grupach, niezbyt małe liczebności
      oczekiwane. Wtedy przyjmowaliśmy je na wiarę. Teraz nauczymy się je
      sprawdzać i oceniać, kiedy naruszenie ma znaczenie, a kiedy można je
      pominąć."),

    lc_chapter_next(
      num       = "01",
      title     = "Założenie normalności i wykres Q-Q",
      lead      = "kiedy kształt danych ma znaczenie",
      target_id = "ch-normalnosc"
    )
  )
)
