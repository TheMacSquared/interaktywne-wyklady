# ============================================================================
# CHAPTER 0: Wprowadzenie — historia, pytanie, plan wykładu
# Rysunki i źródła faktów: modules/historia.R. Nazwy rozdziałów w planie są takie
# same jak ich tytuły; po zmianie tytułu popraw plan.
# ============================================================================

ch0_ui <- lecture_chapter(
  id = "ch-wprowadzenie", num = "00", title = "Wprowadzenie",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 00 · Przedziały ufności",
      num    = "00",
      title  = "Wprowadzenie",
      lead   = "Wynik z kilku pomiarów jest niepełny, dopóki nie wiadomo, jak
                bardzo może się mylić."
    ),

    lc_p("Większość metod statystycznych ma w historii matematyka. Ta, od której
      zaczniemy, zawdzięcza dużo piwowarowi."),

    h_gosset,

    lc_p("Gosset miał kilka próbek jęczmienia, my mamy pomiary kilkudziesięciu osób i
      ich średni wzrost. O ile ta średnia może się różnić od średniej wszystkich
      studentów? Jeśli próba jest duża, a pomiary podobne do siebie, zwykle
      niewiele. Jeśli próba jest mała albo bardzo zróżnicowana, sama średnia
      obiecuje dokładność, której nie ma. W obu przypadkach warto podać nie tylko
      wynik, lecz także
      zakres wartości, które da się pogodzić z tymi pomiarami."),

    lc_h2("ch0-plan", "Plan wykładu"),

    lc_p("Od pojedynczej liczby przejdziemy do przedziału, a na końcu do planowania
      badania."),

    lc_map_table(
      questions = c(
        "O ile typowo myli się wynik z próby?",
        "Jak podać wynik razem z niepewnością?",
        "Jak zrobić to dla średniej?",
        "Jak zrobić to dla odsetka?",
        "Ile osób trzeba zbadać?"),
      chapters = c(
        "Estymator i błąd standardowy",
        "Przedział ufności i poziom ufności",
        "Przedział ufności dla średniej",
        "Przedział ufności dla proporcji",
        "Szerokość przedziału i planowanie wielkości próby"),
      tools = c(
        "błąd standardowy",
        "poziom ufności",
        "rozkład t-Studenta",
        "błąd standardowy proporcji",
        "margines błędu, liczebność próby"),
      caption = "Pięć pytań o dokładność wyniku"
    ),

    lc_h2("ch0-umiemy", "Co już umiemy"),

    lc_p("Wykład „Rozkłady prawdopodobieństwa” zakończył się centralnym twierdzeniem
      granicznym: średnie z wielu prób układają się w przewidywalny rozkład. Tam
      znaliśmy populację i pytaliśmy, jakie próby mogą z niej wyjść. Teraz
      odwracamy kierunek: mamy jedną próbę i pytamy o populację. Dochodzi jedno
      nowe pojęcie: przedział ufności."),

    lc_chapter_next(
      num       = "01",
      title     = "Estymator i błąd standardowy",
      lead      = "o ile myli się wynik z jednej próby",
      target_id = "ch-estymacja"
    )
  )
)
