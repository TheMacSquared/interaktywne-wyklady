# ============================================================================
# CHAPTER 0: Wprowadzenie — historia, pytanie, plan wykładu
# Rysunki i źródła faktów: modules/historia.R. Nazwy rozdziałów w planie są takie
# same jak ich tytuły; po zmianie tytułu popraw plan.
# ============================================================================

ch0_ui <- lecture_chapter(
  id = "ch-wprowadzenie", num = "00", title = "Wprowadzenie",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 00 · Testowanie hipotez",
      num    = "00",
      title  = "Wprowadzenie",
      lead   = "Dwie grupy prawie nigdy nie wypadają identycznie. Test
                statystyczny pomaga ocenić, czy różnicę da się wytłumaczyć samym
                przypadkiem."
    ),

    lc_p("Zaczniemy od badania, w którym wynik miał zdecydować o zdrowiu milionów
      dzieci, więc nie można było pomylić działania szczepionki z przypadkiem."),

    h_polio,

    lc_p("To samo pytanie zadamy w dużo spokojniejszych okolicznościach: czy telefon
      leżący na biurku pogarsza koncentrację? Jeśli różnice takie jak
      zaobserwowana często powstają przypadkiem, wynik niczego nie dowodzi. Jeśli
      przypadek daje je rzadko, mamy powód uznać, że telefon ma wpływ. W obu
      przypadkach możemy się pomylić, dlatego wykład zaczyna się od tego, jak
      często."),

    lc_h2("ch0-plan", "Plan wykładu"),

    lc_p("Pierwsze trzy rozdziały budują sposób rozumowania wspólny dla wszystkich
      testów. Kolejne stosują go do różnych pytań, a dwa ostatnie pomagają ocenić
      wynik i wybrać test."),

    lc_map_table(
      questions = c(
        "Jak zamienić pytanie na hipotezy i jak często decyzja bywa błędna?",
        "Czy średnia albo odsetek różni się od podanej wartości?",
        "Czy dwie cechy są ze sobą związane?",
        "Czy grupy się różnią?",
        "Czy różnica jest na tyle duża, żeby miała znaczenie?",
        "Który test wybrać?"),
      chapters = c(
        "01–03: hipotezy, błędy, moc testu i p-wartość",
        "04–05: jedna zmienna",
        "06–07: związek dwóch zmiennych",
        "08–09: porównanie grup",
        "10: Wielkość efektu",
        "11: Wybór testu statystycznego"),
      tools = c(
        "hipoteza zerowa i alternatywna, p-wartość",
        "test t jednej próby, test dwumianowy",
        "test korelacji Pearsona, test χ² niezależności",
        "testy t dla dwóch prób, ANOVA",
        "miary siły efektu",
        "drzewo wyboru testu"),
      caption = "Sześć pytań, na które odpowiadają testy"
    ),

    lc_h2("ch0-umiemy", "Co już umiemy"),

    lc_p("Z „Przedziałów ufności” wracają błąd standardowy i zmienność próbkowa. Tam
      pytaliśmy, gdzie leży parametr, i sprawdzaliśmy, czy przedział obejmuje
      wartość progową. Ze „Związków dwóch zmiennych” wracają trzy pary typów
      zmiennych: dla każdej poznamy test. Dochodzi jedno nowe pojęcie: test
      statystyczny, który zamiast zakresu wartości daje decyzję."),

    lc_chapter_next(
      num       = "01",
      title     = "Hipoteza zerowa i alternatywna",
      lead      = "jak test oddziela efekt od przypadku",
      target_id = "ch-logika"
    )
  )
)
