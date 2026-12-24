# ============================================================================
# CHAPTER 0: Wprowadzenie — historia, pytanie, plan wykładu
# Rysunki i źródła faktów: modules/historia.R. Nazwy rozdziałów w planie są takie
# same jak ich tytuły; po zmianie tytułu popraw plan.
# ============================================================================

ch0_ui <- lecture_chapter(
  id = "ch-wprowadzenie", num = "00", title = "Wprowadzenie",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 00 · Rozkłady prawdopodobieństwa",
      num    = "00",
      title  = "Wprowadzenie",
      lead   = "Przypadek nie rozkłada wyników równo. Model mówi, jakich
                nierówności można się po nim spodziewać."
    ),

    lc_p("W wynikach losowych łatwo zobaczyć wzór, którego nie ma. Zaczniemy od
      miasta, w którym takie wrażenie decydowało o tym, gdzie ludzie czuli się
      bezpiecznie."),

    h_bombs,

    lc_p("Z ankietą jest podobnie. Opisuje 200 konkretnych studentów, a my chcemy
      powiedzieć coś o następnym. Jeśli znamy regułę, według której powstają
      wyniki, policzymy szansę każdego z nich, także takiego, którego jeszcze nie
      widzieliśmy. Jeśli reguła nie pasuje do danych, wszystkie policzone z niej
      szanse będą złe. Dlatego model zawsze porównujemy z danymi."),

    lc_h2("ch0-plan", "Plan wykładu"),

    lc_p("Najpierw poznamy samo pojęcie rozkładu, potem gotowe rozkłady, a na końcu
      powód, dla którego jeden z nich wraca tak często."),

    lc_map_table(
      questions = c(
        "Jak często pojawia się każdy wynik?",
        "Na jaki wynik można liczyć w długim okresie?",
        "Jaki mechanizm stoi za zliczeniami?",
        "Co, jeśli wynik może być dowolną liczbą z przedziału?",
        "Jak policzyć szansę, gdy wyniki układają się w dzwon?",
        "Jak zachowuje się średnia z wielu obserwacji?"),
      chapters = c(
        "Zmienna losowa i rozkład prawdopodobieństwa",
        "Wartość oczekiwana i wariancja",
        "Rozkłady dyskretne",
        "Funkcja gęstości i dystrybuanta",
        "Rozkład normalny i standaryzacja",
        "Rozkład próbkowy i centralne twierdzenie graniczne"),
      tools = c(
        "częstość a prawdopodobieństwo",
        "E(X) i Var(X)",
        "cztery gotowe rozkłady",
        "pole pod krzywą",
        "rozkład N(μ, σ), wartość z",
        "rozkład średniej z próby"),
      caption = "Sześć pytań o wyniki losowe"
    ),

    lc_h2("ch0-umiemy", "Co już umiemy"),

    lc_p("Ze „Statystyki opisowej” wracają częstości względne, histogram, średnia i
      odchylenie standardowe. Opisywały zebrane dane, a teraz dostaną odpowiedniki
      po stronie modelu. Dochodzi jedno nowe pojęcie: rozkład prawdopodobieństwa,
      czyli reguła, która mówi, czego się spodziewać, zanim zbierzemy dane."),

    lc_chapter_next(
      num       = "01",
      title     = "Zmienna losowa i rozkład prawdopodobieństwa",
      lead      = "od częstości w danych do prawdopodobieństwa w modelu",
      target_id = "ch-most"
    )
  )
)
