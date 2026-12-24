# ============================================================================
# CHAPTER 0: Wprowadzenie — historia, pytanie, plan wykładu
# Rysunki i źródła faktów: modules/historia.R. Nazwy rozdziałów w planie są takie
# same jak ich tytuły; po zmianie tytułu popraw plan.
# ============================================================================

ch0_ui <- lecture_chapter(
  id = "ch-wprowadzenie", num = "00", title = "Wprowadzenie",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 00 · Statystyka opisowa",
      num    = "00",
      title  = "Wprowadzenie",
      lead   = "Jedna liczba potrafi streścić setki obserwacji, ale zawsze coś
                pomija. Opis danych polega na tym, żeby wiedzieć co."
    ),

    lc_p("Najczęściej liczoną statystyką jest średnia. Zaczniemy od pytania, ilu ludzi
      naprawdę jest przeciętnych."),

    h_pilot,

    lc_p("Przed nami zadanie tego samego rodzaju. W ankiecie 200 studentów podało
      między innymi kierunek, wzrost, czas dojazdu i zadowolenie ze studiów. Jak
      opisać te odpowiedzi w kilku zdaniach i nie zgubić tego, co ważne? Jeśli
      odpowiedzi skupiają się wokół jednej wartości, wystarczą dwie liczby: gdzie
      leży środek i jak daleko od niego są pozostali. Jeśli kilka osób mocno
      odstaje albo odpowiedzi są kategoriami, te same liczby wprowadzą w błąd i
      trzeba sięgnąć po inne."),

    lc_h2("ch0-plan", "Plan wykładu"),

    lc_p("Opis ankiety rozkłada się na pięć pytań. Każdy rozdział odpowiada na jedno z
      nich."),

    lc_map_table(
      questions = c(
        "Co wolno zrobić z daną zmienną?",
        "Jak opisać odpowiedzi, których nie da się uśrednić?",
        "Gdzie leży typowa wartość?",
        "Jak bardzo obserwacje różnią się od siebie?",
        "Czego nie widać w średniej i odchyleniu?"),
      chapters = c(
        "Zmienne ilościowe i jakościowe",
        "Tabela częstości i dominanta",
        "Statystyki położenia",
        "Statystyki rozrzutu",
        "Skośność i kurtoza"),
      tools = c(
        "typ zmiennej",
        "częstości, wykres słupkowy, dominanta",
        "średnia, mediana, percentyle",
        "odchylenie standardowe, wykres pudełkowy",
        "kształt rozkładu"),
      caption = "Pięć pytań o jedną ankietę"
    ),

    lc_h2("ch0-umiemy", "Co już umiemy"),

    lc_p("Z wykładu „Dane i populacja” wracają obserwacja i zmienna oraz podział na
      opis próby i wniosek o populacji. Tutaj zajmujemy się wyłącznie opisem:
      każda liczba dotyczy tych 200 osób, które odpowiedziały. Nowe jest
      streszczanie całej kolumny danych jedną liczbą i pytanie, co ta liczba
      pomija."),

    lc_chapter_next(
      num       = "01",
      title     = "Zmienne ilościowe i jakościowe",
      lead      = "kiedy na liczbach wolno liczyć",
      target_id = "ch-typy"
    )
  )
)
