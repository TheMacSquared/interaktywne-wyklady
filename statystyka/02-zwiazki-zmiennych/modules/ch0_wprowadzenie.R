# ============================================================================
# CHAPTER 0: Wprowadzenie — historia, pytanie, plan wykładu
# Rysunki i źródła faktów: modules/historia.R. Nazwy rozdziałów w planie są takie
# same jak ich tytuły; po zmianie tytułu popraw plan.
# ============================================================================

ch0_ui <- lecture_chapter(
  id = "ch-wprowadzenie", num = "00", title = "Wprowadzenie",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 00 · Związki dwóch zmiennych",
      num    = "00",
      title  = "Wprowadzenie",
      lead   = "Związek dwóch cech widać dopiero wtedy, gdy porównujemy grupy
                uczciwie, czyli odsetki i rozkłady zamiast surowych liczb."
    ),

    lc_p("Dotąd opisywaliśmy każdą cechę osobno. Zaczniemy od lekarza, który zestawił
      dwie i dzięki temu zrozumiał, skąd bierze się choroba."),

    h_snow,

    lc_p("W tym wykładzie zadamy podobne pytanie o zwykłe dane: płeć kierowcy i wynik
      kontroli drogowej, branżę i pensję, staż i pensję. Czy jedna cecha mówi coś
      o drugiej? Jeśli druga cecha rozkłada się tak samo w każdej grupie, związku
      nie ma. Jeśli się różni, związek jest, ale trzeba jeszcze sprawdzić, czy nie
      tworzy go coś trzeciego."),

    lc_h2("ch0-plan", "Plan wykładu"),

    lc_p("Każdy rozdział odpowiada na jedno pytanie. Trzy środkowe różnią się typami
      zmiennych, a ostatni pokazuje, kiedy trzeba uważać."),

    lc_map_table(
      questions = c(
        "Co to znaczy, że dwie cechy są związane?",
        "Czy płeć kierowcy wiąże się z wynikiem kontroli?",
        "Czy branża mówi coś o pensji?",
        "Czy pensja rośnie ze stażem?",
        "Kiedy poprawnie policzona liczba wprowadza w błąd?"),
      chapters = c(
        "Związek zmiennych",
        "Tabela krzyżowa i rozkład warunkowy",
        "Porównanie grup",
        "Wykres rozrzutu i korelacja Pearsona",
        "Korelacja pozorna i paradoks Simpsona"),
      tools = c(
        "trzy pary typów zmiennych",
        "procenty w wierszach tabeli",
        "średnie, mediany i wykresy pudełkowe obok siebie",
        "wykres rozrzutu, współczynnik r",
        "zmienna zakłócająca"),
      caption = "Pięć pytań o dwie cechy naraz"
    ),

    lc_h2("ch0-umiemy", "Co już umiemy"),

    lc_p("Ze „Statystyki opisowej” wracają częstości, średnie, odchylenia, histogramy
      i wykresy słupkowe. Tam opisywały jedną zmienną, tutaj policzymy je osobno w
      grupach i porównamy. Dochodzi jedno nowe pojęcie: związek zmiennych."),

    lc_chapter_next(
      num       = "01",
      title     = "Związek zmiennych",
      lead      = "trzy pary typów zmiennych i trzy sposoby opisu",
      target_id = "ch-mapa"
    )
  )
)
