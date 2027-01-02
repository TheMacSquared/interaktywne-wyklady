# ==============================================================================
# Poradniki „Jak to zrobić w LOS-stat”: analiza ryzyka
# ==============================================================================
#
#   source(file.path(project_root, "los-stat", "poradniki.R"), local = TRUE)
#   ...
#   los_stat_guide("rozklad-geometryczny")
#
# Mechanizm jest w shared/los_stat.R, opis pracy w README.md.
# ==============================================================================

.los_stat_dir <- file.path(project_root, "los-stat")
source(file.path(shared_root, "los_stat.R"), local = TRUE)

# Menu Rozkłady; y: środek klikanej pozycji na zrzucie.
.los_dist_menu <- function(name, y, at_x) {
  .los_step("Menu",
    .los_shot("rozklady-menu.webp", 1456, 832,
      "Karta Analizy z rozwiniętym menu Rozkłady: rozkłady ciągłe i dyskretne.",
      .los_click(c(372, 112), c(202, 90, 370, 140)),
      .los_click(c(at_x, y), c(212, y - 24, 535, y + 24))),
    "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Rozkłady"), " i wybierz ",
    .los_ui(name), ".")
}

.los_nb_params <- function(...) {
  .los_step("Parametry",
    .los_shot("ujemny-parametry.webp", 1204, 688,
      "Panel Rozkład ujemny dwumianowy: r = 4, p = 0.4, X = numer próby, w której pada r-ty sukces.",
      .los_click(c(762, 228), c(78, 204, 720, 251)),
      .los_click(c(850, 288), c(78, 264, 720, 311))),
    ...)
}

.los_stat_guides <- list(
  "rozklad-geometryczny" = list(
    title   = "Prawdopodobieństwo i kwantyl w rozkładzie geometrycznym",
    version = "1.6.0",
    intro   = tagList("Skaner w sortowni nie odczytuje 4% etykiet, niezależnie od siebie. Jaka jest
      szansa, że pierwsza nieczytelna etykieta pojawi się najpóźniej przy 30. paczce? Ile paczek
      trzeba sprawdzić, żeby trafić na nią z prawdopodobieństwem 95%?"),
    steps = list(
      .los_dist_menu("Rozkład geometryczny", 726, 500),
      .los_step("Parametry",
        .los_shot("geometryczny-parametry.webp", 1204, 688,
          "Panel Rozkład geometryczny: p = 0.04 i zaznaczone X = numer próby, w której pada pierwszy sukces.",
          .los_click(c(682, 228), c(78, 204, 640, 251)),
          .los_click(c(892, 330), c(78, 311, 850, 348))),
        "Wpisz ", .los_ui("p = 0.04"), " i wybierz ", .los_ui("X = numer próby"),
        ". Program domyślnie liczy porażki przed pierwszym sukcesem, czyli liczbę o 1 mniejszą
         niż X z wykładu. Sukcesem jest tu nieczytelna etykieta."),
      .los_step("Pytanie",
        .los_shot("geometryczny-pytanie.webp", 1204, 688,
          "Części Funkcja i Momenty: zaznaczone Oblicz prawdopodobieństwo, x1 = 30, P(X ≤ x1) i wartość oczekiwana.",
          .los_click(c(505, 93), c(78, 75, 467, 111)),
          .los_click(c(402, 147), c(78, 123, 361, 171)),
          .los_click(c(275, 249), c(78, 231, 235, 267)),
          .los_click(c(545, 528), c(78, 510, 505, 546))),
        "Zaznacz ", .los_ui("Oblicz prawdopodobieństwo"), ", wpisz ", .los_ui("x1 = 30"),
        " i wybierz ", .los_ui("P(X ≤ x1)"), ", czyli „najpóźniej przy 30.”. Zaznacz też ",
        .los_ui("Pokaż wartość oczekiwaną E[X]"), "."),
      .los_step("Wynik",
        .los_shot("geometryczny-wynik.webp", 1259, 719,
          "Tabele wyników: prawdopodobieństwo 0.70614 i wartość oczekiwana 25."),
        "P(X ≤ 30) = 0.706, a średnio pierwsza nieczytelna etykieta pojawia się przy 25. paczce.
         Opcja ", .los_ui("P(X ≥ x1)"), " obejmuje też x1, więc „więcej niż 30” wymaga wpisania x1 = 31."),
      .los_step("Kwantyl",
        .los_shot("geometryczny-kwantyl.webp", 1204, 688,
          "Część Funkcja: odznaczone Oblicz prawdopodobieństwo, zaznaczone Oblicz kwantyl(e), p = 0.95 i kwantyl kumulatywny.",
          .los_click(c(500, 93), c(78, 75, 467, 111)),
          .los_click(c(832, 93), c(533, 75, 790, 111)),
          .los_click(c(990, 147), c(533, 123, 836, 171)),
          .los_click(c(880, 201), c(533, 183, 838, 219))),
        "Teraz pytanie odwrotne. Odznacz ", .los_ui("Oblicz prawdopodobieństwo"), ", zaznacz ",
        .los_ui("Oblicz kwantyl(e)"), ", wpisz ", .los_ui("p = 0.95"), " i wybierz ",
        .los_ui("kwantyl kumulatywny"), ". To p jest poziomem pewności, a nie szansą sukcesu."),
      .los_step("Odczyt",
        .los_shot("geometryczny-kwantyl-wynik.webp", 1109, 634,
          "Tabela wyników: kwantyl 74 dla p = 0.95."),
        "Kwantyl rzędu 0.95 to 74: tyle paczek wystarcza w co najmniej 95% serii, choć średnia
         wynosi 25. Medianę odczytasz tak samo, wpisując p = 0.5.")
    )
  ),

  "rozklad-ujemny-dwumianowy" = list(
    title   = "Prawdopodobieństwo w rozkładzie ujemnym dwumianowym",
    version = "1.6.0",
    intro   = tagList("Ankieter dzwoni, dopóki nie przeprowadzi 4 wywiadów. Każdy telefon, niezależnie
      od pozostałych, kończy się wywiadem z prawdopodobieństwem 0.4. Jaka jest szansa, że wystarczy
      12 telefonów?"),
    steps = list(
      .los_dist_menu("Rozkład ujemny dwumianowy", 777, 566),
      .los_nb_params("Wpisz liczbę sukcesów ", .los_ui("r = 4"), " i prawdopodobieństwo ",
        .los_ui("p = 0.4"), ". Zostaw ustawienie ", .los_ui("X = numer próby"),
        ": wtedy X liczy wszystkie telefony, tak jak we wzorze (5.5). Druga opcja liczy tylko
         telefony bez wywiadu."),
      .los_step("Pytanie",
        .los_shot("ujemny-pytanie.webp", 1204, 688,
          "Części Funkcja i Momenty: zaznaczone Oblicz prawdopodobieństwo, x1 = 12, P(X ≤ x1) i wartość oczekiwana.",
          .los_click(c(505, 93), c(78, 75, 467, 111)),
          .los_click(c(402, 147), c(78, 123, 361, 171)),
          .los_click(c(275, 249), c(78, 231, 235, 267)),
          .los_click(c(545, 528), c(78, 510, 505, 546))),
        "Zaznacz ", .los_ui("Oblicz prawdopodobieństwo"), ", wpisz ", .los_ui("x1 = 12"),
        " i wybierz ", .los_ui("P(X ≤ x1)"), ". Zaznacz też ",
        .los_ui("Pokaż wartość oczekiwaną E[X]"), "."),
      .los_step("Wynik",
        .los_shot("ujemny-wynik.webp", 1073, 613,
          "Tabele wyników: prawdopodobieństwo 0.77466 i wartość oczekiwana 10."),
        "P(X ≤ 12) = 0.775. Średnio potrzeba E(X) = 10 telefonów, a 12 telefonów nie wystarcza
         w około 23% serii."),
      .los_step("Odczyt",
        .los_shot("ujemny-wykres.webp", 1274, 728,
          "Wykres słupkowy rozkładu liczby telefonów z wyróżnionymi słupkami od 4 do 12."),
        "Wyróżnione słupki od 4 do 12 składają się na wynik. Wykres zaczyna się od 4, bo mniej
         telefonów nie może dać czterech wywiadów.")
    )
  ),

  "limit-planistyczny" = list(
    title   = "Limit planistyczny jako kwantyl",
    version = "1.6.0",
    intro   = tagList("Ankieter dzwoni, dopóki nie przeprowadzi 4 wywiadów, a telefon kończy się
      wywiadem z prawdopodobieństwem 0.4. Ile telefonów zaplanować, żeby wystarczyło w co najmniej
      95% przypadków?"),
    steps = list(
      .los_dist_menu("Rozkład ujemny dwumianowy", 777, 566),
      .los_nb_params("Wpisz ", .los_ui("r = 4"), " i ", .los_ui("p = 0.4"), ". Zostaw ustawienie ",
        .los_ui("X = numer próby"), ", żeby limit obejmował wszystkie telefony."),
      .los_step("Kwantyl",
        .los_shot("ujemny-kwantyl.webp", 1204, 688,
          "Część Funkcja: zaznaczone Oblicz kwantyl(e), p = 0.95 i kwantyl kumulatywny.",
          .los_click(c(832, 93), c(533, 75, 790, 111)),
          .los_click(c(990, 147), c(533, 123, 836, 171)),
          .los_click(c(880, 201), c(533, 183, 838, 219))),
        "Zaznacz ", .los_ui("Oblicz kwantyl(e)"), ", wpisz poziom ", .los_ui("p = 0.95"),
        " i wybierz ", .los_ui("kwantyl kumulatywny"), ". Domyślna opcja ",
        .los_ui("kwantyle przedziału centralnego"), " podaje dwie granice i do limitu się nie nadaje."),
      .los_step("Odczyt",
        .los_shot("ujemny-kwantyl-wynik.webp", 1216, 695,
          "Wykres rozkładu liczby telefonów z linią kwantyla przy 17."),
        "Tabela podaje kwantyl 17, na wykresie zaznacza go przerywana linia. Limit planistyczny to
         17 telefonów, a średnia r/p = 10, więc zapas wynosi 7 telefonów.")
    )
  )
)
