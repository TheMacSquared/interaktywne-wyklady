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

# Kadr z panelem analizy albo arkuszem; takie zrzuty mają zawsze 1204 × 688 pikseli.
.los_panel <- function(file, alt, ...) {
  clicks <- list(...)
  # .los_move() zwraca parę kliknięć, więc spłaszczamy ją do zwykłej listy.
  clicks <- do.call(c, lapply(clicks, function(k) if (is.null(k$at)) k else list(k)))
  do.call(.los_shot, c(list(file, 1204, 688, alt), clicks))
}

# Przeniesienie zmiennej: wiersz na liście i strzałka przy polu (y środków na zrzucie).
.los_move <- function(row, arrow) list(
  .los_click(c(470, row), c(53, row - 24, 551, row + 24)),
  .los_click(c(590, arrow), c(572, arrow - 27, 639, arrow + 27)))

# Menu Ryzyko; y: środek klikanej pozycji na zrzucie.
.los_risk_menu <- function(name, y) {
  .los_step("Menu",
    .los_shot("ryzyko-menu.webp", 1276, 729,
      "Karta Analizy z rozwiniętym menu Ryzyko na końcu wstążki.",
      .los_click(c(872, 145), c(872, 113, 1064, 177)),
      .los_click(c(742, y), c(745, y - 30, 1268, y + 30))),
    "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Ryzyko"), " i wybierz ", .los_ui(name),
    ". Menu jest na końcu wstążki; jeśli go nie widać, przewiń ją strzałką ", .los_ui("›"), ".")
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
  ),

  # Wykład 01 -----------------------------------------------------------------
  "suma-iloczyn-zdarzen" = list(
    title   = "Prawdopodobieństwo sumy i iloczynu zdarzeń",
    version = "1.6.0",
    intro   = tagList("Losujemy jedną osobę spośród 1309 pasażerów Titanica. A: to kobieta, B: osoba
      przeżyła. Ile wynoszą P(A ∩ B) i P(A ∪ B)? Otwórz zbiór ", .los_ui("Titanic (pasażerowie)"),
      " z Biblioteki programu: przycisk menu obok nazwy LOS-stat, potem ", .los_ui("Otwórz"), " i ",
      .los_ui("Biblioteka"), ". Potrzebne są kolumny ", .los_var("sex"), " (płeć) i ",
      .los_var("survived"), " (czy przeżyła)."),
    steps = list(
      .los_risk_menu("Zdarzenia i warunkowanie", 278),
      .los_step("Zdarzenie A",
        .los_panel("titanic-pole-a.webp",
          "Panel Zdarzenia i warunkowanie z pustymi polami; na liście zmienne survived, sex, age, passengerClass.",
          .los_move(233, 216)),
        "Zaznacz ", .los_var("sex"), " i strzałką przenieś do pola ", .los_ui("A — ekspozycja / warunek"), "."),
      .los_step("Zdarzenie B",
        .los_panel("titanic-sex-pole-b.webp",
          "Zmienna sex jest w polu A; pole B — zdarzenie jest puste.",
          .los_move(185, 324)),
        "Przenieś ", .los_var("survived"), " do pola ", .los_ui("B — zdarzenie"), "."),
      .los_step("Poziomy i wyniki",
        .los_panel("titanic-sex-opcje.webp",
          "Poziom oznaczający A: female, poziom oznaczający B: yes, wszystkie dodatkowe wyniki odznaczone.",
          .los_click(c(1075, 318), c(336, 294, 1033, 342)),
          .los_click(c(765, 432), c(78, 414, 727, 450))),
        "W polu ", .los_ui("Poziom oznaczający B"), " zmień ", .los_ui("no"), " na ", .los_ui("yes"),
        ", bo B ma oznaczać przeżycie. Poziom A, czyli ", .los_ui("female"), ", jest już dobry. Odznacz ",
        .los_ui("Prawdopodobieństwa warunkowe i reguła iloczynu"), ": to temat następnego wykładu."),
      .los_step("Odczyt",
        .los_shot("titanic-sex-wynik.webp", 1073, 613,
          "Tabela liczebności: 339, 127, 161, 682, razem 1309. P(A) = 0.35600, P(B) = 0.38197, P(A ∩ B) = 0.25898, P(A ∪ B) = 0.47899."),
        "P(A ∩ B) = 339/1309 ≈ 0.259: kobiety, które przeżyły. P(A ∪ B) ≈ 0.479 obejmuje kobiety i
         wszystkich, którzy przeżyli. Aᶜ i Bᶜ w tabeli to dopełnienia, a wzór (1.5) na sumę program podaje
         w kolumnie Wzór.")
    )
  ),

  # Wykład 02 -----------------------------------------------------------------
  "porownanie-ryzyk" = list(
    title   = "Różnica i iloraz ryzyk z danych",
    version = "1.6.0",
    intro   = tagList("O ile większe było ryzyko śmierci w trzeciej klasie Titanica niż w pozostałych
      klasach? Otwórz z Biblioteki zbiór ", .los_ui("Titanic (pasażerowie)"), ". Potrzebne są kolumny ",
      .los_var("passengerClass"), " (klasa) i ", .los_var("survived"), " (czy osoba przeżyła). Uwaga na
      litery: w programie A jest warunkiem, a B zdarzeniem, odwrotnie niż we wzorze (2.6)."),
    steps = list(
      .los_risk_menu("Zdarzenia i warunkowanie", 278),
      .los_step("Warunek",
        .los_panel("titanic-pole-a.webp",
          "Panel Zdarzenia i warunkowanie z pustymi polami; na liście zmienne survived, sex, age, passengerClass.",
          .los_move(329, 216)),
        "Zaznacz ", .los_var("passengerClass"), " i strzałką przenieś do pola ",
        .los_ui("A — ekspozycja / warunek"), "."),
      .los_step("Zdarzenie",
        .los_panel("titanic-klasa-pole-b.webp",
          "Zmienna passengerClass jest w polu A; pole B — zdarzenie jest puste.",
          .los_move(185, 324)),
        "Przenieś ", .los_var("survived"), " do pola ", .los_ui("B — zdarzenie"), "."),
      .los_step("Poziomy i wyniki",
        .los_panel("titanic-klasa-opcje.webp",
          "Poziom oznaczający A: 3rd, poziom oznaczający B: no, zaznaczone Porównanie ryzyk (RD, RR).",
          .los_click(c(1075, 254), c(336, 230, 1033, 278)),
          .los_click(c(765, 432), c(78, 414, 727, 450)),
          .los_click(c(488, 480), c(78, 462, 450, 498))),
        "W polu ", .los_ui("Poziom oznaczający A"), " zmień ", .los_ui("1st"), " na ", .los_ui("3rd"),
        ". Poziom B zostaje ", .los_ui("no"), ", bo pytamy o śmierć. Odznacz prawdopodobieństwa
         warunkowe i zaznacz ", .los_ui("Porównanie ryzyk (RD, RR)"), "."),
      .los_step("Odczyt",
        .los_shot("titanic-klasa-wynik.webp", 1099, 628,
          "Porównanie ryzyk: P(B | A) = 0.74471, P(B | Aᶜ) = 0.46833, RD = 0.27638, RR = 1.59013."),
        "W trzeciej klasie zginęło 74.5% osób, w pozostałych 46.8%. RD ≈ 0.276 to o około 28 ofiar więcej na
         100 osób, a RR ≈ 1.59 oznacza ryzyko 1.6 razy większe. Nie wiemy z tego, czy sama klasa była
         przyczyną.")
    )
  ),

  # Wykład 03 -----------------------------------------------------------------
  "czulosc-swoistosc" = list(
    title   = "Czułość i swoistość z tabeli liczności",
    version = "1.6.0",
    intro   = tagList("Detektor metalu na linii pakowania sprawdzono na 80 paczkach z podłożonym metalem i
      400 czystych. Dał sygnał przy 72 paczkach z metalem i przy 12 czystych. Jaką ma czułość i
      swoistość?"),
    steps = list(
      .los_step("Dane",
        .los_panel("detektor-dane.webp",
          "Arkusz z kolumnami metal, sygnal i licznosc: tak, tak, 72; tak, nie, 8; nie, tak, 12; nie, nie, 388.",
          .los_click(c(690, 101), c(468, 82, 668, 124))),
        "Wpisz do pustego arkusza cztery wiersze, po jednym na każdą komórkę tablicy 2×2. Dwukrotne
         kliknięcie nagłówka otwiera ustawienia kolumny, w których nadasz jej nazwę. Otwórz je dla ",
        .los_var("licznosc"), "."),
      .los_step("Poziom pomiaru",
        .los_panel("detektor-poziom.webp",
          "Ustawienia kolumny licznosc: poziom pomiaru Ciągła.",
          .los_click(c(575, 203), c(303, 183, 497, 223))),
        "Ustaw ", .los_ui("Poziom pomiaru"), ": ", .los_ui("Ciągła"), ". Przy nazwie pojawi się ikona
         linijki i program pozwoli użyć kolumny jako liczności."),
      .los_risk_menu("Zdarzenia i warunkowanie", 278),
      .los_step("Stan rzeczywisty",
        .los_panel("detektor-pole-a.webp",
          "Panel Zdarzenia i warunkowanie: na liście metal, sygnal, licznosc, pola są puste.",
          .los_move(185, 216)),
        "Przenieś ", .los_var("metal"), " do pola ", .los_ui("A — ekspozycja / warunek"),
        ". A to stan rzeczywisty: czy w paczce jest metal."),
      .los_step("Wynik detektora",
        .los_panel("detektor-pole-b.webp",
          "Zmienna metal jest w polu A; pole B — zdarzenie jest puste.",
          .los_move(185, 324)),
        "Przenieś ", .los_var("sygnal"), " do pola ", .los_ui("B — zdarzenie"), "."),
      .los_step("Liczność",
        .los_panel("detektor-licznosc.webp",
          "Zmienne metal i sygnal są w polach A i B; pole Liczność jest puste.",
          .los_move(185, 432)),
        "Przenieś ", .los_var("licznosc"), " do pola ", .los_ui("Liczność (opcjonalnie)"),
        ". Bez tego program uzna, że każdy wiersz to jedna paczka."),
      .los_step("Wyniki",
        .los_panel("detektor-opcje.webp",
          "Poziomy A i B: tak; zaznaczone Metryki detektora (A = stan rzeczywisty, B = alarm/test).",
          .los_click(c(765, 432), c(78, 414, 727, 450)),
          .los_click(c(830, 528), c(78, 510, 790, 546))),
        "Oba poziomy mają być ", .los_ui("tak"), ". Odznacz prawdopodobieństwa warunkowe i zaznacz ",
        .los_ui("Metryki detektora"), "."),
      .los_step("Odczyt",
        .los_shot("detektor-wynik.webp", 1256, 718,
          "Metryki detektora: czułość 0.90000, swoistość 0.97000, PPV 0.85714, NPV 0.97980."),
        "Czułość to 72/80 = 0.90, a swoistość 388/400 = 0.97, więc FPR = 0.03. PPV i NPV to ilorazy
         liczone w kolumnach. Zależą od tego, że metal podłożono w co szóstej paczce, więc na zwykłą
         produkcję ich nie przenosimy.")
    )
  ),

  # Wykład 04 -----------------------------------------------------------------
  "rozklad-dwumianowy" = list(
    title   = "Prawdopodobieństwo w rozkładzie dwumianowym",
    version = "1.6.0",
    intro   = tagList("Warsztat przyjął na dziś 18 zapisów. Każdy klient, niezależnie od innych, nie
      przychodzi z prawdopodobieństwem 0.15. Jaka jest szansa, że zabraknie co najmniej 5 osób?"),
    steps = list(
      .los_dist_menu("Rozkład dwumianowy", 624, 500),
      .los_step("Parametry",
        .los_panel("dwumianowy-parametry.webp",
          "Panel Rozkład dwumianowy: n = 18, Prawdopodb. = 0.15.",
          .los_click(c(425, 228), c(78, 204, 380, 251)),
          .los_click(c(530, 288), c(78, 264, 380, 311))),
        "Wpisz liczbę prób ", .los_ui("n = 18"), " i prawdopodobieństwo sukcesu ",
        .los_ui("Prawdopodb. = 0.15"), ". Sukcesem jest tu nieobecność, bo ją liczymy."),
      .los_step("Pytanie",
        .los_panel("dwumianowy-pytanie.webp",
          "Części Funkcja i Momenty: zaznaczone Oblicz prawdopodobieństwo, x1 = 5, P(X ≥ x1) i wartość oczekiwana.",
          .los_click(c(505, 93), c(78, 75, 467, 111)),
          .los_click(c(402, 147), c(78, 123, 361, 171)),
          .los_click(c(275, 297), c(78, 279, 235, 315)),
          .los_click(c(545, 528), c(78, 510, 505, 546))),
        "Zaznacz ", .los_ui("Oblicz prawdopodobieństwo"), ", wpisz ", .los_ui("x1 = 5"), " i wybierz ",
        .los_ui("P(X ≥ x1)"), ", czyli „co najmniej 5”. Zaznacz też ",
        .los_ui("Pokaż wartość oczekiwaną E[X]"), "."),
      .los_step("Wynik",
        .los_shot("dwumianowy-wynik.webp", 1148, 656,
          "Tabele wyników: prawdopodobieństwo 0.12056 i wartość oczekiwana 2.7."),
        "P(X ≥ 5) ≈ 0.121, a średnio brakuje np = 2.7 osoby. Program sam odejmuje od jedności
         P(X ≤ 4), jak we wzorze (4.4). „Więcej niż 5” wymaga wpisania x1 = 6."),
      .los_step("Odczyt",
        .los_shot("dwumianowy-wykres.webp", 1265, 723,
          "Wykres słupkowy rozkładu dwumianowego z wyróżnionymi słupkami od 5 w górę."),
        "Wyróżnione słupki od 5 w górę składają się na wynik. Mniej więcej w jeden taki dzień na osiem
         zabraknie co najmniej 5 osób.")
    )
  ),

  "granica-czestosci" = list(
    title   = "Górna granica p z serii kontroli",
    version = "1.6.0",
    intro   = tagList("W losowej kontroli 150 gaśnic 2 okazały się niesprawne. Jak duży może jeszcze być
      odsetek niesprawnych gaśnic? Wzór (4.8) działa tylko przy zerze wad, a program policzy granicę także
      wtedy, gdy wady się zdarzyły."),
    steps = list(
      .los_step("Dane",
        .los_panel("gasnice-dane.webp",
          "Arkusz z kolumnami wynik i licznosc: niesprawna 2, sprawna 148."),
        "Wpisz do pustego arkusza dwa wiersze: wynik kontroli i liczbę gaśnic. Dwukrotne kliknięcie
         nagłówka pozwala nadać nazwę kolumnie. Kolumna ", .los_var("licznosc"), " musi mieć poziom
         pomiaru ", .los_ui("Ciągła"), " (ikona linijki)."),
      .los_risk_menu("Schemat Bernoulliego (seria binarna)", 344),
      .los_step("Wynik próby",
        .los_panel("gasnice-wynik-proby.webp",
          "Panel Schemat Bernoulliego: na liście wynik i licznosc, pola są puste.",
          .los_move(185, 216)),
        "Przenieś ", .los_var("wynik"), " do pola ", .los_ui("Wynik próby"), "."),
      .los_step("Liczność",
        .los_panel("gasnice-licznosc.webp",
          "Zmienna wynik jest w polu Wynik próby; pole Liczność jest puste.",
          .los_move(185, 324)),
        "Przenieś ", .los_var("licznosc"), " do pola ", .los_ui("Liczność (opcjonalnie)"), "."),
      .los_step("Sukces i granica",
        .los_panel("gasnice-opcje.webp",
          "Poziom oznaczający sukces: niesprawna; zaznaczona Jednostronna górna granica p (95%).",
          .los_click(c(1142, 379), c(401, 355, 1099, 403)),
          .los_click(c(610, 494), c(78, 476, 567, 512))),
        "Zmień ", .los_ui("Poziom oznaczający sukces"), " ze ", .los_ui("sprawna"), " na ",
        .los_ui("niesprawna"), ": p ma być odsetkiem niesprawnych. Zaznacz ",
        .los_ui("Jednostronna górna granica p (95%)"), "."),
      .los_step("Odczyt",
        .los_shot("gasnice-wynik.webp", 1344, 768,
          "Seria prób: n = 150, sukcesy 2, częstość 0.01333, przedział 95% od 0.00366 do 0.04731, górna granica jednostronna 0.04137."),
        "W próbie niesprawnych było 1.3%, ale p może jeszcze wynosić około 4.1%. Przy większym p wynik
         „najwyżej 2 niesprawne” miałby szansę mniejszą niż 5%. Gdy wad jest zero, ta sama opcja daje
         granicę ze wzoru (4.8).")
    )
  ),

  # Wykład 06 -----------------------------------------------------------------
  "rozklad-normalny" = list(
    title   = "Przekroczenie progu i kwantyl w rozkładzie normalnym",
    version = "1.6.0",
    intro   = tagList("Hałas na stanowisku ma w przybliżeniu rozkład normalny o średniej 78 dB i odchyleniu
      standardowym 4 dB. Jak często pomiar przekracza 85 dB? Jaki poziom przekracza tylko 1% pomiarów?"),
    steps = list(
      .los_dist_menu("Rozkład normalny", 217, 500),
      .los_step("Parametry",
        .los_panel("normalny-parametry.webp",
          "Panel Rozkład normalny: Średnia = 78, Odch. std. = 4.",
          .los_click(c(392, 228), c(78, 204, 347, 251)),
          .los_click(c(497, 288), c(78, 264, 347, 311))),
        "Wpisz średnią ", .los_ui("78"), " i odchylenie standardowe ", .los_ui("4"),
        ". To odpowiednio μ i σ. Wariancja, czyli 16, nie jest tu potrzebna."),
      .los_step("Przekroczenie",
        .los_panel("normalny-pytanie.webp",
          "Część Funkcja: zaznaczone Oblicz prawdopodobieństwo, x1 = 85 i P(X ≥ x1).",
          .los_click(c(505, 93), c(78, 75, 467, 111)),
          .los_click(c(402, 147), c(78, 123, 361, 171)),
          .los_click(c(275, 249), c(78, 231, 235, 267))),
        "Zaznacz ", .los_ui("Oblicz prawdopodobieństwo"), ", wpisz próg ", .los_ui("x1 = 85"),
        " i wybierz ", .los_ui("P(X ≥ x1)"), ". Dla zmiennej ciągłej to to samo co P(X > 85)."),
      .los_step("Wynik",
        .los_shot("normalny-wynik.webp", 1204, 688,
          "Tabela wyników: prawdopodobieństwo 0.04006."),
        "P(X > 85) ≈ 0.040, czyli około 40 pomiarów na 1000. Standaryzacja nie była potrzebna: program sam
         przelicza próg na z = (85 − 78)/4 = 1.75."),
      .los_step("Pole ogona",
        .los_shot("normalny-wykres.webp", 1286, 735,
          "Krzywa gęstości rozkładu normalnego z zacieniowanym polem na prawo od 85."),
        "Zacieniowane pole na prawo od 85 to policzone prawdopodobieństwo."),
      .los_step("Kwantyl",
        .los_panel("normalny-kwantyl.webp",
          "Część Funkcja: odznaczone Oblicz prawdopodobieństwo, zaznaczone Oblicz kwantyl(e), p = 0.99 i kwantyl kumulatywny.",
          .los_click(c(500, 93), c(78, 75, 467, 111)),
          .los_click(c(832, 93), c(533, 75, 790, 111)),
          .los_click(c(990, 147), c(533, 123, 836, 171)),
          .los_click(c(880, 201), c(533, 183, 838, 219))),
        "Teraz pytanie odwrotne. Odznacz ", .los_ui("Oblicz prawdopodobieństwo"), ", zaznacz ",
        .los_ui("Oblicz kwantyl(e)"), " i wybierz ", .los_ui("kwantyl kumulatywny"), ". Wpisz ",
        .los_ui("p = 0.99"), ", a nie 0.01: kwantyl liczy pole po lewej stronie."),
      .los_step("Odczyt",
        .los_shot("normalny-kwantyl-wynik.webp", 1204, 688,
          "Tabela wyników: kwantyl x1 = 87.30539 dla p = 0.99."),
        "Poziom 87.3 dB przekracza tylko 1% pomiarów. Ze wzoru (6.6) wychodzi to samo:
         78 + 2.326 · 4 ≈ 87.3.")
    )
  ),

  # Wykład 07 -----------------------------------------------------------------
  "czas-zycia-parametry" = list(
    title   = "Niezawodność i MTTF ze znanego modelu",
    version = "1.6.0",
    intro   = tagList("Pompa ma rozkład Weibulla z parametrem kształtu β = 1.8 i skalą η = 4000 h. Jaka jest
      szansa, że przepracuje 1500 h bez awarii, i ile wynosi jej MTTF?"),
    steps = list(
      .los_risk_menu("Modele czasu życia", 476),
      .los_step("Model i czas",
        .los_panel("zycie-model.webp",
          "Część Model (tryb parametryczny): rozkład Weibulla, kształt β = 1.8, skala η = 4000, czas t = 1500.",
          .los_click(c(610, 88), c(341, 64, 566, 112)),
          .los_click(c(480, 330), c(78, 306, 441, 354)),
          .los_click(c(590, 390), c(78, 366, 441, 414)),
          .los_click(c(340, 517), c(78, 493, 298, 541))),
        "Zostaw tryb ", .los_ui("Parametry (znany model)"), " i przewiń panel niżej. Wybierz rozkład ",
        .los_ui("Weibulla"), ", wpisz ", .los_ui("Kształt (β) = 1.8"), ", ", .los_ui("Skala (η) = 4000"),
        " i ", .los_ui("Czas t = 1500"), ". Pola innych rozkładów są wyszarzone."),
      .los_step("Wynik",
        .los_shot("zycie-wynik.webp", 1073, 613,
          "Dla t = 1500: f = 0.00017, F = 0.15726, R = 0.84274, h = 0.00021. MTTF 3557.1, mediana 3263.1, hazard rosnący."),
        "R(1500) ≈ 0.843: około 84% pomp pracuje 1500 h bez awarii. MTTF wynosi 3557 h, a mediana 3263 h.
         Hazard h(1500) ≈ 0.0002 na godzinę rośnie z wiekiem, bo β > 1."),
      .los_step("Odczyt",
        .los_shot("zycie-wykres.webp", 1265, 723,
          "Krzywa niezawodności R(t) malejąca od 1, z pionową linią przy t = 1500."),
        "Przerywana linia zaznacza t = 1500, a krzywa R(t) ma tam wysokość 0.84. Czas i MTTF są w tej samej
         jednostce co η, tutaj w godzinach.")
    )
  ),

  "czas-zycia-dane" = list(
    title   = "Model czasu życia z danych cenzorowanych",
    version = "1.6.0",
    intro   = tagList("Wracamy do badania z przykładu 7.2: cztery wentylatory zawiodły po 220, 480, 760 i
      990 h, a cztery działały do końca, czyli do 1200 h. Parametry rozkładów oszacuje program. Ile wynosi
      R(1000) w każdym modelu?"),
    steps = list(
      .los_step("Dane",
        .los_panel("cenzorowane-dane.webp",
          "Arkusz z kolumnami czas i awaria: 220, 480, 760, 990 z wartością tak oraz cztery razy 1200 z wartością nie."),
        "Wpisz po jednym wierszu na wentylator: ", .los_var("czas"), " pracy i to, czy skończył się
         awarią. ", .los_var("nie"), " oznacza obserwację cenzorowaną. Kolumna ", .los_var("czas"),
        " musi mieć poziom pomiaru ", .los_ui("Ciągła"), " (ikona linijki)."),
      .los_risk_menu("Modele czasu życia", 476),
      .los_step("Tryb i czas",
        .los_panel("cenzorowane-czas.webp",
          "Panel Modele czasu życia: wybrany tryb Dane (dopasowanie modeli), na liście czas i awaria, pola są puste.",
          .los_click(c(498, 270), c(78, 252, 457, 288)),
          .los_click(c(330, 348), c(53, 324, 551, 372)),
          .los_click(c(590, 379), c(572, 352, 639, 406))),
        "Wybierz tryb ", .los_ui("Dane (dopasowanie modeli)"), " i przenieś ", .los_var("czas"),
        " do pola ", .los_ui("Czas"), "."),
      .los_step("Status",
        .los_panel("cenzorowane-status.webp",
          "Zmienna czas jest w polu Czas; pole Status zdarzenia jest puste.",
          .los_move(218, 358)),
        "Przenieś ", .los_var("awaria"), " do pola ", .los_ui("Status zdarzenia (opcjonalnie)"),
        ". Bez statusu program uznałby wszystkie czasy za awarie."),
      .los_step("Awaria i czas",
        .los_panel("cenzorowane-opcje.webp",
          "Poziom oznaczający awarię: tak; czas t = 1000.",
          .los_click(c(1136, 49), c(395, 25, 1094, 73)),
          .los_click(c(340, 602), c(78, 578, 298, 626))),
        "Zmień ", .los_ui("Poziom oznaczający awarię"), " z ", .los_ui("nie"), " na ", .los_ui("tak"),
        " i wpisz ", .los_ui("Czas t = 1000"), "."),
      .los_step("Dopasowanie",
        .los_shot("cenzorowane-dopasowanie.webp", 1029, 588,
          "Dane: 8 obserwacji, 4 awarie, 4 cenzurowane. AIC: wykładniczy 70.02, gamma 71.31, Weibulla 71.41."),
        "Sprawdź najpierw liczbę awarii: 4 z 8. AIC porównuje modele: im mniejsze, tym lepsza zgodność z
         danymi przy uwzględnieniu liczby parametrów. Najmniejsze ma model wykładniczy, ale różnice są
         niewielkie, a awarii było tylko cztery."),
      .los_step("Odczyt",
        .los_shot("cenzorowane-wynik.webp", 1186, 678,
          "Parametry modeli i charakterystyki: R(1000) 0.576, 0.575, 0.579; MTTF 1812.5, 1427.9, 1366.8."),
        "Wszystkie trzy modele dają R(1000) ≈ 0.58, ale MTTF od 1367 do 1813 h. MTTF zależy od tego, co
         stanie się po 1200 h, a tego badanie nie widziało. Model wykładniczy powtarza wynik 1812.5 h z
         przykładu 7.2.")
    )
  ),

  # Wykład 08 -----------------------------------------------------------------
  "uklad-mieszany" = list(
    title   = "Niezawodność układu mieszanego",
    version = "1.6.0",
    intro   = tagList("Sklep internetowy działa, gdy działa co najmniej jeden z dwóch serwerów (R = 0.90 i
      0.85), a do tego router (0.99) i baza danych (0.98). Elementy zawodzą niezależnie. Ile wynosi
      niezawodność całości?"),
    steps = list(
      .los_step("Dane",
        .los_panel("serwery-dane.webp",
          "Arkusz z kolumnami element, R i grupa: serwer A 0.90 serwery; serwer B 0.85 serwery; router 0.99 router; baza 0.98 baza."),
        "Wpisz po jednym wierszu na element: nazwę, niezawodność ", .los_var("R"), " i ",
        .los_var("grupa"), ". Elementy, które się zastępują, mają tę samą grupę. Każdy pozostały element
         tworzy własną."),
      .los_risk_menu("Niezawodność systemów", 541),
      .los_step("Tryb i niezawodność",
        .los_panel("serwery-niezawodnosc.webp",
          "Panel Niezawodność systemów: wybrany tryb Dane (komponenty z arkusza), na liście element, R, grupa, pola są puste.",
          .los_click(c(520, 270), c(78, 252, 482, 288)),
          .los_click(c(470, 395), c(53, 371, 551, 419)),
          .los_click(c(590, 379), c(572, 352, 639, 406))),
        "Wybierz tryb ", .los_ui("Dane (komponenty z arkusza)"), " i przenieś ", .los_var("R"),
        " do pola ", .los_ui("Niezawodność komponentu"), "."),
      .los_step("Etykieta",
        .los_panel("serwery-etykieta.webp",
          "Zmienna R jest w polu Niezawodność komponentu; pole Etykieta komponentu jest puste.",
          .los_move(218, 358)),
        "Przenieś ", .los_var("element"), " do pola ", .los_ui("Etykieta komponentu"), "."),
      .los_step("Grupa",
        .los_panel("serwery-grupa.webp",
          "Zmienne R i element są w swoich polach; pole Podsystem/grupa jest puste.",
          .los_move(218, 466)),
        "Przenieś ", .los_var("grupa"), " do pola ", .los_ui("Podsystem/grupa"), "."),
      .los_step("Połączenia",
        .los_panel("serwery-polaczenia.webp",
          "Połączenie w podsystemie: Równoległe (rezerwa), połączenie między podsystemami: Szeregowe."),
        "Sprawdź część ", .los_ui("Bramki (tryb danych)"), ". W podsystemie ma być ",
        .los_ui("Równoległe (rezerwa)"), ", a między podsystemami ", .los_ui("Szeregowe"),
        ". Takie są ustawienia domyślne."),
      .los_step("Odczyt",
        .los_shot("serwery-wynik.webp", 1344, 768,
          "Niezawodność systemu R = 0.95565, Q = 0.04435. Schemat blokowy: serwery A i B równolegle, potem router i baza."),
        "Najpierw porównaj schemat z opisem: serwery równolegle, router i baza szeregowo. R ≈ 0.956, czyli
         tyle, ile daje redukcja: (1 − 0.10 · 0.15) · 0.99 · 0.98. Q = 1 − R ≈ 0.044 to
         prawdopodobieństwo awarii.")
    )
  ),

  # Wykład 09 -----------------------------------------------------------------
  "drzewo-galezie" = list(
    title   = "Drzewo błędów opisane gałęziami",
    version = "1.6.0",
    intro   = tagList("Serwerownia zostanie zalana, gdy w ciągu roku wystąpi wyciek (0.02) i zawiedzie
      ochrona. Ochrona zawodzi, gdy nie zadziała czujnik (0.05) lub nie dotrze komunikat do dyżurnego
      (0.01). Zdarzenia są niezależne. Ile wynosi P(TOP)?"),
    steps = list(
      .los_step("Dane",
        .los_panel("zalanie-dane.webp",
          "Arkusz z kolumnami zdarzenie, p i galaz: wyciek 0.02 wyciek; czujnik 0.05 ochrona; komunikat 0.01 ochrona."),
        "Wpisz po jednym wierszu na zdarzenie bazowe: nazwę, prawdopodobieństwo ", .los_var("p"), " i ",
        .los_var("galaz"), ". Zdarzenia spod jednej bramki mają tę samą gałąź, tutaj ",
        .los_var("ochrona"), ". Wyciek stoi sam, więc tworzy własną gałąź."),
      .los_risk_menu("Drzewo błędów (FTA)", 607),
      .los_step("Etykieta",
        .los_panel("zalanie-etykieta.webp",
          "Panel Drzewo błędów (FTA): na liście zdarzenie, p, galaz, pola są puste.",
          .los_move(185, 216)),
        "Przenieś ", .los_var("zdarzenie"), " do pola ", .los_ui("Etykieta zdarzenia (węzła)"), "."),
      .los_step("Prawdopodobieństwo",
        .los_panel("zalanie-p.webp",
          "Zmienna zdarzenie jest w polu Etykieta; pole Prawdopodobieństwo jest puste.",
          .los_move(185, 324)),
        "Przenieś ", .los_var("p"), " do pola ", .los_ui("Prawdopodobieństwo"), "."),
      .los_step("Gałąź",
        .los_panel("zalanie-galaz.webp",
          "Zmienne zdarzenie i p są w swoich polach; pole Gałąź jest puste.",
          .los_move(185, 432)),
        "Przenieś ", .los_var("galaz"), " do pola ", .los_ui("Gałąź (opcjonalnie)"), ". Pola ",
        .los_ui("Rodzic"), " i ", .los_ui("Bramka"), " zostają puste."),
      .los_step("Bramki",
        .los_panel("zalanie-bramki.webp",
          "Opis drzewa: Gałęzie; nazwa Zalanie; bramka wewnątrz gałęzi OR; bramka zdarzenia szczytowego AND.",
          .los_click(c(905, 466), c(78, 442, 874, 490)),
          .los_click(c(1005, 528), c(78, 504, 954, 552)),
          .los_click(c(880, 592), c(78, 568, 844, 616))),
        "Wpisz nazwę ", .los_ui("Zalanie"), ". Program domyślnie ustawia bramki odwrotnie, więc zmień obie:
         wewnątrz gałęzi ", .los_ui("OR (dowolne zdarzenie gałęzi)"), ", a na szczycie ",
        .los_ui("AND (wszystkie gałęzie)"), "."),
      .los_step("Wynik",
        .los_shot("zalanie-wynik.webp", 1178, 673,
          "P(zdarzenie szczytowe) = 0.00119; gałąź wyciek 0.02, gałąź ochrona 0.0595."),
        "Gałąź ochrony: 1 − 0.95 · 0.99 = 0.0595. Zdarzenie szczytowe: 0.02 · 0.0595 = 0.00119, czyli około
         12 zalań na 10 000 lat pracy takich serwerowni."),
      .los_step("Odczyt",
        .los_shot("zalanie-diagram.webp", 1279, 731,
          "Diagram drzewa: Zalanie, bramka AND, pod nią wyciek i ochrona z bramką OR nad czujnikiem i komunikatem."),
        "Na koniec sprawdź diagram: bramka AND na szczycie, OR pod ochroną. Liczby są tu zaokrąglone, więc
         wynik bierz z tabeli.")
    )
  ),

  "drzewo-wezly" = list(
    title   = "Drzewo błędów z powtórzonym zdarzeniem",
    version = "1.6.0",
    intro   = tagList("Zakład traci łączność, gdy zawiodą oba tory. Tor A zawodzi przez przerwany kabel (0.04)
      lub brak zasilania, a tor B przez uszkodzoną antenę (0.06) lub brak zasilania. Zasilanie (0.01) jest
      wspólne. Ile wynosi prawdopodobieństwo braku łączności?"),
    steps = list(
      .los_step("Dane",
        .los_panel("wezly-dane.webp",
          "Arkusz z kolumnami wezel, rodzic, bramka i p: brak łączności z bramką AND, tor A i tor B z bramką OR oraz cztery zdarzenia bazowe."),
        "Każdy węzeł drzewa ma swój wiersz. ", .los_var("rodzic"), " to węzeł o poziom wyżej. Bramki mają ",
        .los_ui("AND"), " lub ", .los_ui("OR"), ", a zdarzenia bazowe ", .los_var("p"), ". ",
        .los_var("zasilanie"), " występuje dwa razy, pod tym samym napisem."),
      .los_risk_menu("Drzewo błędów (FTA)", 607),
      .los_step("Opis drzewa",
        .los_panel("wezly-opis.webp",
          "Część Opis drzewa: wybrana Tabela węzłów (dowolna głębokość).",
          .los_click(c(598, 602), c(78, 584, 557, 620))),
        "W części ", .los_ui("Opis drzewa"), " wybierz ", .los_ui("Tabela węzłów (dowolna głębokość)"), "."),
      .los_step("Węzeł",
        .los_panel("wezly-etykieta.webp",
          "Panel Drzewo błędów: na liście wezel, rodzic, bramka, p, pola są puste.",
          .los_move(185, 216)),
        "Przenieś ", .los_var("wezel"), " do pola ", .los_ui("Etykieta zdarzenia (węzła)"), "."),
      .los_step("Prawdopodobieństwo",
        .los_panel("wezly-p.webp",
          "Zmienna wezel jest w polu Etykieta; pole Prawdopodobieństwo jest puste.",
          .los_move(281, 324)),
        "Przenieś ", .los_var("p"), " do pola ", .los_ui("Prawdopodobieństwo"), "."),
      .los_step("Rodzic",
        .los_panel("wezly-rodzic.webp",
          "Zmienne wezel i p są w swoich polach; pole Rodzic jest puste.",
          .los_move(185, 540)),
        "Przenieś ", .los_var("rodzic"), " do pola ", .los_ui("Rodzic"), ". Pole ", .los_ui("Gałąź"),
        " w tym trybie zostaje puste."),
      .los_step("Bramka",
        .los_panel("wezly-bramka.webp",
          "Zmienne wezel, p i rodzic są w swoich polach; pole Bramka jest puste.",
          .los_move(185, 648)),
        "Przenieś ", .los_var("bramka"), " do pola ", .los_ui("Bramka"), "."),
      .los_step("Powtórzenie",
        .los_panel("wezly-powtorzenie.webp",
          "Zaznaczona opcja Powtórzona etykieta = to samo zdarzenie.",
          .los_click(c(658, 648), c(78, 630, 618, 666))),
        "Program zauważy, że ", .los_var("zasilanie"), " się powtarza, i wstrzyma wynik. Zaznacz ",
        .los_ui("Powtórzona etykieta = to samo zdarzenie"), ", bo to jedno i to samo zasilanie."),
      .los_step("Wynik",
        .los_shot("wezly-wynik.webp", 1279, 731,
          "Zdarzenia z bramką: brak łączności 0.01238, tor A 0.04960, tor B 0.06940. Minimalne przekroje: {zasilanie} 0.01 i {kabel, antena} 0.0024."),
        "P(brak łączności) ≈ 0.0124. Mnożenie torów, 0.0496 · 0.0694 ≈ 0.0034, dałoby wynik ponad trzy razy
         za mały. Przekrój jednoelementowy {zasilanie} to pojedynczy punkt awarii."),
      .los_step("Odczyt",
        .los_shot("wezly-diagram.webp", 1279, 731,
          "Diagram drzewa: brak łączności, bramka AND, tory A i B z bramkami OR; zdarzenie E2, zasilanie, stoi pod oboma torami."),
        "Na diagramie zasilanie ma pod oboma torami ten sam symbol E2. Po tym poznasz, że program traktuje je
         jak jedno zdarzenie.")
    )
  )
)
