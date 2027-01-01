# ==============================================================================
# Poradniki „Jak to zrobić w LOS-stat”
# ==============================================================================
#
# Treść wszystkich poradników i funkcja, która wstawia je do wykładu:
#
#   source(file.path(project_root, "los-stat", "poradniki.R"), local = TRUE)
#   ...
#   los_stat_guide("test-t-dwie-grupy")
#
# Poradnik to panel z widgetem krokowym: na każdym kadrze klika się numery.
# Zrzuty leżą w img/, style w ../R/los_stat.css, opis pracy w README.md.
# ==============================================================================

.los_stat_dir <- file.path(project_root, "los-stat")
addResourcePath("los-stat", file.path(.los_stat_dir, "img"))

# Zrzut ekranu. w, h: wymiary pliku w pikselach; ...: kliknięcia (.los_click).
# Każdy kadr ma proporcje 7:4 i wypełnia całą szerokość panelu.
.los_shot <- function(file, w, h, alt, ...) {
  if (abs(w / h - 7 / 4) > .02) stop("los_shot: kadr ", file, " nie ma proporcji 7:4", call. = FALSE)
  list(file = file, w = w, h = h, alt = alt, clicks = list(...))
}

# Jedno kliknięcie. at: środek przycisku z numerem c(x, y), hit: klikany element
# programu c(x0, y0, x1, y1), w pikselach pliku. Numery idą kolejno przez cały
# poradnik. Gdy kadr ma kilka kliknięć, do następnego prowadzi odhaczenie wszystkich.
.los_click <- function(at, hit) list(at = at, hit = hit)

# name: nazwa kadru nad opisem (najwyżej 3 słowa); ...: opis czynności.
.los_step <- function(name, shot, ...) list(name = name, shot = shot, text = tagList(...))

# Nazwa polecenia albo pola w programie.
.los_ui <- function(x) tags$span(class = "lc-los-ui", x, .noWS = "outside")
.los_var <- function(x) tags$code(x, .noWS = "outside")

.los_stat_guides <- list(

  "otwarcie-zbioru" = list(
    title   = "Otwarcie zbioru danych",
    version = "1.6.0",
    intro   = tagList("Program ma Bibliotekę gotowych zbiorów danych. Otworzymy z niej dane
      o okręgach szkolnych w Kalifornii i sprawdzimy, ile mają obserwacji i zmiennych."),
    steps = list(
      .los_step("Menu",
        .los_shot("otwarcie-pasek.webp", 1448, 827,
          "Okno LOS-stat z pustym arkuszem i przyciskiem menu obok nazwy programu.",
          .los_click(c(393, 51), c(312, 30, 362, 72))),
        "Kliknij przycisk z trzema kreskami, obok nazwy programu."),
      .los_step("Otwórz",
        .los_shot("otwarcie-menu.webp", 1448, 827,
          "Menu programu z pozycją Otwórz.",
          .los_click(c(185, 252), c(20, 228, 465, 280))),
        "Wybierz ", .los_ui("Otwórz"), "."),
      .los_step("Biblioteka",
        .los_shot("otwarcie-biblioteka.webp", 1448, 827,
          "Pozycja Otwórz z rozwiniętymi źródłami danych: Ten komputer i Biblioteka.",
          .los_click(c(268, 396), c(78, 363, 464, 429))),
        "Wybierz ", .los_ui("Biblioteka"), ". Własny plik otwiera się przez ",
        .los_ui("Ten komputer"), "."),
      .los_step("Zbiór",
        .los_shot("otwarcie-zbior.webp", 1448, 827,
          "Lista zbiorów w Bibliotece, na niej Kalifornijskie szkoły (CASchools).",
          .los_click(c(1040, 734), c(523, 700, 1413, 824))),
        "Kliknij zbiór ", .los_ui("Kalifornijskie szkoły (CASchools)"), "."),
      .los_step("Wynik",
        .los_shot("otwarcie-dane.webp", 1448, 827,
          "Tabela danych CASchools: wiersze to okręgi szkolne, kolumny to zmienne."),
        "Nad tabelą widać jej rozmiar: 420 × 14, czyli 420 obserwacji i 14 zmiennych.
         Jeden wiersz to jeden okręg szkolny.")
    )
  ),

  "zmienna-wyliczona" = list(
    title   = "Zmienna wyliczona",
    version = "1.6.0",
    intro   = tagList("Ilu uczniów przypada w każdym okręgu na jednego nauczyciela? Otwórz
      z Biblioteki zbiór ", .los_ui("Kalifornijskie szkoły (CASchools)"), ". Potrzebne są
      kolumny ", .los_var("students"), " i ", .los_var("teachers"), "."),
    steps = list(
      .los_step("Oblicz",
        .los_shot("wyliczona-oblicz.webp", 1236, 706,
          "Karta Dane z zaznaczoną komórką w kolumnie teachers i przyciskiem Oblicz.",
          .los_click(c(1043, 400), c(842, 309, 1043, 478)),
          .los_click(c(760, 121), c(612, 118, 760, 185))),
        "Na karcie ", .los_ui("Dane"), " kliknij komórkę w kolumnie ", .los_var("teachers"),
        ", a potem ", .los_ui("Oblicz"), ". Nowa kolumna stanie obok zaznaczonej."),
      .los_step("Formuła",
        .los_shot("wyliczona-formula.webp", 1194, 682,
          "Edytor zmiennej wyliczonej: nazwa student_teacher_ratio i formuła students / teachers.",
          .los_click(c(700, 90), c(88, 60, 1081, 119)),
          .los_click(c(700, 250), c(144, 202, 1081, 300)),
          .los_click(c(1126, 128), c(1086, 24, 1165, 104))),
        "Wpisz nazwę ", .los_var("student_teacher_ratio"), " i formułę ",
        .los_var("students / teachers"), ". Zatwierdź ją klawiszem Enter i zamknij edytor strzałką."),
      .los_step("Nowa kolumna",
        .los_shot("wyliczona-kolumna.webp", 1194, 682,
          "Arkusz z nową kolumną obok kolumn students i teachers."),
        "W pierwszym okręgu 195 / 10.9 = 17.89 ucznia na nauczyciela. Kropka przy nazwie kolumny
         oznacza zmienną wyliczoną. Formułę można później zmienić po kliknięciu ", .los_ui("Edytuj"), ".")
    )
  ),

  "zmienna-przeksztalcona" = list(
    title   = "Zmienna przekształcona",
    version = "1.6.0",
    intro   = tagList("Podzielimy okręgi na trzy kategorie według odsetka uczniów z dotacją do obiadów (",
      .los_var("lunch"), "): powyżej 60%, powyżej 30% i pozostałe. Otwórz z Biblioteki zbiór ",
      .los_ui("Kalifornijskie szkoły (CASchools)"), "."),
    steps = list(
      .los_step("Przekształcenie",
        .los_shot("przeksztalcona-przycisk.webp", 1236, 706,
          "Karta Dane z zaznaczoną komórką w kolumnie lunch i przyciskiem Przekształcenie.",
          .los_click(c(660, 360), c(458, 309, 660, 437)),
          .los_click(c(1060, 121), c(805, 118, 1060, 185))),
        "Na karcie ", .los_ui("Dane"), " kliknij komórkę w kolumnie ", .los_var("lunch"),
        ", a potem ", .los_ui("Przekształcenie"), "."),
      .los_step("Reguły",
        .los_shot("przeksztalcona-reguly.webp", 1454, 831,
          "Edytor zmiennej przekształconej: dwie reguły dla zmiennej lunch i kategoria niski w pozostałych przypadkach.",
          .los_click(c(700, 74), c(73, 49, 1320, 98)),
          .los_click(c(626, 175), c(436, 157, 606, 194)),
          .los_click(c(880, 244), c(73, 206, 1361, 283)),
          .los_click(c(880, 330), c(73, 291, 1361, 368)),
          .los_click(c(690, 402), c(73, 376, 1361, 428)),
          .los_click(c(1402, 112), c(1368, 19, 1435, 86))),
        "Wpisz nazwę i dodaj drugą regułę. Wypełnij obie reguły, zaczynając od progu 60,
         a na końcu kategorię dla pozostałych. Cudzysłowu tu nie trzeba. Zamknij edytor strzałką."),
      .los_step("Nowa kolumna",
        .los_shot("przeksztalcona-kolumna.webp", 1194, 682,
          "Arkusz z kolumną lunch i nową kolumną o wartościach niski, średni, wysoki."),
        "Porównaj nową kolumnę z ", .los_var("lunch"), ": 2% to odsetek niski, 47.9% średni,
         a 76.3% wysoki. Nowej zmiennej można używać jak każdej zmiennej jakościowej.")
    )
  ),

  "filtr" = list(
    title   = "Filtr obserwacji",
    version = "1.6.0",
    intro   = tagList("Jaki jest średni wynik z matematyki w okręgach typu KK-08, które mają
      ponad 1000 uczniów? Otwórz z Biblioteki zbiór ",
      .los_ui("Kalifornijskie szkoły (CASchools)"), "."),
    steps = list(
      .los_step("Filtry",
        .los_shot("filtr-przycisk.webp", 1456, 832,
          "Karta Dane z przyciskiem Filtry.",
          .los_click(c(1345, 94), c(1240, 90, 1345, 154))),
        "Na karcie ", .los_ui("Dane"), " kliknij ", .los_ui("Filtry"), "."),
      .los_step("Warunek",
        .los_shot("filtr-warunek.webp", 1454, 831,
          "Edytor filtra z warunkiem grades == \"KK-08\" and students > 1000.",
          .los_click(c(900, 140), c(205, 121, 1345, 160)),
          .los_click(c(1402, 112), c(1368, 19, 1435, 86))),
        "Wpisz warunek ", .los_var("grades == \"KK-08\" and students > 1000"),
        " i zatwierdź klawiszem Enter. Zamknij edytor strzałką."),
      .los_step("Odfiltrowane wiersze",
        .los_shot("filtr-wiersze.webp", 1456, 832,
          "Arkusz z kolumną filtra: pominięte wiersze są szare, na dole napis Odfiltrowano 251."),
        "Szare wiersze nie wejdą do analiz. Pod tabelą widać, że z 420 okręgów odfiltrowano 251,
         więc zostało 169."),
      .los_step("Wynik",
        .los_shot("filtr-wynik.webp", 1167, 667,
          "Statystyki opisowe zmiennej math po włączeniu filtra: N = 169, średnia 652.5."),
        "Statystyki opisowe zmiennej ", .los_var("math"), " dotyczą teraz tylko wybranych okręgów:
         N = 169, średnia 652.5. Nad tabelą nie ma informacji o filtrze, dlatego sprawdzaj N."),
      .los_step("Wyłączenie",
        .los_shot("filtr-wylaczenie.webp", 1456, 832,
          "Edytor filtra z przełącznikiem aktywny.",
          .los_click(c(1345, 94), c(1240, 90, 1345, 154)),
          .los_click(c(1122, 341), c(1136, 324, 1284, 358))),
        "Ponownie kliknij ", .los_ui("Filtry"), " i przełącznikiem wyłącz filtr. Warunek zostanie
         zapisany, więc można go później włączyć."),
      .los_step("Bez filtra",
        .los_shot("filtr-bez.webp", 1167, 667,
          "Statystyki opisowe zmiennej math po wyłączeniu filtra: N = 420, średnia 653.3."),
        "Ta sama tabela przeliczyła się sama: N = 420, średnia 653.3.")
    )
  ),

  "tabela-liczebnosci" = list(
    title   = "Tabela liczebności i dominanta",
    version = "1.6.0",
    intro   = tagList("Który gatunek pingwinów jest w danych najliczniejszy? Otwórz
      z Biblioteki zbiór ", .los_ui("Pingwiny (Palmer)"), ". Gatunek zapisano
      w zmiennej ", .los_var("species"), "."),
    steps = list(
      .los_step("Eksploracja",
        .los_shot("jakosciowe-menu.webp", 1221, 696,
          "Karta Analizy z rozwiniętym menu Eksploracja.",
          .los_click(c(258, 125), c(16, 121, 261, 185))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Eksploracja"), "."),
      .los_step("Analiza",
        .los_shot("jakosciowe-analiza.webp", 1221, 696,
          "Menu Eksploracja z pozycją Zmienne jakościowe.",
          .los_click(c(520, 340), c(30, 294, 563, 388))),
        "Wybierz ", .los_ui("Zmienne jakościowe"), "."),
      .los_step("Zmienna",
        .los_shot("jakosciowe-zmienna.webp", 1206, 689,
          "Panel Zmienne jakościowe ze zmienną species na liście i strzałką do pola Zmienne.",
          .los_click(c(470, 189), c(63, 165, 520, 214)),
          .los_click(c(616, 278), c(583, 196, 650, 250))),
        "Zaznacz na liście ", .los_var("species"), " i strzałką przenieś do pola ",
        .los_ui("Zmienne"), "."),
      .los_step("Tabela",
        .los_shot("jakosciowe-tabela.webp", 1206, 689,
          "Opcje analizy: zaznaczone Liczności i procenty skumulowane.",
          .los_click(c(582, 386), c(90, 367, 548, 404))),
        "W części ", .los_ui("Tabela"), " zaznacz ",
        .los_ui("Liczności i procenty skumulowane"), "."),
      .los_step("Odczyt",
        .los_shot("jakosciowe-tabele.webp", 1272, 727,
          "Wyniki: dominanta Adelie, liczności 152, 68 i 124, razem 344."),
        "Dominantę program podaje wprost w tabeli ", .los_ui("Podsumowanie"),
        ": Adelie, 44% obserwacji. Tabela liczności pokazuje, że to 152 z 344 pingwinów.")
    )
  ),

  "wykres-slupkowy" = list(
    title   = "Wykres słupkowy do edycji",
    version = "1.6.0",
    intro   = tagList("Pokażemy liczebności gatunków na wykresie. Wykresy rób na karcie ",
      .los_ui("Wykresy"), ", bo tylko tam można później zmienić tytuły, osie i legendę.
      Wykresy zaznaczane w opcjach analiz nie mają takich ustawień."),
    steps = list(
      .los_step("Karta Wykresy",
        .los_shot("wykres-karta.webp", 1221, 696,
          "Okno LOS-stat z otwartą kartą Analizy i kartą Wykresy obok.",
          .los_click(c(1049, 52), c(881, 2, 1050, 102))),
        "Przejdź na kartę ", .los_ui("Wykresy"), "."),
      .los_step("Rodzaj rozkładu",
        .los_shot("wykres-menu.webp", 1221, 696,
          "Karta Wykresy z rozwiniętym menu Rozkład jakościowe.",
          .los_click(c(686, 125), c(341, 121, 687, 185))),
        "Gatunek jest zmienną jakościową, więc otwórz menu ", .los_ui("Rozkład jakościowe"), "."),
      .los_step("Rodzaj wykresu",
        .los_shot("wykres-rodzaj.webp", 1221, 696,
          "Menu Rozkład jakościowe z pozycją Wykres słupkowy.",
          .los_click(c(624, 298), c(356, 266, 641, 330))),
        "Wybierz ", .los_ui("Wykres słupkowy"), "."),
      .los_step("Zmienna",
        .los_shot("wykres-zmienna.webp", 1206, 689,
          "Panel Wykres słupkowy ze zmienną species na liście i strzałką do pola Zmienna X.",
          .los_click(c(470, 189), c(63, 165, 520, 214)),
          .los_click(c(616, 277), c(583, 196, 650, 250))),
        "Zaznacz na liście ", .los_var("species"), " i strzałką przenieś do pola ",
        .los_ui("Zmienna X"), "."),
      .los_step("Wysokość słupków",
        .los_shot("wykres-opcje.webp", 1206, 689,
          "Rozwinięte Opcje ogólne, wysokość słupków ustawiona na Liczebności.",
          .los_click(c(316, 116), c(62, 81, 1167, 150)),
          .los_click(c(316, 236), c(90, 217, 282, 257))),
        "Program domyślnie układa kategorie w jeden słupek. Rozwiń ",
        .los_ui("Opcje ogólne"), " i wybierz ", .los_ui("Liczebności"), "."),
      .los_step("Tytuł osi",
        .los_shot("wykres-tytuly.webp", 1206, 689,
          "Rozwinięta sekcja Tytuły wykresów i osi z zakładką Tytuł osi X i polem Tekst tytułu.",
          .los_click(c(418, 215), c(62, 180, 1167, 250)),
          .los_click(c(788, 364), c(714, 276, 863, 331)),
          .los_click(c(640, 384), c(283, 360, 679, 407))),
        "Rozwiń ", .los_ui("Tytuły wykresów i osi"), ", wybierz ", .los_ui("Tytuł osi X"),
        " i wpisz „Gatunek pingwina”."),
      .los_step("Odczyt",
        .los_shot("wykres-wynik.webp", 1455, 831,
          "Gotowy wykres słupkowy z tytułem osi Gatunek pingwina; najwyższy słupek ma Adelie."),
        "Dominancie odpowiada najwyższy słupek. Aby później poprawić wykres, kliknij go
         w wynikach: program znów pokaże jego opcje.")
    )
  ),

  "poziom-pomiaru" = list(
    title   = "Poziom pomiaru zmiennej",
    version = "1.6.0",
    intro   = tagList("LOS-stat zapisuje typ zmiennej jako poziom pomiaru i pokazuje go ikoną przy nazwie kolumny.
      Otwórz z Biblioteki zbiór ", .los_ui("Opóźnienia autobusów"), ". Pora dnia (", .los_var("pora_dnia"),
      ") ma naturalną kolejność, a program odczytał ją jako nominalną."),
    steps = list(
      .los_step("Edycja zmiennej",
        .los_shot("poziom-edytuj.webp", 1456, 831,
          "Karta Dane z zaznaczoną komórką w kolumnie pora_dnia i przyciskiem Edytuj.",
          .los_click(c(462, 351), c(271, 332, 462, 371)),
          .los_click(c(544, 114), c(402, 112, 544, 178))),
        "Na karcie ", .los_ui("Dane"), " kliknij komórkę w kolumnie ", .los_var("pora_dnia"),
        ", a potem ", .los_ui("Edytuj"), "."),
      .los_step("Poziom pomiaru",
        .los_shot("poziom-lista.webp", 1197, 683,
          "Edytor zmiennej pora_dnia z rozwiniętą listą: Nominalna, Porządkowa, Ciągła, ID.",
          .los_click(c(480, 194), c(290, 198, 480, 237)),
          .los_click(c(560, 315), c(292, 290, 690, 340))),
        "Rozwiń listę ", .los_ui("Poziom pomiaru"), " i wybierz ", .los_ui("Porządkowa"),
        ". Zmienne ilościowe mają w programie poziom ", .los_ui("Ciągła"), "."),
      .los_step("Kolejność kategorii",
        .los_shot("poziom-po.webp", 1197, 683,
          "Edytor zmiennej pora_dnia: poziom pomiaru Porządkowa, kategorie 1_rano, 2_popoludnie, 3_wieczor.",
          .los_click(c(1126, 128), c(1085, 24, 1165, 104))),
        "Sprawdź kolejność na liście ", .los_ui("Poziomy"), ". Gdy jest inna niż trzeba, zaznacz kategorię
         i przesuń ją strzałkami obok listy. Zamknij edytor strzałką w rogu."),
      .los_step("Odczyt",
        .los_shot("poziom-naglowek.webp", 1456, 831,
          "Arkusz z ikoną trzech słupków przy nazwie pora_dnia."),
        "Ikona trzech słupków oznacza zmienną porządkową, trzy koła nominalną, a linijka ilościową.
         Numer linii (", .los_var("nr_linii"), ") jest liczbą, ale tylko nazywa linię, więc poziom
         nominalny jest dla niego właściwy.")
    )
  ),

  "statystyki-opisowe" = list(
    title   = "Średnia, mediana i kwartyle",
    version = "1.6.0",
    intro   = tagList("Jak długie są skrzydła pingwinów? Otwórz z Biblioteki zbiór ",
      .los_ui("Pingwiny (Palmer)"), ". Długość skrzydła w milimetrach to zmienna ",
      .los_var("flipper_length_mm"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("jakosciowe-menu.webp", 1221, 696,
          "Karta Analizy z rozwiniętym menu Eksploracja i pozycją Zmienne ilościowe.",
          .los_click(c(258, 125), c(16, 121, 261, 185)),
          .los_click(c(520, 245), c(30, 200, 563, 290))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Eksploracja"), " i wybierz ",
        .los_ui("Zmienne ilościowe"), "."),
      .los_step("Zmienna",
        .los_shot("opisowe-zmienna.webp", 1204, 688,
          "Panel Zmienne ilościowe ze zmienną flipper_length_mm na liście i strzałką do pola Zmienne.",
          .los_click(c(470, 372), c(53, 348, 551, 396)),
          .los_click(c(616, 278), c(572, 184, 639, 239))),
        "Zaznacz na liście ", .los_var("flipper_length_mm"), " i strzałką przenieś do pola ",
        .los_ui("Zmienne"), "."),
      .los_step("Miary",
        .los_shot("opisowe-miary.webp", 1204, 688,
          "Lista statystyk: zaznaczone także Minimum, Maksimum i Współczynnik zmienności V (%).",
          .los_click(c(275, 361), c(82, 343, 235, 380)),
          .los_click(c(355, 409), c(82, 391, 248, 427)),
          .los_click(c(548, 457), c(82, 439, 515, 475))),
        "Średnia, mediana i kwartyle są zaznaczone od razu. Dodaj ", .los_ui("Minimum"), ", ",
        .los_ui("Maksimum"), " i ", .los_ui("Współczynnik zmienności V (%)"),
        ", który poznamy w następnym rozdziale."),
      .los_step("Odczyt",
        .los_shot("opisowe-wynik.webp", 1442, 824,
          "Tabela statystyk opisowych: N = 342, średnia 200.9, mediana 197, Q1 = 190, Q3 = 213."),
        "Średnia długość skrzydła to 200.9 mm, a mediana 197 mm. Środkowa połowa pingwinów ma skrzydła
         od 190 do 213 mm. Kolumny SD i V opisują rozrzut, czyli temat następnego rozdziału.")
    )
  ),

  "histogram" = list(
    title   = "Histogram",
    version = "1.6.0",
    intro   = tagList("Zobaczmy rozkład tej samej zmiennej, ", .los_var("flipper_length_mm"),
      " ze zbioru ", .los_ui("Pingwiny (Palmer)"), ", z przedziałami o szerokości 10 mm."),
    steps = list(
      .los_step("Menu",
        .los_shot("histogram-menu.webp", 1456, 831,
          "Karta Wykresy z rozwiniętym menu Rozkład ilościowe i pozycją Histogram.",
          .los_click(c(1007, 47), c(843, 0, 1007, 95)),
          .los_click(c(318, 114), c(16, 112, 318, 173)),
          .los_click(c(230, 220), c(24, 188, 546, 250))),
        "Na karcie ", .los_ui("Wykresy"), " otwórz menu ", .los_ui("Rozkład ilościowe"), " i wybierz ",
        .los_ui("Histogram"), "."),
      .los_step("Zmienna",
        .los_shot("histogram-zmienna.webp", 1204, 688,
          "Panel Histogram ze zmienną flipper_length_mm na liście i strzałką do pola Zmienna.",
          .los_click(c(470, 372), c(53, 348, 551, 396)),
          .los_click(c(584, 200), c(572, 184, 639, 239))),
        "Przenieś ", .los_var("flipper_length_mm"), " do pola ", .los_ui("Zmienna"), "."),
      .los_step("Przedziały",
        .los_shot("histogram-opcje.webp", 1204, 688,
          "Rozwinięte Opcje ogólne: szerokość słupka ustawiana ręcznie, szerokość 10, początek przedziałów 170.",
          .los_click(c(330, 53), c(52, 18, 1159, 87)),
          .los_click(c(265, 232), c(82, 214, 222, 250)),
          .los_click(c(530, 284), c(392, 261, 492, 307)),
          .los_click(c(605, 344), c(392, 321, 492, 367))),
        "Rozwiń ", .los_ui("Opcje ogólne"), " i zaznacz ", .los_ui("Ręcznie"),
        ". Wpisz szerokość słupka 10 i początek przedziałów 170."),
      .los_step("Odczyt",
        .los_shot("histogram-wynik.webp", 1456, 832,
          "Histogram długości skrzydła z dwoma szczytami: między 190 a 200 mm i między 210 a 220 mm."),
        "Widać dwa szczyty: między 190 a 200 mm i między 210 a 220 mm. W danych są trzy gatunki, a jeden
         z nich ma wyraźnie dłuższe skrzydła. Jedna średnia, 200.9 mm, źle opisuje taki zbiór.")
    )
  ),

  "statystyki-w-grupach" = list(
    title   = "Statystyki opisowe w grupach",
    version = "1.6.0",
    intro   = tagList("Ile rozrzutu długości skrzydła (", .los_var("flipper_length_mm"),
      ") zostaje, gdy każdy gatunek (", .los_var("species"), ") opiszemy osobno? Zbiór w Bibliotece to ",
      .los_ui("Pingwiny (Palmer)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("jakosciowe-menu.webp", 1221, 696,
          "Karta Analizy z rozwiniętym menu Eksploracja i pozycją Zmienne ilościowe.",
          .los_click(c(258, 125), c(16, 121, 261, 185)),
          .los_click(c(520, 245), c(30, 200, 563, 290))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Eksploracja"), " i wybierz ",
        .los_ui("Zmienne ilościowe"), "."),
      .los_step("Zmienna i grupy",
        .los_shot("opisowe-zmienna.webp", 1204, 688,
          "Panel Zmienne ilościowe: flipper_length_mm i species na liście, strzałki do pól Zmienne i Podziel według.",
          .los_click(c(470, 372), c(53, 348, 551, 396)),
          .los_click(c(616, 278), c(572, 184, 639, 239)),
          .los_click(c(470, 181), c(53, 157, 505, 205)),
          .los_click(c(616, 547), c(572, 453, 639, 508))),
        "Przenieś ", .los_var("flipper_length_mm"), " do pola ", .los_ui("Zmienne"), ", a ",
        .los_var("species"), " do pola ", .los_ui("Podziel według"), "."),
      .los_step("Miary",
        .los_shot("opisowe-miary.webp", 1204, 688,
          "Lista statystyk: zaznaczone także Minimum, Maksimum i Współczynnik zmienności V (%).",
          .los_click(c(275, 361), c(82, 343, 235, 380)),
          .los_click(c(355, 409), c(82, 391, 248, 427)),
          .los_click(c(548, 457), c(82, 439, 515, 475))),
        "Dodaj ", .los_ui("Minimum"), ", ", .los_ui("Maksimum"), " i ",
        .los_ui("Współczynnik zmienności V (%)"), ". W programie V to ten sam współczynnik, który wyżej
         oznaczyliśmy CV."),
      .los_step("Odczyt",
        .los_shot("opisowe-grupy-wynik.webp", 1456, 832,
          "Statystyki opisowe długości skrzydła osobno dla gatunków Adelie, Chinstrap i Gentoo."),
        "W grupach odchylenie standardowe wynosi od 6.5 do 7.1 mm, a V od 3.0% do 3.6%. Dla wszystkich
         pingwinów razem to 14.1 mm i 7.0%. Duża część rozrzutu bierze się więc z różnic między gatunkami.")
    )
  ),

  "wykres-pudelkowy" = list(
    title   = "Wykres pudełkowy w grupach",
    version = "1.6.0",
    intro   = tagList("Porównamy długość skrzydła (", .los_var("flipper_length_mm"),
      ") trzech gatunków pingwinów (", .los_var("species"), "). Otwórz z Biblioteki zbiór ",
      .los_ui("Pingwiny (Palmer)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("pudelkowy-menu.webp", 1456, 831,
          "Karta Wykresy z rozwiniętym menu Porównania i pozycją Wykres pudełkowy.",
          .los_click(c(1007, 47), c(843, 0, 1007, 95)),
          .los_click(c(888, 114), c(672, 112, 888, 173)),
          .los_click(c(965, 220), c(664, 188, 996, 250))),
        "Na karcie ", .los_ui("Wykresy"), " otwórz menu ", .los_ui("Porównania"), " i wybierz ",
        .los_ui("Wykres pudełkowy"), "."),
      .los_step("Zmienna i grupy",
        .los_shot("pudelkowy-zmienne.webp", 1204, 688,
          "Panel Wykres pudełkowy: flipper_length_mm i species na liście, strzałki do pól Zmienna i Zmienna grupująca 1.",
          .los_click(c(470, 462), c(53, 438, 551, 486)),
          .los_click(c(584, 291), c(572, 275, 639, 330)),
          .los_click(c(470, 271), c(53, 247, 505, 295)),
          .los_click(c(584, 399), c(572, 383, 639, 438))),
        "Przenieś ", .los_var("flipper_length_mm"), " do pola ", .los_ui("Zmienna"), ", a ",
        .los_var("species"), " do pola ", .los_ui("Zmienna grupująca 1"), "."),
      .los_step("Odczyt",
        .los_shot("pudelkowy-wynik.webp", 1456, 832,
          "Wykres pudełkowy długości skrzydła dla gatunków Adelie, Chinstrap i Gentoo; pudełko Gentoo leży najwyżej."),
        "Pudełko Gentoo leży wyraźnie nad pozostałymi. Pudełka Adelie i Chinstrap częściowo się pokrywają.
         Dwie kropki przy Adelie, 172 i 210 mm, to wartości odstające w tej grupie.")
    )
  ),

  "skosnosc-kurtoza" = list(
    title   = "Skośność i kurtoza",
    version = "1.6.0",
    intro   = tagList("Jaki kształt ma rozkład odsetka uczniów z rodzin pobierających zasiłek (",
      .los_var("calworks"), ") w okręgach szkolnych? Otwórz z Biblioteki zbiór ",
      .los_ui("Kalifornijskie szkoły (CASchools)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("ksztalt-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Eksploracja i pozycją Zmienne ilościowe.",
          .los_click(c(252, 114), c(16, 112, 252, 173)),
          .los_click(c(490, 232), c(40, 200, 540, 268))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Eksploracja"), " i wybierz ",
        .los_ui("Zmienne ilościowe"), "."),
      .los_step("Zmienna",
        .los_shot("ksztalt-zmienna.webp", 1204, 688,
          "Panel Zmienne ilościowe ze zmienną calworks na liście i strzałką do pola Zmienne.",
          .los_click(c(470, 420), c(53, 396, 551, 444)),
          .los_click(c(616, 278), c(572, 184, 639, 239))),
        "Przenieś ", .los_var("calworks"), " do pola ", .los_ui("Zmienne"), "."),
      .los_step("Zaawansowane",
        .los_shot("ksztalt-zaawansowane.webp", 1204, 688,
          "Niżej w panelu rozwinięta sekcja Zaawansowane.",
          .los_click(c(330, 265), c(52, 230, 1159, 300))),
        "Przewiń panel w dół i rozwiń ", .los_ui("Zaawansowane"), "."),
      .los_step("Kształt",
        .los_shot("ksztalt-opcje.webp", 1204, 688,
          "Koniec sekcji Zaawansowane: w części Kształt zaznaczone Skośność i Kurtoza.",
          .los_click(c(285, 485), c(82, 467, 245, 503)),
          .los_click(c(365, 533), c(82, 515, 222, 551))),
        "Na samym dole, w części ", .los_ui("Kształt"), ", zaznacz ", .los_ui("Skośność"), " i ",
        .los_ui("Kurtoza"), "."),
      .los_step("Odczyt",
        .los_shot("ksztalt-wynik.webp", 1456, 831,
          "Statystyki opisowe zmiennej calworks: średnia 13.2, mediana 10.5, skośność 1.69, kurtoza 4.66."),
        "Skośność 1.69 oznacza silną asymetrię prawostronną, zgodnie z tym, że średnia (13.2%) jest większa
         od mediany (10.5%). Kurtoza 4.66 jest dodatnia, więc ogony są cięższe niż w rozkładzie normalnym.
         Kolumny SE na razie pomiń.")
    )
  ),

  "tabela-krzyzowa" = list(
    title   = "Tabela krzyżowa z procentami",
    version = "1.6.0",
    intro   = tagList("Czy osoby grające na instrumencie (", .los_var("instrumentalist"),
      ") częściej komponują muzykę (", .los_var("composer"), ")? Otwórz z Biblioteki zbiór ",
      .los_ui("Muzyka a zdrowie psychiczne (ankieta)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("krzyzowa-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Eksploracja i pozycją Zmienne jakościowe.",
          .los_click(c(252, 114), c(16, 112, 252, 173)),
          .los_click(c(490, 322), c(40, 290, 540, 358))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Eksploracja"), " i wybierz ",
        .los_ui("Zmienne jakościowe"), "."),
      .los_step("Wiersze i kolumny",
        .los_shot("krzyzowa-zmienne.webp", 1204, 688,
          "Panel Zmienne jakościowe: instrumentalist i composer na liście, strzałki do pól Zmienne i Podziel według.",
          .los_click(c(470, 372), c(53, 348, 551, 396)),
          .los_click(c(616, 278), c(572, 184, 639, 239)),
          .los_click(c(385, 420), c(53, 396, 551, 444)),
          .los_click(c(584, 469), c(572, 453, 639, 508))),
        "Przenieś ", .los_var("instrumentalist"), " do pola ", .los_ui("Zmienne"), ", a ",
        .los_var("composer"), " do pola ", .los_ui("Podziel według"),
        ". Pierwsza zmienna utworzy wiersze tabeli, druga kolumny."),
      .los_step("Procenty",
        .los_shot("krzyzowa-procenty.webp", 1204, 688,
          "Część Procenty (przy podziale): odznaczone % w kolumnie, zaznaczone % w wierszu.",
          .los_click(c(335, 490), c(82, 472, 292, 508)),
          .los_click(c(415, 538), c(82, 520, 277, 556))),
        "Porównujemy osoby grające i niegrające, czyli wiersze. Odznacz ", .los_ui("% w kolumnie"),
        " i zaznacz ", .los_ui("% w wierszu"), "."),
      .los_step("Odczyt",
        .los_shot("krzyzowa-wynik.webp", 1221, 698,
          "Tabela krzyżowa instrumentalist i composer z liczebnościami i procentami w wierszach."),
        "Komponuje 39.1% osób grających na instrumencie (92 z 235) i 6.6% niegrających (33 z 497).
         Rozkłady w wierszach wyraźnie się różnią, więc w tej próbie zmienne są związane.")
    )
  ),

  "wykres-mozaikowy" = list(
    title   = "Wykres mozaikowy",
    version = "1.6.0",
    intro   = tagList("Te same zmienne, ", .los_var("instrumentalist"), " i ", .los_var("composer"),
      ", pokażemy na wykresie. W wykresie mozaikowym szerokość słupka odpowiada wielkości grupy,
      a podział słupka to procenty w tej grupie."),
    steps = list(
      .los_step("Menu",
        .los_shot("mozaikowy-menu.webp", 1456, 831,
          "Karta Wykresy z rozwiniętym menu Rozkład jakościowe i pozycją Wykres mozaikowy.",
          .los_click(c(1007, 47), c(843, 0, 1007, 95)),
          .los_click(c(656, 114), c(328, 112, 656, 173)),
          .los_click(c(626, 220), c(336, 188, 620, 250))),
        "Na karcie ", .los_ui("Wykresy"), " otwórz menu ", .los_ui("Rozkład jakościowe"), " i wybierz ",
        .los_ui("Wykres mozaikowy"), "."),
      .los_step("Zmienne",
        .los_shot("mozaikowy-zmienne.webp", 1204, 688,
          "Panel Wykres mozaikowy: instrumentalist i composer na liście, strzałki do pól Zmienna X i Zmienna Y.",
          .los_click(c(470, 372), c(53, 348, 551, 396)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(385, 420), c(53, 396, 551, 444)),
          .los_click(c(584, 309), c(572, 293, 639, 348))),
        "Porównywane grupy, czyli ", .los_var("instrumentalist"), ", przenieś do pola ",
        .los_ui("Zmienna X"), ", a ", .los_var("composer"), " do pola ", .los_ui("Zmienna Y"), "."),
      .los_step("Etykiety",
        .los_shot("mozaikowy-opcje.webp", 1204, 688,
          "Rozwinięte Opcje ogólne z zaznaczonym polem Pokaż etykiety procentowe.",
          .los_click(c(330, 53), c(52, 18, 1159, 87)),
          .los_click(c(492, 174), c(82, 155, 450, 192))),
        "Rozwiń ", .los_ui("Opcje ogólne"), " i zaznacz ", .los_ui("Pokaż etykiety procentowe"), "."),
      .los_step("Odczyt",
        .los_shot("mozaikowy-wynik.webp", 1456, 833,
          "Wykres mozaikowy: w grupie No komponuje 7% osób, w węższej grupie Yes 39%."),
        "Słupek osób niegrających jest szerszy, bo jest ich ponad dwa razy więcej. Jasna część, czyli
         osoby komponujące, zajmuje w nim 7%, a w słupku grających 39%.")
    )
  ),

  "wykres-rozrzutu" = list(
    title   = "Wykres rozrzutu z linią prostą",
    version = "1.6.0",
    intro   = tagList("Czy pingwiny o dłuższych skrzydłach (", .los_var("flipper_length_mm"),
      ") mają też dłuższe dzioby (", .los_var("bill_length_mm"), ")? Otwórz z Biblioteki zbiór ",
      .los_ui("Pingwiny (Palmer)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("rozrzut-menu.webp", 1072, 613,
          "Karta Wykresy z rozwiniętym menu Zależności i pozycją Wykres rozrzutu.",
          .los_click(c(187, 49), c(16, 0, 187, 97)),
          .los_click(c(692, 120), c(458, 116, 692, 182)),
          .los_click(c(733, 229), c(465, 199, 755, 259))),
        "Na karcie ", .los_ui("Wykresy"), " otwórz menu ", .los_ui("Zależności"), " i wybierz ",
        .los_ui("Wykres rozrzutu"), "."),
      .los_step("Osie",
        .los_shot("rozrzut-zmienne.webp", 1204, 688,
          "Panel Wykres rozrzutu: flipper_length_mm i bill_length_mm na liście, strzałki do pól Oś X i Oś Y.",
          .los_click(c(470, 372), c(53, 348, 551, 396)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(470, 276), c(53, 252, 551, 300)),
          .los_click(c(584, 309), c(572, 293, 639, 348))),
        "Przenieś ", .los_var("flipper_length_mm"), " do pola ", .los_ui("Oś X"), ", a ",
        .los_var("bill_length_mm"), " do pola ", .los_ui("Oś Y"), "."),
      .los_step("Linia prosta",
        .los_shot("rozrzut-opcje.webp", 1204, 688,
          "Rozwinięte Opcje ogólne: zaznaczone Pokaż linię, odznaczony Przedział ufności.",
          .los_click(c(330, 53), c(52, 18, 1159, 87)),
          .los_click(c(305, 302), c(82, 284, 262, 320)),
          .los_click(c(408, 412), c(112, 394, 365, 430))),
        "Rozwiń ", .los_ui("Opcje ogólne"), " i zaznacz ", .los_ui("Pokaż linię"), ". Odznacz ",
        .los_ui("Przedział ufności"), ", bo na razie go nie potrzebujemy."),
      .los_step("Odczyt",
        .los_shot("rozrzut-wynik.webp", 1456, 832,
          "Wykres rozrzutu długości skrzydła i długości dzioba z rosnącą linią prostą."),
        "Linia rośnie, więc związek jest dodatni: dłuższym skrzydłom towarzyszą na ogół dłuższe dzioby.
         Punkty leżą jednak dość szeroko wokół linii.")
    )
  ),

  "wspolczynnik-korelacji" = list(
    title   = "Współczynnik korelacji Pearsona",
    version = "1.6.0",
    intro   = tagList("Opiszemy liczbą związek z poprzedniego wykresu: długości skrzydła (",
      .los_var("flipper_length_mm"), ") i długości dzioba (", .los_var("bill_length_mm"), ")."),
    steps = list(
      .los_step("Menu",
        .los_shot("wspolczynnik-menu.webp", 1072, 613,
          "Karta Analizy z rozwiniętym menu Regresja i pozycją Korelacja.",
          .los_click(c(216, 49), c(62, 0, 216, 98)),
          .los_click(c(738, 120), c(530, 116, 738, 182)),
          .los_click(c(905, 232), c(540, 205, 940, 272))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Regresja"), " i wybierz ",
        .los_ui("Korelacja"), "."),
      .los_step("Zmienne",
        .los_shot("wspolczynnik-zmienne.webp", 1204, 688,
          "Panel Korelacja: flipper_length_mm i bill_length_mm na liście, strzałka do pola Zmienne, odznaczony Wykres rozrzutu.",
          .los_click(c(470, 358), c(53, 334, 551, 382)),
          .los_click(c(584, 176), c(572, 169, 639, 197)),
          .los_click(c(470, 262), c(53, 238, 551, 286)),
          .los_click(c(616, 256), c(572, 197, 639, 225)),
          .los_click(c(926, 645), c(645, 627, 885, 664))),
        "Przenieś kolejno obie zmienne do pola ", .los_ui("Zmienne"), ", za każdym razem tą samą strzałką.
         Odznacz ", .los_ui("Wykres rozrzutu"), ", bo wykres już mamy."),
      .los_step("Odczyt",
        .los_shot("wspolczynnik-wynik.webp", 1047, 598,
          "Tabela Korelacja: flipper_length_mm i bill_length_mm, N = 342, r = 0.656."),
        "Współczynnik r = 0.66 potwierdza dodatni związek liniowy, wyraźny, choć daleki od idealnego.
         Kolumna p należy do testu statystycznego, o którym mówi wykład „Testowanie hipotez”.")
    )
  ),

  "wykres-rozrzutu-grupy" = list(
    title   = "Wykres rozrzutu z podziałem na grupy",
    version = "1.6.0",
    intro   = tagList("Czy związek długości skrzydła i dzioba wygląda tak samo w każdym gatunku pingwinów?
      Zacznij od wykresu rozrzutu z poradnika w poprzednim rozdziale i dodaj do niego zmienną ",
      .los_var("species"), "."),
    steps = list(
      .los_step("Powrót do opcji",
        .los_shot("rozrzut-wynik.webp", 1456, 832,
          "Wykres rozrzutu długości skrzydła i długości dzioba w oknie wyników.",
          .los_click(c(1215, 120), c(543, 70, 1294, 815))),
        "Kliknij gotowy wykres w wynikach. Program znów pokaże jego opcje."),
      .los_step("Grupy",
        .los_shot("rozrzut-grupy-zmienna.webp", 1204, 688,
          "Panel Wykres rozrzutu z wypełnionymi osiami; species na liście, strzałka do pola Zmienna grupująca.",
          .los_click(c(470, 181), c(53, 157, 505, 205)),
          .los_click(c(584, 416), c(572, 401, 639, 456))),
        "Przenieś ", .los_var("species"), " do pola ", .los_ui("Zmienna grupująca"), "."),
      .los_step("Odczyt",
        .los_shot("rozrzut-grupy-wynik.webp", 1456, 832,
          "Wykres rozrzutu z osobnym kolorem i osobną rosnącą linią dla każdego z trzech gatunków."),
        "Każdy gatunek ma własny kolor i własną linię. Wszystkie trzy rosną, tak jak linia dla całego zbioru,
         więc paradoksu Simpsona tu nie ma. Gdyby linie w grupach opadały, wniosek z całego zbioru byłby mylący.")
    )
  ),

  "rozklad-dwumianowy" = list(
    title   = "Prawdopodobieństwo w rozkładzie dwumianowym",
    version = "1.6.0",
    intro   = tagList("Około 10% ludzi jest leworęcznych. Jaka jest szansa, że w losowej grupie
      25 osób będzie ich co najmniej 5? Program liczy to z samych parametrów rozkładu,
      więc nie trzeba otwierać żadnego zbioru danych."),
    steps = list(
      .los_step("Menu",
        .los_shot("rozklady-menu.webp", 1456, 832,
          "Karta Analizy z rozwiniętym menu Rozkłady: rozkłady ciągłe i dyskretne.",
          .los_click(c(372, 112), c(202, 90, 370, 140)),
          .los_click(c(490, 624), c(212, 600, 535, 648))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Rozkłady"), " i wybierz ",
        .los_ui("Rozkład dwumianowy"), "."),
      .los_step("Parametry",
        .los_shot("dwumianowy-parametry.webp", 1204, 688,
          "Panel Rozkład dwumianowy z parametrami n = 25 i prawdopodobieństwem 0.1.",
          .los_click(c(430, 223), c(82, 199, 382, 247)),
          .los_click(c(520, 283), c(82, 259, 382, 307))),
        "Wpisz liczbę prób ", .los_ui("n = 25"), " i prawdopodobieństwo sukcesu ",
        .los_ui("Prawdopodb. = 0.1"), ". Sukcesem jest tu osoba leworęczna."),
      .los_step("Pytanie",
        .los_shot("dwumianowy-pytanie.webp", 1204, 688,
          "Części Funkcja i Momenty: zaznaczone Oblicz prawdopodobieństwo, x1 = 5, P(X ≥ x1) i wartość oczekiwana.",
          .los_click(c(505, 99), c(82, 81, 467, 117)),
          .los_click(c(412, 160), c(82, 129, 363, 177)),
          .los_click(c(285, 302), c(82, 284, 235, 320)),
          .los_click(c(550, 535), c(82, 517, 505, 553))),
        "Zaznacz ", .los_ui("Oblicz prawdopodobieństwo"), ", wpisz ", .los_ui("x1 = 5"),
        " i wybierz ", .los_ui("P(X ≥ x1)"), ", czyli „co najmniej 5”. Zaznacz też ",
        .los_ui("Pokaż wartość oczekiwaną E[X]"), "."),
      .los_step("Wynik",
        .los_shot("dwumianowy-wynik.webp", 698, 399,
          "Tabele wyników: prawdopodobieństwo 0.09799 i wartość oczekiwana 2.5."),
        "P(X ≥ 5) = 0.098. Przeciętnie w takiej grupie są E(X) = 2.5 osoby leworęczne,
         a pięć lub więcej trafia się mniej więcej raz na dziesięć grup."),
      .los_step("Odczyt",
        .los_shot("dwumianowy-wykres.webp", 1286, 736,
          "Wykres słupkowy rozkładu B(25, 0.1) z wyróżnionymi słupkami od 5 w górę."),
        "Wyróżnione słupki składają się na wynik. Słupek dla 5 też się wlicza. Przy pytaniu
         „więcej niż 5” trzeba wpisać x1 = 6. ", .los_ui("Rozkład Poissona"),
        " działa tak samo, tylko zamiast n i prawdopodobieństwa podaje się λ.")
    )
  ),

  "rozklad-normalny" = list(
    title   = "Prawdopodobieństwo i kwantyl w rozkładzie normalnym",
    version = "1.6.0",
    intro   = tagList("Wzrost kobiet opisuje model N(166, 6). Jaki odsetek kobiet ma co najmniej
      170 cm? Od jakiego wzrostu zaczyna się 10% najwyższych? Zbiór danych nie jest potrzebny."),
    steps = list(
      .los_step("Menu",
        .los_shot("rozklady-menu.webp", 1456, 832,
          "Karta Analizy z rozwiniętym menu Rozkłady: rozkłady ciągłe i dyskretne.",
          .los_click(c(372, 112), c(202, 90, 370, 140)),
          .los_click(c(455, 217), c(212, 193, 535, 241))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Rozkłady"), " i wybierz ",
        .los_ui("Rozkład normalny"), "."),
      .los_step("Prawdopodobieństwo",
        .los_shot("normalny-pytanie.webp", 1204, 688,
          "Panel Rozkład normalny: średnia 166, odchylenie 6, zaznaczone Oblicz prawdopodobieństwo, x1 = 170 i P(X ≥ x1).",
          .los_click(c(400, 223), c(82, 199, 348, 247)),
          .los_click(c(490, 283), c(82, 259, 348, 307)),
          .los_click(c(505, 406), c(82, 388, 467, 424)),
          .los_click(c(412, 467), c(82, 436, 363, 484)),
          .los_click(c(285, 561), c(82, 543, 235, 579))),
        "Wpisz średnią 166 i odchylenie standardowe 6. Zaznacz ",
        .los_ui("Oblicz prawdopodobieństwo"), ", wpisz ", .los_ui("x1 = 170"),
        " i wybierz ", .los_ui("P(X ≥ x1)"), "."),
      .los_step("Wynik",
        .los_shot("normalny-wynik.webp", 748, 426,
          "Tabela wyników: prawdopodobieństwo 0.25249 dla x1 = 170."),
        "P(X ≥ 170) = 0.252, czyli w tym modelu co najmniej 170 cm ma około 25% kobiet."),
      .los_step("Pole",
        .los_shot("normalny-wykres.webp", 1291, 738,
          "Krzywa gęstości N(166, 6) z zacieniowanym polem na prawo od 170."),
        "To samo na wykresie: prawdopodobieństwo jest polem pod krzywą na prawo od 170 cm."),
      .los_step("Kwantyl",
        .los_shot("normalny-kwantyl.webp", 1204, 688,
          "Panel Rozkład normalny: odznaczone Oblicz prawdopodobieństwo, zaznaczone Oblicz kwantyl(e), p = 0.9 i kwantyl kumulatywny.",
          .los_click(c(490, 385), c(82, 388, 467, 424)),
          .los_click(c(830, 400), c(537, 388, 788, 424)),
          .los_click(c(895, 462), c(537, 436, 837, 484)),
          .los_click(c(500, 514), c(537, 496, 837, 532))),
        "Teraz pytanie odwrotne. Odznacz ", .los_ui("Oblicz prawdopodobieństwo"), ", zaznacz ",
        .los_ui("Oblicz kwantyl(e)"), ", wpisz ", .los_ui("p = 0.9"), " i wybierz ",
        .los_ui("kwantyl kumulatywny"), ". Poniżej szukanej wartości ma leżeć 90% kobiet."),
      .los_step("Odczyt",
        .los_shot("normalny-kwantyl-wynik.webp", 748, 426,
          "Tabela wyników: kwantyl 173.68931 dla p = 0.9."),
        "Kwantyl rzędu 0.9 to 173.7 cm, więc 10% kobiet jest wyższych. Druga opcja, ",
        .los_ui("kwantyle przedziału centralnego"), ", podaje dwie granice, między którymi
         leży środkowa część rozkładu o podanym prawdopodobieństwie.")
    )
  ),

  "przedzial-srednia" = list(
    title   = "Przedział ufności dla średniej",
    version = "1.6.0",
    intro   = tagList("Ile godzin dziennie słuchają muzyki osoby takie jak uczestnicy ankiety?
      Otwórz z Biblioteki zbiór ", .los_ui("Muzyka a zdrowie psychiczne (ankieta)"),
      ". Czas słuchania to zmienna ", .los_var("hours_per_day"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("przedzialy-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Przedziały ufności.",
          .los_click(c(778, 114), c(460, 112, 778, 173)),
          .los_click(c(660, 262), c(470, 250, 895, 312))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Przedziały ufności"),
        " i wybierz ", .los_ui("Średnia"), "."),
      .los_step("Zmienna",
        .los_shot("ci-srednia-zmienna.webp", 1204, 688,
          "Panel Przedział ufności dla średniej: hours_per_day zaznaczona na liście, obok strzałka do pola Zmienna.",
          .los_click(c(470, 276), c(53, 252, 551, 300)),
          .los_click(c(584, 200), c(572, 184, 639, 239))),
        "Przenieś ", .los_var("hours_per_day"), " do pola ", .los_ui("Zmienna"), "."),
      .los_step("Opcje",
        .los_shot("ci-srednia-opcje.webp", 1204, 688,
          "Opcje przedziału: poziom ufności 95%, metoda t-Studenta, odznaczony Wykres.",
          .los_click(c(915, 326), c(736, 308, 870, 344))),
        "Zostaw poziom ufności 95% i metodę ", .los_ui("t-Studenta"), ". Odznacz ",
        .los_ui("Wykres"), ", bo wykresu z tej analizy nie da się edytować."),
      .los_step("Odczyt",
        .los_shot("ci-srednia-wynik.webp", 1069, 611,
          "Tabela: n = 736, średnia 3.57276, SE 0.11162, granice przedziału 3.35362 i 3.79189."),
        "Średnia w próbie 736 osób to 3.57 godziny, a 95% CI ma granice 3.35 i 3.79.
         SE to błąd standardowy średniej. Przedział dotyczy średniej w populacji, a nie
         czasu pojedynczych osób.")
    )
  ),

  "przedzial-roznica-srednich" = list(
    title   = "Przedział ufności dla różnicy średnich",
    version = "1.6.0",
    intro   = tagList("Czy osoby, które szukają nowych wykonawców (", .los_var("exploratory"),
      "), słuchają muzyki dłużej niż pozostałe? Otwórz z Biblioteki zbiór ",
      .los_ui("Muzyka a zdrowie psychiczne (ankieta)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("przedzialy-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Przedziały ufności.",
          .los_click(c(778, 114), c(460, 112, 778, 173)),
          .los_click(c(760, 370), c(470, 340, 895, 402))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Przedziały ufności"),
        " i wybierz ", .los_ui("Różnica średnich"), "."),
      .los_step("Zmienne",
        .los_shot("ci-roznica-zmienne.webp", 1204, 688,
          "Panel Przedział ufności dla różnicy średnich: hours_per_day i exploratory na liście, strzałki do pól Zmienna i Zmienna grupująca.",
          .los_click(c(470, 276), c(53, 252, 551, 300)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(470, 516), c(53, 492, 551, 540)),
          .los_click(c(584, 309), c(572, 293, 639, 348))),
        "Przenieś ", .los_var("hours_per_day"), " do pola ", .los_ui("Zmienna"), ", a ",
        .los_var("exploratory"), " do pola ", .los_ui("Zmienna grupująca"), "."),
      .los_step("Grupy",
        .los_shot("ci-roznica-opcje.webp", 1204, 688,
          "Opcje: odznaczony Wykres, metoda Welcha, Grupa 1 = Yes, Grupa 2 = No.",
          .los_click(c(1005, 87), c(828, 69, 962, 105)),
          .los_click(c(480, 402), c(82, 377, 436, 427))),
        "Odznacz ", .los_ui("Wykres"), ". W polu ", .los_ui("Grupa 1"), " wybierz ",
        .los_ui("Yes"), ", a w polu ", .los_ui("Grupa 2"), " zostaw ", .los_ui("No"),
        ". Na początku w obu polach jest ta sama grupa i program nie liczy przedziału."),
      .los_step("Odczyt",
        .los_shot("ci-roznica-wynik.webp", 1231, 703,
          "Tabela: różnica średnich 0.94879, SE 0.23199, granice przedziału 0.49284 i 1.40474."),
        "Program odejmuje średnią grupy 2 od średniej grupy 1. Osoby szukające nowych wykonawców
         słuchają muzyki średnio o 0.95 godziny dłużej, 95% CI [0.49; 1.40]. Cały przedział
         leży powyżej zera. Po zamianie grup zmieniłby się tylko znak.")
    )
  ),

  "przedzial-proporcja" = list(
    title   = "Przedział ufności dla proporcji",
    version = "1.6.0",
    intro   = tagList("Jaki odsetek osób regularnie słucha muzyki w języku, którego nie zna biegle (",
      .los_var("foreign_languages"), ")? Otwórz z Biblioteki zbiór ",
      .los_ui("Muzyka a zdrowie psychiczne (ankieta)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("przedzialy-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Przedziały ufności.",
          .los_click(c(778, 114), c(460, 112, 778, 173)),
          .los_click(c(760, 612), c(470, 583, 895, 645))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Przedziały ufności"),
        " i wybierz ", .los_ui("Proporcja"), "."),
      .los_step("Zmienna",
        .los_shot("ci-proporcja-zmienna.webp", 1204, 688,
          "Panel Przedział ufności dla proporcji: foreign_languages zaznaczona na liście, obok strzałka do pola Zmienna.",
          .los_click(c(470, 484), c(53, 460, 551, 507)),
          .los_click(c(616, 278), c(572, 184, 639, 239))),
        "Przenieś ", .los_var("foreign_languages"), " do pola ", .los_ui("Zmienna"),
        ". Listę zmiennych trzeba trochę przewinąć."),
      .los_step("Sukces",
        .los_shot("ci-proporcja-opcje.webp", 1204, 688,
          "Opcje: odznaczony Wykres, metoda Wilsona, kategoria sukces ustawiona na Yes.",
          .los_click(c(1000, 326), c(823, 308, 957, 344)),
          .los_click(c(612, 526), c(82, 501, 568, 551))),
        "Odznacz ", .los_ui("Wykres"), ". W polu ", .los_ui("Kategoria „sukces”"), " wybierz ",
        .los_ui("Yes"), ". Program wstawia tam pierwszą kategorię, tutaj ", .los_ui("No"),
        ", i bez tej zmiany policzyłby odsetek odpowiedzi przeczących."),
      .los_step("Odczyt",
        .los_shot("ci-proporcja-wynik.webp", 1231, 703,
          "Tabela: 404 sukcesy na 732 osoby, proporcja 0.55191, granice przedziału 0.51571 i 0.58757."),
        "Odpowiedź twierdzącą dały 404 osoby z 732, czyli 55.2%, 95% CI [51.6%; 58.8%].
         LOS-stat domyślnie liczy przedział Wilsona. Przedziały Walda i Cloppera-Pearsona
         można wybrać w polu ", .los_ui("Metoda przedziału"), ".")
    )
  ),

  "przedzial-roznica-proporcji" = list(
    title   = "Przedział ufności dla różnicy proporcji",
    version = "1.6.0",
    intro   = tagList("O ile częściej komponują muzykę (", .los_var("composer"),
      ") osoby grające na instrumencie (", .los_var("instrumentalist"),
      ")? Otwórz z Biblioteki zbiór ", .los_ui("Muzyka a zdrowie psychiczne (ankieta)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("przedzialy-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Przedziały ufności.",
          .los_click(c(778, 114), c(460, 112, 778, 173)),
          .los_click(c(760, 704), c(470, 672, 895, 735))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Przedziały ufności"),
        " i wybierz ", .los_ui("Różnica proporcji"), "."),
      .los_step("Zmienne",
        .los_shot("ci-proporcje-zmienne.webp", 1204, 688,
          "Panel Przedział ufności dla różnicy proporcji: composer i instrumentalist na liście, strzałki do pól Zmienna i Zmienna grupująca.",
          .los_click(c(470, 420), c(53, 396, 551, 444)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(385, 372), c(53, 348, 551, 396)),
          .los_click(c(584, 309), c(572, 293, 639, 348))),
        "Przenieś ", .los_var("composer"), " do pola ", .los_ui("Zmienna"), ", a ",
        .los_var("instrumentalist"), " do pola ", .los_ui("Zmienna grupująca"), "."),
      .los_step("Sukces i grupy",
        .los_shot("ci-proporcje-opcje.webp", 1204, 688,
          "Opcje: odznaczony Wykres, kategoria sukces Yes, Grupa 1 = Yes, Grupa 2 = No.",
          .los_click(c(915, 87), c(736, 69, 870, 105)),
          .los_click(c(612, 286), c(82, 262, 568, 311)),
          .los_click(c(690, 350), c(82, 325, 568, 375))),
        "Odznacz ", .los_ui("Wykres"), ". W polach ", .los_ui("Kategoria „sukces”"), " i ",
        .los_ui("Grupa 1"), " wybierz ", .los_ui("Yes"), ", a w polu ", .los_ui("Grupa 2"),
        " zostaw ", .los_ui("No"), ". Sukcesem jest komponowanie, a grupą 1 osoby grające."),
      .los_step("Odczyt",
        .los_shot("ci-proporcje-wynik.webp", 1231, 703,
          "Tabela: proporcje 0.39149 i 0.06640, różnica 0.32509, granice przedziału 0.25978 i 0.39146."),
        "Komponuje 39.1% osób grających i 6.6% niegrających. Różnica wynosi 32.5 punktu
         procentowego, 95% CI [26.0; 39.1]. Cały przedział leży daleko od zera.
         LOS-stat domyślnie liczy go metodą Newcombe’a.")
    )
  ),

  "test-t-dwie-grupy" = list(
    title   = "Test t Welcha dla dwóch grup",
    version = "1.6.0",
    intro   = tagList("Czy średni wynik z matematyki różni się między okręgami
      dwóch typów, KK-06 i KK-08? Otwórz z Biblioteki zbiór ",
      .los_ui("Kalifornijskie szkoły (CASchools)"), ". Wynik to zmienna ",
      .los_var("math"), ", a typ okręgu to ", .los_var("grades"), "."),
    steps = list(
      .los_step("Testy t",
        .los_shot("test-t-menu.webp", 1221, 696,
          "Karta Analizy z rozwiniętym menu Testy t.",
          .los_click(c(866, 125), c(683, 121, 869, 185))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Testy t"), "."),
      .los_step("Dwie grupy",
        .los_shot("test-t-analiza.webp", 1221, 696,
          "Menu Testy t z pozycją Dwie grupy.",
          .los_click(c(1035, 340), c(696, 294, 1076, 388))),
        "Wybierz ", .los_ui("Dwie grupy"), "."),
      .los_step("Zmienna",
        .los_shot("test-t-zmienna.webp", 1206, 689,
          "Panel Test t dla dwóch grup ze zmienną math na liście i strzałką do pola Zmienne zależne.",
          .los_click(c(470, 489), c(63, 465, 560, 512)),
          .los_click(c(616, 278), c(583, 196, 650, 250))),
        "Zaznacz na liście ", .los_var("math"), " i strzałką przenieś do pola ",
        .los_ui("Zmienne zależne"), "."),
      .los_step("Grupy",
        .los_shot("test-t-grupy.webp", 1206, 689,
          "Panel Test t dla dwóch grup: math w polu Zmienne zależne, grades na liście, obok strzałka do pola Zmienna grupująca.",
          .los_click(c(470, 287), c(63, 263, 560, 310)),
          .los_click(c(616, 546), c(583, 464, 650, 519))),
        "Tak samo przenieś ", .los_var("grades"), " do pola ",
        .los_ui("Zmienna grupująca"), "."),
      .los_step("Opcje",
        .los_shot("test-t-opcje.webp", 1206, 689,
          "Opcje testu: zaznaczone t Welcha i Statystyki opisowe.",
          .los_click(c(531, 312), c(90, 292, 497, 330)),
          .los_click(c(995, 263), c(690, 244, 960, 282))),
        "W części ", .los_ui("Testy"), " zostaw zaznaczony tylko ", .los_ui("t Welcha"),
        ". Zaznacz też ", .los_ui("Statystyki opisowe"), "."),
      .los_step("Odczyt",
        .los_shot("test-t-wyniki.webp", 1190, 680,
          "Wyniki testu t Welcha i statystyki opisowe zmiennej math w grupach KK-06 i KK-08."),
        "Pierwsza tabela podaje wynik testu: t(79.4) = 3.40, p = 0.001. Przy α = 0.05
         odrzucamy H₀. Średnie z drugiej tabeli pokazują kierunek różnicy: 661.1 pkt
         w KK-06 i 652.0 pkt w KK-08.")
    )
  ),

  "test-t-jedna-proba" = list(
    title   = "Test t jednej próby",
    version = "1.6.0",
    intro   = tagList("Czy średni wynik z matematyki w okręgach różni się od 650 pkt?
      Otwórz z Biblioteki zbiór ", .los_ui("Kalifornijskie szkoły (CASchools)"),
      ". Wynik to zmienna ", .los_var("math"), "."),
    steps = list(
      .los_step("Testy t",
        .los_shot("test-t-menu.webp", 1221, 696,
          "Karta Analizy z przyciskiem menu Testy t.",
          .los_click(c(866, 125), c(683, 121, 869, 185))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Testy t"), "."),
      .los_step("Jedna próba",
        .los_shot("jedna-analiza.webp", 1183, 676,
          "Menu Testy t z pozycją Jedna próba.",
          .los_click(c(1005, 226), c(676, 194, 1044, 283))),
        "Wybierz ", .los_ui("Jedna próba"), "."),
      .los_step("Zmienna",
        .los_shot("jedna-zmienna.webp", 1206, 689,
          "Panel Test t dla jednej próby ze zmienną math na liście i strzałką do pola Zmienne.",
          .los_click(c(470, 489), c(63, 465, 560, 512)),
          .los_click(c(616, 278), c(583, 196, 650, 250))),
        "Zaznacz na liście ", .los_var("math"), " i strzałką przenieś do pola ",
        .los_ui("Zmienne"), "."),
      .los_step("Hipoteza",
        .los_shot("jedna-opcje.webp", 1206, 689,
          "Opcje testu: wartość testowa 650, hipoteza alternatywna dwustronna, zaznaczone Statystyki opisowe.",
          .los_click(c(515, 284), c(380, 260, 479, 308)),
          .los_click(c(995, 114), c(690, 96, 960, 132))),
        "W polu ", .los_ui("Wartość testowa"), " wpisz 650, czyli średnią z H₀.
         Zaznacz też ", .los_ui("Statystyki opisowe"), ". Test jednostronny ustawia się na liście ",
        .los_ui("Hipoteza alternatywna"), "."),
      .los_step("Odczyt",
        .los_shot("jedna-wyniki.webp", 1335, 763,
          "Wyniki testu t dla jednej próby i statystyki opisowe zmiennej math."),
        "Wynik testu: t(419) = 3.65, p < 0.001. Przy α = 0.05 odrzucamy H₀. Średnia w próbie
         to 653.3 pkt, czyli o 3.3 pkt więcej niż 650.")
    )
  ),

  "nowa-zmienna" = list(
    title   = "Nowa zmienna z warunku",
    version = "1.6.0",
    intro   = tagList("Test dwumianowy wymaga zmiennej o dwóch kategoriach. Podzielimy okręgi
      według zmiennej ", .los_var("calworks"), " (odsetek uczniów z rodzin na zasiłku): powyżej 15%
      i pozostałe. Otwórz z Biblioteki zbiór ", .los_ui("Kalifornijskie szkoły (CASchools)"), "."),
    steps = list(
      .los_step("Oblicz",
        .los_shot("nowa-oblicz.webp", 1221, 696,
          "Karta Dane z zaznaczoną kolumną calworks i przyciskiem Oblicz.",
          .los_click(c(1081, 306), c(882, 310, 1081, 394)),
          .los_click(c(757, 125), c(612, 121, 757, 189))),
        "Na karcie ", .los_ui("Dane"), " kliknij komórkę w kolumnie ", .los_var("calworks"),
        ", a potem ", .los_ui("Oblicz"), ". Nowa kolumna stanie obok zaznaczonej."),
      .los_step("Warunek",
        .los_shot("nowa-warunek.webp", 1206, 689,
          "Edytor zmiennej wyliczonej: nazwa ponad_15, wzór calworks > 15 i strzałka zamykająca edytor.",
          .los_click(c(600, 110), c(89, 81, 1085, 140)),
          .los_click(c(600, 272), c(145, 223, 1085, 322)),
          .los_click(c(1130, 160), c(1091, 45, 1169, 125))),
        "Wpisz nazwę ", .los_var("ponad_15"), ", a w polu wzoru warunek ",
        .los_var("calworks > 15"), ". Zatwierdź go klawiszem Enter i zamknij edytor strzałką."),
      .los_step("Nowa kolumna",
        .los_shot("nowa-kolumna.webp", 1206, 689,
          "Arkusz z nową kolumną ponad_15 obok kolumny calworks."),
        "Kolumna ", .los_var("ponad_15"), " ma wartość ", .los_var("true"),
        " tam, gdzie warunek jest spełniony, a ", .los_var("false"), " w pozostałych okręgach.
         Można jej używać jak każdej zmiennej jakościowej.")
    )
  ),

  "test-dwumianowy" = list(
    title   = "Test dwumianowy",
    version = "1.6.0",
    intro   = tagList("Czy w ponad jednej czwartej okręgów odsetek uczniów z rodzin na zasiłku
      przekracza 15%? Skorzystamy ze zmiennej ", .los_var("ponad_15"), " z poprzedniego poradnika."),
    steps = list(
      .los_step("Częstości",
        .los_shot("menu-analizy.webp", 1221, 696,
          "Karta Analizy z przyciskiem menu Częstości.",
          .los_click(c(940, 125), c(720, 121, 942, 185))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Częstości"), "."),
      .los_step("Jedna zmienna",
        .los_shot("dwumianowy-analiza.webp", 1221, 696,
          "Menu Częstości z pozycją Jedna zmienna.",
          .los_click(c(1150, 228), c(731, 200, 1187, 293))),
        "Wybierz ", .los_ui("Jedna zmienna"), "."),
      .los_step("Zmienna",
        .los_shot("dwumianowy-zmienna.webp", 1206, 689,
          "Panel Test zgodności ze zmienną ponad_15 na liście i strzałką do pola Zmienna.",
          .los_click(c(470, 480), c(63, 457, 560, 503)),
          .los_click(c(584, 200), c(583, 196, 650, 250))),
        "Zaznacz na liście ", .los_var("ponad_15"), " i strzałką przenieś do pola ",
        .los_ui("Zmienna"), "."),
      .los_step("Hipoteza",
        .los_shot("dwumianowy-opcje.webp", 1206, 689,
          "Opcje testu: Jedna kategoria, kategoria true, wartość p₀ równa 0.25, hipoteza alternatywna Większa.",
          .los_click(c(357, 204), c(250, 227, 464, 283)),
          .los_click(c(500, 337), c(212, 311, 655, 362)),
          .los_click(c(350, 399), c(212, 375, 311, 422)),
          .los_click(c(556, 461), c(350, 435, 609, 486))),
        "Przełącz na ", .los_ui("Jedna kategoria"), ", wybierz kategorię ", .los_var("true"),
        ", w polu ", .los_ui("Wartość p₀"), " wpisz 0.25, a hipotezę alternatywną ustaw na ",
        .los_ui("Większa (>)"), "."),
      .los_step("Odczyt",
        .los_shot("dwumianowy-wyniki.webp", 1274, 728,
          "Wyniki: rozkład zmiennej ponad_15, proporcja w próbie i test dwumianowy."),
        "Warunek spełnia 145 z 420 okręgów, czyli 34.5%. Dokładny test dwumianowy daje p < 0.001,
         więc przy α = 0.05 odrzucamy H₀: p ≤ 0.25.")
    )
  ),

  "test-korelacji" = list(
    title   = "Test korelacji Pearsona",
    version = "1.6.0",
    intro   = tagList("Czy odsetek uczniów z dotacją do obiadów (", .los_var("lunch"),
      ") wiąże się z wynikiem z matematyki (", .los_var("math"), ")? Otwórz z Biblioteki zbiór ",
      .los_ui("Kalifornijskie szkoły (CASchools)"), "."),
    steps = list(
      .los_step("Regresja",
        .los_shot("menu-analizy.webp", 1221, 696,
          "Karta Analizy z przyciskiem menu Regresja.",
          .los_click(c(715, 125), c(508, 121, 717, 185))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Regresja"), "."),
      .los_step("Korelacja",
        .los_shot("korelacja-analiza.webp", 1221, 696,
          "Menu Regresja z pozycją Korelacja.",
          .los_click(c(868, 228), c(522, 201, 906, 292))),
        "Wybierz ", .los_ui("Korelacja"), "."),
      .los_step("Pierwsza zmienna",
        .los_shot("korelacja-pierwsza.webp", 1206, 689,
          "Panel Korelacja ze zmienną lunch na liście i strzałką do pola Zmienne.",
          .los_click(c(470, 528), c(63, 505, 560, 551)),
          .los_click(c(616, 278), c(583, 196, 650, 250))),
        "Zaznacz na liście ", .los_var("lunch"), " i strzałką przenieś do pola ",
        .los_ui("Zmienne"), "."),
      .los_step("Druga zmienna",
        .los_shot("korelacja-druga.webp", 1206, 689,
          "Panel Korelacja: lunch w polu Zmienne, math na liście.",
          .los_click(c(470, 489), c(63, 465, 560, 512)),
          .los_click(c(616, 278), c(583, 196, 650, 250))),
        "Tak samo przenieś ", .los_var("math"), ". Dwie zmienne dają jedną korelację,
         a większa liczba zmiennych całą macierz."),
      .los_step("Opcje",
        .los_shot("korelacja-opcje.webp", 1206, 689,
          "Opcje korelacji: odznaczony Wykres rozrzutu, rozwinięta część Zaawansowane, zaznaczony Przedział ufności.",
          .los_click(c(935, 114), c(656, 95, 897, 132)),
          .los_click(c(400, 333), c(63, 298, 1169, 367)),
          .los_click(c(385, 586), c(92, 568, 343, 604))),
        "Odznacz ", .los_ui("Wykres rozrzutu"), ", bo wykres do edycji powstaje na karcie ",
        .los_ui("Wykresy"), ". Rozwiń część ", .los_ui("Zaawansowane"), " i zaznacz ",
        .los_ui("Przedział ufności"), "."),
      .los_step("Odczyt",
        .los_shot("korelacja-wyniki.webp", 1040, 594,
          "Tabela korelacji zmiennych lunch i math z przedziałem ufności i p-wartością."),
        "Współczynnik r = −0.82, 95% przedział ufności od −0.85 do −0.79, p < 0.001. Przy α = 0.05
         odrzucamy H₀: ρ = 0. Im więcej uczniów z dotacją, tym zwykle niższy wynik okręgu.")
    )
  ),

  "test-chi-kwadrat" = list(
    title   = "Test χ² niezależności",
    version = "1.6.0",
    intro   = tagList("Czy typ okręgu (", .los_var("grades"), ") wiąże się z tym, że odsetek uczniów
      z rodzin na zasiłku przekracza 15%? W zbiorze ", .los_ui("Kalifornijskie szkoły (CASchools)"),
      " utwórz najpierw zmienną ", .los_var("ponad_15"), " z warunku ", .los_var("calworks > 15"),
      ". Robi się to na karcie ", .los_ui("Dane"), ", przyciskiem ", .los_ui("Oblicz"), "."),
    steps = list(
      .los_step("Częstości",
        .los_shot("menu-analizy.webp", 1221, 696,
          "Karta Analizy z przyciskiem menu Częstości.",
          .los_click(c(940, 125), c(720, 121, 942, 185))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Częstości"), "."),
      .los_step("Tabela kontyngencji",
        .los_shot("chi2-analiza.webp", 1221, 696,
          "Menu Częstości z pozycją Tabela kontyngencji.",
          .los_click(c(1150, 340), c(731, 294, 1187, 387))),
        "Wybierz ", .los_ui("Tabela kontyngencji"), "."),
      .los_step("Dwie zmienne",
        .los_shot("chi2-zmienne.webp", 1206, 689,
          "Panel Tabela kontyngencji: zmienne grades i ponad_15 na liście, strzałki do pól Wiersze i Kolumny.",
          .los_click(c(470, 288), c(63, 265, 560, 311)),
          .los_click(c(584, 200), c(583, 196, 650, 250)),
          .los_click(c(470, 480), c(63, 457, 560, 503)),
          .los_click(c(584, 309), c(583, 305, 650, 359))),
        "Przenieś ", .los_var("grades"), " do pola ", .los_ui("Wiersze"), ", a ",
        .los_var("ponad_15"), " do pola ", .los_ui("Kolumny"),
        ". Test χ² i procenty w wierszach są włączone od razu."),
      .los_step("Liczebności oczekiwane",
        .los_shot("chi2-opcje.webp", 1206, 689,
          "Rozwinięta część Zaawansowane z zaznaczonymi Liczebnościami oczekiwanymi.",
          .los_click(c(400, 47), c(63, 13, 1166, 82)),
          .los_click(c(465, 543), c(92, 526, 424, 561))),
        "Niżej rozwiń część ", .los_ui("Zaawansowane"), " i zaznacz ",
        .los_ui("Liczebności oczekiwane"), ". Posłużą do sprawdzenia założenia testu."),
      .los_step("Odczyt",
        .los_shot("chi2-wyniki.webp", 1274, 728,
          "Tabela kontyngencji grades i ponad_15 z licznościami oczekiwanymi oraz wynik testu χ²."),
        "Najmniejsza liczność oczekiwana to 21.1, więc test można stosować. Wynik: χ²(1) = 5.51,
         p = 0.019. Przy α = 0.05 odrzucamy H₀. Warunek spełnia 21.3% okręgów KK-06 i 36.8% okręgów KK-08.")
    )
  ),

  "test-t-pary" = list(
    title   = "Test t dla prób zależnych",
    version = "1.6.0",
    intro   = tagList("Ankietowani ocenili w skali 0–10 swój lęk (", .los_var("anxiety"),
      ") i swoją bezsenność (", .los_var("insomnia"), "). Czy średnie tych ocen się różnią?
      Każda osoba ma dwa pomiary, więc to próby zależne. Otwórz z Biblioteki zbiór ",
      .los_ui("Muzyka a zdrowie psychiczne (ankieta)"), "."),
    steps = list(
      .los_step("Testy t",
        .los_shot("pary-menu.webp", 1221, 696,
          "Karta Analizy z przyciskiem menu Testy t.",
          .los_click(c(866, 125), c(683, 121, 869, 185))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Testy t"), "."),
      .los_step("Próby sparowane",
        .los_shot("pary-analiza.webp", 1221, 696,
          "Menu Testy t z pozycją Próby sparowane.",
          .los_click(c(1035, 414), c(697, 388, 1075, 480))),
        "Wybierz ", .los_ui("Próby sparowane"), "."),
      .los_step("Pierwszy pomiar",
        .los_shot("pary-pierwsza.webp", 1206, 689,
          "Panel Test t dla prób sparowanych ze zmienną anxiety na liście i strzałką do pola Pary zmiennych.",
          .los_click(c(470, 346), c(63, 323, 560, 369)),
          .los_click(c(616, 278), c(583, 196, 650, 250))),
        "Zaznacz na liście ", .los_var("anxiety"), " i strzałką przenieś do pola ",
        .los_ui("Pary zmiennych"), "."),
      .los_step("Drugi pomiar",
        .los_shot("pary-druga.webp", 1206, 689,
          "Panel Test t dla prób sparowanych: anxiety w parze, insomnia na liście.",
          .los_click(c(470, 442), c(63, 419, 560, 465)),
          .los_click(c(616, 278), c(583, 196, 650, 250))),
        "Tak samo przenieś ", .los_var("insomnia"), ". Trafi do tej samej pary. Program policzy
         różnicę: pierwsza zmienna minus druga."),
      .los_step("Opcje",
        .los_shot("pary-opcje.webp", 1206, 689,
          "Opcje testu: zaznaczone t Studenta i Statystyki opisowe.",
          .los_click(c(995, 114), c(690, 96, 960, 132))),
        "Zaznacz ", .los_ui("Statystyki opisowe"), "."),
      .los_step("Odczyt",
        .los_shot("pary-wyniki.webp", 1440, 823,
          "Wyniki testu t dla prób sparowanych i statystyki opisowe zmiennych anxiety, insomnia i ich różnicy."),
        "Wynik testu: t(735) = 16.24, p < 0.001. Przy α = 0.05 odrzucamy H₀. Średnia różnic to 2.1 pkt:
         ankietowani przeciętnie oceniali lęk (5.8) wyżej niż bezsenność (3.7).")
    )
  ),

  "anova" = list(
    title   = "ANOVA i test Games-Howella",
    version = "1.6.0",
    intro   = tagList("Czy średnia wysokość dzioba (", .los_var("bill_depth_mm"),
      ") różni się między trzema gatunkami pingwinów (", .los_var("species"),
      ")? Otwórz z Biblioteki zbiór ", .los_ui("Pingwiny (Palmer)"), "."),
    steps = list(
      .los_step("Menu ANOVA",
        .los_shot("anova-menu.webp", 1221, 696,
          "Karta Analizy z przyciskiem menu ANOVA.",
          .los_click(c(876, 125), c(686, 121, 878, 185))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("ANOVA"), "."),
      .los_step("Analiza",
        .los_shot("anova-analiza.webp", 1221, 696,
          "Menu ANOVA z pierwszą pozycją ANOVA.",
          .los_click(c(1150, 224), c(698, 201, 1192, 292))),
        "Wybierz ", .los_ui("ANOVA"), "."),
      .los_step("Zmienne",
        .los_shot("anova-zmienne.webp", 1206, 689,
          "Panel ANOVA: bill_depth_mm i species na liście, strzałki do pól Zmienna zależna i Czynniki.",
          .los_click(c(470, 336), c(63, 313, 560, 359)),
          .los_click(c(584, 200), c(583, 196, 650, 250)),
          .los_click(c(470, 192), c(63, 169, 510, 215)),
          .los_click(c(584, 309), c(583, 305, 650, 359))),
        "Przenieś ", .los_var("bill_depth_mm"), " do pola ", .los_ui("Zmienna zależna"), ", a ",
        .los_var("species"), " do pola ", .los_ui("Czynniki"), "."),
      .los_step("Opcje",
        .los_shot("anova-opcje.webp", 1206, 689,
          "Opcje: zaznaczone Nierówne wariancje (Welch), porównania Gamesa-Howella i Tabela porównań parami.",
          .los_click(c(505, 114), c(92, 96, 468, 132)),
          .los_click(c(1030, 238), c(656, 220, 992, 255))),
        "Zaznacz ", .los_ui("Nierówne wariancje (Welch)"), ". Porównania przełączą się wtedy na test ",
        .los_ui("Gamesa-Howella"), ". Zaznacz też ", .los_ui("Tabela porównań parami"), "."),
      .los_step("Odczyt ANOVA",
        .los_shot("anova-wyniki.webp", 1040, 594,
          "Tabela analizy wariancji i tabela testu Welcha dla zmiennej species."),
        "Pierwsza tabela to klasyczna ANOVA, druga wersja Welcha, bez założenia równych wariancji:
         F(2, 177.1) = 400.6, p < 0.001. Przy α = 0.05 odrzucamy H₀, więc można porównać pary."),
      .los_step("Odczyt par",
        .los_shot("anova-pary.webp", 1454, 831,
          "Średnie trzech gatunków i tabela porównań parami testem Gamesa-Howella."),
        "Gentoo różni się od obu pozostałych gatunków (p < 0.001): ma dziób niższy średnio o 3.4 mm.
         Między Adelie i Chinstrap nie wykazano różnicy (p = 0.90). To samo mówią litery: wspólna litera
         oznacza brak istotnej różnicy.")
    )
  ),

  "normalnosc" = list(
    title   = "Wykres Q-Q i test Shapiro-Wilka w grupach",
    version = "1.6.0",
    intro   = tagList("Czy długość dzioba (", .los_var("bill_length_mm"),
      ") ma w każdym gatunku pingwinów (", .los_var("species"),
      ") rozkład zbliżony do normalnego? Otwórz z Biblioteki zbiór ", .los_ui("Pingwiny (Palmer)"), "."),
    steps = list(
      .los_step("Menu wykresu",
        .los_shot("qq-menu.webp", 1456, 831,
          "Karta Wykresy z rozwiniętym menu Rozkład ilościowy i pozycją Wykres Q-Q.",
          .los_click(c(1007, 47), c(843, 0, 1007, 95)),
          .los_click(c(326, 114), c(16, 112, 326, 173)),
          .los_click(c(300, 409), c(20, 379, 545, 440))),
        "Na karcie ", .los_ui("Wykresy"), " otwórz menu ", .los_ui("Rozkład ilościowy"), " i wybierz ",
        .los_ui("Wykres Q-Q"), "."),
      .los_step("Zmienna i grupy",
        .los_shot("qq-zmienne.webp", 1204, 688,
          "Panel Wykres Q-Q: bill_length_mm i species na liście, strzałki do pól Zmienna i Zmienna grupująca.",
          .los_click(c(470, 276), c(53, 252, 551, 300)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(470, 181), c(53, 157, 500, 205)),
          .los_click(c(584, 309), c(572, 293, 639, 348))),
        "Przenieś ", .los_var("bill_length_mm"), " do pola ", .los_ui("Zmienna"), ", a ",
        .los_var("species"), " do pola ", .los_ui("Zmienna grupująca"), "."),
      .los_step("Opcje wykresu",
        .los_shot("qq-opcje.webp", 1204, 688,
          "Rozwinięte Opcje ogólne: linia odniesienia włączona, Standaryzuj dane wyłączone, Rozdzielone wykresy włączone.",
          .los_click(c(600, 52), c(52, 18, 1158, 87)),
          .los_click(c(388, 222), c(82, 203, 345, 241)),
          .los_click(c(1075, 363), c(645, 343, 1026, 383))),
        "Rozwiń ", .los_ui("Opcje ogólne"), ". Odznacz ", .los_ui("Standaryzuj dane"),
        ", żeby oś pokazywała milimetry, i zaznacz ", .los_ui("Rozdzielone wykresy (facet)"),
        ", żeby każdy gatunek miał własny panel."),
      .los_step("Odczyt wykresu",
        .los_shot("qq-wynik.webp", 1284, 734,
          "Trzy wykresy kwantylowe długości dzioba: Adelie, Chinstrap i Gentoo, każdy z prostą odniesienia."),
        "W każdym gatunku punkty leżą blisko prostej. U Gentoo wyraźnie odstaje jeden punkt w prawym górnym
         rogu: pingwin z dziobem długości 59.6 mm."),
      .los_step("Menu testu",
        .los_shot("eksploracja-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Eksploracja i pozycją Zmienne ilościowe.",
          .los_click(c(845, 47), c(695, 0, 845, 95)),
          .los_click(c(250, 114), c(16, 112, 250, 173)),
          .los_click(c(480, 222), c(30, 200, 540, 268))),
        "Do testu przejdź na kartę ", .los_ui("Analizy"), ", otwórz menu ", .los_ui("Eksploracja"),
        " i wybierz ", .los_ui("Zmienne ilościowe"), "."),
      .los_step("Zmienna i podział",
        .los_shot("shapiro-zmienne.webp", 1204, 688,
          "Panel Zmienne ilościowe: bill_length_mm i species na liście, strzałki do pól Zmienne i Podziel według.",
          .los_click(c(470, 276), c(53, 252, 551, 300)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(470, 181), c(53, 157, 500, 205)),
          .los_click(c(584, 468), c(572, 452, 639, 507))),
        "Przenieś ", .los_var("bill_length_mm"), " do pola ", .los_ui("Zmienne"), ", a ",
        .los_var("species"), " do pola ", .los_ui("Podziel według"),
        ". Bez podziału test sprawdziłby wszystkie gatunki naraz."),
      .los_step("Test",
        .los_shot("shapiro-opcje.webp", 1204, 688,
          "Rozwinięta sekcja Założenia z zaznaczonym testem Shapiro-Wilk.",
          .los_click(c(600, 276), c(52, 242, 1158, 310)),
          .los_click(c(330, 398), c(82, 378, 281, 418))),
        "Rozwiń ", .los_ui("Założenia"), " i zaznacz ", .los_ui("Shapiro-Wilk"), "."),
      .los_step("Odczyt",
        .los_shot("shapiro-wynik.webp", 1229, 702,
          "Statystyki opisowe długości dzioba w trzech gatunkach i tabela testu Shapiro-Wilka."),
        "Adelie: p = 0.717, Chinstrap: p = 0.194, Gentoo: p = 0.013. Przy α = 0.05 test odrzuca normalność
         tylko u Gentoo, a wykres pokazuje dlaczego: bez ptaka z dziobem 59.6 mm wartość p wynosi 0.407.
         Test wskazuje grupę, wykres przyczynę.")
    )
  ),

  "levene" = list(
    title   = "Test Levene’a",
    version = "1.6.0",
    intro   = tagList("Czy długość dzioba (", .los_var("bill_length_mm"),
      ") jest podobnie zróżnicowana w trzech gatunkach pingwinów (", .los_var("species"),
      ")? Otwórz z Biblioteki zbiór ", .los_ui("Pingwiny (Palmer)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("levene-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu ANOVA i pozycją ANOVA.",
          .los_click(c(1144, 114), c(958, 112, 1144, 173)),
          .los_click(c(1330, 206), c(970, 200, 1440, 268))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("ANOVA"), " i wybierz ",
        .los_ui("ANOVA"), ". Test Levene’a jest jedną z opcji tej analizy."),
      .los_step("Zmienne",
        .los_shot("levene-zmienne.webp", 1204, 688,
          "Panel ANOVA: bill_length_mm i species na liście, strzałki do pól Zmienna zależna i Czynniki.",
          .los_click(c(470, 276), c(53, 252, 551, 300)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(470, 181), c(53, 157, 500, 205)),
          .los_click(c(584, 309), c(572, 293, 639, 348))),
        "Przenieś ", .los_var("bill_length_mm"), " do pola ", .los_ui("Zmienna zależna"), ", a ",
        .los_var("species"), " do pola ", .los_ui("Czynniki"), "."),
      .los_step("Opcje",
        .los_shot("levene-opcje.webp", 1204, 688,
          "Opcje ANOVA: Wykres średnich z literami wyłączony, w sekcji Założenia zaznaczona Jednorodność wariancji.",
          .los_click(c(50, 183), c(82, 164, 448, 202)),
          .los_click(c(600, 421), c(52, 387, 1158, 455)),
          .los_click(c(425, 494), c(52, 475, 380, 513))),
        "Odznacz ", .los_ui("Wykres średnich z literami"), ", tu niepotrzebny. Rozwiń ",
        .los_ui("Założenia"), " i zaznacz ", .los_ui("Jednorodność wariancji"), "."),
      .los_step("Odczyt",
        .los_shot("levene-wynik.webp", 813, 465,
          "Tabela Jednorodność wariancji z wynikami testów Levene’a i Bartletta."),
        "F(2, 339) = 2.24, p = 0.108. Przy α = 0.05 nie ma podstaw do odrzucenia równości wariancji, ale
         wynik jej nie dowodzi. LOS-stat liczy odchylenia od mediany (wersja Browna-Forsythe’a), odporniejsze
         na skośność. Przy dwóch grupach tę samą opcję znajdziesz w ", .los_ui("Testy t"), " → ",
        .los_ui("Dwie grupy"), ".")
    )
  ),

  "fisher" = list(
    title   = "Liczebności oczekiwane i test Fishera",
    version = "1.6.0",
    intro   = tagList("Czy drażliwość macicy (", .los_var("ui"), ") wiąże się z nadciśnieniem matki (",
      .los_var("ht"), ")? Otwórz z Biblioteki zbiór ", .los_ui("Masa urodzeniowa (birthwt)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("kontyngencja-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Częstości i pozycją Tabela kontyngencji.",
          .los_click(c(1043, 114), c(828, 112, 1043, 173)),
          .los_click(c(1160, 312), c(840, 290, 1280, 358))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Częstości"), " i wybierz ",
        .los_ui("Tabela kontyngencji"), "."),
      .los_step("Zmienne",
        .los_shot("fisher-zmienne.webp", 1204, 688,
          "Panel Tabela kontyngencji: ui i ht na liście, strzałki do pól Wiersze i Kolumny.",
          .los_click(c(470, 516), c(53, 492, 551, 540)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(330, 468), c(53, 444, 551, 492)),
          .los_click(c(584, 309), c(572, 293, 639, 348))),
        "Przenieś ", .los_var("ui"), " do pola ", .los_ui("Wiersze"), ", a ", .los_var("ht"),
        " do pola ", .los_ui("Kolumny"), "."),
      .los_step("Ostrzeżenie",
        .los_shot("fisher-ostrzezenie.webp", 1246, 713,
          "Wyniki z ostrzeżeniem, że najmniejsza liczebność oczekiwana wynosi 1.78, i tabela kontyngencji."),
        "Program sam ostrzega: najmniejsza liczebność oczekiwana to 1.78, poniżej 5, więc przybliżenie
         rozkładem χ² jest zawodne."),
      .los_step("Test Fishera",
        .los_shot("fisher-opcje.webp", 1204, 688,
          "Opcje tabeli kontyngencji z zaznaczonym dokładnym testem Fishera.",
          .los_click(c(435, 157), c(82, 138, 387, 178)),
          .los_click(c(600, 475), c(52, 440, 1158, 509))),
        "Zaznacz ", .los_ui("Dokładny test Fishera"), " i rozwiń ", .los_ui("Zaawansowane"), "."),
      .los_step("Liczebności oczekiwane",
        .los_shot("fisher-oczekiwane.webp", 1204, 688,
          "Sekcja Zaawansowane z zaznaczoną opcją Liczebności oczekiwane.",
          .los_click(c(465, 551), c(82, 532, 415, 572))),
        "W części ", .los_ui("Liczności"), " zaznacz ", .los_ui("Liczebności oczekiwane"), "."),
      .los_step("Odczyt",
        .los_shot("fisher-wynik.webp", 1256, 718,
          "Tabela kontyngencji z liczebnościami oczekiwanymi oraz wyniki testu χ² i dokładnego testu Fishera."),
        "W komórce yes/yes jest 0 kobiet, a oczekiwalibyśmy 1.8. Odczytujemy test Fishera: p = 0.219 (χ² dałby
         0.135). Przy α = 0.05 nie odrzucamy H₀. O wyborze testu decyduje liczebność oczekiwana, nie samo
         zero w tabeli. Ostrzeżenie zostaje na ekranie także po włączeniu testu Fishera.")
    )
  ),

  "mann-whitney" = list(
    title   = "Test Manna-Whitneya",
    version = "1.6.0",
    intro   = tagList("Czy osoby słuchające muzyki w obcych językach (", .los_var("foreign_languages"),
      ") słuchają jej dłużej (", .los_var("hours_per_day"),
      ")? Czas słuchania jest silnie prawoskośny. Otwórz z Biblioteki zbiór ",
      .los_ui("Muzyka a zdrowie psychiczne (ankieta)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("dwie-grupy-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Testy t i pozycją Dwie grupy.",
          .los_click(c(957, 114), c(779, 112, 957, 173)),
          .los_click(c(1020, 314), c(790, 290, 1155, 358))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Testy t"), " i wybierz ",
        .los_ui("Dwie grupy"), ". Test Manna-Whitneya jest jedną z opcji tej analizy."),
      .los_step("Zmienne",
        .los_shot("mann-whitney-zmienne.webp", 1204, 688,
          "Panel Test t dla dwóch grup: hours_per_day i foreign_languages na liście, strzałki do obu pól.",
          .los_click(c(470, 197), c(53, 173, 500, 221)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(470, 484), c(53, 460, 551, 508)),
          .los_click(c(584, 468), c(572, 452, 639, 507))),
        "Przenieś ", .los_var("hours_per_day"), " do pola ", .los_ui("Zmienne zależne"), ", a ",
        .los_var("foreign_languages"), " do pola ", .los_ui("Zmienna grupująca"), "."),
      .los_step("Opcje",
        .los_shot("mann-whitney-opcje.webp", 1204, 688,
          "Opcje testu: t Studenta i wykres wyłączone, zaznaczone Manna-Whitneya U i Statystyki opisowe.",
          .los_click(c(295, 87), c(82, 68, 250, 106)),
          .los_click(c(403, 183), c(82, 163, 355, 203)),
          .los_click(c(995, 87), c(680, 68, 948, 106)),
          .los_click(c(1135, 203), c(680, 184, 1088, 222))),
        "Odznacz ", .los_ui("t Studenta"), ", zaznacz ", .los_ui("Manna-Whitneya U"), " i ",
        .los_ui("Statystyki opisowe"), ", a odznacz ", .los_ui("Wykres pudełkowy z punktami"),
        ". Wykres pudełkowy, który można edytować, zrobisz na karcie ", .los_ui("Wykresy"), "."),
      .los_step("Odczyt",
        .los_shot("mann-whitney-wynik.webp", 1396, 798,
          "Wynik testu Manna-Whitneya i statystyki opisowe czasu słuchania w dwóch grupach."),
        "U = 55888, p < 0.001: przy α = 0.05 odrzucamy H₀. Mediany to 2 godziny (No) i 3 godziny (Yes). Wielkość
         efektu −0.16 jest mała; minus oznacza, że w grupie No wartości są zwykle mniejsze. Liczba −0.5 w kolumnie ",
        .los_ui("Różnica średnich"), " to przy tym teście typowe przesunięcie między grupami, a nie różnica średnich.")
    )
  ),

  "kruskal-wallis" = list(
    title   = "Test Kruskala-Wallisa",
    version = "1.6.0",
    intro   = tagList("Czy czas słuchania muzyki (", .los_var("hours_per_day"),
      ") różni się między osobami, które inaczej oceniają jej wpływ na siebie (", .los_var("music_effects"),
      ", trzy grupy)? Otwórz z Biblioteki zbiór ", .los_ui("Muzyka a zdrowie psychiczne (ankieta)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("kruskal-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu ANOVA i pozycją ANOVA.",
          .los_click(c(1144, 114), c(958, 112, 1144, 173)),
          .los_click(c(1330, 206), c(970, 200, 1440, 268))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("ANOVA"), " i wybierz ",
        .los_ui("ANOVA"), "."),
      .los_step("Zmienna zależna",
        .los_shot("kruskal-zmienna.webp", 1204, 688,
          "Panel ANOVA: hours_per_day na liście i strzałka do pola Zmienna zależna.",
          .los_click(c(470, 276), c(53, 252, 551, 300)),
          .los_click(c(584, 200), c(572, 184, 639, 239))),
        "Przenieś ", .los_var("hours_per_day"), " do pola ", .los_ui("Zmienna zależna"), "."),
      .los_step("Czynnik",
        .los_shot("kruskal-czynnik.webp", 1204, 688,
          "Lista zmiennych przewinięta do music_effects i strzałka do pola Czynniki.",
          .los_click(c(470, 526), c(53, 502, 551, 550)),
          .los_click(c(584, 309), c(572, 293, 639, 348))),
        "Przewiń listę na koniec i przenieś ", .los_var("music_effects"), " do pola ",
        .los_ui("Czynniki"), "."),
      .los_step("Opcje",
        .los_shot("kruskal-opcje.webp", 1204, 688,
          "Opcje ANOVA: zaznaczone Nieparametrycznie (rangi) i Tabela porównań parami.",
          .los_click(c(485, 135), c(82, 115, 437, 155)),
          .los_click(c(1030, 210), c(645, 190, 982, 230))),
        "Zaznacz ", .los_ui("Nieparametrycznie (rangi)"), " i ", .los_ui("Tabela porównań parami"),
        ". Zamiast ANOVA program policzy test Kruskala-Wallisa, a pary porówna testem Dunna."),
      .los_step("Odczyt testu",
        .los_shot("kruskal-wynik.webp", 1022, 583,
          "Tabela testu Kruskala-Wallisa oraz mediany i średnie rangi trzech grup."),
        "χ²(2) = 7.22, p = 0.027: przy α = 0.05 odrzucamy H₀. Efekt jest jednak bardzo mały (ε² = 0.01),
         a wszystkie grupy mają tę samą literę."),
      .los_step("Odczyt par",
        .los_shot("kruskal-pary.webp", 1144, 653,
          "Mediany trzech grup i tabela porównań parami testem Dunna."),
        "Żadna para nie różni się istotnie (najmniejsze p = 0.125). Test ogólny sygnalizuje różnicę, ale po
         poprawce na liczbę porównań nie da się wskazać, między którymi grupami.")
    )
  ),

  "regresja-prosta" = list(
    title   = "Regresja prosta i wartości przewidywane",
    version = "1.6.0",
    intro   = tagList("O ile więcej białka (", .los_var("protein"), ") mają bardziej kaloryczne (",
      .los_var("calories"), ") pozycje z menu? Otwórz z Biblioteki zbiór ",
      .los_ui("Fast food — wartości odżywcze"),
      ". Zacznij od wykresu rozrzutu: jego wykonanie pokazuje wykład „Związki dwóch zmiennych”."),
    steps = list(
      .los_step("Menu",
        .los_shot("regresja-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Regresja i pozycją Regresja liniowa.",
          .los_click(c(875, 114), c(673, 112, 875, 173)),
          .los_click(c(970, 402), c(690, 382, 1050, 448))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Regresja"), " i wybierz ",
        .los_ui("Regresja liniowa"), "."),
      .los_step("Zmienne",
        .los_shot("regresja-zmienne.webp", 1204, 688,
          "Panel Regresja liniowa: protein i calories na liście, strzałki do pól Zmienna zależna i Predyktory ilościowe.",
          .los_click(c(470, 602), c(53, 578, 551, 626)),
          .los_click(c(584, 94), c(572, 78, 639, 133)),
          .los_click(c(470, 123), c(53, 99, 551, 147)),
          .los_click(c(584, 203), c(572, 187, 639, 242))),
        "Przenieś ", .los_var("protein"), " do pola ", .los_ui("Zmienna zależna"), ", a ",
        .los_var("calories"), " do pola ", .los_ui("Predyktory ilościowe"), "."),
      .los_step("Wykres",
        .los_shot("regresja-opcje.webp", 1204, 688,
          "Opcje regresji z wyłączonym wykresem rozrzutu z prostą.",
          .los_click(c(555, 506), c(600, 487, 1158, 525))),
        "Odznacz ", .los_ui("Wykres rozrzutu z prostą"), ". Wykres z karty ", .los_ui("Wykresy"),
        " możesz edytować, tego nie."),
      .los_step("Odczyt równania",
        .los_shot("regresja-wynik.webp", 1221, 698,
          "Tabele Dopasowanie modelu i Współczynniki regresji białka na kalorie."),
        "Kolumna ", .los_ui("b"), " daje równanie: białko = 0.17 + 0.0523 · kalorie. Każde 100 kcal więcej to
         średnio o 5.2 g białka więcej. 95% CI nachylenia to [0.049; 0.055], R² = 0.692, a typowy błąd
         przewidywania (RMSE) 9.8 g. Dla 600 kcal model przewiduje 31.6 g."),
      .los_step("Zapis do arkusza",
        .los_shot("regresja-zapis.webp", 1204, 688,
          "Sekcja Zaawansowane z zaznaczonymi opcjami Wartości przewidywane do arkusza i Reszty do arkusza.",
          .los_click(c(500, 426), c(52, 391, 1158, 460)),
          .los_click(c(1158, 547), c(645, 528, 1112, 566)),
          .los_click(c(960, 597), c(645, 576, 910, 615))),
        "Rozwiń ", .los_ui("Zaawansowane"), " i zaznacz ", .los_ui("Wartości przewidywane do arkusza"), " oraz ",
        .los_ui("Reszty do arkusza"), "."),
      .los_step("Odczyt",
        .los_shot("regresja-arkusz.webp", 1192, 681,
          "Arkusz danych z nowymi kolumnami Przewidywane i Reszty na końcu."),
        "Na końcu arkusza są nowe kolumny: ", .los_var("Przewidywane"), " i ", .los_var("Reszty"),
        ". Pierwsza pozycja ma 380 kcal i 37 g białka. Model przewiduje 20.1 g, więc reszta to
         37 − 20.1 = 16.9 g.")
    )
  ),

  "wykres-reszt" = list(
    title   = "Wykres reszt",
    version = "1.6.0",
    intro   = tagList("Czy rozrzut reszt jest jednakowy w całym zakresie? Zbiór ",
      .los_ui("Fast food — wartości odżywcze"), ", model ", .los_var("protein"), " względem ",
      .los_var("calories"), " z poradnika „Regresja prosta i wartości przewidywane”. Kolumny ",
      .los_var("Przewidywane"), " i ", .los_var("Reszty"), " trzeba najpierw zapisać do arkusza."),
    steps = list(
      .los_step("Menu",
        .los_shot("reszty-menu.webp", 1456, 831,
          "Karta Wykresy z rozwiniętym menu Zależności i pozycją Wykres rozrzutu.",
          .los_click(c(487, 47), c(323, 0, 487, 95)),
          .los_click(c(972, 114), c(747, 112, 972, 173)),
          .los_click(c(1020, 222), c(752, 190, 1036, 250))),
        "Na karcie ", .los_ui("Wykresy"), " otwórz menu ", .los_ui("Zależności"), " i wybierz ",
        .los_ui("Wykres rozrzutu"), "."),
      .los_step("Osie",
        .los_shot("reszty-zmienne.webp", 1204, 688,
          "Panel Wykres rozrzutu: kolumny Przewidywane i Reszty na liście, strzałki do pól Oś X i Oś Y.",
          .los_click(c(470, 430), c(53, 406, 551, 454)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(330, 478), c(53, 454, 551, 502)),
          .los_click(c(584, 309), c(572, 293, 639, 348))),
        "Przewiń listę na koniec. Przenieś ", .los_var("Przewidywane"), " do pola ", .los_ui("Oś X"),
        ", a ", .los_var("Reszty"), " do pola ", .los_ui("Oś Y"), "."),
      .los_step("Odczyt",
        .los_shot("reszty-wynik.webp", 1290, 737,
          "Wykres reszt względem wartości przewidywanych: chmura punktów rozszerza się w prawo."),
        "Chmura rozszerza się w prawo: odchylenie standardowe reszt to ok. 7 g dla pozycji do 400 kcal i
         ok. 18 g powyżej 800 kcal. Wariancja nie jest stała. Prosta nadal opisuje trend, ale błędy
         standardowe i przedziały ufności z tabeli są niepewne. Najniższy punkt to pozycja z 1350 kcal i
         23 g białka, choć model przewiduje 70.8 g.")
    )
  ),

  "vif" = list(
    title   = "Regresja wieloraka i VIF",
    version = "1.6.0",
    intro   = tagList("Które składniki wiążą się z ilością sodu (", .los_var("sodium"),
      ")? Zbiór podaje tłuszcz dwa razy: w gramach (", .los_var("total_fat"), ") i jako kalorie z tłuszczu (",
      .los_var("cal_fat"), "). Otwórz z Biblioteki zbiór ", .los_ui("Fast food — wartości odżywcze"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("regresja-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Regresja i pozycją Regresja liniowa.",
          .los_click(c(875, 114), c(673, 112, 875, 173)),
          .los_click(c(970, 402), c(690, 382, 1050, 448))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Regresja"), " i wybierz ",
        .los_ui("Regresja liniowa"), "."),
      .los_step("Zmienne",
        .los_shot("vif-zmienne.webp", 1204, 688,
          "Panel Regresja liniowa: sodium i cztery składniki na liście, strzałki do pól Zmienna zależna i Predyktory ilościowe.",
          .los_click(c(470, 390), c(53, 366, 551, 414)),
          .los_click(c(584, 74), c(572, 58, 639, 113)),
          .los_click(c(470, 582), c(53, 558, 551, 606)),
          .los_click(c(330, 438), c(53, 414, 551, 462)),
          .los_click(c(470, 199), c(53, 175, 551, 223)),
          .los_click(c(330, 151), c(53, 127, 551, 175)),
          .los_click(c(584, 183), c(572, 167, 639, 222))),
        "Przenieś ", .los_var("sodium"), " do pola ", .los_ui("Zmienna zależna"), ". Potem ",
        .los_var("protein"), ", ", .los_var("total_carb"), ", ", .los_var("total_fat"), " i ",
        .los_var("cal_fat"), " przenieś kolejno do pola ", .los_ui("Predyktory ilościowe"),
        ", każdą tą samą strzałką."),
      .los_step("Opcje",
        .los_shot("vif-opcje.webp", 1204, 688,
          "Wykres rozrzutu wyłączony, w rozwiniętej sekcji Założenia zaznaczona Współliniowość (VIF).",
          .los_click(c(555, 112), c(600, 93, 1158, 131)),
          .los_click(c(600, 330), c(52, 296, 1158, 365)),
          .los_click(c(988, 499), c(645, 480, 940, 518))),
        "Odznacz ", .los_ui("Wykres rozrzutu z prostą"), ", bo dotyczy jednego predyktora. Rozwiń ",
        .los_ui("Założenia"), " i zaznacz ", .los_ui("Współliniowość (VIF)"), "."),
      .los_step("Pierwszy odczyt",
        .los_shot("vif-wynik.webp", 1259, 721,
          "Współczynniki modelu z czterema predyktorami i tabela Współliniowość z VIF około 106 dla total_fat i cal_fat."),
        "VIF obu zmiennych o tłuszczu to ok. 106. Żadna z nich nie jest istotna, a przy ", .los_var("total_fat"),
        " współczynnik jest nawet ujemny (−4.9). Model nie potrafi rozdzielić dwóch zapisów tej samej informacji."),
      .los_step("Usunięcie predyktora",
        .los_shot("vif-usun.webp", 1204, 688,
          "Zmienna cal_fat zaznaczona w polu Predyktory ilościowe i strzałka w lewo.",
          .los_click(c(1000, 337), c(662, 314, 1158, 360)),
          .los_click(c(584, 183), c(572, 167, 639, 222))),
        "Zaznacz ", .los_var("cal_fat"), " w polu predyktorów i strzałką, teraz skierowaną w lewo, odeślij
         na listę. Wyniki przeliczą się same."),
      .los_step("Odczyt",
        .los_shot("vif-po.webp", 1259, 721,
          "Współczynniki modelu bez cal_fat i tabela Współliniowość z VIF poniżej 3."),
        "VIF spada do 1.3–2.2. Każdy gram tłuszczu więcej, przy stałej ilości białka i węglowodanów, to średnio
         o 6.8 mg sodu więcej, 95% CI [4.3; 9.3], p < 0.001. R² prawie się nie zmieniło (0.727 i 0.726):
         usunięta zmienna nie wnosiła nowej informacji.")
    )
  ),

  "predyktor-jakosciowy" = list(
    title   = "Predyktor jakościowy w regresji",
    version = "1.6.0",
    intro   = tagList("Czy pingwiny o tej samej długości płetwy (", .los_var("flipper_length_mm"),
      ") różnią się długością dzioba (", .los_var("bill_length_mm"), ") zależnie od gatunku (",
      .los_var("species"), ")? Otwórz z Biblioteki zbiór ", .los_ui("Pingwiny (Palmer)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("gatunek-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Regresja i pozycją Regresja liniowa.",
          .los_click(c(875, 114), c(673, 112, 875, 173)),
          .los_click(c(970, 402), c(690, 382, 1050, 448))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Regresja"), " i wybierz ",
        .los_ui("Regresja liniowa"), "."),
      .los_step("Zmienne",
        .los_shot("gatunek-zmienne.webp", 1204, 688,
          "Panel Regresja liniowa: trzy zmienne na liście i strzałki do pól Zmienna zależna, Predyktory ilościowe i Predyktory jakościowe.",
          .los_click(c(470, 276), c(53, 252, 551, 300)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(470, 372), c(53, 348, 551, 396)),
          .los_click(c(584, 309), c(572, 293, 639, 348)),
          .los_click(c(470, 181), c(53, 157, 500, 205)),
          .los_click(c(584, 576), c(572, 560, 639, 615))),
        "Przenieś ", .los_var("bill_length_mm"), " do pola ", .los_ui("Zmienna zależna"), ", ",
        .los_var("flipper_length_mm"), " do pola ", .los_ui("Predyktory ilościowe"), ", a ",
        .los_var("species"), " do pola ", .los_ui("Predyktory jakościowe"),
        ". Zmienne wskaźnikowe program utworzy sam."),
      .los_step("Odczyt",
        .los_shot("gatunek-wynik.webp", 1261, 721,
          "Dopasowanie modelu i współczynniki: flipper_length_mm, species Chinstrap (vs Adelie), species Gentoo (vs Adelie)."),
        "Dopisek vs Adelie wskazuje poziom odniesienia. Przy tej samej płetwie dziób Chinstrap jest średnio o
         8.8 mm dłuższy niż u Adelie, a Gentoo o 2.9 mm. Różnicę Chinstrap i Gentoo dostaniesz przez
         odejmowanie: 8.8 − 2.9 = 5.9 mm. R² = 0.776.")
    )
  ),

  "regresja-logistyczna" = list(
    title   = "Regresja logistyczna i iloraz szans",
    version = "1.6.0",
    intro   = tagList("Jak dzienny czas słuchania muzyki (", .los_var("hours_per_day"),
      ") wiąże się ze słuchaniem jej podczas pracy (", .los_var("while_working"),
      ")? Otwórz z Biblioteki zbiór ", .los_ui("Muzyka a zdrowie psychiczne (ankieta)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("logistyczna-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Regresja i pozycją Dwie kategorie w części Regresja logistyczna.",
          .los_click(c(875, 114), c(673, 112, 875, 173)),
          .los_click(c(960, 540), c(690, 532, 1050, 598))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Regresja"), " i w części ",
        .los_ui("Regresja logistyczna"), " wybierz ", .los_ui("Dwie kategorie"), "."),
      .los_step("Zmienne",
        .los_shot("logistyczna-zmienne.webp", 1204, 688,
          "Panel Regresja logistyczna: while_working i hours_per_day na liście, strzałki do pól Zmienna zależna i Predyktory ilościowe.",
          .los_click(c(470, 324), c(53, 300, 551, 348)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(330, 276), c(53, 252, 551, 300)),
          .los_click(c(584, 309), c(572, 293, 639, 348))),
        "Przenieś ", .los_var("while_working"), " do pola ", .los_ui("Zmienna zależna"), ", a ",
        .los_var("hours_per_day"), " do pola ", .los_ui("Predyktory ilościowe"), "."),
      .los_step("Zdarzenie",
        .los_shot("logistyczna-opcje.webp", 1204, 688,
          "Opcje regresji logistycznej: kategoria „zdarzenie” ustawiona na Yes, krzywa logistyczna zaznaczona.",
          .los_click(c(601, 470), c(363, 488, 601, 539))),
        "Na liście ", .los_ui("Kategoria „zdarzenie”"), " wybierz ", .los_ui("Yes"),
        ". Domyślnie jest tam pierwsza kategoria, ", .los_ui("No"),
        ", i wtedy model opisuje szanse niesłuchania, a iloraz szans się odwraca."),
      .los_step("Odczyt tabeli",
        .los_shot("logistyczna-wynik.webp", 1259, 718,
          "Dopasowanie modelu logistycznego i tabela współczynników z ilorazem szans OR i przedziałem ufności."),
        "Pod pierwszą tabelą sprawdź, czy zdarzenie to Yes. OR = 1.78, 95% CI [1.54; 2.06], p < 0.001: każda
         dodatkowa godzina słuchania mnoży szanse słuchania przy pracy przez 1.78."),
      .los_step("Odczyt krzywej",
        .los_shot("logistyczna-krzywa.webp", 1379, 788,
          "Krzywa logistyczna: prawdopodobieństwo słuchania przy pracy rośnie z liczbą godzin i zbliża się do 100%."),
        "Krzywa pokazuje prawdopodobieństwa. OR = 1.78 nie oznacza wzrostu prawdopodobieństwa o 78%: od 1 do 2
         godzin rośnie ono z 0.59 do 0.72, a od 2 do 3 godzin do 0.82. Karta ", .los_ui("Wykresy"),
        " nie ma krzywej logistycznej, dlatego tu wyjątkowo korzystamy z wykresu analizy.")
    )
  ),

  "braki-skrajne" = list(
    title   = "Braki danych i wartości skrajne",
    version = "1.6.0",
    intro   = tagList("Czy w ankiecie osobowości brakuje odpowiedzi i czy są w niej wartości niemożliwe? Sprawdzimy
      wiek (", .los_var("age"), ") i sumienność w skali od 1 do 7 (", .los_var("Conscientiousness"),
      "). Otwórz z Biblioteki zbiór ", .los_ui("Ankieta TIPI — Wielka Piątka (heplots)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("braki-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Eksploracja i pozycją Zmienne ilościowe.",
          .los_click(c(250, 114), c(16, 112, 250, 173)),
          .los_click(c(480, 222), c(30, 200, 540, 268))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Eksploracja"), " i wybierz ",
        .los_ui("Zmienne ilościowe"), "."),
      .los_step("Zmienne",
        .los_shot("braki-zmienne.webp", 1204, 688,
          "Panel Zmienne ilościowe: Conscientiousness i age na liście, strzałka do pola Zmienne.",
          .los_click(c(470, 532), c(53, 508, 551, 556)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(430, 197), c(53, 173, 500, 221))),
        "Przewiń listę, zaznacz ", .los_var("age"), " i strzałką przenieś do pola ", .los_ui("Zmienne"),
        ". Tak samo dodaj ", .los_var("Conscientiousness"), "."),
      .los_step("Statystyki",
        .los_shot("braki-opcje.webp", 1204, 688,
          "Opcje: zaznaczone Braki, Minimum i Maksimum, układ tabeli Zmienne w kolumnach.",
          .los_click(c(232, 141), c(82, 122, 190, 160)),
          .los_click(c(282, 380), c(82, 361, 238, 399)),
          .los_click(c(385, 428), c(82, 409, 258, 447)),
          .los_click(c(1100, 268), c(808, 287, 1152, 338))),
        "Zaznacz ", .los_ui("Braki"), ", ", .los_ui("Minimum"), " i ", .los_ui("Maksimum"),
        ". Przy wielu statystykach wygodniejszy jest układ ", .los_ui("Zmienne w kolumnach"), "."),
      .los_step("Odczyt",
        .los_shot("braki-wynik.webp", 1000, 571,
          "Statystyki opisowe: age ma 0 braków i maksimum 5555, Conscientiousness 13 braków, minimum 1 i maksimum 7."),
        "W sumienności brakuje 13 z 1799 odpowiedzi, a wartości mieszczą się w skali od 1 do 7. W wieku nie ma
         braków, ale maksimum 5555 lat jest niemożliwe. To ono daje odchylenie standardowe 131 lat.")
    )
  ),

  "blad-jako-brak" = list(
    title   = "Błędna wartość jako brak danych",
    version = "1.6.0",
    intro   = tagList("W tej samej ankiecie jedna osoba ma wpisany wiek 5555 lat. Prawdziwej wartości nie znamy,
      więc oznaczymy ją jako brak danych."),
    steps = list(
      .los_step("Edycja zmiennej",
        .los_shot("brak-edytuj.webp", 1456, 831,
          "Karta Dane z zaznaczoną kolumną age i przyciskiem Edytuj.",
          .los_click(c(672, 47), c(550, 0, 672, 95)),
          .los_click(c(1020, 318), c(862, 299, 1052, 337)),
          .los_click(c(538, 108), c(376, 120, 524, 180))),
        "Na karcie ", .los_ui("Dane"), " kliknij nagłówek kolumny ", .los_var("age"), ", a potem ",
        .los_ui("Edytuj"), "."),
      .los_step("Braki danych",
        .los_shot("brak-zmienna.webp", 1204, 688,
          "Edytor zmiennej age z pustym polem Braki danych.",
          .los_click(c(470, 426), c(260, 405, 518, 447))),
        "W edytorze zmiennej kliknij pole ", .los_ui("Braki danych"), "."),
      .los_step("Nowa reguła",
        .los_shot("brak-dodaj.webp", 1204, 688,
          "Pusta lista reguł z przyciskiem Zdefiniuj braki danych.",
          .los_click(c(800, 568), c(412, 544, 1000, 592))),
        "Kliknij ", .los_ui("Zdefiniuj braki danych"), ". Jeśli wiersz reguły się nie pojawi, naciśnij
         dwa razy Enter."),
      .los_step("Warunek",
        .los_shot("brak-warunek.webp", 1204, 688,
          "Reguła: gdy $source == 5555.",
          .los_click(c(800, 245), c(412, 217, 1000, 274)),
          .los_click(c(200, 400), c(30, 210, 380, 600))),
        "Wpisz ", .los_var("== 5555"), " i kliknij poza okienkiem, żeby zatwierdzić. Słowo ",
        .los_var("$source"), " oznacza wartość edytowanej zmiennej, a ", .los_var("=="), " znaczy „równa się”."),
      .los_step("Odczyt",
        .los_shot("brak-wynik.webp", 1000, 571,
          "Statystyki opisowe po zmianie: age ma 1 brak, średnią 28.4, odchylenie standardowe 13.8 i maksimum 75."),
        "Tabela przeliczyła się sama. Przybył jeden brak, maksimum to 75 lat, średnia spadła z 31.5 do 28.4,
         a odchylenie standardowe ze 131.0 do 13.8. Mediana nadal wynosi 23. Wiersz tej osoby zostaje
         w zbiorze, więc jej pozostałe odpowiedzi wchodzą do analiz.")
    )
  ),

  "opis-metod" = list(
    title   = "Opis metod do raportu",
    version = "1.6.0",
    intro   = tagList("Jak zapisać w raporcie, którym testem porównano oceny kursów (", .los_var("eval"),
      ") według statusu native speaker (", .los_var("native"), ")? Otwórz z Biblioteki zbiór ",
      .los_ui("Uroda wykładowcy a ocena zajęć (TeachingRatings)"), "."),
    steps = list(
      .los_step("Menu",
        .los_shot("opis-menu.webp", 1456, 831,
          "Karta Analizy z rozwiniętym menu Testy t i pozycją Dwie grupy.",
          .los_click(c(957, 114), c(779, 112, 957, 173)),
          .los_click(c(1020, 314), c(790, 290, 1155, 358))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Testy t"), " i wybierz ",
        .los_ui("Dwie grupy"), "."),
      .los_step("Zmienne",
        .los_shot("opis-zmienne.webp", 1204, 688,
          "Panel Test t dla dwóch grup: eval i native na liście, strzałki do obu pól.",
          .los_click(c(470, 420), c(53, 396, 551, 444)),
          .los_click(c(584, 200), c(572, 184, 639, 239)),
          .los_click(c(470, 516), c(53, 492, 551, 540)),
          .los_click(c(584, 468), c(572, 452, 639, 507))),
        "Przenieś ", .los_var("eval"), " do pola ", .los_ui("Zmienne zależne"), ", a ",
        .los_var("native"), " do pola ", .los_ui("Zmienna grupująca"), "."),
      .los_step("Opcje",
        .los_shot("opis-opcje.webp", 1204, 688,
          "Zaznaczone Manna-Whitneya U, Statystyki opisowe i Opis zastosowanych metod; t Studenta i wykres wyłączone.",
          .los_click(c(295, 254), c(82, 235, 250, 273)),
          .los_click(c(403, 350), c(82, 331, 355, 369)),
          .los_click(c(995, 254), c(680, 235, 948, 273)),
          .los_click(c(1135, 371), c(680, 352, 1088, 390)),
          .los_click(c(1100, 486), c(680, 467, 1052, 505))),
        "Odznacz ", .los_ui("t Studenta"), ", zaznacz ", .los_ui("Manna-Whitneya U"), " i ",
        .los_ui("Statystyki opisowe"), ", odznacz ", .los_ui("Wykres pudełkowy z punktami"),
        " i zaznacz ", .los_ui("Opis zastosowanych metod"), "."),
      .los_step("Odczyt wyniku",
        .los_shot("opis-wynik.webp", 1278, 730,
          "Wynik testu Manna-Whitneya i statystyki opisowe ocen w dwóch grupach."),
        "U = 3843, p = 0.001. Mediana oceny to 3.6 w 28 kursach osób, dla których angielski nie jest językiem
         ojczystym, i 4.0 w pozostałych 435. Liczby bierz z tabel, a sposób ich obliczenia z opisu pod nimi."),
      .los_step("Odczyt opisu",
        .los_shot("opis-metod.webp", 1022, 584,
          "Opis zastosowanych metod: dane, testy, wielkość efektu i statystyki opisowe."),
        "Do raportu przenieś własnymi słowami to, co dotyczy użytego testu: „Oceny kursów porównano dwustronnym
         testem Manna-Whitneya z poprawką ciągłości, a wielkość efektu opisano współczynnikiem r
         rangowo-dwuseryjnym (r = −0.37)”. Zdanie o d Cohena pomiń, bo odnosi się do testu t.")
    )
  )
)

# first: numer pierwszego kliknięcia na kadrze.
.los_shot_ui <- function(shot, step, first) {
  if (!file.exists(file.path(.los_stat_dir, "img", shot$file)))
    stop("los_stat_guide: brak zrzutu ", shot$file, call. = FALSE)
  px <- function(v) 100 * v / shot$w
  py <- function(v) 100 * v / shot$h
  tags$div(class = "lc-los-frame", `data-los-step` = step,
    tags$div(class = "lc-los-shot",
      tags$img(alt = shot$alt, src = paste0("los-stat/", shot$file),
               width = shot$w, height = shot$h),
      lapply(seq_along(shot$clicks), function(i) {
        k <- shot$clicks[[i]]
        nr <- first + i - 1L
        tagList(
          # Obszar elementu programu powtarza działanie przycisku z numerem (dla myszy i dotyku).
          tags$button(type = "button", class = "lc-los-hit",
            `data-lc-go` = step + 1L, `data-lc-tick` = nr, tabindex = "-1", `aria-hidden` = "true",
            style = sprintf("left:%.2f%%;top:%.2f%%;width:%.2f%%;height:%.2f%%",
                            px(k$hit[1]), py(k$hit[2]),
                            px(k$hit[3] - k$hit[1]), py(k$hit[4] - k$hit[2]))),
          tags$button(type = "button", class = "lc-los-mark",
            `data-lc-go` = step + 1L, `data-lc-tick` = nr, `aria-label` = paste("Wykonaj krok", nr),
            style = sprintf("left:%.2f%%;top:%.2f%%", px(k$at[1]), py(k$at[2])), nr)
        )
      })
    )
  )
}

# Odsyłacz do poradnika w tym samym rozdziale; tytuł bierze z definicji poradnika.
los_stat_link <- function(id) {
  g <- .los_stat_guides[[id]]
  if (is.null(g)) stop("los_stat_link: brak poradnika ", id, call. = FALSE)
  tags$a(href = paste0("#los-stat-", id), paste0("„", g$title, "”"), .noWS = "outside")
}

# Wskazówka do ćwiczeń: nazwa zbioru w Bibliotece i to, co trzeba w nim
# przygotować. `...` to dalsze zdania; dataset to nazwa zbioru z programu.
los_stat_exercise_hint <- function(..., dataset = "Kalifornijskie szkoły (CASchools)") {
  p(strong("W LOS-stat:"), " otwórz z Biblioteki zbiór ", .los_ui(dataset), ". ", ...)
}

# Zdania o kolumnie student_teacher_ratio, której zbiór z Biblioteki nie ma.
los_stat_str_hint <- function() {
  tagList("Nie ma w nim kolumny ", .los_var("student_teacher_ratio"),
    ": oblicz ją przez ", .los_ui("Dane"), " → ", .los_ui("Oblicz"), " wzorem ",
    .los_var("students / teachers"), ". Zmienną wyliczoną opisuje wykład
    „Dane i populacja”. ")
}

los_stat_guide <- function(id) {
  g <- .los_stat_guides[[id]]
  if (is.null(g)) stop("los_stat_guide: brak poradnika ", id, call. = FALSE)
  clicks <- vapply(g$steps, function(s) length(s$shot$clicks), 0L)
  last <- cumsum(clicks)
  first <- last - clicks + 1L
  name <- vapply(g$steps, `[[`, "", "name")
  kickers <- ifelse(clicks == 0L, name,
    sprintf("Krok %s z %d · %s",
            ifelse(clicks > 1L, paste0(first, "–", last), first), sum(clicks), name))
  tags$div(class = "lc-los", id = paste0("los-stat-", id),
    figure_panel(
      label = "Jak to zrobić w LOS-stat",
      title = g$title,
      tags$p(class = "lc-los-intro", g$intro),
      lc_step_widget(paste0("los_", gsub("-", "_", id)),
        steps = name, kickers = kickers,
        texts = lapply(g$steps, `[[`, "text"),
        body  = tags$div(class = "lc-los-stage",
          lapply(seq_along(g$steps), function(i) .los_shot_ui(g$steps[[i]]$shot, i, first[i]))),
        extra = tags$p(class = "lc-los-v", paste0("Klikaj numery na obrazie. Zrzuty ekranu: LOS-stat ", g$version))
      )
    )
  )
}
