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
