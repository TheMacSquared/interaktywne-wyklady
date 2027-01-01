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
# Poradnik to panel z widgetem krokowym: jeden krok, jeden zrzut, jedna czynność.
# Zrzuty leżą w img/, style w ../R/los_stat.css, opis pracy w README.md.
# ==============================================================================

.los_stat_dir <- file.path(project_root, "los-stat")
addResourcePath("los-stat", file.path(.los_stat_dir, "img"))

# Zrzut ekranu. w, h: wymiary pliku w pikselach. at: środek
# przycisku z numerem kroku c(x, y), hit: klikany element programu c(x0, y0, x1, y1),
# w pikselach pliku. Kliknięcie numeru albo elementu prowadzi do następnego kroku.
# Każdy kadr ma proporcje 7:4 i wypełnia całą szerokość panelu.
.los_shot <- function(file, w, h, alt, at = NULL, hit = NULL) {
  if (abs(w / h - 7 / 4) > .02) stop("los_shot: kadr ", file, " nie ma proporcji 7:4", call. = FALSE)
  list(file = file, w = w, h = h, alt = alt, at = at, hit = hit)
}

# name: nazwa kroku nad opisem (najwyżej 3 słowa); ...: opis czynności.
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
          at = c(393, 51), hit = c(312, 30, 362, 72)),
        "Kliknij przycisk z trzema kreskami, obok nazwy programu."),
      .los_step("Otwórz",
        .los_shot("otwarcie-menu.webp", 1448, 827,
          "Menu programu z pozycją Otwórz.",
          at = c(185, 252), hit = c(20, 228, 465, 280)),
        "Wybierz ", .los_ui("Otwórz"), "."),
      .los_step("Biblioteka",
        .los_shot("otwarcie-biblioteka.webp", 1448, 827,
          "Pozycja Otwórz z rozwiniętymi źródłami danych: Ten komputer i Biblioteka.",
          at = c(268, 396), hit = c(78, 363, 464, 429)),
        "Wybierz ", .los_ui("Biblioteka"), ". Własny plik otwiera się przez ",
        .los_ui("Ten komputer"), "."),
      .los_step("Zbiór",
        .los_shot("otwarcie-zbior.webp", 1448, 827,
          "Lista zbiorów w Bibliotece, na niej Kalifornijskie szkoły (CASchools).",
          at = c(1040, 734), hit = c(523, 700, 1413, 824)),
        "Kliknij zbiór ", .los_ui("Kalifornijskie szkoły (CASchools)"), "."),
      .los_step("Wynik",
        .los_shot("otwarcie-dane.webp", 1448, 827,
          "Tabela danych CASchools: wiersze to okręgi szkolne, kolumny to zmienne."),
        "Nad tabelą widać jej rozmiar: 420 × 14, czyli 420 obserwacji i 14 zmiennych.
         Jeden wiersz to jeden okręg szkolny.")
    )
  ),

  "zmienna-jakosciowa" = list(
    title   = "Tabela liczebności i wykres słupkowy",
    version = "1.6.0",
    intro   = tagList("Który gatunek pingwinów jest w danych najliczniejszy? Otwórz
      z Biblioteki zbiór ", .los_ui("Pingwiny (Palmer)"), ". Gatunek zapisano
      w zmiennej ", .los_var("species"), "."),
    steps = list(
      .los_step("Eksploracja",
        .los_shot("jakosciowe-menu.webp", 1221, 696,
          "Karta Analizy z rozwiniętym menu Eksploracja.",
          at = c(258, 125), hit = c(16, 121, 261, 185)),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Eksploracja"), "."),
      .los_step("Analiza",
        .los_shot("jakosciowe-analiza.webp", 1221, 696,
          "Menu Eksploracja z pozycją Zmienne jakościowe.",
          at = c(520, 340), hit = c(30, 294, 563, 388)),
        "Wybierz ", .los_ui("Zmienne jakościowe"), "."),
      .los_step("Zmienna species",
        .los_shot("jakosciowe-zmienna.webp", 1206, 689,
          "Panel Zmienne jakościowe ze zmienną species na liście.",
          at = c(470, 189), hit = c(63, 165, 520, 214)),
        "Zaznacz na liście zmienną ", .los_var("species"), "."),
      .los_step("Pole Zmienne",
        .los_shot("jakosciowe-zmienna.webp", 1206, 689,
          "Panel Zmienne jakościowe: strzałka przenosi species do pola Zmienne.",
          at = c(616, 278), hit = c(583, 196, 650, 250)),
        "Strzałką przenieś ją do pola ", .los_ui("Zmienne"), "."),
      .los_step("Tabela",
        .los_shot("jakosciowe-tabela.webp", 1206, 689,
          "Opcje analizy: zaznaczone Liczności i procenty skumulowane.",
          at = c(582, 386), hit = c(90, 367, 548, 404)),
        "W części ", .los_ui("Tabela"), " zaznacz ",
        .los_ui("Liczności i procenty skumulowane"), "."),
      .los_step("Wykres",
        .los_shot("jakosciowe-slupkowy.webp", 1206, 689,
          "Opcje analizy: zaznaczony wykres Słupkowy.",
          at = c(876, 338), hit = c(678, 319, 842, 356)),
        "W części ", .los_ui("Wykres"), " zaznacz ", .los_ui("Słupkowy"), "."),
      .los_step("Odczyt tabeli",
        .los_shot("jakosciowe-tabele.webp", 1272, 727,
          "Wyniki: dominanta Adelie, liczności 152, 68 i 124, razem 344."),
        "Dominantę program podaje wprost w tabeli ", .los_ui("Podsumowanie"),
        ": Adelie, 44% obserwacji. Tabela liczności pokazuje, że to 152 z 344 pingwinów."),
      .los_step("Odczyt wykresu",
        .los_shot("jakosciowe-wykres.webp", 1126, 643,
          "Wykres słupkowy liczności gatunków Adelie, Chinstrap i Gentoo."),
        "Na wykresie dominancie odpowiada najwyższy słupek.")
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
          at = c(866, 125), hit = c(683, 121, 869, 185)),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Testy t"), "."),
      .los_step("Dwie grupy",
        .los_shot("test-t-analiza.webp", 1221, 696,
          "Menu Testy t z pozycją Dwie grupy.",
          at = c(1035, 340), hit = c(696, 294, 1076, 388)),
        "Wybierz ", .los_ui("Dwie grupy"), "."),
      .los_step("Zmienna math",
        .los_shot("test-t-zmienna.webp", 1206, 689,
          "Panel Test t dla dwóch grup ze zmienną math na liście.",
          at = c(470, 489), hit = c(63, 465, 560, 512)),
        "Zaznacz na liście zmienną ", .los_var("math"), "."),
      .los_step("Zmienne zależne",
        .los_shot("test-t-zmienna.webp", 1206, 689,
          "Panel Test t dla dwóch grup: strzałka przenosi math do pola Zmienne zależne.",
          at = c(616, 278), hit = c(583, 196, 650, 250)),
        "Strzałką przenieś ją do pola ", .los_ui("Zmienne zależne"), "."),
      .los_step("Zmienna grades",
        .los_shot("test-t-grupy.webp", 1206, 689,
          "Panel Test t dla dwóch grup: math w polu Zmienne zależne, grades na liście.",
          at = c(470, 287), hit = c(63, 263, 560, 310)),
        "Teraz zaznacz ", .los_var("grades"), "."),
      .los_step("Zmienna grupująca",
        .los_shot("test-t-grupy.webp", 1206, 689,
          "Panel Test t dla dwóch grup: strzałka przenosi grades do pola Zmienna grupująca.",
          at = c(616, 546), hit = c(583, 464, 650, 519)),
        "Dolną strzałką przenieś ją do pola ", .los_ui("Zmienna grupująca"), "."),
      .los_step("Test Welcha",
        .los_shot("test-t-opcje.webp", 1206, 689,
          "Opcje testu: w części Testy zaznaczone tylko t Welcha.",
          at = c(531, 312), hit = c(90, 292, 497, 330)),
        "W części ", .los_ui("Testy"), " zostaw zaznaczony tylko ", .los_ui("t Welcha"), "."),
      .los_step("Statystyki opisowe",
        .los_shot("test-t-opcje.webp", 1206, 689,
          "Opcje testu: zaznaczone Statystyki opisowe.",
          at = c(995, 263), hit = c(690, 244, 960, 282)),
        "Zaznacz też ", .los_ui("Statystyki opisowe"), "."),
      .los_step("Odczyt",
        .los_shot("test-t-wyniki.webp", 1190, 680,
          "Wyniki testu t Welcha i statystyki opisowe zmiennej math w grupach KK-06 i KK-08."),
        "Pierwsza tabela podaje wynik testu: t(79.4) = 3.40, p = 0.001. Przy α = 0.05
         odrzucamy H₀. Średnie z drugiej tabeli pokazują kierunek różnicy: 661.1 pkt
         w KK-06 i 652.0 pkt w KK-08.")
    )
  )
)

.los_shot_ui <- function(shot, step, name) {
  if (!file.exists(file.path(.los_stat_dir, "img", shot$file)))
    stop("los_stat_guide: brak zrzutu ", shot$file, call. = FALSE)
  px <- function(v) 100 * v / shot$w
  py <- function(v) 100 * v / shot$h
  tags$div(class = "lc-los-frame", `data-los-step` = step,
    tags$div(class = "lc-los-shot",
      tags$img(alt = shot$alt, src = paste0("los-stat/", shot$file),
               width = shot$w, height = shot$h),
      # Obszar elementu programu powtarza działanie przycisku z numerem (dla myszy i dotyku).
      if (!is.null(shot$hit)) tags$button(type = "button", class = "lc-los-hit",
        `data-lc-go` = step + 1L, tabindex = "-1", `aria-hidden` = "true",
        style = sprintf("left:%.2f%%;top:%.2f%%;width:%.2f%%;height:%.2f%%",
                        px(shot$hit[1]), py(shot$hit[2]),
                        px(shot$hit[3] - shot$hit[1]), py(shot$hit[4] - shot$hit[2]))),
      if (!is.null(shot$at)) tags$button(type = "button", class = "lc-los-mark",
        `data-lc-go` = step + 1L, `aria-label` = sprintf("Krok %d: %s. Przejdź dalej", step, name),
        style = sprintf("left:%.2f%%;top:%.2f%%", px(shot$at[1]), py(shot$at[2])), step)
    )
  )
}

los_stat_guide <- function(id) {
  g <- .los_stat_guides[[id]]
  if (is.null(g)) stop("los_stat_guide: brak poradnika ", id, call. = FALSE)
  tags$div(class = "lc-los", id = paste0("los-stat-", id),
    figure_panel(
      label = "Jak to zrobić w LOS-stat",
      title = g$title,
      tags$p(class = "lc-los-intro", g$intro),
      lc_step_widget(paste0("los_", gsub("-", "_", id)),
        steps = vapply(g$steps, `[[`, "", "name"),
        texts = lapply(g$steps, `[[`, "text"),
        body  = tags$div(class = "lc-los-stage",
          lapply(seq_along(g$steps), function(i) .los_shot_ui(g$steps[[i]]$shot, i, g$steps[[i]]$name))),
        extra = tags$p(class = "lc-los-v", paste0("Klikaj numery na obrazie. Zrzuty ekranu: LOS-stat ", g$version))
      )
    )
  )
}
