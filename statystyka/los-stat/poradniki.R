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

# Zrzut ekranu. w, h: wymiary pliku w pikselach. marks: miejsca kliknięć c(x, y)
# w pikselach pliku, rysowane nad obrazem z numerem kroku. Każdy kadr ma proporcje
# 7:4 i wypełnia całą szerokość panelu.
.los_shot <- function(file, w, h, alt, marks = list()) {
  if (abs(w / h - 7 / 4) > .02) stop("los_shot: kadr ", file, " nie ma proporcji 7:4", call. = FALSE)
  list(file = file, w = w, h = h, alt = alt, marks = marks)
}

# name: nazwa na pasku kroków (najwyżej 3 słowa); ...: opis czynności.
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
          list(c(393, 51))),
        "Kliknij przycisk z trzema kreskami, obok nazwy programu."),
      .los_step("Otwórz",
        .los_shot("otwarcie-menu.webp", 1448, 827,
          "Menu programu z pozycją Otwórz.",
          list(c(185, 252))),
        "Wybierz ", .los_ui("Otwórz"), "."),
      .los_step("Biblioteka",
        .los_shot("otwarcie-biblioteka.webp", 1448, 827,
          "Pozycja Otwórz z rozwiniętymi źródłami danych: Ten komputer i Biblioteka.",
          list(c(268, 396))),
        "Wybierz ", .los_ui("Biblioteka"), ". Własny plik otwiera się przez ",
        .los_ui("Ten komputer"), "."),
      .los_step("Zbiór",
        .los_shot("otwarcie-zbior.webp", 1448, 827,
          "Lista zbiorów w Bibliotece, na niej Kalifornijskie szkoły (CASchools).",
          list(c(1040, 734))),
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
          list(c(258, 125))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Eksploracja"), "."),
      .los_step("Analiza",
        .los_shot("jakosciowe-analiza.webp", 1221, 696,
          "Menu Eksploracja z pozycją Zmienne jakościowe.",
          list(c(520, 340))),
        "Wybierz ", .los_ui("Zmienne jakościowe"), "."),
      .los_step("Zmienna",
        .los_shot("jakosciowe-zmienna.webp", 1206, 689,
          "Panel Zmienne jakościowe: zaznaczona zmienna species, obok strzałka do pola Zmienne.",
          list(c(470, 189), c(616, 278))),
        "Zaznacz na liście ", .los_var("species"), " i strzałką przenieś do pola ",
        .los_ui("Zmienne"), "."),
      .los_step("Tabela",
        .los_shot("jakosciowe-tabela.webp", 1206, 689,
          "Opcje analizy: zaznaczone Liczności i procenty skumulowane.",
          list(c(582, 386))),
        "W części ", .los_ui("Tabela"), " zaznacz ",
        .los_ui("Liczności i procenty skumulowane"), "."),
      .los_step("Wykres",
        .los_shot("jakosciowe-slupkowy.webp", 1206, 689,
          "Opcje analizy: zaznaczony wykres Słupkowy.",
          list(c(876, 338))),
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
          list(c(866, 125))),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Testy t"), "."),
      .los_step("Dwie grupy",
        .los_shot("test-t-analiza.webp", 1221, 696,
          "Menu Testy t z pozycją Dwie grupy.",
          list(c(1035, 340))),
        "Wybierz ", .los_ui("Dwie grupy"), "."),
      .los_step("Zmienna",
        .los_shot("test-t-zmienna.webp", 1206, 689,
          "Panel Test t dla dwóch grup: zaznaczona zmienna math, obok strzałka do pola Zmienne zależne.",
          list(c(470, 489), c(616, 278))),
        "Zaznacz ", .los_var("math"), " i strzałką przenieś do pola ",
        .los_ui("Zmienne zależne"), "."),
      .los_step("Grupy",
        .los_shot("test-t-grupy.webp", 1206, 689,
          "Panel Test t dla dwóch grup: zaznaczona zmienna grades, obok strzałka do pola Zmienna grupująca.",
          list(c(470, 287), c(616, 546))),
        "Tak samo przenieś ", .los_var("grades"), " do pola ",
        .los_ui("Zmienna grupująca"), "."),
      .los_step("Opcje",
        .los_shot("test-t-opcje.webp", 1206, 689,
          "Opcje testu: zaznaczone t Welcha i Statystyki opisowe.",
          list(c(531, 312), c(995, 263))),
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

.los_shot_ui <- function(shot, step) {
  if (!file.exists(file.path(.los_stat_dir, "img", shot$file)))
    stop("los_stat_guide: brak zrzutu ", shot$file, call. = FALSE)
  tags$div(class = "lc-los-frame", `data-los-step` = step,
    tags$div(class = "lc-los-shot",
      tags$img(alt = shot$alt, src = paste0("los-stat/", shot$file),
               width = shot$w, height = shot$h),
      lapply(shot$marks, function(m) {
        tags$span(class = "lc-los-mark", `aria-hidden` = "true",
          style = sprintf("left:%.2f%%;top:%.2f%%", 100 * m[[1]] / shot$w, 100 * m[[2]] / shot$h),
          step)
      })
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
          lapply(seq_along(g$steps), function(i) .los_shot_ui(g$steps[[i]]$shot, i))),
        extra = tags$p(class = "lc-los-v", paste0("Zrzuty ekranu: LOS-stat ", g$version))
      )
    )
  )
}
