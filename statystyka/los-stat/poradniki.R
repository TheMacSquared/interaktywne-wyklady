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
# w pikselach pliku, rysowane nad obrazem z numerem kroku. scale: szerokość na
# stronie względem szerokości pliku.
.los_shot <- function(file, w, h, alt, marks = list(), scale = .56) {
  list(file = file, w = w, h = h, alt = alt, marks = marks, scale = scale)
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
        .los_shot("otwarcie-pasek.webp", 770, 88,
          "Górny pasek LOS-stat z przyciskiem menu obok nazwy programu.",
          list(c(252, 44)), scale = .8),
        "Kliknij przycisk z trzema kreskami, obok nazwy programu."),
      .los_step("Otwórz",
        .los_shot("otwarcie-menu.webp", 429, 660,
          "Menu programu z pozycją Otwórz.", list(c(385, 230))),
        "Wybierz ", .los_ui("Otwórz"), "."),
      .los_step("Biblioteka",
        .los_shot("otwarcie-menu.webp", 429, 660,
          "Menu programu z pozycją Biblioteka pod pozycją Otwórz.", list(c(385, 351))),
        "Wybierz ", .los_ui("Biblioteka"), ". Własny plik otwiera się przez ",
        .los_ui("Ten komputer"), "."),
      .los_step("Zbiór",
        .los_shot("otwarcie-biblioteka.webp", 821, 713,
          "Lista zbiorów w Bibliotece, na niej Kalifornijskie szkoły (CASchools).",
          list(c(486, 627)), scale = .54),
        "Kliknij zbiór ", .los_ui("Kalifornijskie szkoły (CASchools)"), "."),
      .los_step("Wynik",
        .los_shot("otwarcie-dane.webp", 1020, 463,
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
        .los_shot("jakosciowe-menu.webp", 577, 387,
          "Karta Analizy z rozwiniętym menu Eksploracja.",
          list(c(262, 28)), scale = .7),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Eksploracja"), "."),
      .los_step("Analiza",
        .los_shot("jakosciowe-menu.webp", 577, 387,
          "Menu Eksploracja z pozycją Zmienne jakościowe.",
          list(c(530, 237)), scale = .7),
        "Wybierz ", .los_ui("Zmienne jakościowe"), "."),
      .los_step("Zmienna",
        .los_shot("jakosciowe-zmienna.webp", 1110, 600,
          "Panel Zmienne jakościowe ze zmienną species w polu Zmienne.",
          list(c(555, 147))),
        "Zaznacz na liście ", .los_var("species"), " i strzałką przenieś do pola ",
        .los_ui("Zmienne"), "."),
      .los_step("Tabela",
        .los_shot("jakosciowe-opcje.webp", 1110, 349,
          "Opcje analizy: zaznaczone Liczności i procenty skumulowane.",
          list(c(34, 121))),
        "W części ", .los_ui("Tabela"), " zaznacz ",
        .los_ui("Liczności i procenty skumulowane"), "."),
      .los_step("Wykres",
        .los_shot("jakosciowe-opcje.webp", 1110, 349,
          "Opcje analizy: zaznaczony wykres Słupkowy.", list(c(594, 75))),
        "W części ", .los_ui("Wykres"), " zaznacz ", .los_ui("Słupkowy"), "."),
      .los_step("Odczyt tabeli",
        .los_shot("jakosciowe-tabele.webp", 884, 522,
          "Wyniki: dominanta Adelie, liczności 152, 68 i 124, razem 344.", scale = .65),
        "Dominantę program podaje wprost w tabeli ", .los_ui("Podsumowanie"),
        ": Adelie, 44% obserwacji. Tabela liczności pokazuje, że to 152 z 344 pingwinów."),
      .los_step("Odczyt wykresu",
        .los_shot("jakosciowe-wykres.webp", 944, 734,
          "Wykres słupkowy liczności gatunków Adelie, Chinstrap i Gentoo.", scale = .5),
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
        .los_shot("test-t-menu.webp", 406, 387,
          "Karta Analizy z rozwiniętym menu Testy t.", list(c(186, 28)), scale = .8),
        "Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Testy t"), "."),
      .los_step("Dwie grupy",
        .los_shot("test-t-menu.webp", 406, 387,
          "Menu Testy t z pozycją Dwie grupy.", list(c(355, 237)), scale = .8),
        "Wybierz ", .los_ui("Dwie grupy"), "."),
      .los_step("Zmienna",
        .los_shot("test-t-zmienne.webp", 1110, 530,
          "Panel Test t dla dwóch grup: math w polu Zmienne zależne.", list(c(555, 147))),
        "Zaznacz ", .los_var("math"), " i strzałką przenieś do pola ",
        .los_ui("Zmienne zależne"), "."),
      .los_step("Grupy",
        .los_shot("test-t-zmienne.webp", 1110, 530,
          "Panel Test t dla dwóch grup: grades w polu Zmienna grupująca.", list(c(555, 403))),
        "Tak samo przenieś ", .los_var("grades"), " do pola ",
        .los_ui("Zmienna grupująca"), "."),
      .los_step("Opcje",
        .los_shot("test-t-opcje.webp", 1110, 456,
          "Opcje testu: zaznaczone t Welcha i Statystyki opisowe.",
          list(c(34, 119), c(605, 74))),
        "W części ", .los_ui("Testy"), " zostaw zaznaczony tylko ", .los_ui("t Welcha"),
        ". Zaznacz też ", .los_ui("Statystyki opisowe"), "."),
      .los_step("Odczyt",
        .los_shot("test-t-wyniki.webp", 994, 400,
          "Wyniki testu t Welcha i statystyki opisowe zmiennej math w grupach KK-06 i KK-08.",
          scale = .65),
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
    tags$div(class = "lc-los-shot", style = sprintf("max-width:%.0fpx", shot$w * shot$scale),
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
