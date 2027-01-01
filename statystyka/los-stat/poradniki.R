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
# Zrzuty leżą w img/, style w ../R/los_stat.css, opis pracy w README.md.
# ==============================================================================

.los_stat_dir <- file.path(project_root, "los-stat")
addResourcePath("los-stat", file.path(.los_stat_dir, "img"))

# Zrzut ekranu. w, h: wymiary pliku w pikselach. marks: numerowane znaczniki
# list(numer kroku, x, y) w pikselach pliku, rysowane nad obrazem.
.los_shot <- function(file, w, h, alt, marks = list()) {
  list(file = file, w = w, h = h, alt = alt, marks = marks)
}

.los_step <- function(..., shot = NULL) list(text = tagList(...), shot = shot)

# Nazwa polecenia albo pola w programie.
.los_ui <- function(x) tags$span(class = "lc-los-ui", x, .noWS = "outside")

.los_stat_guides <- list(

  "otwarcie-zbioru" = list(
    title   = "otwarcie zbioru danych",
    version = "1.6.0",
    intro   = tagList("Program ma Bibliotekę gotowych zbiorów danych. Otworzymy z niej dane
      o okręgach szkolnych w Kalifornii i sprawdzimy, ile mają obserwacji i zmiennych."),
    steps = list(
      .los_step("Kliknij przycisk menu z trzema kreskami, obok nazwy programu.",
        shot = .los_shot("otwarcie-pasek.webp", 770, 88,
          "Górny pasek LOS-stat z przyciskiem menu obok nazwy programu.",
          list(list(1, 252, 44)))),
      .los_step("Wybierz ", .los_ui("Otwórz"), "."),
      .los_step("Wybierz ", .los_ui("Biblioteka"), ". Własny plik otwiera się
        obok, przez ", .los_ui("Ten komputer"), "."),
      .los_step("Kliknij zbiór ", .los_ui("Kalifornijskie szkoły (CASchools)"), ".",
        shot = .los_shot("otwarcie-biblioteka.webp", 1262, 737,
          "Menu z wybranymi pozycjami Otwórz i Biblioteka, obok lista zbiorów danych.",
          list(list(2, 385, 230), list(3, 385, 351), list(4, 463, 677))))
    ),
    result = .los_step("Nad tabelą widać jej rozmiar: 420 × 14, czyli 420 obserwacji
      i 14 zmiennych. Jeden wiersz to jeden okręg szkolny. Nazwy zmiennych stoją
      w nagłówkach kolumn.",
      shot = .los_shot("otwarcie-dane.webp", 1020, 463,
        "Tabela danych CASchools: wiersze to okręgi szkolne, kolumny to zmienne."))
  ),

  "zmienna-jakosciowa" = list(
    title   = "tabela liczebności i wykres słupkowy",
    version = "1.6.0",
    intro   = tagList("Który gatunek pingwinów jest w danych najliczniejszy? Otwórz
      z Biblioteki zbiór ", .los_ui("Pingwiny (Palmer)"), ". Gatunek zapisano
      w zmiennej ", tags$code("species", .noWS = "outside"), "."),
    steps = list(
      .los_step("Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Eksploracja"), "."),
      .los_step("Wybierz ", .los_ui("Zmienne jakościowe"), ".",
        shot = .los_shot("jakosciowe-menu.webp", 577, 387,
          "Rozwinięte menu Eksploracja z pozycją Zmienne jakościowe.",
          list(list(1, 262, 28), list(2, 530, 237)))),
      .los_step("Zaznacz na liście ", tags$code("species"), " i strzałką przenieś
        do pola ", .los_ui("Zmienne"), "."),
      .los_step("W części ", .los_ui("Tabela"), " zaznacz ",
        .los_ui("Liczności i procenty skumulowane"), "."),
      .los_step("W części ", .los_ui("Wykres"), " zaznacz ", .los_ui("Słupkowy"), ".",
        shot = .los_shot("jakosciowe-opcje.webp", 1110, 967,
          "Panel Zmienne jakościowe: species w polu Zmienne, zaznaczone liczności i wykres słupkowy.",
          list(list(3, 555, 147), list(4, 34, 739), list(5, 594, 693))))
    ),
    result = list(
      .los_step("Dominantę program podaje wprost w tabeli ", .los_ui("Podsumowanie"),
        ": Adelie, 44% obserwacji. Tabela liczności pokazuje, że to 152 z 344 pingwinów.",
        shot = .los_shot("jakosciowe-tabele.webp", 884, 522,
          "Wyniki: dominanta Adelie, liczności 152, 68 i 124, razem 344.")),
      .los_step("Na wykresie dominancie odpowiada najwyższy słupek.",
        shot = .los_shot("jakosciowe-wykres.webp", 944, 734,
          "Wykres słupkowy liczności gatunków Adelie, Chinstrap i Gentoo."))
    )
  ),

  "test-t-dwie-grupy" = list(
    title   = "test t Welcha dla dwóch grup",
    version = "1.6.0",
    intro   = tagList("Czy średni wynik z matematyki różni się między okręgami
      dwóch typów, KK-06 i KK-08? Otwórz z Biblioteki zbiór ",
      .los_ui("Kalifornijskie szkoły (CASchools)"), ". Wynik to zmienna ",
      tags$code("math", .noWS = "outside"), ", a typ okręgu to ",
      tags$code("grades", .noWS = "outside"), "."),
    steps = list(
      .los_step("Na karcie ", .los_ui("Analizy"), " otwórz menu ", .los_ui("Testy t"), "."),
      .los_step("Wybierz ", .los_ui("Dwie grupy"), ".",
        shot = .los_shot("test-t-menu.webp", 406, 387,
          "Rozwinięte menu Testy t z pozycją Dwie grupy.",
          list(list(1, 186, 28), list(2, 355, 237)))),
      .los_step("Przenieś ", tags$code("math"), " do pola ", .los_ui("Zmienne zależne"), "."),
      .los_step("Przenieś ", tags$code("grades"), " do pola ", .los_ui("Zmienna grupująca"), "."),
      .los_step("W części ", .los_ui("Testy"), " zostaw zaznaczony tylko ",
        .los_ui("t Welcha"), ". Zaznacz też ", .los_ui("Statystyki opisowe"), ".",
        shot = .los_shot("test-t-opcje.webp", 1110, 1004,
          "Panel Test t dla dwóch grup: math jako zmienna zależna, grades jako grupująca, zaznaczony test t Welcha.",
          list(list(3, 555, 147), list(4, 555, 403), list(5, 34, 667), list(5, 605, 622))))
    ),
    result = .los_step("Statystykę t, stopnie swobody i p-wartość odczytujemy
      z pierwszej tabeli: t(79.4) = 3.40, p = 0.001. Przy α = 0.05 odrzucamy H₀.
      Średnie z drugiej tabeli mówią, w którą stronę idzie różnica: 661.1 pkt
      w okręgach KK-06 i 652.0 pkt w KK-08, czyli 9.0 pkt na korzyść KK-06.
      Kolejność odejmowania podaje uwaga pod tabelą.",
      shot = .los_shot("test-t-wyniki.webp", 994, 400,
        "Wyniki testu t Welcha i statystyki opisowe zmiennej math w grupach KK-06 i KK-08."))
  )
)

.los_shot_ui <- function(shot) {
  if (is.null(shot)) return(NULL)
  if (!file.exists(file.path(.los_stat_dir, "img", shot$file)))
    stop("los_stat_guide: brak zrzutu ", shot$file, call. = FALSE)
  tags$div(class = "lc-los-shot", style = sprintf("--los-w:%d", shot$w),
    tags$img(alt = shot$alt, src = paste0("los-stat/", shot$file),
             width = shot$w, height = shot$h),
    lapply(shot$marks, function(m) {
      tags$span(class = "lc-los-mark", `aria-hidden` = "true",
        style = sprintf("left:%.2f%%;top:%.2f%%", 100 * m[[2]] / shot$w, 100 * m[[3]] / shot$h),
        m[[1]])
    })
  )
}

los_stat_guide <- function(id) {
  g <- .los_stat_guides[[id]]
  if (is.null(g)) stop("los_stat_guide: brak poradnika ", id, call. = FALSE)
  results <- if (is.null(g$result$text)) g$result else list(g$result)
  tagAppendAttributes(class = "lc-los",
    lc_more(paste0("Jak to zrobić w LOS-stat: ", g$title),
      tags$p(g$intro),
      tags$ol(class = "lc-los-steps",
        lapply(g$steps, function(s) tags$li(s$text, .los_shot_ui(s$shot)))),
      tags$p(class = "lc-los-h", "Odczyt wyniku"),
      lapply(results, function(s) tagList(tags$p(s$text), .los_shot_ui(s$shot))),
      tags$p(class = "lc-los-v", paste0("Zrzuty ekranu: LOS-stat ", g$version))
    ))
}
