# course.R
# Konfiguracja kursu dla wspólnego rdzenia wykładów (shared/).
# Sourcowany w app.R przed plikami z shared/; obecność tego pliku oznacza
# też katalog przedmiotu (.find_app_dir()).

.LC_COURSE <- list(
  title     = "Algebra liniowa",
  logo_mark = "A",

  # Moduły w górnym pasku
  modules = list(
    list(num = "01", slug = "logika-i-zbiory", title = "Logika i zbiory",
         short = "Logika", href = "#"),
    list(num = "02", slug = "dowodzenie-i-rownania", title = "Dowodzenie i równania",
         short = "Dowody", href = "#"),
    list(num = "03", slug = "funkcje", title = "Funkcje",
         short = "Funkcje", href = "#"),
    list(num = "04", slug = "liczby-zespolone", title = "Liczby zespolone",
         short = "Zespolone", href = "#"),
    list(num = "05", slug = "uklady-rownan", title = "Układy równań liniowych",
         short = "Układy", href = "#"),
    list(num = "06", slug = "macierz-jako-przeksztalcenie", title = "Macierz jako przekształcenie",
         short = "Macierze", href = "#"),
    list(num = "07", slug = "wyznacznik", title = "Wyznacznik i macierz odwrotna",
         short = "Wyznacznik", href = "#"),
    list(num = "08", slug = "geometria-w-przestrzeni", title = "Geometria w przestrzeni",
         short = "Geometria", href = "#"),
    list(num = "09", slug = "wartosci-wlasne", title = "Wartości własne",
         short = "Wartości własne", href = "#")
  ),

  # Mapowanie lecture_id → slug modułu
  lecture_module = list(
    "logika-i-zbiory" = "logika-i-zbiory",
    "dowodzenie-i-rownania" = "dowodzenie-i-rownania",
    "funkcje" = "funkcje",
    "liczby-zespolone" = "liczby-zespolone",
    "uklady-rownan" = "uklady-rownan",
    "macierz-jako-przeksztalcenie" = "macierz-jako-przeksztalcenie",
    "wyznacznik" = "wyznacznik",
    "geometria-w-przestrzeni" = "geometria-w-przestrzeni",
    "wartosci-wlasne" = "wartosci-wlasne"
  ),

  chapter_mode = "all",
  plot_scaling = FALSE,

  # Arkusze kursu z <kurs>/R/, ładowane po shared/shared_styles.css.
  styles = "course_styles.css"
)
