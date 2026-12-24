# course.R
# Konfiguracja kursu dla wspólnego rdzenia wykładów (shared/).
# Sourcowany w app.R przed plikami z shared/; obecność tego pliku oznacza
# też katalog przedmiotu (.find_app_dir()).

.LC_COURSE <- list(
  title     = "Analiza matematyczna",
  logo_mark = "∫",

  # Moduły w górnym pasku
  modules = list(
    list(num = "01", slug = "ciagi-i-granica", title = "Ciągi i granica",
         short = "Ciągi", href = "#"),
    list(num = "02", slug = "granica-funkcji", title = "Granica funkcji i ciągłość",
         short = "Granice", href = "#"),
    list(num = "03", slug = "pochodna", title = "Pochodna",
         short = "Pochodna", href = "#"),
    list(num = "04", slug = "lagrange-i-de-lhospital", title = "Twierdzenie Lagrange’a i reguła de L’Hospitala",
         short = "Lagrange", href = "#"),
    list(num = "05", slug = "przebieg-zmiennosci", title = "Przebieg zmienności funkcji",
         short = "Przebieg", href = "#"),
    list(num = "06", slug = "taylor-i-maclaurin", title = "Wzory Taylora i Maclaurina",
         short = "Taylor", href = "#"),
    list(num = "07", slug = "szeregi-liczbowe", title = "Szeregi liczbowe",
         short = "Szeregi", href = "#"),
    list(num = "08", slug = "szeregi-funkcyjne", title = "Ciągi i szeregi funkcyjne, szeregi potęgowe",
         short = "Szeregi funkcyjne", href = "#"),
    list(num = "09", slug = "calka-oznaczona", title = "Całka oznaczona",
         short = "Całka oznaczona", href = "#"),
    list(num = "10", slug = "calka-nieoznaczona", title = "Całka nieoznaczona",
         short = "Całka nieoznaczona", href = "#"),
    list(num = "11", slug = "calki-niewlasciwe", title = "Całki niewłaściwe",
         short = "Całki niewłaściwe", href = "#")
  ),

  # Mapowanie lecture_id → slug modułu
  lecture_module = list(
    "ciagi-i-granica" = "ciagi-i-granica",
    "granica-funkcji" = "granica-funkcji",
    "pochodna" = "pochodna",
    "lagrange-i-de-lhospital" = "lagrange-i-de-lhospital",
    "przebieg-zmiennosci" = "przebieg-zmiennosci",
    "taylor-i-maclaurin" = "taylor-i-maclaurin",
    "szeregi-liczbowe" = "szeregi-liczbowe",
    "szeregi-funkcyjne" = "szeregi-funkcyjne",
    "calka-oznaczona" = "calka-oznaczona",
    "calka-nieoznaczona" = "calka-nieoznaczona",
    "calki-niewlasciwe" = "calki-niewlasciwe"
  ),

  chapter_mode = "all",
  plot_scaling = FALSE,

  # Arkusze kursu z <kurs>/R/, ładowane po shared/shared_styles.css.
  styles = character(0)
)
