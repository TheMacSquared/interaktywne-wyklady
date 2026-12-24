# course.R
# Konfiguracja kursu dla wspólnego rdzenia wykładów (shared/).
# Sourcowany w app.R przed plikami z shared/; obecność tego pliku oznacza
# też katalog przedmiotu (.find_app_dir()).

.LC_COURSE <- list(
  title     = "Algebra liniowa",
  logo_mark = "A",

  # Moduły w górnym pasku. Kolejne działy (wektory, iloczyn skalarny, układy
  # równań) dopisujemy razem z ich wykładami: zakładka bez strony byłaby martwa.
  modules = list(
    list(num = "02", slug = "macierze", title = "Macierz jako przekształcenie",
         short = "Macierze", href = "#")
  ),

  # Mapowanie lecture_id → slug modułu
  lecture_module = list(
    "macierze" = "macierze"
  ),

  chapter_mode = "all",
  plot_scaling = FALSE,

  # Arkusze kursu z <kurs>/R/, ładowane po shared/shared_styles.css.
  styles = "course_styles.css"
)
