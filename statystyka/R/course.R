# course.R
# Konfiguracja kursu dla wspólnego rdzenia wykładów (shared/).
# Sourcowany w app.R przed plikami z shared/; obecność tego pliku oznacza
# też katalog przedmiotu (hub, .find_app_dir()).

.LC_COURSE <- list(
  title     = "Statystyka",
  logo_mark = "Σ",

  # Moduły w górnym pasku
  modules = list(
    list(num = "00", slug = "wstep",      title = "Dane i populacja",            short = "Wstęp",        href = "#"),
    list(num = "01", slug = "opisowa",    title = "Statystyka opisowa",          short = "Opisowa",      href = "#"),
    list(num = "02", slug = "zwiazki",    title = "Związki dwóch zmiennych",     short = "Związki",      href = "#"),
    list(num = "03", slug = "rozklady",   title = "Rozkłady prawdopodobieństwa", short = "Rozkłady",     href = "#"),
    list(num = "04", slug = "przedzialy", title = "Przedziały ufności",          short = "Przedziały",   href = "#"),
    list(num = "05", slug = "testowanie", title = "Testowanie",                  short = "Testowanie",   href = "#"),
    list(num = "06", slug = "zalozenia",  title = "Założenia testów",            short = "Założenia",    href = "#"),
    list(num = "07", slug = "regresja",   title = "Regresja",                    short = "Regresja",     href = "#"),
    list(num = "08", slug = "projekt-1",  title = "Projekt grupowy I",           short = "Projekt cz. I",  href = "#"),
    list(num = "09", slug = "dane",       title = "Dobre dane",                  short = "Dane",         href = "#"),
    list(num = "10", slug = "projekt-2",  title = "Projekt grupowy II",          short = "Projekt cz. II", href = "#"),
    list(num = "11", slug = "case",       title = "Case studies",                short = "Case studies", href = "#"),
    # Listy zadań i quizy do ćwiczeń: gotowe strony z folderu przedmiotu, kopiowane
    # do <kurs>/cwiczenia/ (scripts/sync_cwiczenia.sh). kind = "practice":
    # zakładka wyróżniona i prowadząca wprost do pliku (href).
    list(num = "✎", slug = "listy", title = "Listy zadań", short = "Listy",
         href = "listy-zadan.html", kind = "practice"),
    list(num = "?", slug = "quizy", title = "Quizy do list", short = "Quizy",
         href = "quizy.html", kind = "practice")
  ),

  # Mapowanie lecture_id → slug modułu
  lecture_module = list(
    "dane-i-populacja"            = "wstep",
    "typy-danych"                 = "opisowa",
    "zwiazki-zmiennych"           = "zwiazki",
    "rozklady-prawdopodobienstwa" = "rozklady",
    "przedzialy-ufnosci"          = "przedzialy",
    "wnioskowanie-statystyczne"   = "testowanie",
    "zalozenia-testow"            = "zalozenia",
    "regresja"                    = "regresja",
    "dobre-dane"                  = "dane",
    "case-studies"                = "case",
    "projekt-grupowy-1"           = "projekt-1",
    "projekt-grupowy-2"           = "projekt-2"
  ),

  # chapter_mode "single": rozdział wstawiany do strony przy wejściu.
  # plot_scaling FALSE: wykresy R w rozmiarze z theme_upwr(), bez skalowania
  # czcionek w zoom_plot_server().
  chapter_mode = "single",
  plot_scaling = FALSE,

  # Arkusze kursu z <kurs>/R/, ładowane po shared/shared_styles.css.
  styles = "los_stat.css"
)
