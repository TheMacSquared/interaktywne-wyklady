# helpers.R — dane globalne i funkcje pomocnicze dla dobre-dane

# ============================================================================
# KOLORY LOKALNE
# ============================================================================

data_primary    <- unname(upwr_cat["niebo"])
data_reference  <- upwr_secondary
data_good       <- unname(upwr_cat["szalwia"])
data_mixed      <- unname(upwr_cat["bursztyn"])
data_bad        <- upwr_accent
data_error_bg   <- "#f7ded8"
data_missing_bg <- upwr_bg

# ============================================================================
# DANE
# ============================================================================

# --- Tab 1: CASchool (AER) ---
data("CASchools", package = "AER")

# --- Tab 3: penguins (palmerpenguins) ---
data("penguins", package = "palmerpenguins")

# --- Tab 4: tarantino (fivethirtyeight) ---
data("tarantino", package = "fivethirtyeight")
# Pakiet nie dostarcza kolumny `type`, tylko `profane` (TRUE/FALSE).
# Dodajemy ja, by uzywac jednolitych etykiet "word"/"death" w analizach nizej.
tarantino$type <- ifelse(tarantino$profane, "word", "death")

# --- Generowane zbiory ---
set.seed(2025)

# Tab 2: Za malo danych (n=8)
small_n <- 8
small_data <- data.frame(
  plec = factor(sample(c("Kobieta", "Mężczyzna"), small_n, replace = TRUE)),
  kierunek = factor(sample(c("Informatyka", "Biologia", "Psychologia", "Ekonomia"), small_n, replace = TRUE)),
  godziny_nauki = round(rnorm(small_n, mean = 15, sd = 5), 1),
  stres = round(pmin(10, pmax(1, rnorm(small_n, mean = 5.5, sd = 2))), 1),
  srednia_ocen = round(pmin(5.0, pmax(2.0, rnorm(small_n, mean = 3.8, sd = 0.6))), 2),
  stringsAsFactors = FALSE
)

# Tab 5: Oceny hotelu - brak zmiennosci (n=80)
hotel_n <- 80
hotel_data <- data.frame(
  ocena_ogolna   = sample(1:5, hotel_n, replace = TRUE,
                          prob = c(0.01, 0.01, 0.06, 0.32, 0.60)),
  typ_pokoju     = factor(sample(c("Apartament Premium", "Pokój standardowy", "Pokój ekonomiczny"),
                                 hotel_n, replace = TRUE, prob = c(0.84, 0.09, 0.07))),
  dlugosc_pobytu = sample(1:3, hotel_n, replace = TRUE, prob = c(0.50, 0.35, 0.15)),
  cena_za_noc    = round(rnorm(hotel_n, mean = 450, sd = 85)),
  kraj_goscia    = factor(sample(c("Polska", "Niemcy", "UK", "Francja", "Inne"),
                                 hotel_n, replace = TRUE, prob = c(0.87, 0.05, 0.03, 0.03, 0.02))),
  stringsAsFactors = FALSE
)

# Tab 7: Formularz rejestracyjny kursu - zmienne dobre i zle (n=90)
reg_n <- 90
reg_data <- data.frame(
  wiek = sample(19:36, reg_n, replace = TRUE),
  wyksztalcenie = sample(c("technikum", "licencjat", "inżynier", "magister"),
                         reg_n, replace = TRUE, prob = c(0.12, 0.38, 0.22, 0.28)),
  doswiadczenie = sample(c("trochę", "5 lat", "tak mam", "licencjat znam",
                            "3", "ponad rok", "nie mam", "dużo", "parę miesięcy", "brak"),
                          reg_n, replace = TRUE),
  dostepnosc = sample(c("weekendy", "nie w piątki", "elastycznie", "kiedy trzeba",
                         "tylko rano", "po 16:00", "zawsze", "pon-śr"),
                       reg_n, replace = TRUE),
  ocena_umiejetnosci = sample(c("7", "dobry", "8/10", "6", "bardzo dobry",
                                 "4", "B+", "9", "średni", "7.5"),
                               reg_n, replace = TRUE),
  stringsAsFactors = FALSE
)

# Tab 7b: Dane do uratowania przez kategoryzację (n=12) — formularz kursu
fixable_data <- data.frame(
  id = 1:12,
  poziom = c("podstawowy", "podst.", "PODSTAWOWY",
             "średniozaawansowany", "średnio zaawans.", "średnio-zaawansowany",
             "zaawansowany", "zaawans.", "expert",
             "podstawowy", "śred. zaawans.", "Zaawansowany"),
  platnosc = c("przelew", "przel.", "przelew bankowy",
               "gotówka", "gotówka", "Gotówka",
               "karta", "karta kredytowa", "paypal",
               "przelew", "gotówka", "PRZELEW"),
  godziny_tyg = c("5", "ok. 5", "4-6h", "8", "dużo", "3h",
                  "10", "7-8h", "mało", "6", "5h", "9"),
  stringsAsFactors = FALSE
)
fixable_data_cat <- data.frame(
  id = 1:12,
  poziom_kat = c("podstawowy","podstawowy","podstawowy",
                 "średnio-zaaw.","średnio-zaaw.","średnio-zaaw.",
                 "zaawansowany","zaawansowany","zaawansowany",
                 "podstawowy","średnio-zaaw.","zaawansowany"),
  platnosc_kat = c("przelew","przelew","przelew",
                   "gotówka","gotówka","gotówka",
                   "karta","karta","karta",
                   "przelew","gotówka","przelew"),
  nauka_kat = c("średnie (4-6h)","średnie (4-6h)","średnie (4-6h)",
                "dużo (7h+)", NA, "mało (1-3h)",
                "dużo (7h+)","dużo (7h+)", NA,
                "średnie (4-6h)","średnie (4-6h)","dużo (7h+)"),
  stringsAsFactors = FALSE
)

# Tab 8: Badania laboratoryjne - bledy danych (n=150)
lab_n   <- 150
lab_wiek <- sample(22:77, lab_n, replace = TRUE)
lab_hem  <- round(pmax(10.5, pmin(19.0,
              15.8 - (lab_wiek - 22) * 0.045 + rnorm(lab_n, 0, 1.4))), 1)
lab_gluk <- round(pmax(60, pmin(180, rnorm(lab_n, 90, 20))), 0)
lab_cisc <- round(pmax(85, pmin(175, rnorm(lab_n, 122, 17))), 0)
lab_data <- data.frame(
  wiek        = lab_wiek,
  plec        = factor(sample(c("K", "M"), lab_n, replace = TRUE)),
  hemoglobina = lab_hem,
  glukoza     = lab_gluk,
  cisnienie   = lab_cisc,
  stringsAsFactors = FALSE
)
# Prawdziwy outlier (nie blad): pacjent z niekontrolowana cukrzyca
lab_data$glukoza[100] <- 310
# Bledy wprowadzania danych
lab_data$hemoglobina[3]  <- -14.2   # ujemna — niemozliwa
lab_data$hemoglobina[17] <- 1420    # brak przecinka (powinno byc 14.20)
lab_data$cisnienie[42]   <- -70     # ujemne cisnienie — niemozliwe
lab_data$glukoza[28]     <- 11000   # 3 zera za duzo (powinno byc 110)
lab_data$hemoglobina[55] <- 0       # 0 = blad kodowania braków
lab_data$wiek[71]        <- 108     # prawdopodobny blad wpisania

# W tym miejscu strumienia losowań powstawał dawniej zbiór kawiarni (szereg
# czasowy, usunięty z wykładu). Cztery losowania zostają, żeby ankieta studencka
# poniżej miała te same wartości co dotąd (liczby z niej padają w tekście rozdz. 9).
invisible(rnorm(245, 0, 10)); invisible(sample(245, round(0.13 * 245)))
invisible(rnorm(245, 0, 3.5)); invisible(sample(245, round(0.03 * 245)))

# Tab 9: Ankieta studencka - wzorcowa (n=150)
surv_n <- 150
surv_plec <- sample(c("Kobieta", "Mężczyzna"), surv_n, replace = TRUE, prob = c(0.55, 0.45))
survey_data <- data.frame(
  plec = factor(surv_plec),
  kierunek = factor(sample(c("Informatyka", "Biologia", "Psychologia", "Ekonomia"),
                           surv_n, replace = TRUE, prob = c(0.3, 0.2, 0.25, 0.25))),
  rok_studiow = factor(sample(1:5, surv_n, replace = TRUE, prob = c(0.3, 0.25, 0.2, 0.15, 0.1)),
                        levels = 1:5, ordered = TRUE),
  godziny_nauki = round(pmax(0, rnorm(surv_n, mean = 15, sd = 5)), 1),
  stres = round(pmin(10, pmax(1, rnorm(surv_n, mean = 5.5, sd = 2))), 0),
  srednia_ocen = round(pmin(5.0, pmax(2.0, rnorm(surv_n, mean = 3.8, sd = 0.6))), 2),
  liczba_kursow = sample(3:8, surv_n, replace = TRUE),
  stringsAsFactors = FALSE
)

# ============================================================================
# KATALOG PROBLEMOW - mini-zbiory demonstracyjne
# ============================================================================

# Problem 1: Za malo danych (n=6)
cat_small <- data.frame(
  id = 1:6,
  plec = c("K", "M", "K", "K", "M", "K"),
  wiek = c(21, 23, 20, 22, 24, 21),
  stres = c(7, 4, 8, 6, 3, 7),
  oceny = c(4.2, 3.5, 4.8, 3.9, 3.1, 4.0),
  stringsAsFactors = FALSE
)

# Problem 2: Brak zmiennosci
cat_novar <- data.frame(
  id = 1:12,
  zadowolenie = c(5, 5, 4, 5, 5, 5, 4, 5, 5, 5, 4, 5),
  wynagrodzenie = c(3200, 6800, 4500, 7200, 3800, 5500, 4100, 6200, 3600, 7500, 4800, 5100),
  staz = c(3.1, 3.0, 2.9, 3.2, 3.0, 3.1, 2.8, 3.0, 3.1, 3.0, 2.9, 3.2),
  dzial = c("IT","IT","IT","IT","IT","IT","IT","IT","IT","IT","IT","IT"),
  stringsAsFactors = FALSE
)

# Problem 3: Bledy i literowki
cat_errors <- data.frame(
  id = 1:12,
  cena = c(350000, 420000, 45, 510000, 280000, 390000,
           -300000, 470000, 5500000, 310000, 440000, 360000),
  powierzchnia = c(55, 72, 48, 85, 40, 64, 52, 78, 90, 1200, 68, 58),
  pokoje = c(2, 3, 2, 4, 1, 3, 2, 3, 42, 2, 3, 2),
  dzielnica = c("Mokotów","Wola","Praga","Śródmieście","Ursynów","Bielany",
                "Mokotów","Wola","Śródmieście","Praga","Mokotów","Ursynów"),
  stringsAsFactors = FALSE
)
cat_errors_clean <- data.frame(
  id = 1:12,
  cena = c(350000, 420000, 450000, 510000, 280000, 390000,
           300000, 470000, 550000, 310000, 440000, 360000),
  powierzchnia = c(55, 72, 48, 85, 40, 64, 52, 78, 90, 120, 68, 58),
  pokoje = c(2, 3, 2, 4, 1, 3, 2, 3, 4, 2, 3, 2),
  dzielnica = c("Mokotów","Wola","Praga","Śródmieście","Ursynów","Bielany",
                "Mokotów","Wola","Śródmieście","Praga","Mokotów","Ursynów"),
  stringsAsFactors = FALSE
)

# Problem 4: Zle zdefiniowane zmienne
cat_messy <- data.frame(
  id = 1:10,
  czas_nauki = c("dużo", "3-4h", "5", "cały dzień", "mało",
                 "ok. 2 godziny", "nie wiem", "3", "6h dziennie", "weekendy"),
  ocena_kursu = c("8/10", "dobrze", "4", "B+", "7.5",
                  "średnia", "9", "bardzo dobrze", "6/10", "słabo"),
  aktywnosc = c("tak", "nie", "czasami", "3 razy/tyg", "rzadko",
                "codziennie", "2x", "nie wiem", "tak", "nie"),
  stringsAsFactors = FALSE
)
cat_messy_clean <- data.frame(
  id = 1:10,
  czas_nauki_h = c(NA, 3.5, 5, NA, NA, 2, NA, 3, 6, NA),
  ocena_kursu_1_10 = c(8, NA, 4, NA, 7.5, NA, 9, NA, 6, NA),
  aktywnosc_razy_tyg = c(NA, 0, NA, 3, NA, 7, 2, NA, NA, 0),
  stringsAsFactors = FALSE
)

# Problem 5: Braki danych
cat_missing <- data.frame(
  id = 1:12,
  wiek = c(21, 23, NA, 22, 24, 21, NA, 25, 22, 20, NA, 23),
  stres = c(7, NA, 8, 6, NA, 7, 5, NA, 4, 8, 6, NA),
  oceny = c(4.2, 3.5, NA, 3.9, 3.1, NA, 4.5, 3.8, NA, 4.0, 3.6, NA),
  kierunek = c("Bio", NA, "Psych", "Ekon", "Info", "Bio", NA, "Info", "Psych", NA, "Ekon", "Bio"),
  stringsAsFactors = FALSE
)

# Problem 6: Brak niezaleznosci (uczniowie w klasach; podrecznik przypisany calej klasie)
local({
  set.seed(42)
  klasy <- c("A", "B", "C", "D", "E", "F")
  srednie_klas <- c(A = 55, B = 48, C = 64, D = 60, E = 78, F = 70)
  podrecznik_klas <- c(A = "nowy", B = "dotychczasowy", C = "nowy",
                       D = "dotychczasowy", E = "nowy", F = "dotychczasowy")
  n_w_klasie <- 20
  klasa <- rep(klasy, each = n_w_klasie)
  wynik <- round(pmax(0, pmin(100, srednie_klas[klasa] + rnorm(length(klasa), 0, 7))))
  cat_classes <<- data.frame(
    uczen = seq_along(klasa),
    klasa = klasa,
    podrecznik = unname(podrecznik_klas[klasa]),
    wynik = unname(wynik),
    stringsAsFactors = FALSE
  )
})
cat_classes_agg <- cat_classes |>
  dplyr::group_by(klasa, podrecznik) |>
  dplyr::summarise(
    sredni_wynik = round(mean(wynik), 1),
    n_uczniow = dplyr::n(),
    .groups = "drop"
  ) |>
  as.data.frame()

# Liczby do tekstu problemu 6 (liczone z danych, nie wpisywane ręcznie).
cat_classes_stats <- local({
  fmt_p <- function(p) if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)
  ss_total <- sum((cat_classes$wynik - mean(cat_classes$wynik))^2)
  ss_between <- sum(tapply(cat_classes$wynik, cat_classes$klasa,
                           function(x) length(x) * (mean(x) - mean(cat_classes$wynik))^2))
  by_book <- tapply(cat_classes$wynik, cat_classes$podrecznik, mean)
  list(
    n_students = nrow(cat_classes),
    n_classes = nrow(cat_classes_agg),
    mean_new = sprintf("%.1f", by_book[["nowy"]]),
    mean_old = sprintf("%.1f", by_book[["dotychczasowy"]]),
    class_min = sprintf("%.1f", min(cat_classes_agg$sredni_wynik)),
    class_max = sprintf("%.1f", max(cat_classes_agg$sredni_wynik)),
    share_between = sprintf("%.0f%%", 100 * ss_between / ss_total),
    p_students = fmt_p(rstatix::t_test(cat_classes, wynik ~ podrecznik)$p),
    p_classes = fmt_p(rstatix::t_test(cat_classes_agg, sredni_wynik ~ podrecznik)$p)
  )
})

# Problem 7: Zla struktura (pacjenci vs wizyty)
local({
  set.seed(123)
  n_pacjentow <- 30
  # Kazdy pacjent ma 3-6 wizyt (srednio 4) -> okolo 120 wizyt
  liczby_wizyt <- sample(3:6, n_pacjentow, replace = TRUE, prob = c(0.15, 0.35, 0.35, 0.15))
  plec_pacjenta <- sample(c("K", "M"), n_pacjentow, replace = TRUE, prob = c(0.55, 0.45))
  # Bazowe cisnienie pacjenta (kobiety nieco nizsze, ale z duzym rozrzutem)
  baseline <- ifelse(plec_pacjenta == "K", 128, 134) + round(rnorm(n_pacjentow, 0, 10))

  id_v <- integer(0); plec_v <- character(0); data_v <- as.Date(character(0)); cisn_v <- integer(0)
  for (i in seq_len(n_pacjentow)) {
    k <- liczby_wizyt[i]
    daty_wizyt <- sort(sample(seq(as.Date("2024-01-15"), as.Date("2024-09-30"), by = "day"), k))
    szum <- round(rnorm(k, 0, 5))
    cisnienia <- pmax(95, pmin(185, baseline[i] + szum))
    id_v <- c(id_v, rep(i, k))
    plec_v <- c(plec_v, rep(plec_pacjenta[i], k))
    data_v <- c(data_v, daty_wizyt)
    cisn_v <- c(cisn_v, cisnienia)
  }
  cat_patients_visits <<- data.frame(
    id_pacjenta = id_v,
    plec = plec_v,
    data_wizyty = data_v,
    cisnienie_skurczowe = cisn_v,
    stringsAsFactors = FALSE
  )
})
cat_patients_agg <- cat_patients_visits |>
  dplyr::group_by(id_pacjenta, plec) |>
  dplyr::summarise(
    srednie_cisnienie = round(mean(cisnienie_skurczowe), 1),
    n_wizyt = dplyr::n(),
    .groups = "drop"
  ) |>
  as.data.frame()

# ============================================================================
# FUNKCJE POMOCNICZE
# ============================================================================

# Safe as.numeric with error counting
safe_numeric <- function(x) {
  suppressWarnings(as.numeric(x))
}

# Round all numeric columns in a data.frame to n digits
round_df <- function(df, digits = 2) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) round(x, digits) else x
  })
  df
}

# ============================================================================
# TABELE V2
# ============================================================================

# Liczba miejsc po kropce potrzebna, żeby pokazać kolumnę bez zaokrąglania
# (maks. 3).
dd_decimals <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(0L)
  for (d in 0:2) {
    if (all(abs(x * 10^d - round(x * 10^d)) < 1e-8)) return(d)
  }
  3L
}

# Tabela surowych danych (lc_table v2). Typy kolumn z R, pierwsza kolumna jako
# nagłówek wiersza, typ zmiennej w drugiej linii nagłówka (types), braki jako
# szara kreska. n: liczba pokazanych wierszy (reszta opisana w notce).
# page_size: cały zbiór ze stronicowaniem w przeglądarce; wtedy n jest pomijane.
# cell_class: nazwana lista klucz kolumny → wektor klas (np. is-target).
dd_data_table <- function(df, types = NULL, n = NULL, cell_class = NULL,
                          label = "Podgląd danych", page_size = NULL) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  total <- nrow(df)
  if (is.null(page_size) && !is.null(n) && total > n) df <- utils::head(df, n)

  cols <- lapply(seq_along(df), function(i) {
    x <- df[[i]]
    num <- is.numeric(x)
    lc_col(names(df)[i], names(df)[i],
           type = if (i == 1) "row" else if (num) "num" else "text",
           digits = if (num) dd_decimals(x) else 0,
           sub = if (!is.null(types)) types[[i]])
  })

  classes <- lapply(names(df), function(key) {
    cls <- ifelse(is.na(df[[key]]), "is-dim", NA_character_)
    extra <- cell_class[[key]]
    if (!is.null(extra)) {
      extra <- utils::head(extra, nrow(df))
      cls <- ifelse(is.na(cls), extra,
                    ifelse(is.na(extra), cls, paste(cls, extra)))
    }
    cls
  })
  names(classes) <- names(df)
  classes <- Filter(function(cls) any(!is.na(cls)), classes)

  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) x else ifelse(is.na(x), "–", as.character(x))
  })

  lc_table(df, cols,
    cell_class = if (length(classes)) classes,
    scroll = TRUE, sticky_first = TRUE, label = label,
    page_size = page_size,
    note = if (nrow(df) < total) {
      sprintf("Pierwsze %d z %d obserwacji", nrow(df), total)
    }
  )
}
