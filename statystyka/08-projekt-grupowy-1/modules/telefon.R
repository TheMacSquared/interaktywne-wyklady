# ============================================================================
# PROJEKT O TELEFONIE I KONCENTRACJI: dane i ryciny (zbiór wymyślony)
# ============================================================================
#
# Ten sam eksperyment co w wykładzie o testowaniu hipotez: 80 studentów,
# 40 z telefonem w plecaku i 40 z telefonem na biurku, wynik testu 0–100.
# Tu dane leżą w dwóch tabelach: ankieta (wiersz = osoba) i serie testu
# (wiersz = seria, trzy na osobę).

tel_people <- data.frame(
  kod_osoby       = c("U01", "U02", "U03", "U04", "U05", "U06"),
  grupa           = c("plecak", "biurko", "biurko", "plecak", "biurko", "plecak"),
  wiek            = c(20, 21, 20, 23, 19, 22),
  plec            = c("K", "M", "K", "K", "M", "M"),
  kierunek        = c("geodezja", "informatyka", "biologia", "informatyka", "geodezja", "biologia"),
  sen_godziny     = c(7.5, 6, 8, 5.5, 7, 6.5),
  telefon_godziny = c(3.2, 5.1, 2.4, 4.6, 6.3, 3.8),
  powiadomienia   = c(60, 140, 35, 95, 210, 80),
  kawa_przed      = c("nie", "tak", "nie", "tak", "nie", "tak"),
  samoocena_1_5   = c(4, 3, 4, 2, 3, 4),
  stringsAsFactors = FALSE
)

tel_series <- data.frame(
  kod_osoby = rep(tel_people$kod_osoby, each = 3),
  seria     = rep(1:3, 6),
  wynik     = c(74, 77, 71,  58, 55, 61,  69, 66, 72,  63, 60, 57,  49, 53, 48,  70, 73, 76),
  bledy     = c(5, 4, 6,  9, 10, 8,  6, 7, 5,  8, 9, 10,  12, 11, 13,  6, 5, 4),
  stringsAsFactors = FALSE
)

tel_merged <- local({
  m <- stats::aggregate(cbind(wynik, bledy) ~ kod_osoby, tel_series, mean)
  names(m) <- c("kod_osoby", "sredni_wynik", "srednia_bledow")
  out <- merge(tel_people, m, by = "kod_osoby")
  stopifnot(nrow(out) == nrow(tel_people))
  out
})

.tel_people_cols <- list(
  lc_col("grupa", "grupa", "text"), lc_col("wiek", "wiek"), lc_col("plec", "plec", "text"),
  lc_col("kierunek", "kierunek", "text"), lc_col("sen_godziny", "sen_godziny", digits = 1),
  lc_col("telefon_godziny", "telefon_godziny", digits = 1), lc_col("powiadomienia", "powiadomienia"),
  lc_col("kawa_przed", "kawa_przed", "text"), lc_col("samoocena_1_5", "samoocena_1_5")
)
.tel_key <- list(lc_col("kod_osoby", "kod_osoby", "row"))

tel_fig_merge <- function(label, id = "tel_merge") figure_panel(label = label,
  title = "Od dwóch tabel do jednego zbioru",
  lc_toolbar(
    lc_segmented(id, "Tabela", choices = c(
      "Ankieta" = "ankieta", "Serie testu" = "serie", "Po połączeniu" = "polaczone"
    ), selected = "ankieta")
  ),
  lc_variants(id, list(
    ankieta = tagList(
      lc_table(tel_people, cols = c(.tel_key, .tel_people_cols), scroll = TRUE, sticky_first = TRUE,
               label = "Tabela z ankiety"),
      lc_caption("Tabela 1, sześć z 80 wierszy. Wiersz to osoba: grupa z losowania i odpowiedzi z ankiety.")
    ),
    serie = tagList(
      lc_table(tel_series[1:9, ], cols = c(.tel_key, list(
        lc_col("seria", "seria"), lc_col("wynik", "wynik"), lc_col("bledy", "bledy"))),
        label = "Tabela z seriami testu"),
      lc_caption("Tabela 2, dziewięć z 240 wierszy. Wiersz to jedna seria testu, więc każda osoba występuje trzy razy.")
    ),
    polaczone = tagList(
      lc_table(tel_merged, cols = c(.tel_key, .tel_people_cols, list(
        lc_col("sredni_wynik", "sredni_wynik", digits = 0), lc_col("srednia_bledow", "srednia_bledow", digits = 0))),
        scroll = TRUE, sticky_first = TRUE, label = "Zbiór po połączeniu"),
      lc_caption("Zbiór po połączeniu: wiersz to osoba, a trzy serie zastąpiła ich średnia. Zostaje 80 wierszy.")
    )
  ))
)

# Trzy możliwe jednostki obserwacji.
tel_levels <- list(
  seria = list(n = "240", rows = "seria testu",
    plus = "Widać, czy wynik zmienia się od pierwszej do trzeciej serii.",
    minus = "Trzy serie tej samej osoby są do siebie podobne, więc 240 wierszy nie daje trzy razy więcej informacji niż 80."),
  osoba = list(n = "80", rows = "osoba",
    plus = "Każda osoba występuje raz. Można pytać o grupę, sen i nawyki.",
    minus = "Znika różnica między seriami. Zostaje średni wynik osoby."),
  grupa = list(n = "2", rows = "grupa",
    plus = "Dwie średnie łatwo pokazać na slajdzie.",
    minus = "Z dwóch wierszy nie da się nic sprawdzić. Znika informacja o tym, jak bardzo różnią się osoby.")
)

tel_fig_levels <- function(label, id = "tel_level") figure_panel(label = label,
  title = "Trzy możliwe jednostki obserwacji",
  lc_toolbar(
    lc_segmented(id, "Wiersz to", choices = c(
      "Seria" = "seria", "Osoba" = "osoba", "Grupa" = "grupa"), selected = "seria")
  ),
  lc_variants(id, lapply(tel_levels, function(x) tagList(
    lc_readouts(
      lc_readout("wiersz to", x$rows),
      lc_readout("obserwacje (n)", x$n, color = upwr_accent)
    ),
    lc_note("Co zyskujemy", p(x$plus)),
    lc_note("Co tracimy", p(x$minus))
  )))
)

# Wyniki 12 osób w trzech seriach (dane wymyślone, stałe ziarno).
tel_dots <- local({
  set.seed(517)
  person <- rnorm(12, 66, 8)
  data.frame(id = rep(1:12, each = 3), wynik = rep(person, each = 3) + rnorm(36, 0, 3))
})

.tel_svg <- function(means) {
  d <- tel_dots
  m <- stats::aggregate(wynik ~ id, d, mean)
  pts <- if (means) data.frame(x = m$id, y = m$wynik, cls = "is-grp") else
    data.frame(x = d$id, y = d$wynik, cls = "is-pop")
  pg_scatter_svg(pts, xlim = c(0.4, 12.6), ylim = c(30, 100), xticks = 1:12, yticks = seq(40, 100, 20),
    xlab = "osoba", ylab = "wynik testu (0–100)", r = 5,
    aria = if (means) "Średni wynik każdej z dwunastu osób" else
      "Trzy wyniki każdej z dwunastu osób; wyniki tej samej osoby leżą blisko siebie")
}

tel_fig_series <- function(label, id = "tel_series_steps") figure_panel(label = label, width_mode = "text",
  title = "Trzy serie testu u tej samej osoby",
  lc_step_widget(id,
    steps = c("Wszystkie serie", "Średnia osoby"),
    body = tags$div(class = "pg-cstack",
      tags$div(class = "pg-s1", .tel_svg(FALSE)),
      tags$div(class = "pg-s2", .tel_svg(TRUE))),
    texts = list(
      "Dwanaście osób, po trzy serie. Wyniki tej samej osoby leżą blisko siebie: gdy znamy jeden, dwa pozostałe niewiele dodają.",
      "Po uśrednieniu każda osoba to jeden punkt. Zbiór jest mniejszy, ale wiersze są od siebie niezależne."
    )
  ),
  lc_caption("Dane wymyślone.")
)

tel_dictionary <- data.frame(
  grupa = c("Identyfikacja", "Eksperyment", "Osoba", "Nawyki i forma dnia", "Test koncentracji"),
  kolumny = c("kod_osoby", "grupa", "wiek, plec, kierunek, samoocena_1_5",
              "telefon_godziny, powiadomienia, sen_godziny, kawa_przed", "seria, wynik, bledy"),
  opis = c(
    "Kod nadany przez prowadzących badanie, ten sam w obu tabelach.",
    "Wylosowane miejsce telefonu: plecak albo biurko.",
    "Wiek, płeć, kierunek studiów, ocena własnej koncentracji (1–5).",
    "Czas korzystania z telefonu i liczba powiadomień w ciągu dnia, długość snu przed testem, czy osoba piła kawę.",
    "Numer serii (1–3), wynik od 0 do 100 i liczba błędów w serii."
  ),
  rola = c(
    "Klucz do połączenia tabel.",
    "Predyktor (H1 i H4).",
    "Opis próby.",
    "Czas w telefonie i sen: predyktory (H2–H4). Pozostałe: opis próby.",
    "Wynik: zmienna zależna, po ustaleniu, co jest wierszem."
  ),
  stringsAsFactors = FALSE
)

tel_fig_dict <- function(label) figure_panel(label = label,
  title = "Zmienne w obu tabelach i ich rola w projekcie",
  lc_table(tel_dictionary,
    cols = list(
      lc_col("grupa", "Grupa", "row"),
      lc_col("kolumny", "Kolumny", "text"),
      lc_col("opis", "Co opisują", "text"),
      lc_col("rola", "Rola w projekcie", "text")
    ),
    narrow = "cards", prose = TRUE, label = "Słownik zmiennych"
  )
)

tel_karta <- function() pg_karta(c(
  temat        = "Od czego zależy koncentracja studentów: czy wiąże się z położeniem telefonu, nawykami i snem.",
  zrodlo       = "Dwie zanonimizowane tabele z eksperymentu na uczelni: ankieta i wyniki testu (zbiór wymyślony na potrzeby wykładu, inspirowany badaniem Ward i in., 2017).",
  jednostka    = "Osoba; 80 studentów, po 40 w każdej grupie. Trzy serie testu zastąpione średnią.",
  zmienne      = "Zmienna zależna: średni wynik testu koncentracji (ilościowa, 0–100). Predyktory: grupa (jakościowa: plecak albo biurko), czas korzystania z telefonu i długość snu w godzinach (ilościowe). Opis próby: wiek, płeć, kierunek, liczba powiadomień, kawa przed testem, samoocena koncentracji.",
  pytania      = "1. Czy telefon na biurku obniża wynik testu? 2. Czy osoby dłużej korzystające z telefonu mają niższe wyniki? 3. Czy osoby, które dłużej spały, mają wyższe wyniki? 4. Czy telefon na biurku bardziej przeszkadza osobom, które dużo z niego korzystają?",
  hipotezy     = "H1: średni wynik jest niższy w grupie z telefonem na biurku. H2: dłuższe korzystanie z telefonu współwystępuje z niższym wynikiem. H3: dłuższy sen współwystępuje z wyższym wynikiem. H4: różnica między grupami jest większa u osób, które dużo korzystają z telefonu.",
  plan         = "H1: różnica między dwiema grupami, wykres pudełkowy. H2, H3: związek dwóch zmiennych ilościowych, wykresy rozrzutu. H4: różnica między grupami osobno dla osób, które korzystają z telefonu krótko i długo.",
  ograniczenia = "Studenci jednej uczelni. Sen i czas w telefonie są deklarowane. Losowano tylko położenie telefonu, więc związki ze snem i nawykami nie pokazują przyczyn. Po podziale w H4 grupy są małe."
), label = "Karta projektu: telefon a koncentracja")

# --- Pomysł zespołu ----------------------------------------------------------------

.tel_desk <- function(x, base, phone) {
  paste0(
    sprintf('<path class="tel-desk" d="M%.0f %.0fh84M%.0f %.0fv34M%.0f %.0fv34"/>', x - 42, base - 34, x - 34, base - 34, x + 34, base - 34),
    .sv_person(x, base - 36, 44, 17, if (phone) "is-actor" else ""),
    if (phone) sprintf('<rect class="tel-phone" x="%.0f" y="%.0f" width="20" height="6" rx="2"/>', x + 16, base - 41)
    else sprintf('<path class="tel-bag" d="M%.0f %.0fq0 -8 8 -8q8 0 8 8"/><rect class="tel-bag" x="%.0f" y="%.0f" width="24" height="24" rx="6"/>',
                 x + 50, base - 24, x + 46, base - 24)
  )
}

tel_fig_question <- function(label) figure_panel(label = label, width_mode = "text",
  title = "Pierwsze pytanie zespołu",
  .sv_wrap_w("Zespół patrzy na studenta z telefonem na biurku i studenta z telefonem w plecaku i pyta, czy telefon przeszkadza w skupieniu",
    .sv_group(c(60, 88, 116)),
    '<rect class="pg-sv-bub" x="22" y="22" width="226" height="30" rx="15"/>',
    .sv_text(135, 42, "Czy telefon obok przeszkadza?"),
    .tel_desk(300, 132, TRUE), .tel_desk(400, 132, FALSE),
    .sv_text(300, 152, "na biurku"), .sv_text(400, 152, "w plecaku"))
)

# --- Kłopot z danymi: dwie tabele (wspólny dla obu układów) ---------------------------

tel_problem <- function(k) tagList(
  lc_p("Zespół dostał dwie tabele. W pierwszej wiersz to osoba, w drugiej
    pojedyncza seria testu, a każdy pisał trzy serie. Do analizy potrzebna
    jest jedna tabela, więc najpierw trzeba zdecydować, co będzie jej
    wierszem."),
  tel_fig_levels(ryc(k)),
  lc_p("Trzy serie tej samej osoby są do siebie podobne. Kto dobrze wypadł
    w pierwszej, zwykle dobrze wypada w pozostałych."),
  tel_fig_series(ryc(k))
)

tel_decision <- function(k) tagList(
  lc_p("Pytania zespołu dotyczą osób, więc wierszem zostaje osoba. Trzy serie
    zastępuje ich średnia. Dopiero wtedy zespół łączy obie tabele po kodzie
    osoby."),
  tel_fig_merge(ryc(k)),
  tags$ol(
    tags$li(b_("Wspólny klucz."), " Kod osoby jest w obu tabelach i w obu znaczy to samo."),
    tags$li(b_("Łączenie."), " Do ankiety dołączamy średni wynik testu. Osoba bez wyniku zostaje w zbiorze z brakiem danych, zamiast zniknąć bez śladu."),
    tags$li(b_("Kontrola."), " Po połączeniu wierszy powinno być tyle, ile osób w ankiecie, czyli 80.")
  ),
  lc_warn("Pułapka",
    "Gdyby połączyć tabele bez uśredniania, każda osoba pojawiłaby się trzy
     razy, a jej wiek i sen policzylibyśmy potrójnie. Zbiór miałby 240
     wierszy, ale nadal opisywałby 80 osób."
  )
)
