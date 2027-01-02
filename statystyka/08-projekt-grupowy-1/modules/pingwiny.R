# ============================================================================
# PROJEKT O PINGWINACH PALMERA: dane i ryciny
# ============================================================================
#
# Zespół jest wymyślony, dane są prawdziwe: pełna, 17-kolumnowa wersja zbioru
# z pakietu palmerpenguins (penguins_raw). Poza sceną z obrony (scena „Pytanie z obrony”) nie
# podajemy wyników: zespół ich jeszcze nie zna, pokaże je „Projekt grupowy II”.

# --- Pytanie -------------------------------------------------------

# Pingwin w stylu prostych postaci z panels.R; base = linia ziemi, h = wysokość.
.pgw_bird <- function(x, base, h, cls = "") {
  w <- h * 0.44; r <- h * 0.17
  cy <- base - h * 0.40
  hy <- base - h + r
  paste0(
    sprintf('<ellipse class="pgw-foot" cx="%.1f" cy="%.1f" rx="%.1f" ry="%.1f"/>', x + c(-1, 1) * w * 0.22, base - 1, w * 0.17, h * 0.03) |> paste(collapse = ""),
    sprintf('<ellipse class="pgw-wing" cx="%.1f" cy="%.1f" rx="%.1f" ry="%.1f" transform="rotate(%d %.1f %.1f)"/>',
            x + c(-1, 1) * w * 0.50, cy, w * 0.11, h * 0.24, c(12, -12), x + c(-1, 1) * w * 0.50, cy) |> paste(collapse = ""),
    sprintf('<ellipse class="pgw-body %s" cx="%.1f" cy="%.1f" rx="%.1f" ry="%.1f"/>', cls, x, cy, w / 2, h * 0.40),
    sprintf('<circle class="pgw-body %s" cx="%.1f" cy="%.1f" r="%.1f"/>', cls, x, hy, r),
    sprintf('<ellipse class="pgw-belly" cx="%.1f" cy="%.1f" rx="%.1f" ry="%.1f"/>', x, cy + h * 0.05, w * 0.34, h * 0.29),
    sprintf('<circle class="pgw-eye" cx="%.1f" cy="%.1f" r="%.1f"/>', x + r * 0.35, hy - r * 0.15, r * 0.16),
    sprintf('<path class="pgw-bill" d="M%.1f %.1fL%.1f %.1fL%.1f %.1fZ"/>',
            x + r * 0.8, hy - r * 0.15, x + r * 1.9, hy + r * 0.2, x + r * 0.8, hy + r * 0.45)
  )
}

pgw_fig_question <- function(label, variant = "") figure_panel(label = label, width_mode = "text",
  title = "Pierwsze pytanie zespołu",
  if (nzchar(variant)) pg_bird_art(variant) else .sv_wrap_w("Zespół patrzy na trzy pingwiny różnej wielkości i pyta, czy Gentoo są najcięższe",
    .sv_group(c(60, 88, 116)),
    '<rect class="pg-sv-bub" x="38" y="22" width="200" height="30" rx="15"/>',
    .sv_text(138, 42, "Czy Gentoo są najcięższe?"),
    .pgw_bird(290, 132, 68), .pgw_bird(355, 132, 68), .pgw_bird(425, 132, 86, "is-hi"),
    .sv_text(290, 152, "Adelie"), .sv_text(355, 152, "Chinstrap"), .sv_text(425, 152, "Gentoo"))
)

# --- Zmienne w zbiorze ---------------------------------------------------

pgw_dict <- data.frame(
  grupa = c("Identyfikacja", "Miejsce", "Ptak", "Pomiary ciała", "Lęg", "Skład krwi", "Uwagi"),
  kolumny = c(
    "sezon badań, numer próby, oznaczenie ptaka",
    "region, wyspa",
    "gatunek, płeć, stadium",
    "masa, długość płetwy, długość dzioba, wysokość dzioba",
    "czy w gnieździe były dwa jaja, data pierwszego jaja",
    "zawartość izotopów azotu i węgla",
    "notatki badaczy"
  ),
  rola = c(
    "Rozpoznanie, które dwa ptaki są z jednego gniazda.",
    "Wyspa: predyktor. Region ma we wszystkich wierszach tę samą wartość, więc niczego nie wyjaśni.",
    "Gatunek i płeć: predyktory. Stadium, tak jak region, jest wszędzie takie samo.",
    "Masa: zmienna zależna. Długość płetwy i wysokość dzioba: predyktory. Długość dzioba: opis próby.",
    "Opis próby.",
    "Pośrednia informacja o pożywieniu. Zespół zostawia ją na później, bo nie umie jej jeszcze zinterpretować.",
    "Wyjaśniają, skąd wzięła się część braków."
  ),
  stringsAsFactors = FALSE
)

pgw_fig_dict <- function(label) figure_panel(label = label,
  title = "Siedemnaście zmiennych i ich rola w projekcie",
  lc_table(pgw_dict,
    cols = list(
      lc_col("grupa", "Grupa", "row"),
      lc_col("kolumny", "Zmienne", "text"),
      lc_col("rola", "Rola w projekcie", "text")
    ),
    narrow = "cards", prose = TRUE, label = "Zmienne w zbiorze pingwinów"
  )
)

# --- Cel, pytania, hipotezy -----------------------------------------

pgw_ladder <- c(
  "Pingwiny z Antarktydy",
  "Ustalić, jakie cechy pingwina i miejsca, w którym żyje, wiążą się z jego masą ciała",
  "Czy pingwiny z różnych wysp różnią się masą ciała?",
  "Średnia masa ciała pingwinów różni się między trzema wyspami"
)

pgw_hyp <- data.frame(
  h = c("H1. Średnia masa różni się między gatunkami.",
        "H2. Samce są cięższe od samic.",
        "H3. Pingwiny z dłuższymi płetwami są cięższe.",
        "H4. Pingwiny z wyższym dziobem są cięższe.",
        "H5. Średnia masa różni się między wyspami."),
  skad = c("W opisach gatunków Gentoo uchodzi za największy z tych trzech.",
           "U wielu gatunków zwierząt samce są większe.",
           "Większy ptak ma zwykle większe wszystkie części ciała.",
           "To samo rozumowanie co przy płetwie.",
           "Na każdej wyspie ptaki mogą mieć inny dostęp do pożywienia."),
  inne = c("Inne proporcje samców i samic w każdym gatunku.",
           "Inny udział samców w cięższych i lżejszych gatunkach.",
           "Długie płetwy mogą być cechą gatunku albo płci, a nie samej wielkości ptaka.",
           "Kształt dzioba może zależeć od gatunku i tego, co ptak je.",
           "Na wyspach mogą żyć różne gatunki."),
  stringsAsFactors = FALSE
)

pgw_fig_hyp <- function(label) figure_panel(label = label,
  title = "Pięć hipotez z uzasadnieniem i alternatywnym wyjaśnieniem",
  lc_table(pgw_hyp,
    cols = list(
      lc_col("h", "Hipoteza", "row"),
      lc_col("skad", "Skąd to przypuszczenie", "text"),
      lc_col("inne", "Co jeszcze może tłumaczyć taki wynik", "text")
    ),
    narrow = "cards", prose = TRUE, label = "Hipotezy zespołu od pingwinów"
  )
)

# --- Karta wypełniana pole po polu ----------------------------------------------

pgw_karta_values <- c(
  temat = "Jakie cechy pingwina i miejsca, w którym żyje, wiążą się z jego masą ciała.",
  zrodlo = "Pomiary zespołu Kristen Gorman ze stacji badawczej Palmer na Antarktydzie, 2007–2009. Dane udostępnione w pakiecie palmerpenguins (github.com/allisonhorst/palmerpenguins), licencja CC0.",
  jednostka = "Dorosły pingwin; 344 ptaki, po dwa z każdego ze 172 gniazd. Masę znamy dla 342 ptaków, płeć dla 333.",
  zmienne = "Zmienna zależna: masa ciała w gramach (ilościowa). Predyktory: gatunek i wyspa (jakościowe, po trzy kategorie), płeć (jakościowa, dwie kategorie), długość płetwy i wysokość dzioba w milimetrach (ilościowe). Opis próby: sezon badań, długość dzioba, liczba jaj w gnieździe.",
  pytania = "1. Czy gatunki różnią się masą ciała? 2. Czy samce są cięższe od samic? 3. Czy masa wiąże się z długością płetwy? 4. Czy masa wiąże się z wysokością dzioba? 5. Czy pingwiny z różnych wysp różnią się masą?",
  hipotezy = "H1: średnia masa różni się między gatunkami. H2: samce są cięższe od samic. H3: pingwiny z dłuższymi płetwami są cięższe. H4: pingwiny z wyższym dziobem są cięższe. H5: średnia masa różni się między wyspami.",
  plan = "H1, H2, H5: różnica masy między grupami, wykresy pudełkowe. H3, H4: związek dwóch zmiennych ilościowych, wykresy rozrzutu. Potem te same porównania w obrębie gatunku i płci, żeby sprawdzić alternatywne wyjaśnienia.",
  ograniczenia = "Brak wieku ptaków. Masa zmienia się w ciągu roku, a każdego ptaka zważono raz, w sezonie lęgowym. Ptaki z jednego gniazda mogą być do siebie podobne. Na wyspach żyją różne gatunki, więc trudno oddzielić znaczenie wyspy od znaczenia gatunku. Dane obserwacyjne: pokazują związki, a nie przyczyny."
)

# Rozdział, w którym zespół wypełnia pole.
pgw_karta_when <- c(temat = 3, zrodlo = 2, jednostka = 2, zmienne = 2,
                    pytania = 3, hipotezy = 3, plan = 4, ograniczenia = 4)

# Karta po rozdziale k: nowe pola w całości, wcześniejsze jako „gotowe”, reszta pusta.
pgw_karta <- function(k) {
  tags$dl(class = "pgw-karta", `aria-label` = sprintf("Karta projektu po rozdziale %d", k),
    lapply(names(pg_karta_fields), function(key) {
      state <- if (pgw_karta_when[[key]] == k) "is-new" else if (pgw_karta_when[[key]] < k) "is-done" else "is-empty"
      tags$div(class = paste("pgw-field", state),
        tags$dt(pg_karta_fields[[key]]),
        tags$dd(switch(state, "is-new" = pgw_karta_values[[key]],
                       "is-done" = "wypełnione wcześniej", "is-empty" = "jeszcze puste")))
    })
  )
}

# --- Wyspy i gatunki --------------------------------------------------------------

pgw_islands <- data.frame(
  wyspa = c("Biscoe", "Dream", "Torgersen"),
  adelie = c(44, 56, 52), chinstrap = c(0, 68, 0), gentoo = c(124, 0, 0)
)

pgw_fig_islands <- function(label, variant = "") figure_panel(label = label,
  title = "Liczba pingwinów każdego gatunku na trzech wyspach",
  if (nzchar(variant)) pg_island_ink(pgw_islands),
  lc_table(pgw_islands,
    cols = list(lc_col("wyspa", "Wyspa", "row"), lc_col("adelie", "Adelie"),
                lc_col("chinstrap", "Chinstrap"), lc_col("gentoo", "Gentoo")),
    label = "Gatunki na wyspach")
)

pgw_note_own_data <- function() lc_note("Uwaga",
  p("Zbiór o pingwinach jest jednym z najczęściej używanych w nauce
    statystyki. Dobrze pokazuje drogę projektu, ale do własnego projektu
    lepiej znaleźć dane, z których jeszcze da się dowiedzieć czegoś
    nowego.")
)
