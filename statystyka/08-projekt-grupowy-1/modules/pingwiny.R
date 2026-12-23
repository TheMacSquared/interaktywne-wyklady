# ============================================================================
# STUDIUM PRZYPADKU: PINGWINY PALMERA (kroki zespołu na końcu rozdziałów 1–4)
# ============================================================================
#
# Zespół jest wymyślony, dane są prawdziwe: pełna, 17-kolumnowa wersja zbioru
# z pakietu palmerpenguins (penguins_raw). Zespół nie zna jeszcze wyników,
# więc w tej części nie podajemy żadnych średnich ani zależności.
#
#   pgw_fig_question  Ryc. 1.4  Pierwsze pytanie i pytanie ogólne   kadry
#   pgw_fig_criteria  Ryc. 2.8  Cztery pytania o zbiór              karty
#   pgw_fig_dict      Ryc. 2.9  Zmienne i ich rola                  tabela
#   pgw_karta(2)      Ryc. 2.10 Karta po rozdziale 2
#   pgw_fig_ladder    Ryc. 3.3  Od obszaru do hipotezy              schemat
#   pgw_fig_hyp       Ryc. 3.4  Hipotezy i ich uzasadnienie         tabela
#   pgw_karta(3)      Ryc. 3.5  Karta po rozdziale 3
#   pgw_karta(4)      Ryc. 4.3  Gotowa karta

# --- Rozdział 1: pytanie -------------------------------------------------------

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

pgw_factors <- c("gatunek", "płeć", "budowa ciała", "wyspa, na której żyje",
                 "pożywienie", "wiek", "moment sezonu lęgowego")

pgw_fig_question <- figure_panel(label = "Ryc. 1.4", width_mode = "text",
  title = "Pingwiny Palmera, od pierwszego pytania do pytania ogólnego",
  lc_step_widget("pgw_question",
    steps = c("Pierwsze pytanie", "Pytanie ogólne"),
    body = tags$div(class = "pg-ans",
      .sv_wrap_w("Zespół patrzy na trzy pingwiny różnej wielkości i pyta, czy Gentoo są najcięższe",
        .sv_group(c(60, 88, 116)),
        '<rect class="pg-sv-bub" x="38" y="22" width="200" height="30" rx="15"/>',
        .sv_text(138, 42, "Czy Gentoo są najcięższe?"),
        .pgw_bird(290, 132, 68), .pgw_bird(355, 132, 68), .pgw_bird(425, 132, 86, "is-hi"),
        .sv_text(290, 152, "Adelie"), .sv_text(355, 152, "Chinstrap"), .sv_text(425, 152, "Gentoo")),
      tags$div(class = "pg-factors pg-f2",
        tags$span(class = "pg-factors-q", "Od czego zależy, ile waży pingwin?"),
        tags$div(class = "pg-factors-list",
          lapply(pgw_factors, function(f)
            tags$span(class = paste("pg-factor", if (f == "gatunek") "is-hi"), f)))
      )
    ),
    texts = list(
      "Zespół czyta, że Gentoo to największy z trzech gatunków, i chce to sprawdzić na danych.",
      "Na to pytanie odpowie jedno porównanie. Dlatego zespół pyta szerzej i spisuje wszystko, co może mieć związek z masą, zanim zajrzy do danych."
    )
  )
)

# --- Rozdział 2: ocena zbioru ---------------------------------------------------

pgw_fig_criteria <- figure_panel(label = "Ryc. 2.8", width_mode = "text",
  title = "Cztery pytania o zbiór pingwinów",
  pg_cards(list(
    list(head = "Skąd jest?", q = "badacze ze stacji Palmer na Antarktydzie, lata 2007–2009",
         ex = "opis metody w artykule, licencja CC0", color = "indygo"),
    list(head = "Co jest wierszem?", q = "jeden pingwin; 344 wiersze",
         ex = "po dwa ptaki z gniazda", color = "niebo"),
    list(head = "Czy mierzy to, o co pytam?", q = "masa w gramach, gatunek, płeć, wyspa, wymiary ciała",
         ex = "nie ma wieku", color = "szalwia"),
    list(head = "Ile pracy?", q = "jedna gotowa tabela z opisem zmiennych",
         ex = "niewiele", color = "terakota")
  ), cols = 4)
)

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

pgw_fig_dict <- figure_panel(label = "Ryc. 2.9",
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

# --- Rozdział 3: cel, pytania, hipotezy -----------------------------------------

pgw_fig_ladder <- figure_panel(label = "Ryc. 3.3", width_mode = "text",
  title = "Pingwiny Palmera na czterech poziomach ogólności",
  .pg_ladder(c(
    "Pingwiny z Antarktydy",
    "Ustalić, jakie cechy pingwina i miejsca, w którym żyje, wiążą się z jego masą ciała",
    "Czy pingwiny z różnych wysp różnią się masą ciała?",
    "Średnia masa ciała pingwinów różni się między trzema wyspami"
  ))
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

pgw_fig_hyp <- figure_panel(label = "Ryc. 3.4",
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
  ograniczenia = "Brak wieku ptaków. Masa zmienia się w ciągu roku, a każdego ptaka zważono raz, w sezonie lęgowym. Ptaki z jednego gniazda mogą być do siebie podobne. Na wyspach mogą żyć różne gatunki, a wtedy trudno je od siebie oddzielić. Dane obserwacyjne: pokazują związki, a nie przyczyny."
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

# --- Sekcje dołączane na końcu rozdziałów ---------------------------------------

pgw_ch1 <- tagList(
  lc_h2("ch1-pingwiny", "Studium przypadku, pingwiny Palmera"),
  lc_p("Żeby zobaczyć, jak taki projekt powstaje, będziemy śledzić jeden
    zespół od pierwszego pomysłu do wniosku. Zespół jest wymyślony, ale dane
    są prawdziwe: to pomiary pingwinów z Antarktydy, które znamy z wykładu
    o regresji. Na końcu tego i trzech następnych rozdziałów zespół robi
    krok, o którym była mowa, i wypełnia kolejne pola karty. Analizę
    i wniosek pokaże wykład „Projekt grupowy II”."),
  lc_p("Jedna osoba w zespole od lat obserwuje ptaki. W opisie trzech
    gatunków pingwinów znajduje zdanie, że Gentoo jest z nich największy.
    Od tego zaczyna się projekt."),
  pgw_fig_question,
  lc_p("Zespół ma temat i pytanie, ale karta jest jeszcze pusta. Nie
    wiadomo, czy istnieją dane, które pozwolą sprawdzić choć część
    z wypisanych czynników.")
)

pgw_ch2 <- tagList(
  lc_h2("ch2-pingwiny", "Pingwiny Palmera, ocena zbioru"),
  lc_p("Zespół od pingwinów idzie pierwszą drogą: ma pytanie i szuka do niego
    danych. Trafia na pomiary ze stacji badawczej Palmer. Zanim wpisze zbiór
    do karty, odpowiada na cztery pytania z Ryc. 2.6."),
  pgw_fig_criteria,
  lc_p("Odpowiedzi są dobre, ale nie idealne. W zbiorze nie ma wieku, więc
    tego czynnika zespół nie sprawdzi. Dwa ptaki z jednego gniazda mogą być
    do siebie podobne, co trzeba będzie zapisać w ograniczeniach."),
  lc_p("Potem zespół przegląda wszystkie zmienne i ustala, do czego każda
    może posłużyć."),
  pgw_fig_dict,
  lc_p("Z siedemnastu zmiennych do hipotez trafi sześć. To zwykła proporcja:
    część kolumn porządkuje zbiór, część opisuje próbę, a dwie mają we
    wszystkich wierszach tę samą wartość. Zmienna, która się nie zmienia,
    nie może niczego wyjaśnić."),
  lc_p("Po tym kroku zespół wypełnia w karcie trzy pola."),
  figure_panel(label = "Ryc. 2.10", title = "Karta projektu po wyborze zbioru", pgw_karta(2)),
  lc_note("Uwaga",
    p("Zbiór o pingwinach jest jednym z najczęściej używanych w nauce
      statystyki. Dobrze pokazuje drogę projektu, ale do własnego projektu
      lepiej znaleźć dane, z których jeszcze da się dowiedzieć czegoś
      nowego."))
)

pgw_ch3 <- tagList(
  lc_h2("ch3-pingwiny", "Pingwiny Palmera, od celu do hipotez"),
  lc_p("Zespół ma już temat i zbiór. Teraz schodzi po drabinie z Ryc. 3.1:
    od obszaru, przez cel, do pytań i hipotez. Rycina pokazuje tę drogę
    dla jednego z pytań, o wyspę."),
  pgw_fig_ladder,
  lc_p("Tak samo powstają pozostałe hipotezy. Każda bierze się z czegoś, co
    zespół wie albo podejrzewa o pingwinach, i do każdej od razu dopisuje,
    co jeszcze mogłoby dać taki sam wynik."),
  pgw_fig_hyp,
  lc_p("Trzy hipotezy mają kierunek, a dwie nie. O gatunkach zespół sądzi, że
    się różnią, ale o Adelie i Chinstrap nic nie wie. O wyspach wie jeszcze
    mniej, więc zapisuje tylko, że spodziewa się różnicy."),
  lc_p("W ostatniej kolumnie powtarzają się gatunek i płeć. Zespół jeszcze nic
    nie policzył, a już wie, że pięciu porównań nie będzie można czytać
    osobno."),
  figure_panel(label = "Ryc. 3.5", title = "Karta projektu po zapisaniu hipotez", pgw_karta(3))
)

pgw_ch4 <- tagList(
  lc_h2("ch4-pingwiny", "Pingwiny Palmera, plan i gotowa karta"),
  lc_p("Zespołowi zostały dwa pola. Plan wynika z typów zmiennych. Gatunek,
    płeć i wyspa dzielą ptaki na grupy, więc porównujemy masę między grupami.
    Długość płetwy i wysokość dzioba są ilościowe, więc patrzymy na ich
    związek z masą. Potem zespół chce powtórzyć porównania wśród ptaków tego
    samego gatunku i tej samej płci, bo to one wracały w alternatywnych
    wyjaśnieniach."),
  figure_panel(label = "Ryc. 4.3", title = "Gotowa karta projektu o pingwinach",
    pg_karta(pgw_karta_values, label = "Karta projektu: pingwiny Palmera")),
  lc_p("Karta mieści się na jednej stronie i nie zawiera żadnego wyniku. Od
    pytania, czy Gentoo są najcięższe, zespół doszedł do pięciu hipotez
    o tym, z czym wiąże się masa pingwina. Z tą kartą wróci w wykładzie
    „Projekt grupowy II”, gdzie sprawdzi, które z nich się utrzymają.")
)
