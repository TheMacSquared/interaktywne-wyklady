# ============================================================================
# PANELE NARRACYJNE WYKŁADU 11 (PUNKTY-STOP-PROPOZYCJA.md)
# ============================================================================
#
# Panele bez liczenia w przeglądarce: kadry przez lc_step_widget() z odsłanianiem
# w CSS (modules/panels.css), przełączniki lc_segmented() + lc_variants(),
# wykresy jako statyczny SVG składany w R z danych wymyślonych (ziarno stałe).
#
#   pg_fig_defense   Ryc. 1.1  Obrona projektu                    kadr otwierający (P1)
#   pg_fig_answers   Ryc. 2.1  Jedno pytanie, dwie odpowiedzi      kadry, powrót sceny (P3)
#   pg_fig_topic     Ryc. 2.2  Pytania przed wyborem tematu        lista (P4)
#   pg_fig_routes    Ryc. 2.3  Dwie drogi do tematu                dwa slajdy z ogólną narracją (P4a)
#   pg_fig_sources   Ryc. 2.4  Ile pracy dzieli źródło od analizy  zestawienie (P5)
#   pg_fig_criteria  Ryc. 2.6  Cztery pytania o zbiór              karty (P6)
#   pg_fig_prep      Ryc. 2.8  Folder projektu                     kadry (P6a)
#   pg_fig_ladder    Ryc. 3.1  Drabina ogólności                   schemat z przełącznikiem (P7)
#   pg_fig_plan      Ryc. 4.2  Od hipotezy do planu                kadry z wykresem (P9)
#   pg_fig_season    Ryc. 6.3  Temperatura, pora roku, kalendarz   kadry z wykresem (P14)

# --- Wspólne klocki ------------------------------------------------------------
# Kolor panelu: nazwa z palety kategorii (szalwia, indygo…), „accent” albo kolor CSS.
.pg_color <- function(x) {
  if (x %in% names(upwr_cat)) return(sprintf("var(--upwr-cat-%s, %s)", x, upwr_cat[[x]]))
  if (identical(x, "accent")) return(sprintf("var(--upwr-accent, %s)", upwr_accent))
  .lc_css_color(x)
}


# Karty-hasła: lista list(head, q, ex) albo list(head, q, ex, color).
pg_cards <- function(cards, cols = length(cards)) {
  tags$div(class = "pg-cards", style = sprintf("--pg-cols:%d;", cols),
    lapply(seq_along(cards), function(i) {
      cd <- cards[[i]]
      col <- cd$color %||% "accent"
      tags$div(class = "pg-card", style = paste0("--pg-c:", .pg_color(col), ";"),
        tags$span(class = "pg-card-n", i),
        tags$span(class = "pg-card-h", cd$head),
        if (!is.null(cd$q)) tags$span(class = "pg-card-q", cd$q),
        if (!is.null(cd$ex)) tags$span(class = "pg-card-ex", cd$ex)
      )
    })
  )
}

# Wykres rozrzutu jako SVG. pts: data.frame(x, y, cls); lines: lista list(x1, y1, x2, y2, cls);
# labels: lista list(x, y, text, cls, anchor). Współrzędne danych przeliczane na piksele.
pg_scatter_svg <- function(pts, xlim, ylim, xticks, yticks, xlab, ylab, aria,
                           lines = list(), labels = list(), r = 4.2) {
  W <- 640; H <- 330; L <- 64; R <- 18; T <- 18; B <- 52
  sx <- function(x) L + (x - xlim[1]) / diff(xlim) * (W - L - R)
  sy <- function(y) H - B - (y - ylim[1]) / diff(ylim) * (H - T - B)
  axis <- c(
    sprintf('<line class="pg-ax" x1="%d" x2="%d" y1="%d" y2="%d"/>', L, W - R, H - B, H - B),
    sprintf('<line class="pg-ax" x1="%d" x2="%d" y1="%d" y2="%d"/>', L, L, T, H - B),
    sprintf('<line class="pg-grid" x1="%d" x2="%d" y1="%.1f" y2="%.1f"/>', L, W - R, sy(yticks), sy(yticks)),
    sprintf('<text class="pg-tick" x="%.1f" y="%d" text-anchor="middle">%s</text>', sx(xticks), H - B + 20, sub("^-", "−", trimws(format(xticks, big.mark = " ")))),
    sprintf('<text class="pg-tick" x="%d" y="%.1f" text-anchor="end">%s</text>', L - 8, sy(yticks) + 5, sub("^-", "−", trimws(format(yticks, big.mark = " ")))),
    sprintf('<text class="pg-axlab" x="%.1f" y="%d" text-anchor="middle">%s</text>', (L + W - R) / 2, H - 8, xlab),
    sprintf('<text class="pg-axlab" x="%d" y="%d" text-anchor="start">%s</text>', L + 6, T + 12, ylab)
  )
  dots <- sprintf('<circle class="pg-pt %s" cx="%.1f" cy="%.1f" r="%.1f"/>', pts$cls, sx(pts$x), sy(pts$y), r)
  ln <- vapply(lines, function(l) sprintf('<line class="pg-fit %s" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>',
    l$cls, sx(l$x1), sy(l$y1), sx(l$x2), sy(l$y2)), character(1))
  lb <- vapply(labels, function(l) sprintf('<text class="pg-lab %s" x="%.1f" y="%.1f" text-anchor="%s">%s</text>',
    l$cls, sx(l$x), sy(l$y), l$anchor %||% "start", l$text), character(1))
  HTML(paste0('<svg class="pg-scatter" viewBox="0 0 ', W, ' ', H, '" role="img" aria-label="', aria, '">',
    paste(c(axis, dots, ln, lb), collapse = ""), '</svg>'))
}

# Prosta MNK jako odcinek nad zakresem x.
.pg_fit_line <- function(x, y, cls, xr = range(x)) {
  b <- stats::coef(stats::lm(y ~ x))
  list(x1 = xr[1], y1 = b[1] + b[2] * xr[1], x2 = xr[2], y2 = b[1] + b[2] * xr[2], cls = cls)
}

# --- P1, Ryc. 1.1: obrona projektu (kadr otwierający) ---------------------------

.pg_defense_slide <- function() {
  tags$div(class = "pg-slide",
    tags$span(class = "pg-slide-k", "Slajd 7 · grupa 3"),
    tags$span(class = "pg-slide-t", "Dni z opadem: o ile mniej przejazdów?"),
    tags$div(class = "pg-bars",
      tags$div(class = "pg-bar-row",
        tags$span(class = "pg-bar-l", "dni robocze"),
        tags$span(class = "pg-bar", tags$i(style = "width:34%;")),
        tags$span(class = "pg-bar-v", "−17%")),
      tags$div(class = "pg-bar-row is-hi",
        tags$span(class = "pg-bar-l", "weekendy"),
        tags$span(class = "pg-bar", tags$i(style = "width:76%;")),
        tags$span(class = "pg-bar-v", "−38%"))
    ),
    tags$span(class = "pg-slide-s", "test Manna-Whitneya, p < 0.01")
  )
}

.pg_bubble <- function(who, text, cls = "") {
  tags$div(class = paste("pg-bubble", cls),
    tags$span(class = "pg-bubble-w", who),
    tags$span(class = "pg-bubble-t", text))
}

pg_defense_question <- "„Dlaczego w weekendy deszcz zniechęca bardziej niż we wtorek?”"

pg_fig_defense <- figure_panel(label = "Ryc. 1.1", width_mode = "text",
  title = "Ostatnie zajęcia: obrona projektu",
  tags$div(class = "pg-scene",
    .pg_defense_slide(),
    .pg_bubble("Prowadzący", pg_defense_question, "is-teacher")
  ),
  lc_caption("Jak odpowiedziałaby na to pytanie wasza grupa? Wrócimy do niego w rozdziale 2. Dane na slajdzie są wymyślone.")
)

# --- P3, Ryc. 2.1: jedno pytanie, dwie odpowiedzi (kadry) ----------------------

pg_fig_answers <- figure_panel(label = "Ryc. 2.1", width_mode = "text",
  title = "Jedno pytanie, dwie odpowiedzi",
  lc_step_widget("pg_answers",
    steps = c("Pytanie", "Grupa A", "Grupa B", "Co je różni"),
    body = tags$div(class = "pg-ans",
      .pg_bubble("Prowadzący", pg_defense_question, "is-teacher"),
      tags$div(class = "pg-ans-row",
        tags$div(class = "pg-ans-col pg-f2",
          .pg_bubble("Grupa A", "„Tak wyszło w danych. Różnica jest istotna, p < 0.01.”", "is-a"),
          tags$span(class = "pg-ans-tag pg-f4", "powtarza wynik")),
        tags$div(class = "pg-ans-col pg-f3",
          .pg_bubble("Grupa B", "„W tygodniu rower to dojazd do pracy: jedzie się mimo deszczu. W weekend jedzie się dla przyjemności, a deszcz ją odbiera. Sprawdzilibyśmy to na licznikach przy trasach rekreacyjnych.”", "is-b"),
          tags$span(class = "pg-ans-tag pg-f4", "wyjaśnia, proponuje następny krok"))
      )
    ),
    texts = list(
      "Pytanie z obrony z rozdziału 1. Obie grupy policzyły to samo i dostały ten sam wynik.",
      "Grupa A wybrała zbiór, bo nadawał się do analizy. Odpowiada tym, co już jest na slajdzie.",
      "Grupa B jeździ na rowerach. Zna zjawisko, więc ma mechanizm, alternatywę i pomysł na sprawdzenie.",
      "Różnicy nie zrobił test ani zbiór, tylko zrozumienie tematu."
    )
  )
)

# --- P4, Ryc. 2.2: pytania przed wyborem tematu (lista na rzutnik) -------------

pg_topic_questions <- list(
  list(head = "Zainteresowania", color = "indygo",
       text = "Co naprawdę interesuje członków zespołu, na studiach albo poza nimi: przedmiot, który was wciągnął, sport, muzyka, gry, praca, wolontariat, region, z którego pochodzicie?"),
  list(head = "Wiedza", color = "niebo",
       text = "Gdzie macie wiedzę, której nie ma przeciętna osoba?"),
  list(head = "Spór", color = "szalwia",
       text = "O czym spieracie się ze znajomymi i jakie popularne przekonanie chcielibyście sprawdzić?"),
  list(head = "Rozmowa bez danych", color = "bursztyn",
       text = "Czy potrafilibyście przez dziesięć minut rozmawiać o tym zjawisku, zanim zobaczycie jakiekolwiek dane?")
)

pg_fig_topic <- figure_panel(label = "Ryc. 2.2", width_mode = "text",
  title = "Pytania przed wyborem tematu",
  tags$ol(class = "pg-qlist",
    lapply(seq_along(pg_topic_questions), function(i) {
      q <- pg_topic_questions[[i]]
      tags$li(class = "pg-q", style = paste0("--pg-c:", .pg_color(q$color), ";"),
        tags$span(class = "pg-q-n", i),
        tags$div(class = "pg-q-b",
          tags$span(class = "pg-q-h", q$head),
          tags$span(class = "pg-q-t", q$text)))
    })
  )
)

# --- P4a, Ryc. 2.3: dwie drogi do tematu (dwa slajdy z historiami) -----------

# Proste ilustracje: statyczny SVG w stylu postaci z wykładu 04
# (głowa-koło, tułów-zaokrąglony prostokąt, kolory z palety kategorii).
.sv <- function(...) paste0(...)
.sv_person <- function(x, base, h = 46, w = 16, cls = "") {
  r <- w * 0.36
  .sv(sprintf('<circle class="pg-sv-man %s" cx="%.1f" cy="%.1f" r="%.1f"/>', cls, x, base - h + r, r),
      sprintf('<rect class="pg-sv-man %s" x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="%.1f"/>',
              cls, x - w / 2, base - h + 2 * r + 1, w, h - 2 * r - 1, w * 0.3))
}
.sv_bubble <- function(x, y, txt, w = 22, cls = "") {
  .sv(sprintf('<rect class="pg-sv-bub %s" x="%.1f" y="%.1f" width="%.1f" height="18" rx="9"/>', cls, x - w / 2, y - 13, w),
      sprintf('<text class="pg-sv-bubt" x="%.1f" y="%.1f" text-anchor="middle">%s</text>', x, y, txt))
}
.sv_text <- function(x, y, txt, anchor = "middle", cls = "") {
  sprintf('<text class="pg-sv-t %s" x="%.1f" y="%.1f" text-anchor="%s">%s</text>', cls, x, y, anchor, txt)
}
.sv_grid <- function(x, y, n, cols, size, gap = 1.5, cls = "") {
  i <- seq_len(n) - 1
  paste(sprintf('<rect class="pg-sv-cell %s" x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="1"/>', cls,
    x + (i %% cols) * (size + gap), y + (i %/% cols) * (size + gap), size, size), collapse = "")
}
.sv_house <- function(x, base, w = 34, h = 26, cls = "") {
  .sv(sprintf('<rect class="pg-sv-bld %s" x="%.1f" y="%.1f" width="%.1f" height="%.1f"/>', cls, x - w / 2, base - h, w, h),
      sprintf('<path class="pg-sv-roof %s" d="M%.1f %.1fL%.1f %.1fL%.1f %.1fZ"/>', cls,
              x - w / 2 - 4, base - h, x, base - h - 16, x + w / 2 + 4, base - h))
}
.sv_hospital <- function(x, base, w = 44, h = 58) {
  .sv(sprintf('<rect class="pg-sv-bld" x="%.1f" y="%.1f" width="%.1f" height="%.1f"/>', x - w / 2, base - h, w, h),
      sprintf('<rect class="pg-sv-cross" x="%.1f" y="%.1f" width="6" height="18"/>', x - 3, base - h + 8),
      sprintf('<rect class="pg-sv-cross" x="%.1f" y="%.1f" width="18" height="6"/>', x - 9, base - h + 14))
}
.sv_table <- function(x, y, cols, rows, cw = 22, rh = 9, hi = integer(0)) {
  cells <- c()
  for (j in seq_len(cols)) {
    cells <- c(cells, sprintf('<rect class="pg-sv-head%s" x="%.1f" y="%.1f" width="%.1f" height="%.1f"/>',
      if (j %in% hi) " is-hi" else "", x + (j - 1) * cw, y, cw - 1.5, rh))
    for (k in seq_len(rows)) cells <- c(cells, sprintf('<rect class="pg-sv-row" x="%.1f" y="%.1f" width="%.1f" height="%.1f"/>',
      x + (j - 1) * cw, y + k * (rh + 1.5), cw - 1.5, rh))
  }
  paste(cells, collapse = "")
}
.sv_ball <- function(x, y, r = 9) {
  .sv(sprintf('<circle class="pg-sv-ball" cx="%.1f" cy="%.1f" r="%.1f"/>', x, y, r),
      sprintf('<path class="pg-sv-seam" d="M%.1f %.1fQ%.1f %.1f %.1f %.1fM%.1f %.1fQ%.1f %.1f %.1f %.1f"/>',
              x - r, y, x, y - r * 0.4, x + r * 0.6, y - r * 0.8, x - r * 0.5, y + r * 0.85, x, y, x + r, y))
}
.sv_wrap <- function(aria, ...) {
  HTML(paste0('<svg class="pg-sv" viewBox="0 0 240 120" role="img" aria-label="', aria, '">',
    '<line class="pg-sv-floor" x1="8" x2="232" y1="104" y2="104"/>', paste0(...), '</svg>'))
}

.sv_wrap_w <- function(aria, ...) {
  HTML(paste0('<svg class="pg-sv pg-sv-wide" viewBox="0 0 480 160" role="img" aria-label="', aria, '">',
    '<line class="pg-sv-floor" x1="10" x2="470" y1="132" y2="132"/>', paste0(...), '</svg>'))
}
.sv_arrow_w <- function(x1, x2, y) {
  sprintf('<path class="pg-sv-arrow" d="M%.1f %.1fH%.1fM%.1f %.1fL%.1f %.1fL%.1f %.1f"/>',
          x1, y, x2, x2 - 8, y - 7, x2, y, x2 - 8, y + 7)
}
.sv_group <- function(xs, base = 132, h = 50) {
  paste(vapply(seq_along(xs), function(i) .sv_person(xs[i], base, h - (i %% 2) * 6, 17,
    if (i == 1) "is-actor" else ""), ""), collapse = "")
}

pg_routes_stories <- list(
  pomysl = list(
    title = "Najpierw pomysł, potem dane",
    art = .sv_wrap_w("Grupa z pytaniem o zjawisko szuka wśród wielu zbiorów danych tego, który na nie odpowie",
      .sv_group(c(44, 72, 100)), .sv_bubble(72, 44, "pytanie", 70),
      .sv_text(72, 152, "zjawisko i pytanie"),
      .sv_arrow_w(140, 200, 90),
      .sv_table(228, 52, 4, 5, 14, 7), .sv_table(300, 52, 4, 5, 14, 7, hi = 1:4), .sv_table(372, 52, 4, 5, 14, 7),
      '<circle class="pg-sv-lens" cx="328" cy="74" r="30"/><line class="pg-sv-lens-h" x1="350" y1="96" x2="368" y2="114"/>',
      .sv_text(330, 152, "dane, które na nie odpowiedzą")),
    text = c(
      "Grupa zaczyna od zjawiska, które ją ciekawi, i od pytania, które sobie o nim zadaje. Dopiero potem szuka danych, które pozwolą na nie odpowiedzieć.",
      "Dane rzadko pasują do pytania idealnie. Czasem trzeba zmienić miarę, zawęzić pytanie albo dołożyć drugie źródło. Znajomość tematu pozwala ocenić, czy po takiej zmianie nadal pytamy o to samo zjawisko."
    )
  ),
  dane = list(
    title = "Najpierw dane, potem pytania",
    art = .sv_wrap_w("Grupa przegląda zbiór z dziedziny, którą zna, i przy zmiennych pojawia się wiele pytań",
      .sv_table(30, 40, 6, 7, 20, 8, hi = 1:6),
      .sv_text(112, 152, "zbiór z dziedziny, którą znacie"),
      .sv_arrow_w(170, 230, 90),
      .sv_group(c(300, 328, 356)),
      .sv_bubble(262, 52, "?"), .sv_bubble(300, 30, "?"), .sv_bubble(346, 22, "?", 22, "is-pick"),
      .sv_bubble(390, 40, "?"), .sv_bubble(430, 70, "?"), .sv_bubble(410, 104, "?"),
      .sv_text(350, 152, "pytania i wybór najciekawszych")),
    text = c(
      "Grupa trafia na zbiór z dziedziny, którą zna i lubi. Przegląda zmienne i przy wielu z nich pojawiają się pytania, których wcześniej nie miała.",
      "Pytań szybko jest więcej, niż da się sprawdzić. Wiedza o temacie podpowiada, które są ciekawe, a które trywialne, i o których zespół potrafi rzeczowo dyskutować."
    )
  )
)

.pg_story <- function(st) {
  tags$div(class = "pg-story",
    tags$span(class = "pg-story-who", st$title),
    st$art,
    tags$div(class = "pg-story-text", lapply(st$text, tags$p))
  )
}

pg_fig_routes <- figure_panel(label = "Ryc. 2.3", width_mode = "text",
  title = "Dwie drogi do tematu",
  lc_toolbar(
    lc_segmented("pg_routes", "Droga", choices = c(
      "Najpierw pomysł" = "pomysl",
      "Najpierw dane"   = "dane"), selected = "pomysl")
  ),
  lc_variants("pg_routes", lapply(pg_routes_stories, .pg_story)),
  lc_caption("Obie drogi są poprawne, jeśli kończą się przy zjawisku, które zespół rozumie.")
)

# --- P5, Ryc. 2.4: ile pracy dzieli źródło od analizy (zestawienie) ------------

.pg_source_card <- function(head, form, work, warn, level, col) {
  tags$div(class = "pg-src", style = paste0("--pg-c:", .pg_color(col), ";"),
    tags$span(class = "pg-src-h", head),
    tags$span(class = "pg-src-f", form),
    tags$div(class = "pg-meter", `aria-label` = paste("praca przed analizą:", work),
      tags$i(style = sprintf("width:%d%%;", level))),
    tags$span(class = "pg-src-w", work),
    tags$span(class = "pg-src-x", warn))
}

pg_fig_sources <- figure_panel(label = "Ryc. 2.4", width_mode = "text",
  title = "Ile pracy dzieli źródło od analizy",
  tags$div(class = "pg-srcs",
    .pg_source_card("Badania i repozytoria", "wiersz = obserwacja, słownik zmiennych",
      "mało pracy", "sprawdź licencję i opis metody", 20, "szalwia"),
    .pg_source_card("Agregatory (Kaggle)", "gotowa tabela",
      "mało pracy", "sprawdź pochodzenie: dane syntetyczne?", 25, "kurkuma"),
    .pg_source_card("Statystyka publiczna (GUS, Eurostat)", "zestawienia, wiele tabel, różne lata",
      "dużo pracy", "zbuduj bazę, zanim wybierzesz temat", 85, "terakota")
  ),
  lc_caption("Wiarygodność to nie wszystko: liczy się też czas, który zostanie na analizę.")
)

# --- P6, Ryc. 2.6: cztery pytania o zbiór (karty) ------------------------------

pg_criteria_cards <- list(
  list(head = "Skąd jest?", q = "kto zebrał, jak, na jakiej licencji",
       ex = "zbiór bez opisu: nie wiadomo", color = "indygo"),
  list(head = "Co jest wierszem?", q = "jednostka obserwacji, liczba wierszy",
       ex = "utwór czy utwór w gatunku?", color = "niebo"),
  list(head = "Czy mierzy to, o co pytam?", q = "zmienne i ich definicje",
       ex = "popularność ≠ liczba odtworzeń", color = "szalwia"),
  list(head = "Ile pracy?", q = "droga do jednej tabeli",
       ex = "12 tabel GUS z różnych lat", color = "terakota")
)

pg_fig_criteria <- figure_panel(label = "Ryc. 2.6", width_mode = "text",
  title = "Cztery pytania o zbiór",
  pg_cards(pg_criteria_cards, cols = 4)
)

# --- P6a, Ryc. 2.8: folder projektu (kadry) ------------------------------------

.pg_file <- function(name, note = NULL, depth = 0, cls = "") {
  tags$li(class = paste("pg-file", cls), style = sprintf("--pg-d:%d;", depth),
    tags$span(class = "pg-file-n", name),
    if (!is.null(note)) tags$span(class = "pg-file-x", note))
}

pg_fig_prep <- figure_panel(label = "Ryc. 2.8", width_mode = "text",
  title = "Folder projektu po przygotowaniu danych",
  lc_step_widget("pg_prep",
    steps = c("Surowe pliki", "Skrypt", "Słownik", "Braki", "Liczba wierszy"),
    body = tags$ul(class = "pg-tree",
      .pg_file("projekt-rowery/"),
      .pg_file("dane_surowe/", depth = 1),
      .pg_file("liczniki_2023.csv", "bez zmian", depth = 2),
      .pg_file("pogoda_imgw_2023.csv", "bez zmian", depth = 2),
      .pg_file("ZRODLA.txt", "adresy, data pobrania", depth = 2),
      .pg_file("przygotowanie.R", "łączenie, nazwy, nowe zmienne", depth = 1, cls = "pg-f2"),
      .pg_file("dzien.csv", "tabela do analizy: 365 wierszy", depth = 1, cls = "pg-f2"),
      .pg_file("slownik_zmiennych.csv", "nazwa, opis, typ, jednostka, źródło", depth = 1, cls = "pg-f3"),
      .pg_file("braki.txt", "przejazdy: 12 dni bez danych (awaria licznika), pomijamy", depth = 1, cls = "pg-f4"),
      .pg_file("kontrola.txt", "przed połączeniem 365 dni, po połączeniu 365", depth = 1, cls = "pg-f5")
    ),
    texts = list(
      "Surowe pliki leżą osobno i nikt ich nie edytuje. Obok zapisane są adresy i data pobrania.",
      "Każda zmiana danych jest w skrypcie. Uruchomiony od nowa daje tę samą tabelę.",
      "Słownik opisuje każdą kolumnę tabeli do analizy.",
      "Braki są policzone i opisane razem z decyzją, co z nimi robicie.",
      "Liczba dni po połączeniu się zgadza. Wynik 8 760 oznaczałby, że jedna z tabel miała wiersze godzinowe."
    )
  ),
  lc_caption("Przykład B z rozdziału 6, uproszczony do jednego roku.")
)

# --- P7, Ryc. 3.1: drabina ogólności (schemat z przełącznikiem) ----------------

pg_ladder_levels <- c("Obszar badawczy", "Cel badania", "Pytanie badawcze", "Hipoteza badawcza")
pg_ladder_steps  <- c("+ zjawisko", "+ zmienne i porównanie", "+ oczekiwany wynik")

pg_ladder_examples <- list(
  rowery = c("Transport w mieście",
             "Jak pogoda wiąże się z ruchem rowerowym",
             "Czy w dni z opadem jest mniej przejazdów?",
             "W dni z opadem przejazdów jest mniej niż w dni bez opadu"),
  muzyka = c("Muzyka w serwisach strumieniowych",
             "Jakie cechy utworu współwystępują z popularnością",
             "Czy utwory z oznaczeniem explicit różnią się popularnością?",
             "Utwory z oznaczeniem explicit mają wyższą medianę popularności")
)

.pg_ladder <- function(ex) {
  cols <- c("grafit", "indygo", "niebo", "accent")
  tags$ol(class = "pg-ladder",
    lapply(seq_along(pg_ladder_levels), function(i) {
      tags$li(class = "pg-rung", style = paste0("--pg-c:", .pg_color(cols[i]), ";",
                                                "--pg-indent:", (i - 1) * 6, "%;"),
        tags$span(class = "pg-rung-l", pg_ladder_levels[i]),
        tags$span(class = "pg-rung-t", ex[i]),
        if (i < length(pg_ladder_levels)) tags$span(class = "pg-rung-step", pg_ladder_steps[i])
      )
    })
  )
}

pg_fig_ladder <- figure_panel(label = "Ryc. 3.1", width_mode = "text",
  title = "Drabina ogólności",
  lc_toolbar(
    lc_segmented("pg_ladder", "Przykład", choices = c("Rowery" = "rowery", "Muzyka" = "muzyka"),
                 selected = "rowery")
  ),
  lc_variants("pg_ladder", lapply(pg_ladder_examples, .pg_ladder)),
  lc_caption("Każdy szczebel w dół dokłada jedną decyzję. Do analizy potrzebne są dwa najniższe.")
)

# --- P9, Ryc. 4.2: od hipotezy do planu, z wykresem (kadry) -------------------

# Dane wymyślone: 66 powiatów grodzkich i 120 ziemskich. W grodzkich więcej lekarzy
# (szpitale) i nieco mniej zgonów niemowląt; w obrębie grup związek słaby.
pg_plan_data <- local({
  set.seed(1107)
  n_g <- 66; n_z <- 120
  x_g <- pmin(pmax(rnorm(n_g, 62, 14), 30), 95)
  x_z <- pmin(pmax(rnorm(n_z, 17, 5.5), 6), 34)
  y_g <- pmin(pmax(3.1 - 0.004 * (x_g - 62) + rnorm(n_g, 0, 0.75), 0.8), 7.5)
  y_z <- pmin(pmax(4.4 - 0.012 * (x_z - 17) + rnorm(n_z, 0, 0.95), 0.8), 7.5)
  data.frame(x = c(x_g, x_z), y = c(y_g, y_z),
             typ = rep(c("grodzki", "ziemski"), c(n_g, n_z)))
})

pg_plan_r <- with(pg_plan_data, c(
  all = stats::cor(x, y, method = "spearman"),
  grodzki = stats::cor(x[typ == "grodzki"], y[typ == "grodzki"], method = "spearman"),
  ziemski = stats::cor(x[typ == "ziemski"], y[typ == "ziemski"], method = "spearman")))

.pg_plan_svg <- function() {
  d <- pg_plan_data
  pts <- data.frame(x = d$x, y = d$y, cls = paste0("is-", d$typ))
  g <- d$typ == "grodzki"
  pg_scatter_svg(pts, xlim = c(0, 100), ylim = c(0, 8), xticks = seq(0, 100, 20), yticks = 0:4 * 2,
    xlab = "lekarze na 10 tys. mieszkańców", ylab = "zgony niemowląt na 1000 urodzeń",
    aria = "Wykres rozrzutu powiatów: lekarze na 10 tysięcy mieszkańców i zgony niemowląt; w całym zbiorze związek ujemny, w obrębie powiatów grodzkich i ziemskich prawie płaski",
    lines = list(
      .pg_fit_line(d$x, d$y, "is-all pg-f4only"),
      .pg_fit_line(d$x[g], d$y[g], "is-grodzki pg-f5"),
      .pg_fit_line(d$x[!g], d$y[!g], "is-ziemski pg-f5")),
    labels = list(
      list(x = 70, y = 7.3, text = "powiaty grodzkie", cls = "is-grodzki pg-f5"),
      list(x = 4, y = 7.3, text = "powiaty ziemskie", cls = "is-ziemski pg-f5")))
}

.pg_slot <- function(n, head, value, sub = NULL, cls = "") {
  tags$div(class = paste("pg-slot", cls),
    tags$span(class = "pg-slot-l", paste(n, "·", head)),
    tags$span(class = "pg-slot-v", value),
    if (!is.null(sub)) tags$span(class = "pg-slot-s", sub))
}

pg_fig_plan <- figure_panel(label = "Ryc. 4.2", width_mode = "text",
  title = "Od hipotezy do planu: lekarze i zgony niemowląt",
  lc_step_widget("pg_plan",
    steps = c("Hipoteza", "Zmienne", "Wykres", "Metoda", "Zmienna kontrolna"),
    body = tags$div(class = "pg-plan",
      tags$p(class = "pg-plan-h", "„Powiaty z większą liczbą lekarzy mają niższy współczynnik zgonów niemowląt.”"),
      tags$div(class = "pg-slots",
        .pg_slot(2, "Zmienne", "lekarze · zgony", "obie ilościowe", "pg-f2"),
        .pg_slot(3, "Wykres", "rozrzut", "jeden punkt = powiat", "pg-f3"),
        .pg_slot(4, "Metoda", sprintf("Spearman: %s", lc_fmt(pg_plan_r[["all"]], 2)), "rozkład zgonów skośny", "pg-f4"),
        .pg_slot(5, "Kontrola", "typ powiatu",
          sprintf("w grupach: %s i %s", lc_fmt(pg_plan_r[["grodzki"]], 2), lc_fmt(pg_plan_r[["ziemski"]], 2)), "pg-f5")
      ),
      tags$div(class = "pg-f3", .pg_plan_svg())
    ),
    texts = list(
      "Hipoteza z karty projektu. Jeszcze nic nie liczymy.",
      "Obie zmienne są ilościowe, a jednostką obserwacji jest powiat. To wyznacza resztę planu.",
      "Dwie zmienne ilościowe: wykres rozrzutu. Każdy punkt to jeden powiat. Dane są wymyślone.",
      "Związek jest wyraźny i ujemny. Gdyby plan kończył się tutaj, hipoteza by się potwierdziła.",
      "Powiaty grodzkie mają szpitale, więc i więcej lekarzy. W obrębie każdego typu związek prawie znika."
    )
  )
)

# --- P14, Ryc. 6.4: temperatura, pora roku, kalendarz (kadry) ----------------

# Dane wymyślone: 1096 dni (2022–2024). Liczba przejazdów zależy głównie od pory
# roku (długość dnia, wakacje), słabo od temperatury w obrębie pory roku
# i wyraźnie od tego, czy dzień jest wolny.
pg_season_data <- local({
  set.seed(2024)
  days <- seq(as.Date("2022-01-01"), as.Date("2024-12-31"), by = "day")
  doy <- as.integer(format(days, "%j"))
  m <- as.integer(format(days, "%m"))
  season <- c("zima", "zima", "wiosna", "wiosna", "wiosna", "lato", "lato", "lato",
              "jesień", "jesień", "jesień", "zima")[m]
  wave <- -cos(2 * pi * (doy - 15) / 365)
  temp <- 8.5 + 10 * wave + rnorm(length(days), 0, 3.2)
  season_level <- c(zima = 2200, wiosna = 5200, lato = 7400, `jesień` = 4300)[season]
  wd <- as.integer(format(days, "%u"))
  free <- wd >= 6
  temp_dev <- temp - stats::ave(temp, season)
  rides <- season_level + 55 * temp_dev - ifelse(free, 1600, 0) + rnorm(length(days), 0, 650)
  data.frame(temp = temp, rides = pmax(rides, 200), season = season, free = free)
})

pg_season_r <- with(pg_season_data, c(
  all = stats::cor(temp, rides),
  within = mean(vapply(split(seq_along(temp), season),
    function(i) stats::cor(temp[i], rides[i]), numeric(1)))))

.pg_season_svg <- function() {
  d <- pg_season_data
  key <- c(zima = "zima", wiosna = "wiosna", lato = "lato", `jesień` = "jesien")
  pts <- data.frame(x = d$temp, y = d$rides,
    cls = paste0("is-", key[d$season], ifelse(d$free, " is-free", "")))
  fits <- lapply(names(key), function(s) {
    i <- d$season == s
    .pg_fit_line(d$temp[i], d$rides[i], paste0("is-", key[[s]], " pg-f2"),
                 xr = stats::quantile(d$temp[i], c(0.05, 0.95)))
  })
  pg_scatter_svg(pts, xlim = c(-12, 30), ylim = c(0, 11000), xticks = seq(-10, 30, 10),
    yticks = seq(0, 10000, 2500), xlab = "średnia temperatura dnia (°C)", ylab = "przejazdy w ciągu dnia",
    aria = "Wykres rozrzutu 1096 dni: temperatura i liczba przejazdów; w całym zbiorze silny związek dodatni, w obrębie pór roku słaby; dni wolne leżą niżej",
    lines = c(list(.pg_fit_line(d$temp, d$rides, "is-all pg-f1only")), fits),
    labels = list(
      list(x = -11, y = 10300, text = "zima", cls = "is-zima pg-f2"),
      list(x = -4, y = 10300, text = "wiosna", cls = "is-wiosna pg-f2"),
      list(x = 5, y = 10300, text = "lato", cls = "is-lato pg-f2"),
      list(x = 12, y = 10300, text = "jesień", cls = "is-jesien pg-f2"),
      list(x = 20, y = 10300, text = "○ dzień wolny", cls = "is-free-lab pg-f3")),
    r = 3)
}

pg_fig_season <- figure_panel(label = "Ryc. 6.3", width_mode = "text",
  title = "Temperatura a przejazdy: cały zbiór, pory roku, dni wolne",
  lc_step_widget("pg_season",
    steps = c("Cały zbiór", "Pory roku", "Dni wolne"),
    body = tags$div(class = "pg-season", .pg_season_svg()),
    texts = list(
      sprintf("1096 dni w jednej chmurze: im cieplej, tym więcej przejazdów, r = %s. Dane są wymyślone.",
              lc_fmt(pg_season_r[["all"]], 2)),
      sprintf("Te same dni w kolorach pór roku. W obrębie jednej pory roku związek jest dużo słabszy, średnio r = %s: większość związku to sezonowość.",
              lc_fmt(pg_season_r[["within"]], 2)),
      "Puste kółka to dni wolne. Leżą niżej przy każdej temperaturze, więc kalendarz trzeba uwzględnić tak samo jak porę roku."
    )
  )
)
