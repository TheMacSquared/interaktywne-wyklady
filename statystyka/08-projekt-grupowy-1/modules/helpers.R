# ============================================================================
# Pomocnicze elementy wykładu 08 „Projekt grupowy I”: mapa etapów, karta projektu, style
# ============================================================================

# Etapy projektu grupowego. Pierwsze trzy składają się na kartę projektu.
pg_stages <- list(
  list(num = "1", name = "Temat",            sub = "zjawisko i cel badania"),
  list(num = "2", name = "Zbiór danych",     sub = "źródło i wybór zbioru"),
  list(num = "3", name = "Hipotezy i plan",  sub = "pytania, zmienne, porównania"),
  list(num = "4", name = "Analiza",          sub = "opis, wykresy, testy, modele"),
  list(num = "5", name = "Prezentacja",      sub = "wynik w kontekście pytania"),
  list(num = "6", name = "Obrona",           sub = "pytania i ograniczenia")
)

pg_stage_colors <- c(upwr_accent, upwr_accent, upwr_accent,
                     upwr_secondary, upwr_secondary, upwr_secondary)

# Mapa etapów; current = numer bieżącego etapu daje wersję skróconą (pasek
# na początku rozdziału), NULL — pełną rycinę z podziałem na dwie części.
pg_stage_map <- function(current = NULL) {
  mini <- !is.null(current)
  steps <- lapply(seq_along(pg_stages), function(i) {
    s <- pg_stages[[i]]
    cls <- "pg-step"
    if (mini && i < current) cls <- paste(cls, "is-done")
    if (mini && i == current) cls <- paste(cls, "is-current")
    tags$li(class = cls, style = paste0("--pg-c:", .lc_css_color(pg_stage_colors[[i]]), ";"),
      tags$span(class = "pg-num", s$num),
      tags$span(class = "pg-name", s$name),
      if (!mini) tags$span(class = "pg-sub", s$sub)
    )
  })
  tags$div(class = paste("pg-map", if (mini) "is-mini"),
    `aria-label` = "Etapy projektu grupowego",
    if (!mini) tags$div(class = "pg-phases",
      tags$span(class = "pg-phase", "Część pierwsza: karta projektu"),
      tags$span(class = "pg-phase", "Część druga: analiza i obrona")
    ),
    tags$ol(class = "pg-steps", steps)
  )
}

# Pola karty projektu (rozdział 1) i ich krótki opis.
pg_karta_fields <- c(
  temat      = "Temat i cel badania",
  zrodlo     = "Źródło danych",
  jednostka  = "Jednostka obserwacji i liczba obserwacji",
  zmienne    = "Kluczowe zmienne",
  pytania    = "Pytania badawcze",
  hipotezy   = "Hipotezy badawcze",
  plan       = "Wstępny plan analizy",
  ograniczenia = "Ograniczenia i ryzyka"
)

# Karta projektu jako tabela: values — nazwany wektor treści pól.
pg_karta <- function(values, label = "Karta projektu") {
  keys <- names(pg_karta_fields)
  stopifnot(all(names(values) %in% keys))
  keys <- keys[keys %in% names(values)]
  lc_table(
    data.frame(
      pole  = unname(pg_karta_fields[keys]),
      tresc = unname(values[keys]),
      stringsAsFactors = FALSE
    ),
    cols = list(
      lc_col("pole", "Pole karty", "row"),
      lc_col("tresc", "Treść", "text")
    ),
    narrow = "cards", prose = TRUE, label = label
  )
}

# Blok z poleceniem dla modelu językowego (rozdział 7).
pg_prompt <- function(text, label = "Polecenie") {
  tags$div(class = "pg-prompt",
    tags$div(class = "pg-prompt-l", label),
    tags$pre(class = "lc-code-block pg-prompt-b", tags$code(text), .noWS = c("after-begin", "before-end"))
  )
}

pg_styles <- tags$style(HTML("
  /* Etapy projektu grupowego (scena „Pytanie z obrony” i paski na początku rozdziałów) */
  .pg-map { margin: 8px 0 16px; }
  .pg-phases { display: grid; grid-template-columns: 1fr 1fr; gap: 14px; margin-bottom: 6px; }
  .pg-phase {
    font: 600 12px/1 var(--upwr-mono); letter-spacing: .08em; text-transform: uppercase;
    color: var(--upwr-ink-subtle); border-bottom: 1px solid var(--upwr-rule); padding-bottom: 6px;
  }
  .pg-steps {
    list-style: none; margin: 0; padding: 0; display: grid;
    grid-template-columns: repeat(6, minmax(0, 1fr)); gap: 10px;
  }
  .pg-step { display: flex; flex-direction: column; gap: 3px;
    border-top: 4px solid var(--pg-c); padding-top: 7px; }
  .pg-num  { font: 600 13px/1 var(--upwr-mono); color: var(--pg-c); }
  .pg-name { font-weight: 600; font-size: 14.5px; line-height: 1.2; color: var(--upwr-ink); }
  .pg-sub  { font-size: 12.5px; line-height: 1.3; color: var(--upwr-ink-soft); }
  .pg-map.is-mini .pg-steps { gap: 4px; }
  .pg-map.is-mini .pg-step { border-top-width: 3px; padding-top: 5px;
    border-top-color: color-mix(in srgb, var(--pg-c) 45%, transparent); }
  .pg-map.is-mini .pg-step:not(.is-current) :is(.pg-num, .pg-name) { color: var(--upwr-ink-subtle); }
  .pg-map.is-mini .pg-step.is-done { border-top-color: var(--pg-c); }
  .pg-map.is-mini .pg-step.is-current { border-top-width: 6px; border-top-color: var(--pg-c); }
  .pg-map.is-mini .is-current .pg-num { color: var(--upwr-ink); }
  .pg-map.is-mini .pg-name { font-size: 12px; font-weight: 500; }
  .pg-map.is-mini .is-current .pg-name { font-weight: 700; }
  @media (max-width: 700px) {
    .pg-map:not(.is-mini) .pg-phases { display: none; }
    .pg-map:not(.is-mini) .pg-steps { grid-template-columns: 1fr 1fr; }
    .pg-map.is-mini .pg-name { display: none; }
  }

  /* Polecenia dla modelu językowego (rozdział 7) */
  .pg-prompt { margin: 12px 0 16px; }
  .pg-prompt-l {
    font: 600 12px/1 var(--upwr-mono); letter-spacing: .08em; text-transform: uppercase;
    color: var(--upwr-ink-subtle); margin-bottom: 6px;
  }
  .pg-prompt-b { white-space: pre-wrap; }
"))


# Link do pobrania pliku z katalogu modułów, osadzonego w stronie (data URI),
# bo strona statyczna nie ma serwera ani osobnych plików.
pg_download <- function(file, label, mime = "application/vnd.openxmlformats-officedocument.wordprocessingml.document") {
  path <- file.path(app_dir, "modules", file)
  b64 <- gsub("\\s", "", jsonlite::base64_enc(readBin(path, "raw", file.size(path))))
  tags$p(class = "pg-download",
    tags$a(href = paste0("data:", mime, ";base64,", b64), download = file, label))
}
