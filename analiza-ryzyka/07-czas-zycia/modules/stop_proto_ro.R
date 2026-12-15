# PROTOTYPY PUNKTÓW STOP (2026-12-02) — grupa ro: kroki i czas (proces Poissona) ----
#
#   c7p_33_ui — „Te same trzy pytania: w krokach i w czasie” (P33), 4 kadry policzone
#               w R. Dwa światy na jednej osi 0–4000 h: u góry kontrole co 50 h z
#               p = 0.1 (proces Bernoulliego z wykładu 05), u dołu stanowisko z wymianą,
#               na którym awarie przychodzą jak jednorodny proces Poissona z λ = 1/500 h
#               (ta sama intensywność co w przykładzie z magazynem). Kontrole to te same
#               awarie zaokrąglone do kroku, więc p = λΔ = 50/500 = 0.1.
#               Kadry: ile zdarzeń w okienku (dwumianowy ↔ Poisson) → ile czekać na
#               pierwsze (geometryczny ↔ wykładniczy) → na trzecie (ujemny dwumianowy ↔
#               gamma/Erlang) → kroki coraz krótsze (dyskretne przechodzi w ciągłe).
# Wymaga: stop_proto_common.R (c7p_svg, c7p_axis, c7p_frames_ui).

c7po_lambda <- 1 / 500; c7po_dt <- 50; c7po_H <- 4000
# Awarie na stanowisku: odstępy Exp(λ), ziarno 34 dobrane tak, żeby okienka 1000 h
# miały różne liczby awarii (1, 2, 3, 2), a trzecia awaria wypadła koło 1800 h.
c7po_events <- local({ set.seed(34); t <- cumsum(rexp(20, c7po_lambda)); t[t < c7po_H] })
c7po_step <- ceiling(c7po_events / c7po_dt)     # numer kontroli, w której wykryto zdarzenie

c7po_css <- tags$style(HTML("
  .c7po-cell { fill: var(--upwr-surface-sunken); stroke: var(--upwr-rule); stroke-width: .6; }
  .c7po-hit { fill: var(--upwr-accent); stroke: var(--upwr-accent); }
  .c7po-ev { stroke: var(--upwr-accent); stroke-width: 3; }
  .c7po-win { fill: color-mix(in srgb, var(--upwr-cat-niebo) 18%, transparent); stroke: var(--upwr-cat-niebo); stroke-width: 1.2; stroke-dasharray: 4 3; }
  .c7po-br { stroke: var(--upwr-ink); stroke-width: 2; fill: none; }
  .c7po-halo { paint-order: stroke; stroke: var(--upwr-surface); stroke-width: 4px; stroke-linejoin: round; }
"))

c7po_x <- function(t) 160 + pmin(t, c7po_H) / c7po_H * 670
c7po_ytop <- 58; c7po_ybot <- 150

# Rząd kontroli o kroku dt (zdarzenia zaokrąglone w górę do kroku).
c7po_cells <- function(dt, y, h = 16) {
  n <- c7po_H / dt; hit <- unique(ceiling(c7po_events / dt))
  i <- seq_len(n); x0 <- c7po_x((i - 1) * dt); w <- c7po_x(dt) - c7po_x(0)
  if (w < 3) {   # bardzo drobne kroki: tylko pasek z zaznaczonymi wykryciami
    return(paste0(sprintf('<rect class="c7po-cell" x="%.1f" y="%g" width="%.1f" height="%g"/>', c7po_x(0), y, c7po_x(c7po_H) - c7po_x(0), h),
      paste(sprintf('<rect class="c7po-hit" x="%.1f" y="%g" width="%.1f" height="%g"/>', c7po_x((hit - 1) * dt), y, max(w, 1.6), h), collapse = "")))
  }
  paste(sprintf('<rect class="%s" x="%.1f" y="%g" width="%.1f" height="%g"/>',
    ifelse(i %in% hit, "c7po-cell c7po-hit", "c7po-cell"), x0 + .5, y, w - 1, h), collapse = "")
}
c7po_time <- function(y) paste0(
  sprintf('<line class="c7p-axis" x1="%.1f" x2="%.1f" y1="%g" y2="%g"/>', c7po_x(0), c7po_x(c7po_H), y, y),
  paste(sprintf('<line class="c7po-ev" x1="%.1f" x2="%.1f" y1="%g" y2="%g"/>', c7po_x(c7po_events), c7po_x(c7po_events), y - 12, y + 12), collapse = ""))

c7po_worlds <- function() paste0(
  '<text x="16" y="52" font-size="15" font-weight="700">Kontrole</text>',
  '<text class="c7p-subtle" x="16" y="70" font-size="12">co 50 h, p = 0.1</text>',
  c7po_cells(c7po_dt, c7po_ytop - 8),
  sprintf('<text x="16" y="%g" font-size="15" font-weight="700">Czas</text>', c7po_ybot - 4),
  sprintf('<text class="c7p-subtle" x="16" y="%g" font-size="12">λ = 1/500 na godz.</text>', c7po_ybot + 14),
  c7po_time(c7po_ybot),
  c7p_axis(c7po_x, c7po_ybot + 34, seq(0, 4000, 1000), "czas pracy (h)"))

# Klamra od 0 do chwili t nad rzędem y, z podpisem.
c7po_brace <- function(t, y, label) paste0(
  sprintf('<path class="c7po-br" d="M%.1f,%gv-6H%.1fv6"/>', c7po_x(0), y, c7po_x(t)),
  sprintf('<text class="c7p-mono c7po-halo" x="%.1f" y="%g" font-size="13" text-anchor="middle">%s</text>', (c7po_x(0) + c7po_x(t)) / 2, y - 10, label))

c7po_win <- c(1000, 2000)
c7po_nwin <- c(steps = sum(c7po_step > c7po_win[1] / c7po_dt & c7po_step <= c7po_win[2] / c7po_dt),
  time = sum(c7po_events > c7po_win[1] & c7po_events <= c7po_win[2]))

c7p33_svg <- function(step) {
  if (step == 4) {
    rows <- c(200, 50, 10)
    body <- paste0(
      paste(vapply(seq_along(rows), function(k) paste0(
        sprintf('<text class="c7p-mono" x="16" y="%g" font-size="13">co %d h, p = %s</text>', 40 + (k - 1) * 34, rows[k], c7p_num(c7po_lambda * rows[k], 2)),
        c7po_cells(rows[k], 28 + (k - 1) * 34)), ""), collapse = ""),
      sprintf('<text class="c7p-mono" x="16" y="%g" font-size="13">czas ciągły</text>', c7po_ybot + 4),
      c7po_time(c7po_ybot), c7p_axis(c7po_x, c7po_ybot + 34, seq(0, 4000, 1000), "czas pracy (h)"))
    return(c7p_svg(860, c7po_ybot + 78, "Kontrole co 200, 50 i 10 godzin z p = 0.4, 0.1 i 0.02 oraz czas ciągły: im krótszy krok, tym bliżej awarii na osi czasu.", body))
  }
  extra <- switch(step,
    paste0(sprintf('<rect class="c7po-win" x="%.1f" y="%g" width="%.1f" height="%g"/>', c7po_x(c7po_win[1]), c7po_ytop - 22,
        c7po_x(c7po_win[2]) - c7po_x(c7po_win[1]), c7po_ybot - c7po_ytop + 40),
      sprintf('<text class="c7p-mono c7po-halo" x="%.1f" y="%g" font-size="13" text-anchor="middle">%d wady w 20 kontrolach</text>', (c7po_x(1000) + c7po_x(2000)) / 2, c7po_ytop - 26, c7po_nwin[["steps"]]),
      sprintf('<text class="c7p-mono c7po-halo" x="%.1f" y="%g" font-size="13" text-anchor="middle">%d awarie w 1000 h</text>', (c7po_x(1000) + c7po_x(2000)) / 2, c7po_ybot + 28 - 2, c7po_nwin[["time"]])),
    paste0(c7po_brace(c7po_step[1] * c7po_dt, c7po_ytop - 14, sprintf("%d kontroli", c7po_step[1])),
      c7po_brace(c7po_events[1], c7po_ybot - 18, sprintf("%d h", round(c7po_events[1])))),
    paste0(c7po_brace(c7po_step[3] * c7po_dt, c7po_ytop - 14, sprintf("%d kontroli do trzeciej wady", c7po_step[3])),
      c7po_brace(c7po_events[3], c7po_ybot - 18, sprintf("%d h do trzeciej awarii", round(c7po_events[3])))))
  aria <- c(sprintf("Okienko od 1000 do 2000 godzin: %d wady w 20 kontrolach i %d awarie na osi czasu.", c7po_nwin[["steps"]], c7po_nwin[["time"]]),
    sprintf("Czekanie na pierwsze zdarzenie: %d kontroli i %d godzin.", c7po_step[1], round(c7po_events[1])),
    sprintf("Czekanie na trzecie zdarzenie: %d kontroli i %d godzin.", c7po_step[3], round(c7po_events[3])))[step]
  c7p_svg(860, c7po_ybot + 78, aria, c7po_worlds(), extra)
}

c7p33_frames <- list(
  list(name = "Ile w okienku",
    text = "Te same awarie widziane dwa razy: u góry przez kontrole co 50 h, u dołu na osi czasu. Pierwsze pytanie: ile zdarzeń wpadnie do okienka? W krokach odpowiada rozkład dwumianowy, w czasie rozkład Poissona o średniej λt.",
    read = "B(20; 0.1): średnio 2 · Poisson: λt = 1000/500 = 2"),
  list(name = "Ile do pierwszego",
    text = "Drugie pytanie: ile czekamy na pierwsze zdarzenie? W krokach to rozkład geometryczny, w czasie wykładniczy. Odstępy między kolejnymi awariami mają ten sam rozkład.",
    read = "geometryczny: średnio 1/p = 10 kontroli · wykładniczy: średnio 1/λ = 500 h"),
  list(name = "Ile do trzeciego",
    text = "Trzecie pytanie: ile czekamy na trzecie zdarzenie? W krokach to rozkład ujemny dwumianowy, w czasie rozkład gamma (Erlanga) z α = 3: suma trzech odstępów. To czas, po którym magazyn z trzema zapasowymi wentylatorami będzie pusty.",
    read = "ujemny dwumianowy: średnio r/p = 30 kontroli · gamma: średnio α/λ = 1500 h"),
  list(name = "Kroki coraz krótsze",
    text = "Gdy kontrole są coraz częstsze, a p = λΔ coraz mniejsze, wykrycia zbliżają się do prawdziwych chwil awarii. Dwumianowy przechodzi w Poissona, geometryczny w wykładniczy, ujemny dwumianowy w gammę.",
    read = "krok 200 h → 50 h → 10 h: p = 0.4 → 0.1 → 0.02")
)

c7p_33_ui <- tagList(c7po_css,
  c7p_frames_ui("P33", "pojęcie", "Geometryczny i ujemny dwumianowy a wykładniczy i gamma", c7p33_frames, c7p33_svg))

# Tabela i akapit do tekstu wykładu (propozycja): ten sam schemat w krokach i w czasie.
c7po_table <- lc_table(
  data.frame(
    q = c("Ile zdarzeń w ustalonym odcinku?", "Ile czekamy na pierwsze zdarzenie?", "Ile czekamy na r-te zdarzenie (r = α)?"),
    steps = c("dwumianowy, średnio np", "geometryczny, średnio 1/p", "ujemny dwumianowy, średnio r/p"),
    time = c("Poisson, średnio λt", "wykładniczy, średnio 1/λ", "gamma (Erlang) z α = r, średnio α/λ")
  ),
  cols = list(
    lc_col("q", "Pytanie", "row"),
    lc_col("steps", "Kontrole co krok (wykład 05)", "text"),
    lc_col("time", "Czas ciągły (proces Poissona)", "text")
  ),
  caption = "Te same trzy pytania w krokach i w czasie",
  narrow = "cards", prose = TRUE
)
