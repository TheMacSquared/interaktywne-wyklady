# PROTOTYPY PUNKTÓW STOP (2026-12-02) — grupa rk: gotowość (P27); P28 (AIC) odrzucony 2026-12-02
#
# Pojęcia z list zadań (tydzień 8, zadania 8.2, 8.4, 8.10, 8.11, 8.14), których wykład
# dotąd nie wprowadzał. Liczby w godzinach, z kart katalogowych Bananpolu (oferta 1:
# MTTF 1500 h, oferta 2: β = 2, η = 1693 h); bez zestawiania z danymi w miesiącach.
#
#   c7p_27_ui — Scena „Praca, naprawa, praca” (P27), 4 kadry policzone w R: jeden
#               wentylator oferty 1 z naprawami (MTTR 24 h) na osi 30 000 h; udział
#               czasu działania zbiega do A = 1500/1524 ≈ 0.984; R(t) to inna liczba
#               (R(1000) ≈ 0.513); krótszy serwis (MTTR 12 h) zmienia A, nie R(t).
# Wymaga: stop_proto_common.R.

c7pk_mttr <- 24
c7pk_avail <- function(mttf, mttr) mttf / (mttf + mttr)

# ============================================================================
# P27 — SCENA „PRACA, NAPRAWA, PRACA”
# ============================================================================

# Jeden wentylator oferty 1: czasy pracy Exp(MTTF 1500 h), naprawy Exp(MTTR 24 h).
# Ziarno 58 dobrane tak, żeby po 30 000 h udział pracy był bliski A (0.9845 wobec 0.9843).
c7p27_H <- 30000
c7p27_cycles <- local({
  set.seed(58)
  up <- rexp(60, 1 / c7p_mttf); rep <- rexp(60, 1 / c7pk_mttr)
  start <- c(0, cumsum(up + rep))[1:60]
  k <- which(start < c7p27_H)
  data.frame(start = start[k], up = up[k], rep = rep[k])
})

# Udział czasu działania do chwili T, gdy naprawy trwają m razy dłużej / krócej.
c7p27_frac <- function(T, m = 1) {
  cy <- c7p27_cycles; s <- 0; u <- 0
  for (j in seq_len(nrow(cy))) {
    u <- u + max(0, min(s + cy$up[j], T) - s)
    s <- s + cy$up[j] + m * cy$rep[j]
    if (s >= T) break
  }
  u / T
}
c7p27_grid <- seq(200, c7p27_H, by = 100)
# Podziałka osi czasu: 0–6000 h co 2000 albo 0–30 000 h co 10 000.
c7pk_ticks <- function(tmax) {
  at <- seq(0, tmax, if (tmax > 10000) 10000 else 2000)
  list(at = at, lab = ifelse(at >= 10000, format(at, big.mark = " ", trim = TRUE), as.character(at)))
}
c7p27_first <- c7p27_cycles$up[1]

# Geometria: pasek pracy i napraw u góry, wykres pod spodem.
c7pk_x0 <- 90; c7pk_w <- 710
c7pk_x <- function(t, tmax = c7p27_H) c7pk_x0 + pmin(t, tmax) / tmax * c7pk_w
c7pk_strip_y <- 52; c7pk_strip_h <- 22
c7pk_top <- 120; c7pk_base <- 320
c7pk_lo <- 0.96
c7pk_yf <- function(p) c7pk_base - (p - c7pk_lo) / (1 - c7pk_lo) * (c7pk_base - c7pk_top)
c7pk_yr <- function(r) c7pk_base - r * (c7pk_base - c7pk_top)

c7pk_css <- tags$style(HTML("
  .c7pk-up { fill: color-mix(in srgb, var(--upwr-sage) 75%, var(--upwr-surface)); }
  .c7pk-rep { fill: var(--upwr-accent); }
  .c7pk-line { stroke: var(--upwr-ink); stroke-width: 2; fill: none; }
  .c7pk-ghost { stroke: var(--upwr-ink-subtle); stroke-width: 1.4; stroke-dasharray: 4 4; fill: none; }
  .c7pk-dim { opacity: .25; }
  .c7pk-halo { paint-order: stroke; stroke: var(--upwr-surface); stroke-width: 4px; stroke-linejoin: round; }
"))

# Pasek: praca (szałwia) i naprawy (akcent, co najmniej 3 px szerokości, żeby były widoczne).
c7pk_strip <- function(m = 1, first_only = FALSE, tmax = c7p27_H) {
  xs <- function(t) c7pk_x(t, tmax)
  cy <- c7p27_cycles; s <- 0; out <- character(0)
  for (j in seq_len(nrow(cy))) {
    a <- s; b <- s + cy$up[j]; r <- m * cy$rep[j]
    dim <- if (first_only && j > 1) " c7pk-dim" else ""
    out <- c(out,
      sprintf('<rect class="c7pk-up%s" x="%.1f" y="%g" width="%.1f" height="%g"/>', dim, xs(a), c7pk_strip_y,
        max(0, xs(min(b, tmax)) - xs(a)), c7pk_strip_h),
      if (b < tmax) sprintf('<rect class="c7pk-rep%s" x="%.1f" y="%g" width="%.1f" height="%g"/>', dim, xs(b) - 1, c7pk_strip_y - 4,
        max(3, xs(min(b + r, tmax)) - xs(b)), c7pk_strip_h + 8) else "")
    s <- b + r
    if (s >= tmax) break
  }
  tk <- c7pk_ticks(tmax)
  paste0(paste(out, collapse = ""),
    c7p_axis(xs, c7pk_strip_y + c7pk_strip_h + 6, tk$at, labels = paste0(tk$lab, c(rep("", length(tk$at) - 1), " h"))))
}

c7pk_yaxis <- function(ticks, labels, y_of, title) paste0(
  sprintf('<line class="c7p-axis" x1="%g" x2="%g" y1="%.1f" y2="%.1f"/>', c7pk_x0 - 8, c7pk_x0 - 8, y_of(min(ticks)), y_of(max(ticks))),
  paste(sprintf('<line class="c7p-axis" x1="%g" x2="%g" y1="%.1f" y2="%.1f"/><text class="c7p-tick" style="text-anchor:end" x="%g" y="%.1f">%s</text>',
    c7pk_x0 - 13, c7pk_x0 - 8, y_of(ticks), y_of(ticks), c7pk_x0 - 17, y_of(ticks) + 4, labels), collapse = ""),
  sprintf('<text class="c7p-subtle" x="22" y="%.1f" font-size="12" transform="rotate(-90 22 %.1f)" text-anchor="middle">%s</text>',
    (c7pk_top + c7pk_base) / 2, (c7pk_top + c7pk_base) / 2, title))

# Wykres udziału czasu działania od 0 do T (do: koniec rysowanej części krzywej).
c7pk_frac_plot <- function(m = 1, ghost = FALSE, tmax = c7p27_H) {
  xs <- function(t) c7pk_x(t, tmax); tk <- c7pk_ticks(tmax)
  g <- c(seq(50, 150, 50), c7p27_grid[c7p27_grid <= tmax])
  pts <- function(mm) paste(sprintf("%.1f,%.1f", xs(g), c7pk_yf(pmax(c7pk_lo, vapply(g, c7p27_frac, 0, m = mm)))), collapse = " L")
  A <- c7pk_avail(c7p_mttf, m * c7pk_mttr)
  paste0(
    c7pk_yaxis(c(0.96, 0.98, 1), c("0.96", "0.98", "1"), c7pk_yf, "udział czasu działania"),
    c7p_axis(xs, c7pk_base + 4, tk$at, "czas od uruchomienia (h)", labels = tk$lab),
    if (ghost) sprintf('<path class="c7pk-ghost" d="M%s"/>', pts(1)) else "",
    sprintf('<line class="c7p-mean" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/>', xs(0), xs(tmax), c7pk_yf(A), c7pk_yf(A)),
    # Napis pod linią A przy lewym końcu osi: tam krzywa udziału jest jeszcze przy 1.
    sprintf('<text class="c7p-mono c7pk-halo" x="%.1f" y="%.1f" font-size="13">gotowość = %s</text>',
      xs(0) + 8, c7pk_yf(A) + 17, c7p_num(A, 3)),
    sprintf('<path class="c7pk-line" d="M%s"/>', pts(m)))
}

# Kadr 3: R(t) oferty 1 na osi 0–4500 h i pozioma linia gotowości.
c7pk_r_plot <- function() {
  xr <- function(t) c7pk_x(t, 4500)
  A <- c7pk_avail(c7p_mttf, c7pk_mttr); R1 <- c7p_R(1000, 1, c7p_mttf)
  paste0(
    c7pk_yaxis(c(0, 0.5, 1), c("0", "0.5", "1"), c7pk_yr, "prawdopodobieństwo"),
    c7p_axis(xr, c7pk_base + 4, seq(0, 4000, 1000), "wymagany czas pracy t (h)"),
    sprintf('<line class="c7p-mean" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/>', xr(0), xr(4500), c7pk_yr(A), c7pk_yr(A)),
    sprintf('<text class="c7p-mono c7pk-halo" x="%.1f" y="%.1f" font-size="13" text-anchor="end">gotowość = %s (nie zależy od t)</text>',
      xr(4500), c7pk_yr(A) + 17, c7p_num(A, 3)),
    sprintf('<path class="c7p-life c7p-life-a" style="stroke-width:2.6" d="%s"/>',
      c7p_path(function(t) c7p_R(t, 1, c7p_mttf), xr, c7pk_yr, 0, 4500, n = 160)),
    c7p_vmark(xr(1000), c7pk_top - 6, c7pk_base, NULL),
    sprintf('<circle class="c7p-bad" cx="%.1f" cy="%.1f" r="5.5"/>', xr(1000), c7pk_yr(R1)),
    sprintf('<text class="c7p-mono c7pk-halo" x="%.1f" y="%.1f" font-size="13">R(1000) = %s: bez żadnej awarii</text>',
      xr(1000) + 10, c7pk_yr(R1) - 8, c7p_num(R1, 3)))
}

c7p27_svg <- function(step) {
  head <- function(txt) sprintf('<text class="c7p-subtle" x="%g" y="18" font-size="13">%s</text>', c7pk_x0, txt)
  body <- switch(step,
    paste0(head("jeden wentylator oferty 1: praca (zielone) i naprawy (czerwone, średnio 24 h)"),
      c7pk_strip(tmax = 6000), c7pk_frac_plot(tmax = 6000),
      sprintf('<text class="c7p-mono c7pk-halo" x="%.1f" y="%g" font-size="13">pierwsza awaria po %d h</text>',
        c7pk_x(c7p27_first, 6000) + 6, c7pk_strip_y - 10, round(c7p27_first))),
    paste0(head("ten sam wentylator przez 30 000 h (oś pięć razy dłuższa)"), c7pk_strip(), c7pk_frac_plot()),
    paste0(head("R(t) pyta tylko o pierwszy odcinek pracy"), c7pk_strip(first_only = TRUE), c7pk_r_plot()),
    paste0(head("serwis skraca naprawy o połowę: średnio 12 h"), c7pk_strip(m = 0.5), c7pk_frac_plot(m = 0.5, ghost = TRUE)))
  aria <- c("Pasek pracy i napraw jednego wentylatora; udział czasu działania w pierwszych 6000 godzinach.",
    "Udział czasu działania przez 30 000 godzin zbliża się do gotowości 0.984.",
    "Krzywa niezawodności oferty 1: R(1000) = 0.513, a gotowość 0.984 jest poziomą linią.",
    "Przy naprawach o połowę krótszych udział czasu działania zbliża się do 0.992.")[step]
  c7p_svg(860, c7pk_base + 44, aria, body)
}

c7p27_frames <- local({
  A <- c7pk_avail(c7p_mttf, c7pk_mttr); A2 <- c7pk_avail(c7p_mttf, c7pk_mttr / 2)
  list(
    list(name = "Praca i naprawa",
      text = sprintf("Wentylator pracuje, psuje się, jest naprawiany i pracuje dalej. Pierwsza awaria przyszła po %d h; potem cykl się powtarza. Wykres pod paskiem to udział czasu, w którym wentylator działał od uruchomienia.", round(c7p27_first)),
      read = sprintf("po 6000 h działał przez %s czasu", c7p_num(c7p27_frac(6000), 3))),
    list(name = "Długi horyzont",
      text = sprintf("Po %d cyklach udział czasu działania ustala się blisko MTTF/(MTTF + MTTR) = 1500/1524. To gotowość: ile czasu funkcja jest dostępna, gdy naprawy są dozwolone.", nrow(c7p27_cycles)),
      read = sprintf("po 30 000 h: %s; gotowość = %s", c7p_num(c7p27_frac(c7p27_H), 4), c7p_num(A, 4))),
    list(name = "Inna liczba: R(t)",
      text = "Niezawodność pyta o coś innego: czy wentylator przepracuje cały wymagany czas bez żadnej awarii. Liczy się tylko pierwszy odcinek pracy; naprawy niczego tu nie ratują.",
      read = sprintf("R(1000) = %s, choć gotowość = %s", c7p_num(c7p_R(1000, 1, c7p_mttf), 3), c7p_num(A, 3))),
    list(name = "Szybszy serwis",
      text = "Serwis skraca naprawy o połowę. Gotowość rośnie, bo przestoje są krótsze. R(t) się nie zmienia: wentylator psuje się tak samo często.",
      read = sprintf("gotowość: %s → %s; R(1000) zostaje %s", c7p_num(A, 3), c7p_num(A2, 3), c7p_num(c7p_R(1000, 1, c7p_mttf), 3)))
  )
})

c7p_27_ui <- tagList(c7pk_css,
  c7p_frames_ui("P27", "scena", "Gotowość a niezawodność R(t): element naprawialny", c7p27_frames, c7p27_svg))

# Notka nad tekstem wykładu dopisanym razem z prototypem (do decyzji w kolejce).
c7pk_proposal <- function(text) lc_caption(tags$strong("Propozycja tekstu:"), " ", text, tone = "info")
