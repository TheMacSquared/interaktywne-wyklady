# PROTOTYPY PUNKTÓW STOP (2026-12-02) — grupa rm: trzy rachunki w skrócie --------
#
#   c7p_30_ui — „Trzy rachunki w skrócie” (P30), 4 kadry policzone w R. Stoi na
#               początku trzech podrozdziałów o średnim czasie życia (rozdział 2) i idzie
#               razem z narracją: rejestr awarii → dolna granica → 1/λ̂ → trzy liczby
#               na jednej osi z prawdziwą średnią. Każdy kadr: osiem linii życia uciętych
#               na 1200 h, w których widać, co idzie do licznika (godziny) i do mianownika
#               (kropki po lewej), jeden wzór w skrócie, jedna liczba.
#               Liczby z tekstu i przykładu 7.2 (c7pc_* w stop_proto_rc.R).
# Wymaga: stop_proto_common.R, stop_proto_rc.R (dane badania i c7pc_css).

c7pm_css <- tags$style(HTML("
  .c7pm-life { stroke: var(--upwr-secondary); stroke-width: 5; fill: none; }
  .c7pm-life.is-alive { stroke: var(--upwr-sage); }
  .c7pm-life.is-off { opacity: .15; }
  .c7pm-dot { fill: var(--upwr-ink); }
  .c7pm-dot.is-off { fill: none; stroke: var(--upwr-rule); stroke-width: 1.4; }
  .c7pm-cut { stroke: var(--upwr-ink); stroke-width: 2.6; }
  .c7pm-box { fill: var(--upwr-surface-sunken); stroke: none; }
  .c7pm-big { font-family: var(--upwr-mono); font-weight: 700; }
  .c7pm-mark { stroke: var(--upwr-surface); stroke-width: 1.5; }
  .c7pm-zone { fill: color-mix(in srgb, var(--upwr-ink) 8%, transparent); }
"))

# Lewa część kadru: osiem linii na osi 0–1500 h.
c7pm_x <- function(t) 110 + pmin(t, 1500) / 1500 * 330
c7pm_y <- function(i) 50 + (i - 1) * 24

# off_life: linie poza licznikiem (wyblakłe); in_denom: kropki w mianowniku;
# cut: kreska „liczony, jakby zawiódł w 1200 h” na końcu działających.
c7pm_lines <- function(off_life, in_denom, cut = FALSE) {
  i <- seq_along(c7pc_times); y <- c7pm_y(i)
  paste0(
    sprintf('<text class="c7p-subtle" x="22" y="30" font-size="14">mianownik</text><text class="c7p-subtle" x="%.1f" y="30" font-size="14">licznik: godziny pracy</text>', c7pm_x(0)),
    paste(sprintf('<circle class="c7pm-dot%s" cx="60" cy="%g" r="6"/>', ifelse(in_denom, "", " is-off"), y), collapse = ""),
    paste(sprintf('<line class="c7pm-life%s%s" x1="%.1f" x2="%.1f" y1="%g" y2="%g"/>',
      ifelse(c7pc_failed, "", " is-alive"), ifelse(off_life, " is-off", ""), c7pm_x(0), c7pm_x(c7pc_obs), y, y), collapse = ""),
    paste(sprintf('<line class="c7pc-tick%s" x1="%.1f" x2="%.1f" y1="%g" y2="%g"/>', ifelse(off_life[c7pc_failed], " is-ghost", ""),
      c7pm_x(c7pc_obs[c7pc_failed]), c7pm_x(c7pc_obs[c7pc_failed]), y[c7pc_failed] - 8, y[c7pc_failed] + 8), collapse = ""),
    if (cut) paste(sprintf('<line class="c7pm-cut" x1="%.1f" x2="%.1f" y1="%g" y2="%g"/>',
      c7pm_x(c7pc_end), c7pm_x(c7pc_end), y[!c7pc_failed] - 8, y[!c7pc_failed] + 8), collapse = "")
    else paste(sprintf('<path class="c7pc-tri%s" d="M%.1f,%gl-9,-6v12z"/>', ifelse(off_life[!c7pc_failed], " is-dim", ""),
      c7pm_x(c7pc_end) + 13, y[!c7pc_failed]), collapse = ""),
    c7p_vmark(c7pm_x(c7pc_end), 38, c7pm_y(8) + 14, NULL),
    c7p_axis(c7pm_x, c7pm_y(8) + 22, c(0, 500, 1000, 1500), "czas pracy (h)"))
}

# Prawa część kadru: wzór w skrócie i jedna duża liczba.
c7pm_card <- function(label, formula, value, cls = "") paste0(
  '<rect class="c7pm-box" x="500" y="40" width="340" height="190" rx="6"/>',
  sprintf('<text class="c7p-subtle" x="520" y="72" font-size="16">%s</text>', label),
  sprintf('<text class="c7p-mono" x="520" y="112" font-size="20">%s</text>', formula),
  sprintf('<text class="c7pm-big %s" x="520" y="180" font-size="44">%s</text>', cls, value))

# Kadr 4: trzy liczby i prawdziwa średnia na jednej osi 0–2000 h.
c7pm_summary <- function() {
  x <- function(t) 70 + t / 2000 * 740
  mk <- function(t, row, cls, style, txt) paste0(
    sprintf('<line class="c7p-grid" x1="%.1f" x2="%.1f" y1="%g" y2="178"/>', x(t), x(t), 60 + row * 34),
    sprintf('<path class="c7pm-mark %s" style="%s" d="M%.1f,%gl9,10l-9,10l-9,-10z"/>', cls, style, x(t), 178),
    sprintf('<text class="c7p-mono" x="%.1f" y="%g" font-size="15" text-anchor="middle">%s</text>', x(t), 52 + row * 34, txt))
  paste0(
    sprintf('<rect class="c7pm-zone" x="%.1f" y="40" width="%.1f" height="160"/>', x(0), x(c7pc_lower) - x(0)),
    sprintf('<text class="c7p-subtle" x="%.1f" y="238" font-size="14">tu średnia być nie może: poniżej dolnej granicy</text>', x(0) + 4),
    mk(c7pc_naive, 0, "", "fill:var(--upwr-accent)", "rejestr 612.5 h"),
    mk(c7pc_lower, 1, "", "fill:var(--upwr-ink-subtle)", "dolna granica 906 h"),
    mk(c7pc_true, 2, "", "fill:var(--upwr-ink)", "prawdziwa średnia 1368.75 h"),
    mk(c7pc_est, 3, "", "fill:var(--upwr-cat-niebo)", "1/λ̂ = 1812.5 h"),
    sprintf('<line class="c7p-axis" x1="%.1f" x2="%.1f" y1="200" y2="200"/>', x(0), x(2000)),
    paste(sprintf('<line class="c7p-axis" x1="%.1f" x2="%.1f" y1="200" y2="205"/><text class="c7p-tick" x="%.1f" y="218">%d</text>',
      x(seq(0, 2000, 500)), x(seq(0, 2000, 500)), x(seq(0, 2000, 500)), as.integer(seq(0, 2000, 500))), collapse = ""))
}

c7p30_svg <- function(step) {
  aria <- c("Średnia z rejestru: tylko cztery wentylatory z awarią, 2450 godzin na 4 awarie, 612.5 godziny.",
    "Dolna granica: wszystkie osiem wentylatorów, działające ucięte w 1200 godzinach, 7250 godzin na 8, około 906 godzin.",
    "Szacunek jeden przez lambda z daszkiem: 7250 godzin na 4 awarie, 1812.5 godziny.",
    "Trzy rachunki na jednej osi: 612.5, 906 i 1812.5 godziny; prawdziwa średnia 1368.75 godziny.")[step]
  body <- switch(step,
    paste0(c7pm_lines(off_life = !c7pc_failed, in_denom = c7pc_failed),
      c7pm_card("1. średnia z rejestru awarii", "2450 h / 4 awarie", "612.5 h", "c7p-bad")),
    paste0(c7pm_lines(off_life = rep(FALSE, 8), in_denom = rep(TRUE, 8), cut = TRUE),
      c7pm_card("2. dolna granica (bez założeń)", "7250 h / 8 wentylatorów", "≈ 906 h")),
    paste0(c7pm_lines(off_life = rep(FALSE, 8), in_denom = c7pc_failed),
      c7pm_card("3. godziny pracy na awarię", "1/λ̂ = 7250 h / 4 awarie", "1812.5 h", "c7p-fill-a")),
    c7pm_summary())
  c7p_svg(860, if (step == 4) 256 else c7pm_y(8) + 62, aria, body)
}

c7p30_frames <- list(
  list(name = "Rejestr awarii",
    text = "Liczymy tylko wentylatory, które się zepsuły: ich godziny i ich liczbę. Działające znikają z obu miejsc.",
    read = NULL),
  list(name = "Dolna granica",
    text = "Wracają wszystkie godziny i wszystkie wentylatory, a działającym liczymy 1200 h, jakby wtedy zawiodły. Żyły dłużej, więc to pewna dolna granica.",
    read = NULL),
  list(name = "Godziny na awarię",
    text = "Te same godziny dzielimy przez liczbę awarii: działające dokładają godzin, ale nie awarii. Szacunek ma sens, jeśli ryzyko awarii nie zależy od wieku.",
    read = NULL),
  list(name = "Trzy liczby",
    text = "Prawdziwa średnia leży nad dolną granicą, bo musi. Rejestr awarii leży pod nią, więc jest błędem. Szacunek 1/λ̂ wyszedł za wysoko, bo te wentylatory nie psują się ze stałym ryzykiem.",
    read = "612.5 h < 906 h ≤ 1368.75 h (prawdziwa) < 1812.5 h")
)

c7p_30_ui <- tagList(c7pc_css, c7pm_css,
  c7p_frames_ui("P30", "przykłady", "Trzy sposoby liczenia λ z danych cenzorowanych", c7p30_frames, c7p30_svg))
