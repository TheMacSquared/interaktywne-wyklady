# PROTOTYPY PUNKTÓW STOP (2026-12-02) — grupa rn: cztery funkcje jako podróż ----
#
#   c7p_31_ui — „Cztery funkcje jako podróż” (P31), 5 kadrów policzonych w R; przyjęty
#               2026-12-02, zastąpił tabelę w podsekcji „Tempo to nie wynik: analogia
#               z prędkością”. Dwa równoległe obrazy: u góry trasa podróży
#               z samochodem i dwoma prędkościomierzami, u dołu park 100 wentylatorów.
#               Kadry 1–4: oferta A po 1000 h (liczby z przykładu 7.3): F, R, f, h.
#               Kadr 5: oferta B po 3000 h — jedzie wolno (mała f), ale to, co zostało,
#               znika szybko (duże h); 1/h jak w P25A.
#               Tempa w przeliczeniu na 100 h: f · 100 h to zepsute na 100 nowych,
#               h · 100 h to udział działających, które padną w najbliższych 100 h.
# Wymaga: stop_proto_common.R (c7p_svg, c7p_R, c7p_frames_ui, stałe ofert).

c7pn_state <- function(t, beta, eta) {
  R <- c7p_R(t, beta, eta); h <- (beta / eta) * (t / eta)^(beta - 1)
  list(t = t, F = 1 - R, R = R, h = h, f = h * R)
}
c7pn_a <- c7pn_state(1000, 1, c7p_mttf)        # przykład 7.3
c7pn_b <- c7pn_state(3000, c7p_beta, c7p_eta)  # koniec trasy oferty B

c7pn_css <- tags$style(HTML("
  .c7pn-road { fill: var(--upwr-surface-sunken); }
  .c7pn-done { fill: color-mix(in srgb, var(--upwr-accent) 70%, var(--upwr-surface)); }
  .c7pn-left { fill: color-mix(in srgb, var(--upwr-sage) 70%, var(--upwr-surface)); }
  .c7pn-cell-bad { fill: var(--upwr-accent); }
  .c7pn-cell-ok { fill: color-mix(in srgb, var(--upwr-sage) 80%, var(--upwr-surface)); }
  .c7pn-dim { opacity: .22; }
  .c7pn-next { fill: none; stroke: var(--upwr-ink); stroke-width: 2.2; }
  .c7pn-group { fill: none; stroke: var(--upwr-ink); stroke-width: 1.4; stroke-dasharray: 4 3; }
  .c7pn-dial { fill: none; stroke: var(--upwr-rule); stroke-width: 7; }
  .c7pn-arc { fill: none; stroke-width: 7; }
  .c7pn-needle { stroke: var(--upwr-ink); stroke-width: 2.4; }
  .c7pn-car { fill: var(--upwr-ink); }
  .c7pn-halo { paint-order: stroke; stroke: var(--upwr-surface); stroke-width: 4px; stroke-linejoin: round; }
"))

# Trasa: od x 120 do 600 na wysokości y 64; przejechana część to F.
c7pn_rx <- function(p) 110 + p * 360

c7pn_road <- function(s, hi) {
  x <- c7pn_rx(s$F)
  paste0(
    '<text x="16" y="50" font-size="17" font-weight="700">Podróż</text>',
    '<text class="c7p-subtle" x="16" y="70" font-size="13">trasa = hala</text>',
    sprintf('<rect class="c7pn-road" x="%g" y="56" width="%g" height="16" rx="8"/>', c7pn_rx(0), c7pn_rx(1) - c7pn_rx(0)),
    sprintf('<rect class="c7pn-done%s" x="%g" y="56" width="%.1f" height="16" rx="8"/>', if (hi %in% c("F", "f")) "" else " c7pn-dim", c7pn_rx(0), x - c7pn_rx(0)),
    sprintf('<rect class="c7pn-left%s" x="%.1f" y="56" width="%.1f" height="16" rx="8"/>', if (hi %in% c("R", "h", "end")) "" else " c7pn-dim", x, c7pn_rx(1) - x),
    # samochód: nadwozie i dwa koła nad trasą
    sprintf('<rect class="c7pn-car" x="%.1f" y="40" width="30" height="9" rx="2"/><path class="c7pn-car" d="M%.1f,40l5,-7h11l5,7z"/><circle class="c7pn-car" cx="%.1f" cy="51" r="4"/><circle class="c7pn-car" cx="%.1f" cy="51" r="4"/>',
      x - 30, x - 25, x - 23, x - 7),
    sprintf('<text class="c7p-subtle" x="%g" y="94" font-size="13">start</text><text class="c7p-subtle" x="%g" y="94" font-size="13" text-anchor="end">cel</text>', c7pn_rx(0), c7pn_rx(1)),
    sprintf('<text class="c7p-mono c7pn-halo" x="%.1f" y="94" font-size="14" text-anchor="middle">%s</text>',
      min(max(x, 250), 330), switch(hi, F = sprintf("przejechane %s", c7p_num(s$F, 3)), R = sprintf("zostało %s", c7p_num(s$R, 3)),
        f = "jak szybko jedzie", h = "jak szybko znika to, co zostało", end = sprintf("zostało tylko %s", c7p_num(s$R, 3)))))
}

# Prędkościomierz: łuk 180°, wartość v na skali 0–vmax, podpis pod spodem.
c7pn_gauge <- function(cx, v, vmax, label, value, cls, on) {
  r <- 34; cy <- 78; a <- pi * (1 - min(v, vmax) / vmax)
  arc <- function(a1) sprintf("M%.1f,%.1f A%g,%g 0 0 1 %.1f,%.1f", cx - r, cy, r, r, cx + r * cos(a1), cy - r * sin(a1))
  paste0(sprintf('<g%s>', if (on) "" else ' class="c7pn-dim"'),
    sprintf('<path class="c7pn-dial" d="M%.1f,%.1f A%g,%g 0 0 1 %.1f,%.1f"/>', cx - r, cy, r, r, cx + r, cy),
    sprintf('<path class="c7pn-arc" style="stroke:%s" d="%s"/>', cls, arc(a)),
    sprintf('<line class="c7pn-needle" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>', cx, cy, cx + (r - 8) * cos(a), cy - (r - 8) * sin(a)),
    sprintf('<text class="c7p-subtle" x="%.1f" y="%g" font-size="13" text-anchor="middle">%s</text>', cx, cy + 17, label),
    sprintf('<text class="c7p-mono" x="%.1f" y="%g" font-size="15" font-weight="700" text-anchor="middle">%s</text>', cx, cy + 40, value),
    '</g>')
}

# Park: 100 komórek kolumnami po 4 (zepsute z lewej, jak przejechana część trasy).
c7pn_park <- function(s, hi) {
  n_bad <- round(100 * s$F); n_ok <- 100 - n_bad
  n_next <- round(100 * s$f * 100)               # padną w najbliższych 100 h (na 100 nowych)
  i <- 0:99; x <- 110 + (i %/% 5) * 18; y <- 146 + (i %% 5) * 18
  bad <- i < n_bad; nxt <- i >= n_bad & i < n_bad + n_next
  dimb <- !(hi %in% c("F", "f", "end")); dimo <- !(hi %in% c("R", "h", "end"))
  xs <- x[!bad]
  paste0(
    '<text x="16" y="174" font-size="17" font-weight="700">Hala</text>',
    '<text class="c7p-subtle" x="16" y="194" font-size="13">100 sztuk</text>',
    paste(sprintf('<rect class="%s%s" x="%.1f" y="%.1f" width="15" height="15" rx="3"/>',
      ifelse(bad, "c7pn-cell-bad", "c7pn-cell-ok"), ifelse(bad & dimb | !bad & dimo, " c7pn-dim", ""), x, y), collapse = ""),
    if (hi %in% c("f", "h", "end") && n_next > 0) paste(sprintf('<rect class="c7pn-next" x="%.1f" y="%.1f" width="15" height="15" rx="3"/>', x[nxt], y[nxt]), collapse = "") else "",
    if (hi %in% c("h", "end")) sprintf('<rect class="c7pn-group" x="%.1f" y="141" width="%.1f" height="95" rx="4"/>', min(xs) - 4, max(xs) - min(xs) + 23) else "",
    if (hi == "f") '<rect class="c7pn-group" x="105" y="141" width="370" height="95" rx="4"/>' else "")
}

c7pn_read <- function(s, hi) {
  n_bad <- round(100 * s$F); n_next <- c7p_num(100 * s$f * 100, 1)
  v <- switch(hi,
    F = c(sprintf("%d / 100", n_bad), "zawiodło"),
    R = c(sprintf("%d / 100", 100 - n_bad), "działa"),
    f = c(sprintf("%s / 100", n_next), "nowych pada w 100 h"),
    h = c(sprintf("%s / %d", n_next, 100 - n_bad), "działających pada w 100 h"),
    end = c(sprintf("%s / %d", n_next, 100 - n_bad), "działających pada w 100 h"))
  sprintf('<text class="c7p-mono" x="500" y="186" font-size="24" font-weight="700">%s</text><text class="c7p-subtle" x="500" y="208" font-size="13">%s</text>', v[1], v[2])
}

c7p31_svg <- function(step) {
  hi <- c("F", "R", "f", "h", "end")[step]
  s <- if (step == 5) c7pn_b else c7pn_a
  gf <- 100 * s$f * 100; gh <- 100 * s$h * 100   # na 100 h: zepsute na 100 nowych; % działających
  aria <- c("Trasa przejechana w 0.487, hala: 49 ze 100 wentylatorów zawiodło.",
    "Zostało 0.513 trasy, hala: 51 ze 100 wentylatorów działa.",
    "Prędkość: 3.4 zepsutych na 100 nowych w ciągu 100 godzin.",
    "Prędkość w stosunku do tego, co zostało: 3.4 z 51 działających w ciągu 100 godzin, około 6.7 procent.",
    "Oferta B po 3000 godzinach: jedzie wolno, 0.9 na 100 nowych, ale z czterech działających w 100 godzin znika około 21 procent.")[step]
  c7p_svg(730, 250, aria,
    c7pn_road(s, hi),
    c7pn_gauge(560, gf, 5, "f · 100 h", sprintf("%s na 100", c7p_num(gf, 1)), "var(--upwr-cat-niebo)", hi %in% c("f", "h", "end")),
    c7pn_gauge(670, gh, 25, "h · 100 h", sprintf("%s%%", c7p_num(gh, 1)), "var(--upwr-cat-terakota)", hi %in% c("h", "end")),
    c7pn_park(s, hi), c7pn_read(s, hi))
}

c7p31_frames <- list(
  list(name = "Przejechane",
    text = "F(t) to przejechana część trasy. W hali: jaka część wentylatorów już zawiodła.",
    read = sprintf("oferta A, t = 1000 h: F = %s", c7p_num(c7pn_a$F, 3))),
  list(name = "Zostało",
    text = "R(t) to część trasy, która została. W hali: jaka część jeszcze działa.",
    read = sprintf("R = %s; F + R = 1", c7p_num(c7pn_a$R, 3))),
  list(name = "Prędkość",
    text = "f(t) to prędkość: jak szybko teraz przybywa zepsutych, licząc na wszystkie nowe wentylatory. Obwiedzione komórki padną w najbliższych 100 h.",
    read = sprintf("f = %s na godzinę ≈ 3.4 na 100 nowych w 100 h", c7p_num(c7pn_a$f, 6))),
  list(name = "Względem reszty",
    text = "h(t) to prędkość w stosunku do tego, co zostało: te same awarie, ale liczone na działające. Dlatego hazard jest prawie dwa razy większy od gęstości.",
    read = sprintf("h = %s na godzinę ≈ 3.4 z 51 działających w 100 h", c7p_num(c7pn_a$h, 6))),
  list(name = "Koniec trasy",
    text = "Oferta B po 3000 h: samochód jedzie już wolno (mała gęstość), ale zostało tak mało, że znika w szybkim tempie (duży hazard).",
    read = sprintf("f ≈ %s, h ≈ %s na godzinę; przy tym tempie reszta znika za 1/h ≈ %d h",
      c7p_num(c7pn_b$f, 6), c7p_num(c7pn_b$h, 5), round(1 / c7pn_b$h)))
)

c7p_31_ui <- tagList(c7pn_css,
  c7p_frames_ui("P31", "pojęcie", "Cztery funkcje czasu życia: F(t), R(t), f(t), h(t)", c7p31_frames, c7p31_svg))
