# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa re: P11B, P12 (wykład 10) -----
#
#   i10p_11b_ui — Pojęcie (kadry) „Lejek 10 000 okresów pracy” (P11B): 5 kadrów, trzy poziomy pasków,
#                 każdy niższy jest powiększeniem fragmentu wyższego.
#   i10p_12_ui  — Scena „Czy roczne ryzyko utraty ochrony wynosi 64%?” (P12): siatka 1000 lat,
#                 4 kadry; położenia kratek losowane raz, ze stałym ziarnem (set.seed(10)).
# Wymaga: stop_proto_common.R (i10p_cfg, i10p_mission, i10p_panel, i10p_frames_ui, i10p_scene_ui,
# i10p_svg, i10p_p, i10p_num) oraz risk_math.R / risk_block.R (risk_fmt_p).
# Liczby modelu tylko z i10p_cfg i i10p_mission(); w tekstach i odczytach sprintf z policzonych
# wartości. Jedyne stałe w tym pliku to wymiary rysunku (px) i układ siatki 50 × 20 = 1000 lat.

# ============================================================================
# WSPÓLNE: rachunek okresu pracy i rysowanie schematu
# ============================================================================

i10re_m_exp <- i10p_mission()

# Liczba z kropką, bez końcowych zer (do tekstów); całe liczby bez części dziesiętnej.
i10re_fmt <- function(x) if (abs(x - round(x)) < 1e-9) sprintf("%d", round(x)) else sprintf("%.1f", x)

# Tekst SVG: x, y, anchor („start”, „middle”, „end”), klasa opcjonalna, rozmiar w px.
i10re_txt <- function(x, y, text, anchor = "middle", cls = NULL, size = 14, extra = "") {
  sprintf('<text%s x="%g" y="%g" font-size="%g" text-anchor="%s"%s>%s</text>',
    if (is.null(cls)) "" else sprintf(' class="%s"', cls), x, y, size, anchor, extra, text)
}

# Połączenie schematu (klasa i10p-link).
i10re_link <- function(x1, y1, x2, y2) sprintf('<line class="i10p-link" x1="%g" y1="%g" x2="%g" y2="%g"/>', x1, y1, x2, y2)

# ============================================================================
# P11B — POJĘCIE (KADRY) „LEJEK 10 000 OKRESÓW PRACY”
# ============================================================================

i10p11_n <- 10000

# Lejek: liczby okresów pracy na każdym poziomie (ten sam rachunek co we wzorze 9.4).
i10re_11 <- local({
  m <- i10p_mission()
  dem <- i10p11_n * i10p_cfg$init
  miss <- dem * m$miss
  det <- dem - miss
  cool <- det * m$cooling_failure
  ok <- det * m$system_r
  list(dem = dem, miss = miss, det = det, cool = cool, ok = ok,
       loss = miss + cool, top = m$top, miss_p = m$miss, sys = m$system_r,
       init = i10p_cfg$init)
})

i10re_11_frames <- list(
  list(name = "10 000 okresów pracy",
    text = "Jednostką rachunku jest okres pracy. Zaczynamy od 10 000 porównywalnych okresów pracy.",
    read = NULL),
  list(name = "Przegrzanie",
    text = sprintf("Komora przegrzewa się w %s z nich. Tylko w tych okresach pracy można utracić ochronę.",
      i10re_fmt(i10re_11$dem)),
    read = NULL),
  list(name = "Przeoczenia",
    text = sprintf("Detektor przeocza %s przegrzań, czyli %s okresów pracy.",
      sprintf("%g%%", round(100 * i10re_11$miss_p, 6)), i10re_fmt(i10re_11$miss)),
    read = NULL),
  list(name = "Chłodzenie",
    text = sprintf("W %s wykrytych okresach pracy układ musi przepracować cały okres pracy. Nie udaje się to w %s z nich.",
      i10re_fmt(i10re_11$det), i10re_fmt(i10re_11$cool)),
    read = NULL),
  list(name = "Razem",
    text = sprintf("Ochronę tracimy w około %d okresach pracy na %s.", round(i10re_11$loss), format(i10p11_n, big.mark = " ", scientific = FALSE)),
    read = sprintf("P(TOP) = %s · [1 − %s · %s] = %s",
      i10p_num(i10re_11$init, 3), i10p_num(1 - i10re_11$miss_p, 3), i10p_num(i10re_11$sys, 3),
      i10p_p(i10re_11$top)))
)

# Rysunek kadru k (1–5): paski na trzech poziomach, połączenia jak w lupie.
i10re_11_svg <- function(k) {
  R <- i10re_11
  W <- 740; x0 <- 30; h <- 44
  y1 <- 20; y2 <- 116; y3 <- 212
  frag <- max(6, W * R$dem / i10p11_n)      # fragment poziomu 1 (min. 6 px)
  miss_w <- W * R$miss / R$dem              # przeoczone na poziomie 2
  cool_w <- W * R$cool / R$det              # awarie chłodzenia na poziomie 3
  col <- list(all = "#e3eaef", hot = "#ffce88", lost = "#d7633c", ok = "#b9dadd")
  p <- character(0)
  add <- function(...) p <<- c(p, ...)
  bar <- function(x, y, w, fill) rs_box(x, y, w, h, fill)
  lab <- function(x, y, text, anchor = "middle", fill = "#142842", weight = 600) rs_text(x, y, text, 15.5, fill, weight, anchor)

  # Poziom 1: 10 000 okresów pracy, od kadru 2 z wyróżnionym fragmentem.
  add(bar(x0, y1, W, col$all), lab(x0 + W / 2, y1 + 28, "10 000 okresów pracy"))
  if (k >= 2) add(sprintf('<rect x="%g" y="%g" width="%g" height="%g" fill="%s" stroke="#142842" stroke-width="1"/>', x0, y1, frag, h, col$hot),
    i10re_link(x0, y1 + h, x0, y2), i10re_link(x0 + frag, y1 + h, x0 + W, y2))

  # Poziom 2: 50 z przegrzaniem, od kadru 3 podzielone na przeoczone i wykryte.
  if (k == 2) add(bar(x0, y2, W, col$hot), lab(x0 + W / 2, y2 + 28, sprintf("%s z przegrzaniem komory", i10re_fmt(R$dem))))
  if (k >= 3) add(bar(x0, y2, miss_w, col$lost), bar(x0 + miss_w, y2, W - miss_w, col$hot),
    lab(x0 + 8, y2 - 10, sprintf("%s przeoczone", i10re_fmt(R$miss)), "start", "var(--upwr-ink)"),
    lab(x0 + miss_w + (W - miss_w) / 2, y2 + 28, sprintf("%s wykryte", i10re_fmt(R$det))))

  # Poziom 3: wykryte okresy pracy, od kadru 4 podzielone na awarie chłodzenia i utrzymaną ochronę.
  if (k >= 4) add(i10re_link(x0 + miss_w, y2 + h, x0, y3), i10re_link(x0 + W, y2 + h, x0 + W, y3),
    bar(x0, y3, cool_w, col$lost), bar(x0 + cool_w, y3, W - cool_w, col$ok),
    lab(x0 + cool_w / 2, y3 + 28, sprintf("%s bez chłodzenia", i10re_fmt(R$cool)), fill = "#ffffff", weight = 700),
    lab(x0 + cool_w + (W - cool_w) / 2, y3 + 28, sprintf("%s z utrzymaną ochroną", i10re_fmt(R$ok))))

  # Kadr 5: wynik.
  if (k == 5) add('<rect x="170" y="282" width="460" height="52" rx="8" fill="#fbf1da" stroke="#d7633c" stroke-width="2"/>',
    rs_text(400, 315, sprintf("%s + %s ≈ %d okresów pracy bez ochrony", i10re_fmt(R$miss), sprintf("%.1f", R$cool), round(R$loss)), 19, "#142842", 700))
  i10p_svg(800, 346, c(
    sprintf("Pasek: %s okresów pracy.", format(i10p11_n, big.mark = " ", scientific = FALSE)),
    sprintf("Poziom przegrzania: %s okresów pracy.", i10re_fmt(R$dem)),
    sprintf("Poziom przegrzania podzielony na przeoczone %s i wykryte %s.", i10re_fmt(R$miss), i10re_fmt(R$det)),
    sprintf("Poziom wykrytych okresów pracy podzielony na awarie chłodzenia %s i ochronę utrzymaną %s.", i10re_fmt(R$cool), i10re_fmt(R$ok)),
    sprintf("Wynik: około %d okresów pracy na %s bez ochrony.", round(R$loss), format(i10p11_n, big.mark = " ", scientific = FALSE)))[k], p)
}

i10p_11b_ui <- i10p_frames_ui("P11B", "Scena", "Ile z 10 000 okresów pracy kończy się utratą ochrony?", i10re_11_frames,
  function(i) i10re_11_svg(i), proto = FALSE)

# ============================================================================
# P12 — PRZYPADEK BRZEGOWY „TYSIĄC LAT PO TRZY OKRESY PRACY”
# ============================================================================

i10re_12_m <- i10p_mission()
i10re_12_k <- i10p_cfg$missions
i10re_12_p <- list(
  sys = 1 - i10re_12_m$system_r^i10re_12_k,            # układ by zawiódł w co najmniej jednym okresie pracy
  dem = 1 - (1 - i10p_cfg$init)^i10re_12_k,            # przegrzanie w co najmniej jednym okresie pracy
  year = 1 - (1 - i10re_12_m$top)^i10re_12_k)          # utrata ochrony w roku
i10re_12_n <- lapply(i10re_12_p, function(p) round(1000 * p))   # liczba lat na 1000

# Losowanie kratek: 1000 lat = siatka 50 × 20. Ziarno stałe, losowanie raz.
i10re_12_sel <- local({
  set.seed(10)
  fail <- sample(1000L, i10re_12_n$sys)
  dem <- sample(1000L, i10re_12_n$dem)
  loss <- sample(dem, i10re_12_n$year)
  list(fail = fail, dem = dem, loss = loss)
})

# Kratki jako wektor: indeks 1..1000 → pozycja w siatce 50 × 20 (kratka 13 px, odstęp 2 px).
i10re_cells <- function(idx, cls, x0 = 26, y0 = 16) {
  if (!length(idx)) return("")
  col <- (idx - 1L) %% 50L
  row <- (idx - 1L) %/% 50L
  paste(sprintf('<rect class="%s" x="%g" y="%g" width="13" height="13" rx="2"/>', cls, x0 + 15 * col, y0 + 15 * row),
    collapse = "")
}

# Legenda pod siatką: element pojawia się razem z kadrem, w którym wchodzi.
i10re_12_legend <- function(k) {
  item <- function(x, cls, text) paste0(
    sprintf('<rect class="%s" x="%g" y="342" width="13" height="13" rx="2"/>', cls, x),
    i10re_txt(x + 22, 353, text, anchor = "start"))
  paste0(
    if (k >= 2) item(200, "i10p-fill-warn", "układ by zawiódł") else "",
    if (k >= 3) item(390, "i10p-fill-idle i10re-dem", "było przegrzanie") else "",
    if (k >= 4) item(580, "i10p-fill-bad i10re-dem", "utrata ochrony") else "")
}

i10re_12_svg <- function(k) {
  s <- i10re_12_sel
  fail <- if (k >= 2) s$fail else integer(0)
  rest <- setdiff(seq_len(1000L), fail)
  body <- if (k == 1) {
    i10re_cells(seq_len(1000L), "i10p-fill-idle")
  } else if (k == 2) {
    paste0(i10re_cells(rest, "i10p-fill-idle"), i10re_cells(fail, "i10p-fill-warn"))
  } else {
    loss_idx <- if (k == 4) s$loss else integer(0)
    dem_cells <- vapply(s$dem, function(d) {
      cls <- if (d %in% loss_idx) "i10p-fill-bad" else if (d %in% fail) "i10p-fill-warn" else "i10p-fill-idle"
      i10re_cells(d, paste(cls, "i10re-dem"))
    }, character(1))
    paste0(
      i10re_cells(rest, "i10p-fill-idle"),
      sprintf('<g opacity=".35">%s</g>', i10re_cells(fail, "i10p-fill-warn")),
      paste(dem_cells, collapse = ""))
  }
  i10p_svg(800, 380, c("Siatka 1000 kratek: każda to jeden rok.",
    sprintf("Kratki, w których układ by zawiódł: %d z 1000.", i10re_12_n$sys),
    sprintf("Kratki z przegrzaniem: %d z 1000, obwiedzione.", i10re_12_n$dem),
    sprintf("Kratki z utratą ochrony: %d z 1000, wypełnione.", i10re_12_n$year))[k],
    body, i10re_12_legend(k))
}

i10re_12_frames <- list(
  list(name = "1000 lat",
    text = sprintf("Kierownik utrzymania napisał w raporcie: „W roku są trzy okresy pracy, więc roczne ryzyko wynosi 1 − %s³, czyli %.0f%%”. Sprawdźmy to na 1000 lat. Każda kratka to jeden rok z trzema okresami pracy po %s %s.",
      i10p_num(i10re_12_m$system_r, 3), 100 * i10re_12_p$sys, i10p_cfg$time, i10p_cfg$unit),
    read = NULL),
  list(name = "Układ by zawiódł",
    text = sprintf("Gdyby układ chłodzenia musiał pracować w każdym okresie pracy, zawiódłby w co najmniej jednym z trzech okresów pracy w %d latach na 1000.",
      i10re_12_n$sys),
    read = sprintf("1 − %s³ = %s", i10p_num(i10re_12_m$system_r, 3), i10p_p(i10re_12_p$sys))),
  list(name = "Przegrzanie",
    text = sprintf("Układ jest potrzebny tylko wtedy, gdy komora się przegrzeje. Zdarza się to w %d latach na 1000.",
      i10re_12_n$dem),
    read = sprintf("1 − %s³ = %s", i10p_num(1 - i10p_cfg$init, 3), i10p_p(i10re_12_p$dem))),
  list(name = "Utrata ochrony",
    text = sprintf("Ochronę tracimy w %d latach na 1000, nie w %d. Raport kierownika opisuje sam układ chłodzenia i pomija to, że jest on potrzebny tylko przy przegrzaniu.",
      i10re_12_n$year, i10re_12_n$sys),
    read = sprintf("P_rok = 1 − (1 − %s)³ = %s", i10p_p(i10re_12_m$top), i10p_p(i10re_12_p$year)))
)

i10p_12_ui <- tagList(
  # Kolory „Ogień i noc”; w trybie ciemnym te same znaczenia na granatowych kratkach.
  tags$style(HTML("
    [data-proto='P12'] .i10p-fill-idle { fill: #e3eaef; stroke: #cfdbe3; }
    [data-proto='P12'] .i10p-fill-warn { fill: #ffce88; }
    [data-proto='P12'] .i10p-fill-bad { fill: #d7633c; }
    [data-proto='P12'] .i10re-dem { stroke: #142842; stroke-width: 2.5; }
    html[data-lc-theme='dark'] [data-proto='P12'] .i10p-fill-idle { fill: #2d4a6c; stroke: #2d4a6c; }
    html[data-lc-theme='dark'] [data-proto='P12'] .i10re-dem { stroke: #ffffff; }
  ")),
  i10p_frames_ui("P12", "Scena", "Czy roczne ryzyko utraty ochrony wynosi 64%?", i10re_12_frames,
    function(i) i10re_12_svg(i), proto = FALSE))
