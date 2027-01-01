# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa wy: P10, P12, P16A, P18 ----------
#
# Ryciny lcSF liczone w przeglądarce (modules/proto_wy.js, window.lcSF); R składa
# tylko kontenery lc_sf_figure() i odczyty. Bez renderUI i bez input$.
#
#   f9p_10_ui  — przypadek brzegowy „Suma liczy narożnik dwa razy” (P10): suwaki d i s,
#                rycina f9_suma, stałe osie 0–0.6, pasy detekcji i tłumienia, narożnik.
#   f9p_12_ui  — przypadek brzegowy „Dwa wystąpienia, jedno źródło” (P12): suwak q,
#                rycina f9_powtorzenie, prawdziwy wynik i błędne OR / AND na jednej osi.
#   f9p_16a_ui — piaskownica „Ta sama redukcja każdego liścia” (P16A): suwak r,
#                rycina f9_ranking, trzy słupki spadku na stałej osi 0–100%.
#   f9p_18_ui  — pojęcie „Przedział zamiast punktu” (P18): statyczna rycina f9_przedzial,
#                pas d od 0.02 do 0.10 i przedział wyniku.
# Wymaga: stop_proto_common.R (f9p_panel, f9p_read, f9p_pi, f9p_d, f9p_s, f9p_top),
# R/lc_stat_figures.R, R/lecture_layout.R oraz modules/proto_wy.js.

# ============================================================================
# P10 — SUMA LICZY NAROŻNIK DWA RAZY
# ============================================================================

f9p_10_ui <- f9p_panel("P10", "przypadek brzegowy", "Błąd przybliżenia sumą",
  lc_sf_figure("f9_suma",
    control = list(
      lc_sf_slider("f9p10_d", "P(D | I)", 0.01, 0.5, 0.05, 0.01),
      lc_sf_slider("f9p10_s", "P(S | I)", 0.01, 0.5, 0.08, 0.01)),
    toolbar = lc_readouts(f9p_read("sum", "Suma P(D | I) + P(S | I)"), f9p_read("ex", "Dokładnie"),
      f9p_read("cor", "Narożnik (iloczyn)", upwr_accent), f9p_read("err", "Błąd sumy")),
    ratio = "1.5/1", max_height = "400px", legend = TRUE,
    after = lc_caption("Pole całego kwadratu to 1; oś pokazuje jego róg do 0.6. Suma dodaje oba pasy, więc narożnik wchodzi do niej dwa razy."))
)

# ============================================================================
# P12 — DWA WYSTĄPIENIA, JEDNO ŹRÓDŁO
# ============================================================================

f9p_12_ui <- f9p_panel("P12", "przypadek brzegowy", "Powtórzone zdarzenie pod OR i pod AND",
  lc_sf_figure("f9_powtorzenie",
    control = lc_sf_slider("f9p12_q", "q", 0.01, 0.2, 0.05, 0.01),
    toolbar = lc_readouts(f9p_read("q1", "Jedno zdarzenie"),
      f9p_read("or", "Błędne OR kopii"),
      f9p_read("and", "Błędne AND kopii", upwr_accent)),
    ratio = "2.2/1", max_height = "360px", legend = TRUE,
    after = lc_caption("Pod OR błąd zawyża wynik najwyżej dwukrotnie. Pod AND krzywa przykleja się do zera: im rzadsze zdarzenie, tym większe zaniżenie."))
)

# ============================================================================
# P24 — REDUKCJA BEZWZGLĘDNA I WZGLĘDNA (scena z rachunkami, przed P16A)
# ============================================================================
# Tabela jako rysunek: liść, parametr przed → po, zmiana parametru, spadek P(TOP),
# P(TOP) po zmianie.

f9p24_leaves <- list(
  list(lab = "Zapłon", par = "P(I)", p = f9p_pi, ib = risk_gate_or(c(f9p_d, f9p_s))),
  list(lab = "Czujka milczy", par = "P(D | I)", p = f9p_d, ib = f9p_pi * (1 - f9p_s)),
  list(lab = "Instalacja nie gasi", par = "P(S | I)", p = f9p_s, ib = f9p_pi * (1 - f9p_d)))

# mode: "base" (same wartości), "abs" (każdy parametr − delta), "rel" (każdy · (1 − r)).
f9p24_svg <- function(mode, delta = 0.004, r = 0.2) {
  num <- function(x) formatC(x, format = "fg", digits = 3, flag = "")
  pct <- function(x) paste0(formatC(100 * x, format = "f", digits = if (100 * x < 10) 1 else 0), "%")
  hx <- c(10, 186, 328, 470, 706); bar <- 90; rh <- 50; y0 <- 62
  head <- paste0(
    sprintf('<text x="%d" y="26" font-size="14" font-weight="700">Liść</text>', hx[1]),
    sprintf('<text x="%d" y="26" font-size="14" font-weight="700">Parametr</text>', hx[2]),
    if (mode != "base") paste0(
      sprintf('<text x="%d" y="26" font-size="14" font-weight="700">Zmiana parametru</text>', hx[3]),
      sprintf('<text x="%d" y="26" font-size="14" font-weight="700">Spadek P(TOP)</text>', hx[4]),
      sprintf('<text x="%d" y="26" font-size="14" font-weight="700">P(TOP) po zmianie</text>', hx[5])),
    '<line x1="0" y1="38" x2="860" y2="38" class="f9p24-rule"/>')
  rows <- vapply(seq_along(f9p24_leaves), function(k) {
    L <- f9p24_leaves[[k]]; y <- y0 + (k - 1) * rh
    new <- switch(mode, base = L$p, abs = L$p - delta, rel = (1 - r) * L$p)
    dp <- (L$p - new) * L$ib; share <- dp / f9p_top
    paste0(
      sprintf('<text x="%d" y="%d" font-size="15" font-weight="600">%s</text>', hx[1], y, L$lab),
      sprintf('<text class="f9p-subtle" x="%d" y="%d" font-size="12.5">%s</text>', hx[1], y + 17, L$par),
      sprintf('<text class="f9p-mono" x="%d" y="%d" font-size="15">%s</text>', hx[2], y + 6,
        if (mode == "base") num(L$p) else paste(num(L$p), "→", num(new))),
      if (mode != "base") paste0(
        sprintf('<text class="f9p-mono" x="%d" y="%d" font-size="15">−%s (−%s)</text>', hx[3], y + 6, num(L$p - new), pct((L$p - new) / L$p)),
        sprintf('<rect class="f9p24-bar" x="%d" y="%d" width="%.1f" height="18" rx="2"/>', hx[4], y - 8, bar * share),
        sprintf('<text class="f9p-mono" x="%.1f" y="%d" font-size="14">%s (%s)</text>', hx[4] + bar * share + 8, y + 6, num(dp), pct(share)),
        sprintf('<text class="f9p-mono" x="%d" y="%d" font-size="15" font-weight="700">%s</text>', hx[5], y + 6, num(f9p_top - dp))),
      if (k < 3) sprintf('<line x1="0" y1="%d" x2="860" y2="%d" class="f9p24-rule is-soft"/>', y + 28, y + 28) else "")
  }, "")
  f9p_svg(860, y0 + 2 * rh + 34, switch(mode, base = "Stan wyjściowy parametrów liści.",
    abs = sprintf("Redukcja bezwzględna: każdy parametr obniżony o %s.", delta),
    rel = sprintf("Redukcja względna r = %s: każdy parametr obniżony o %s%% swojej wartości.", r, 100 * r)), head, rows)
}

f9p24_css <- tags$style(HTML("
  .f9p24-rule { stroke: var(--upwr-ink); stroke-width: 1.2; }
  .f9p24-rule.is-soft { stroke: var(--upwr-rule); stroke-width: 1; }
  .f9p24-bar { fill: var(--upwr-secondary); }
"))

f9p24_frames <- list(
  list(name = "Stan wyjściowy", mode = "base",
    text = "Mamy pieniądze na poprawę jednego elementu. Żeby porównać trzy liście, musimy ustalić, o ile poprawiamy każdy z nich. Są dwa sposoby.",
    read = "P(TOP) = 0.005 · 0.126 = 0.00063"),
  list(name = "Redukcja bezwzględna", mode = "abs",
    text = "Redukcja bezwzględna: od każdego parametru odejmujemy tę samą liczbę, tu 0.004. Zapłon wygrywa zdecydowanie, ale porównanie jest nieuczciwe: dla zapłonu to usunięcie 80% przypadków, a dla czujki tylko 8%.",
    read = "spadek P(TOP) = 0.004 · I_B(i); np. zapłon: 0.004 · 0.126 = 0.000504, więc P(TOP) = 0.00063 − 0.000504 = 0.000126"),
  list(name = "Redukcja względna r = 0.2", mode = "rel", r = 0.2,
    text = "Redukcja względna r: każdy parametr obniżamy o ten sam ułamek własnej wartości, czyli p_i zastępujemy przez (1 − r) · p_i. Przy r = 0.2 każdy element staje się o 20% lepszy. Teraz kolejność to zapłon, instalacja, czujka.",
    read = "np. instalacja: 0.08 → 0.8 · 0.08 = 0.064; spadek P(TOP) = 0.016 · 0.00475 = 0.000076, więc P(TOP) = 0.00063 − 0.000076 = 0.000554"),
  list(name = "Redukcja względna r = 0.5", mode = "rel", r = 0.5,
    text = "Przy r = 0.5 wszystkie spadki rosną w tej samej proporcji, a kolejność się nie zmienia. Spadek procentowy podzielony przez r jest stały dla każdego liścia: to istotność krytyczna.",
    read = "50% / 0.5 = 1; 30% / 0.5 ≈ 0.60; 18% / 0.5 ≈ 0.37"))

f9p_24_ui <- tagList(f9p24_css, f9p_frames_ui("P24", "przykłady", "Redukcja bezwzględna i względna parametru",
  lapply(f9p24_frames, function(f) list(name = f$name, text = f$text, read = f$read)),
  svg = function(i) { f <- f9p24_frames[[i]]; f9p24_svg(f$mode, r = if (is.null(f$r)) 0.2 else f$r) }))

# ============================================================================
# P16A — TA SAMA REDUKCJA KAŻDEGO LIŚCIA (piaskownica, słupki)
# ============================================================================

f9p_16a_ui <- f9p_panel("P16A", "piaskownica", "Ranking liści przy tej samej redukcji P",
  lc_sf_figure("f9_ranking",
    control = lc_sf_slider("f9p16_r", "Redukcja względna r", 0, 0.9, 0.5, 0.05),
    toolbar = lc_readouts(f9p_read("ri", "Zapłon"), f9p_read("rs", "Tłumienie"),
      f9p_read("rd", "Detekcja")),
    ratio = "2.2/1", max_height = "360px",
    config = list(pi = f9p_pi, d = f9p_d, s = f9p_s, top = f9p_top),
    after = lc_caption("Oś jest stała: 100% to całe wyjściowe P(TOP) = 0.00063. Zmiana r zmienia wysokość słupków, ale nie ich kolejność."))
)

# ============================================================================
# P18 — PRZEDZIAŁ ZAMIAST PUNKTU (pojęcie, bez kontrolek)
# ============================================================================

f9p_18_ui <- f9p_panel("P18", "pojęcie", "Niepewność parametrów: przedział P(TOP)",
  lc_sf_figure("f9_przedzial",
    ratio = "2.2/1", max_height = "360px",
    after = tagList(
      lc_readouts(
        lc_readout("Wartość punktowa", "6.3 na 10 000"),
        lc_readout("Przedział P(TOP)", "4.9 – 8.6 na 10 000", color = upwr_accent),
        lc_readout("Przedział d", "0.02 – 0.10")),
      lc_caption("Pas to wszystko, co wiemy o d. Pionowa rozpiętość linii nad pasem to przedział wyniku: od 4.9 do 8.6 nieopanowanych pożarów na 10 000 magazyno-lat, czyli P(TOP) od 0.000492 do 0.00086 wokół punktu 0.00063.")))
)
