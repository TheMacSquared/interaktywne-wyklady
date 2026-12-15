# PROTOTYPY PUNKTÓW STOP (2026-12-01) — grupa rj: hazard przez styczną (P25A, P26; przyjęte 2026-12-02, P25B odrzucony) ----------
#
#   c7p_25a_ui — Piaskownica „Styczna do F(t) aż do jedynki” (P25A): rycina lcSF
#                c7_styczna (modules/proto_rj.js). Styczna do F(t) w punkcie t ma
#                nachylenie f(t); przedłużona dochodzi do F = 1 po R(t)/f(t) = 1/h(t)
#                godzinach. Oferta A: zawsze 1500 h; oferta B: maleje z wiekiem.
#   c7p_26_ui  — Scena „Styczna zawsze 1500 h dalej” (P26), 4 kadry policzone w R:
#                oferta A przy t = 500, 1000, 2000 h (zawsze 1500 h: brak pamięci),
#                potem oferta B przy tych samych t (2866, 1433, 717 h: hazard rośnie).
# Odczyt dla studenta: „gdyby park dalej tracił działające w dzisiejszym tempie,
# wszystkie działające padłyby za 1/h(t) godzin”. To czas przy niezmienionym
# trendzie, nie oczekiwany pozostały czas życia (wyjątek: rozkład wykładniczy).
# Wymaga: stop_proto_common.R (c7p_panel, c7p_read, c7p_frames_ui, c7p_R, stałe ofert).

c7pj_cfg <- list(mttf = c7p_mttf, beta = c7p_beta, eta = c7p_eta, tmax = 4500)

# Hazard i „czas do jedynki” 1/h(t) dla Weibulla (β = 1: wykładniczy z MTTF = η).
c7pj_h <- function(t, beta, eta) (beta / eta) * (t / eta)^(beta - 1)
c7pj_gap <- function(t, beta, eta) 1 / c7pj_h(t, beta, eta)

c7pj_offer <- c("oferta A: wykładniczy" = "a", "oferta B: Weibull β = 2" = "b")

# ============================================================================
# P25A — PIASKOWNICA „STYCZNA DO F(t) AŻ DO JEDYNKI”
# ============================================================================

c7p_25a_ui <- c7p_panel("P25A", "piaskownica", "Hazard h(t) a styczna do F(t)", c7p_css,
  lc_sf_figure("c7_styczna",
    control = list(
      lc_sf_slider("c7p25a_t", "Czas t", 100, 3000, 1000, 50, suffix = " h"),
      lc_segmented("c7p25a_offer", "Model", c7pj_offer)),
    toolbar = lc_readouts(c7p_read("F", "F(t)"), c7p_read("f", "f(t) [1/h]"),
      c7p_read("h", "h(t) [1/h]"), c7p_read("gap", "1/h(t)", upwr_accent)),
    ratio = "2.1/1", max_height = "380px", legend = TRUE,
    config = c7pj_cfg,
    after = tagList(
      tags$p(class = "c7p-read", "Przy tym tempie wszystkie działające padłyby za ≈ ", lc_sf_value("gap2")),
      lc_caption("Styczna ma nachylenie f(t): o tyle na godzinę rośnie dziś udział zepsutych. Do jedynki brakuje R(t), czyli działających. Brakujące R(t) podzielone przez tempo f(t) daje R(t)/f(t) = 1/h(t), jak w analogii z podróżą: to, co zostało, podzielone przez dzisiejszą prędkość. To czas przy niezmienionym tempie, a nie oczekiwany dalszy czas życia; oba zgadzają się tylko przy stałym hazardzie.")))
)

# ============================================================================
# P26 — SCENA „STYCZNA ZAWSZE 1500 H DALEJ”
# ============================================================================

c7p26_t <- c(500, 1000, 2000)
c7p26_gap <- list(a = c7pj_gap(c7p26_t, 1, c7p_mttf))
c7p32_gap <- c7pj_gap(c7p26_t, c7p_beta, c7p_eta)   # P32: 2866, 1433, 717 h

c7pj_css <- tags$style(HTML("
  .c7pj-tan { stroke: var(--upwr-accent); stroke-width: 2.2; fill: none; }
  .c7pj-r { stroke: var(--upwr-sage); stroke-width: 3.2; fill: none; }
  .c7pj-brace { stroke: var(--upwr-ink); stroke-width: 2.2; fill: none; }
  .c7pj-leg { stroke: var(--upwr-ink-subtle); stroke-width: 1.2; stroke-dasharray: 2 3; fill: none; }
  .c7pj-dim { opacity: .3; }
  .c7pj-halo { paint-order: stroke; stroke: var(--upwr-surface); stroke-width: 4px; stroke-linejoin: round; }
"))

# Geometria: oś czasu 0–4500 h, F od 0 (dół) do 1; nad poziomem 1 trzy rzędy klamer.
c7pj_x0 <- 80; c7pj_w <- 720; c7pj_tmax <- 4500
c7pj_base <- 330; c7pj_top <- 140
c7pj_x <- function(t) c7pj_x0 + pmin(t, c7pj_tmax) / c7pj_tmax * c7pj_w
c7pj_y <- function(p) c7pj_base - p * (c7pj_base - c7pj_top)
c7pj_row <- function(k) c7pj_top - 26 - (k - 1) * 28

c7pj_yaxis <- function() paste0(
  sprintf('<line class="c7p-axis" x1="%g" x2="%g" y1="%g" y2="%g"/>', c7pj_x0 - 8, c7pj_x0 - 8, c7pj_y(0), c7pj_y(1)),
  paste(sprintf('<line class="c7p-axis" x1="%g" x2="%g" y1="%.1f" y2="%.1f"/><text class="c7p-tick" style="text-anchor:end" x="%g" y="%.1f">%s</text>',
    c7pj_x0 - 13, c7pj_x0 - 8, c7pj_y(c(0, .5, 1)), c7pj_y(c(0, .5, 1)), c7pj_x0 - 17, c7pj_y(c(0, .5, 1)) + 4, c("0", "0.5", "1")), collapse = ""),
  sprintf('<text class="c7p-subtle" x="24" y="%.1f" font-size="12" transform="rotate(-90 24 %.1f)" text-anchor="middle">F(t): udział zepsutych</text>',
    c7pj_y(.5), c7pj_y(.5)))

# Jedna styczna w chwili t: punkt, brakujące R(t), styczna do poziomu 1 i klamra
# 1/h(t) w rzędzie k. dim: styczna i punkt wyblakłe (klamra zostaje do porównania).
c7pj_tangent <- function(t, beta, eta, k, fill, dim = FALSE, labels = FALSE) {
  R <- c7p_R(t, beta, eta); F <- 1 - R; gap <- c7pj_gap(t, beta, eta); end <- t + gap
  xt <- c7pj_x(t); xe <- c7pj_x(end); yF <- c7pj_y(F); y1 <- c7pj_y(1); yr <- c7pj_row(k)
  d <- if (dim) " c7pj-dim" else ""
  paste0(
    sprintf('<line class="c7pj-r%s" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/>', d, xt, xt, yF, y1),
    sprintf('<line class="c7pj-tan%s" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/>', d, xt, xe, yF, y1),
    sprintf('<circle class="c7p-fill-%s%s" cx="%.1f" cy="%.1f" r="5.5"/>', fill, d, xt, yF),
    sprintf('<circle class="c7p-bad%s" cx="%.1f" cy="%.1f" r="4"/>', d, xe, y1),
    sprintf('<path class="c7pj-leg" d="M%.1f,%.1fV%.1fM%.1f,%.1fV%.1f"/>', xt, y1, yr, xe, y1, yr),
    sprintf('<path class="c7pj-brace" d="M%.1f,%.1fv-7M%.1f,%.1fH%.1fM%.1f,%.1fv-7"/>', xt, yr + 3.5, xt, yr, xe, xe, yr + 3.5),
    sprintf('<text class="c7p-mono c7pj-halo" x="%.1f" y="%.1f" font-size="13" text-anchor="middle">%s</text>',
      (xt + xe) / 2, yr - 6, paste0(round(gap), " h")),
    # Chwila t: kropkowana linia do osi i napis pod podziałką (z dala od stycznych).
    sprintf('<line class="c7pj-leg%s" x1="%.1f" x2="%.1f" y1="%.1f" y2="%g"/>', d, xt, xt, yF + 6, c7pj_base + 4),
    sprintf('<text class="c7p-mono c7pj-halo%s" x="%.1f" y="%g" font-size="12" text-anchor="middle" style="fill:var(--upwr-accent)">t = %d h</text>', d, xt, c7pj_base + 42, as.integer(t)),
    if (labels) paste0(
      sprintf('<text class="c7p-ok c7pj-halo" x="%.1f" y="%.1f" font-size="13" text-anchor="end">brakuje R(t) = %s</text>',
        xt - 8, (yF + y1) / 2 + 4, c7p_num(R, 3)),
      sprintf('<text class="c7p-bad c7pj-halo" x="%.1f" y="%.1f" font-size="13">styczna: dzisiejsze tempo f(t)</text>',
        (xt + xe) / 2 + 10, (yF + y1) / 2 + 18)) else "")
}

# Kadr k sceny stycznych: chwile c7p26_t[1:k], wcześniejsze styczne wyblakłe (klamry zostają).
c7pj_scene_svg <- function(step, offer, aria) {
  b <- offer == "b"
  beta <- if (b) c7p_beta else 1; eta <- if (b) c7p_eta else c7p_mttf
  c7p_svg(860, c7pj_base + 52, aria,
    sprintf('<line class="c7p-mean" x1="%g" x2="%g" y1="%.1f" y2="%.1f"/>', c7pj_x(0), c7pj_x(c7pj_tmax), c7pj_y(1), c7pj_y(1)),
    sprintf('<text class="c7p-subtle" x="%g" y="%.1f" font-size="12" text-anchor="end">F = 1: zepsute wszystkie</text>', c7pj_x(c7pj_tmax), c7pj_y(1) - 6),
    c7pj_yaxis(),
    c7p_axis(c7pj_x, c7pj_base + 4, seq(0, 4000, 1000), "czas pracy (h)"),
    sprintf('<path class="c7p-life c7p-life-%s" style="stroke-width:2.6" d="%s"/>', offer,
      c7p_path(function(t) 1 - c7p_R(t, beta, eta), c7pj_x, c7pj_y, 0, c7pj_tmax, n = 180)),
    paste(vapply(seq_len(step), function(k) c7pj_tangent(c7p26_t[k], beta, eta, k, offer,
      dim = k < step, labels = step == 1 && !b), ""), collapse = ""))
}

c7p26_svg <- function(step) c7pj_scene_svg(step, "a",
  c("Oferta A, t = 500 godzin: styczna do dystrybuanty dochodzi do jedynki po 1500 godzinach.",
    "Oferta A, t = 1000 godzin: styczna znów dochodzi do jedynki po 1500 godzinach.",
    "Oferta A: trzy styczne w chwilach 500, 1000 i 2000 godzin, każda dochodzi do jedynki po 1500 godzinach.")[step])

c7p26_frames <- list(
  list(name = "Oferta A po 500 h",
    text = "Styczna do F(t) pokazuje dzisiejsze tempo awarii. Do jedynki brakuje R(t): to wentylatory, które jeszcze działają. Gdyby w hali dalej ubywało działających w tym tempie, wszystkie padłyby 1500 h później.",
    read = "t = 500 h: 1/h(t) = 1500 h"),
  list(name = "Oferta A po 1000 h",
    text = "Po 1000 h działa już tylko połowa i krzywa jest bardziej płaska. Tempo spadło jednak w tej samej proporcji co liczba działających, więc styczna znów dochodzi do jedynki po 1500 h.",
    read = "t = 1000 h: 1/h(t) = 1500 h"),
  list(name = "Brak pamięci",
    text = "Trzy chwile, trzy styczne i ta sama klamra 1500 h. Tempo awarii w przeliczeniu na działające nie zależy od wieku: wentylator po 2000 h jest w tej samej sytuacji co nowy. To brak pamięci; tylko przy stałym hazardzie klamra jest zarazem oczekiwanym dalszym czasem życia.",
    read = "1/h(t) = 1500 h w każdej chwili")
)

c7p_26_ui <- tagList(c7pj_css,
  c7p_frames_ui("P26", "scena", "Stały a rosnący hazard: styczna do F(t) w trzech chwilach", c7p26_frames, c7p26_svg))

# ============================================================================
# P32 — SCENA „STYCZNA CORAZ BLIŻEJ” (rozkład Weibulla, analog P26 dla oferty B)
# Stoi po przykładzie 7.7, który liczy h(500), h(1000) i h(2000) oferty B;
# klamry 1/h(t) to odwrotności tych liczb: 2866, 1433 i 717 h.
# ============================================================================

c7p32_svg <- function(step) c7pj_scene_svg(step, "b",
  c("Oferta B, t = 500 godzin: styczna do dystrybuanty dochodzi do jedynki po 2866 godzinach.",
    "Oferta B, t = 1000 godzin: styczna dochodzi do jedynki po 1433 godzinach.",
    "Oferta B: styczne w chwilach 500, 1000 i 2000 godzin dochodzą do jedynki po 2866, 1433 i 717 godzinach.")[step])

c7p32_frames <- list(
  list(name = "Oferta B po 500 h",
    text = sprintf("Ta sama konstrukcja co w scenie z rozdziału o rozkładzie wykładniczym: styczna do F(t) przedłużona do jedynki. Młody wentylator oferty B psuje się wolno, więc klamra ma %d h, dłużej niż 1500 h oferty A.", round(c7p32_gap[1])),
    read = sprintf("t = 500 h: 1/h(t) ≈ %d h", round(c7p32_gap[1]))),
  list(name = "Oferta B po 1000 h",
    text = sprintf("Wiek podwoił się i hazard też (przykład 7.7), więc klamra skróciła się o połowę, do %d h.", round(c7p32_gap[2])),
    read = sprintf("t = 1000 h: 1/h(t) ≈ %d h", round(c7p32_gap[2]))),
  list(name = "Klamra się skraca",
    text = "Przy rozkładzie wykładniczym klamra miała zawsze 1500 h; tu się skraca, bo β > 1: każdy działający wentylator psuje się coraz szybciej. Długość klamry to czas przy niezmienionym tempie, a nie dalsze życie wentylatora.",
    read = sprintf("1/h(t): %s h", paste(round(c7p32_gap), collapse = " → ")))
)

c7p_32_ui <- tagList(c7pj_css,
  c7p_frames_ui("P32", "scena", "Rosnący hazard Weibulla: styczna do F(t) w kolejnych chwilach", c7p32_frames, c7p32_svg))
