# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa rf: P14, P16A, P17 ----------
#
#   c7p_14_ui  — Piaskownica „Rozkład gamma: kształt α” (P14): rycina c7_gamma
#                (modules/proto_rf.js), suwak kształtu α, stałe osie, pole od 1000 h.
#   c7p_16a_ui — Piaskownica „β obraca hazard, η rozciąga oś” (P16A): rycina c7_weibull,
#                suwaki β i η (η domyślnie 1693 h, krok 1 h), R(t) i h(t), stałe osie; przyjęta 2026-12-02.
#   c7p_17_ui  — Piaskownica „Ten sam MTTF, inny ranking” (P17): rycina c7_ranking, suwak
#                wymaganego czasu pracy i przełącznik widoku (krzywe R(t) / linie życia).
# Wymaga: stop_proto_common.R, R/lc_stat_figures.R, R/lc_dist.js (window.lcDist),
# modules/sceny.js (window.lcC7.util), modules/proto_rf.js.

# ============================================================================
# P14 — PIASKOWNICA „CZAS DO K-TEJ AWARII”
# ============================================================================

c7p_14_ui <- c7p_panel("P14", "piaskownica", "Rozkład gamma: kształt α",
  lc_sf_figure("c7_gamma",
    control = list(lc_sf_slider("c7p14_k", "Kształt α", 0.5, 8, 3, 0.5)),
    toolbar = lc_readouts(c7p_read("mean", "Średni czas E(T)"), c7p_read("mode", "Szczyt gęstości"),
      c7p_read("p", "P(T > 1000 h)", upwr_secondary), c7p_read("fam", "Rodzina")),
    ratio = "2.2/1", max_height = "360px", legend = TRUE,
    after = lc_caption("Osie są stałe. Dla całkowitego α to czas do awarii numer α (dla α = 3: do trzeciej) na stanowisku z wymianą, na którym awarie przychodzą średnio co 500 h; pole za kreską to szansa, że ta awaria przyjdzie po 1000 h."))
)

# ============================================================================
# P16A — PIASKOWNICA „β OBRACA HAZARD, η ROZCIĄGA OŚ”
# ============================================================================

c7p_16a_ui <- c7p_panel("P16A", "piaskownica", "Rozkład Weibulla: wpływ β i η na hazard",
  lc_sf_figure("c7_weibull",
    control = list(lc_sf_slider("c7p16_beta", "Kształt β", 0.4, 4, 2, 0.1),
      lc_sf_slider("c7p16_eta", "Skala η", 300, 4000, c7p_eta, 1, suffix = " h")),
    toolbar = lc_readouts(c7p_read("dir", "Kierunek hazardu"), c7p_read("r", "R(1000 h)", upwr_accent),
      c7p_read("h", "h(1000 h) [1/h]"), c7p_read("m", "MTTF")),
    legend = TRUE,
    body = c7p_stack(c("Niezawodność R(t)", "Hazard h(t) w jednostkach 1/h")),
    after = lc_caption("Osie są stałe. Zmiana η nie zmienia kształtu krzywych, tylko rozciąga je wzdłuż osi czasu; punkt t = η leży zawsze na wysokości 0.37."))
)

# ============================================================================
# P17 — PIASKOWNICA „TEN SAM MTTF, INNY RANKING” (połączone P17A i P17B, 2026-12-02)
# ============================================================================

c7p_17_ui <- c7p_panel("P17", "piaskownica", "Ranking ofert Weibulla przy tym samym MTTF",
  lc_sf_figure("c7_ranking",
    control = list(lc_sf_slider("c7p17_t", "Wymagany czas pracy", 100, 3500, 1000, 50, suffix = " h"),
      lc_segmented("c7p17_view", "Widok", c("krzywe R(t)" = "curves", "linie życia" = "lines"))),
    toolbar = lc_readouts(c7p_read("r1", "β = 0.7: R(t) · działa"), c7p_read("r2", "β = 1: R(t) · działa"),
      c7p_read("r3", "β = 2.5: R(t) · działa"), c7p_read("best", "Prowadzi")),
    ratio = "2.2/1", max_height = "380px", legend = TRUE,
    after = lc_caption("Wszystkie trzy modele mają MTTF = 1500 h. Przełącznik zmienia tylko widok: krzywe R(t) albo trzy hale po 100 wentylatorów; wymagany czas pracy zostaje ten sam. Model zużyciowy prowadzi do około 1830 h, potem model wykładniczy, a od około 2600 h model z malejącym hazardem."))
)
