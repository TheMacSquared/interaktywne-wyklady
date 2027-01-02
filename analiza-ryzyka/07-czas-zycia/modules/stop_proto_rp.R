# Wybór modelu czasu życia: AIC (decyzja 2027-01-02) --------------------------
#
#   c7p_aic_table — AIC trzech modeli w trzech halach z galerii „Kiedy szacunek
#                   1/λ̂ trafia” (stop_proto_rc.R: c7pb_calc, badanie do 1200 h)
#   c7p_aic_ui    — Rycina: hala ze zużyciem, dane z badania i dopasowane krzywe
#                   R(t) modelu wykładniczego i Weibulla, także za końcem badania
# Dopasowanie liczy R przy budowaniu (największa wiarygodność z cenzorowaniem
# prawostronnym), tak jak moduł Modele czasu życia w LOS-stat: dla danych
# z przykładu 7.2 daje te same AIC co program (70.02, 71.31, 71.41).
# Wymaga: stop_proto_common.R, stop_proto_rc.R (c7pc_end, c7pb_calc).

# t: czas obserwacji, d: TRUE = awaria, FALSE = cenzorowanie.
c7pq_fit <- function(t, d) {
  m <- sum(t) / sum(d)                                    # 1/λ̂ ze wzoru (7.2)
  minimise <- function(log_f, log_S) stats::optim(c(0, log(m)), function(p) {
    v <- -sum(ifelse(d, log_f(exp(p[1]), exp(p[2])), log_S(exp(p[1]), exp(p[2]))))
    if (is.finite(v)) v else 1e10
  }, control = list(reltol = 1e-12, maxit = 5000))
  # Oba modele dwuparametrowe: kształt i skala czasu.
  w <- minimise(function(b, e) stats::dweibull(t, b, e, log = TRUE),
                function(b, e) stats::pweibull(t, b, e, lower.tail = FALSE, log.p = TRUE))
  g <- minimise(function(a, s) stats::dgamma(t, a, scale = s / a, log = TRUE),
                function(a, s) stats::pgamma(t, a, scale = s / a, lower.tail = FALSE, log.p = TRUE))
  list(
    aic = c(exp = 2 * (sum(d) * log(m) + sum(t) / m) + 2, gamma = 2 * g$value + 4, weibull = 2 * w$value + 4),
    mttf = c(exp = m, gamma = exp(g$par[2]), weibull = exp(w$par[2]) * gamma(1 + 1 / exp(w$par[1]))),
    beta = exp(w$par[1]), eta = exp(w$par[2])
  )
}
c7pq_halls <- lapply(c7pb_calc, function(m) c7pq_fit(pmin(m$t, c7pc_end), m$t <= c7pc_end))

c7p_aic_table <- lc_table(
  data.frame(
    hall = vapply(c7pb_calc, function(m) sprintf("%s (%s)", m$name, m$sub), ""),
    exp = vapply(c7pq_halls, function(h) h$aic[["exp"]], 0),
    gamma = vapply(c7pq_halls, function(h) h$aic[["gamma"]], 0),
    weibull = vapply(c7pq_halls, function(h) h$aic[["weibull"]], 0),
    read = c("wystarczy model wykładniczy", "wykładniczy gorszy, gamma i Weibulla równie dobre", "wykładniczy słabszy, ale niewiele")
  ),
  cols = list(
    lc_col("hall", "Hala", "row"),
    lc_col("exp", "Wykładniczy", digits = 1),
    lc_col("gamma", "Gamma", digits = 1),
    lc_col("weibull", "Weibulla", digits = 1),
    lc_col("read", "Odczyt", "text")
  ),
  caption = "AIC trzech modeli w trzech halach (po 40 wentylatorów, badanie do 1200 h)",
  narrow = "cards"
)

c7pq_svg <- function() {
  hall <- c7pb_calc[[2]]; fit <- c7pq_halls[[2]]
  tmax <- 4000; x <- function(t) 62 + t / tmax * 760; y <- function(r) 318 - r * 280
  # Dane: udział działających, schodek w dół przy każdej awarii widzianej w badaniu.
  tf <- sort(hall$t[hall$t <= c7pc_end]); left <- 1 - seq_along(tf) / c7pb_n
  steps <- paste0(sprintf("M%.1f,%.1f", x(0), y(1)),
    paste(sprintf("H%.1fV%.1f", x(tf), y(left)), collapse = ""), sprintf("H%.1f", x(c7pc_end)))
  curve <- function(f, cls) paste0(
    sprintf('<path class="c7p-life %s" style="stroke-width:2.6" d="%s"/>', cls, c7p_path(f, x, y, 0, c7pc_end)),
    sprintf('<path class="c7p-life %s" style="stroke-width:2.2;stroke-dasharray:7 5" d="%s"/>', cls, c7p_path(f, x, y, c7pc_end, tmax)))
  r_exp <- function(t) exp(-t / fit$mttf[["exp"]]); r_wei <- function(t) c7p_R(t, fit$beta, fit$eta)
  ry <- seq(0, 1, 0.25)
  label <- function(t, r, cls, name, key) sprintf(
    '<text class="%s" x="%.1f" y="%.1f" font-size="15" font-weight="700">%s: AIC = %.1f</text>', cls, x(t), y(r), name, fit$aic[[key]])
  c7p_svg(860, 366,
    sprintf("Hala ze zużyciem. Schodkowa linia danych do 1200 godzin i dwie krzywe niezawodności. Krzywa Weibulla, AIC %.1f, biegnie przy danych. Krzywa wykładnicza, AIC %.1f, najpierw leży pod danymi, a na końcu badania nad nimi.",
      fit$aic[["weibull"]], fit$aic[["exp"]]),
    paste(sprintf('<line class="c7p-grid" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/><text class="c7p-tick" style="text-anchor:end" x="%.1f" y="%.1f">%s</text>',
      x(0), x(tmax), y(ry), y(ry), x(0) - 8, y(ry) + 4, ry), collapse = ""),
    c7p_axis(x, y(0), seq(0, tmax, 1000), "czas pracy (h)"),
    sprintf('<text class="c7p-subtle" x="%.1f" y="18" font-size="12">R(t): udział działających</text>', x(0)),
    sprintf('<line class="c7p-limit" x1="%.1f" x2="%.1f" y1="26" y2="%.1f"/><text class="c7p-mono" x="%.1f" y="36" font-size="13">koniec badania 1200 h</text>',
      x(c7pc_end), x(c7pc_end), y(0), x(c7pc_end) + 8),
    curve(r_exp, "c7p-life-a"), curve(r_wei, "c7p-life-b"),
    sprintf('<path d="%s" style="fill:none;stroke:var(--upwr-ink);stroke-width:2.4"/>', steps),
    sprintf('<text x="%.1f" y="%.1f" font-size="14" font-weight="700">dane z badania</text>', x(130), y(0.60)),
    sprintf('<path d="M%.1f,%.1fL%.1f,%.1f" style="stroke:var(--upwr-ink-subtle);stroke-width:1.2;fill:none"/>', x(420), y(0.645), x(700), y(left[max(which(tf <= 700))]) + 4),
    label(2000, 0.52, "c7p-fill-a", "model wykładniczy", "exp"),
    label(2350, 0.20, "c7p-fill-b", "model Weibulla", "weibull"))
}

c7p_aic_ui <- figure_panel("Rycina", title = "Dwa modele dopasowane do tych samych danych", width_mode = "wide",
  c7p_css, c7pq_svg(),
  tags$p("Hala ze zużyciem: 40 wentylatorów, 16 awarii do 1200 h. Linia schodkowa to dane, krzywe ciągłe to dopasowane modele, a przerywane ich przedłużenie poza badanie. Krzywa Weibulla trzyma się danych. Wykładnicza zapowiada za dużo awarii na początku i za mało później, dlatego ma większe AIC."))
