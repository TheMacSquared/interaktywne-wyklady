# Ryciny wykładu 08 liczone w przeglądarce (modules/wykresy.js, silnik lcSF).
# Tutaj: to, co R liczy raz — odczyty z zaokrągleniem procentów i stałe.
# Wymaga: risk_math.R, risk_block.R.

# s8m_common: niezawodność układu równoległego (0.92, 0.95) bez wspólnej przyczyny
# i udział wspólnej przyczyny w ryzyku dla każdego położenia suwaka (0–0.15 co 0.005).
s8_common_config <- local({
  base <- risk_parallel_reliability(c(.92, .95))
  q <- seq(0, .15, .005)
  r <- risk_common_cause_reliability(base, q)
  list(base = base, base_text = paste0("bez wspólnej przyczyny: ", formatC(base, format = "f", digits = 3)),
       step = .005, share = sprintf("%.0f%%", 100 * q / (1 - r)))
})

# s8m_improvement: wzrost R szeregu (0.92, 0.95, 0.98) po poprawie jednego elementu o 0.02.
s8_improvement_config <- local({
  base <- c(.92, .95, .98)
  sys0 <- risk_series_reliability(base)
  gains <- vapply(seq_along(base), function(i) {
    x <- base
    x[i] <- min(1, x[i] + .02)
    risk_series_reliability(x) - sys0
  }, numeric(1))
  list(labels = c("Wentylator (0.92)", "Czujnik (0.95)", "Zasilanie (0.98)"),
       gains = gains, text = sprintf("%.4f", gains), reads = vapply(gains, risk_fmt_p, ""))
})
