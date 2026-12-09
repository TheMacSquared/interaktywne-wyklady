# Ryciny wykładu 08 liczone w przeglądarce (modules/wykresy.js, silnik lcSF).
# Tutaj: to, co R liczy raz — odczyty z zaokrągleniem procentów i stałe.
# Wymaga: risk_math.R, risk_block.R.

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
