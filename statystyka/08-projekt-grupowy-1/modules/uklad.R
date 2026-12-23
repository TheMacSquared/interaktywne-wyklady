# ============================================================================
# UKŁAD WYKŁADU: przełącznik dwóch wersji do porównania
# ============================================================================
#
# PG_UKLAD=a  jeden zespół (pingwiny) przez cały wykład, dwa kłopoty z danymi
# PG_UKLAD=b  rozdziały 1–4 tylko zasady, potem trzy projekty w jednym schemacie
#
# Rozwiązanie tymczasowe: po wyborze układu zostaje jedna wersja, bez przełącznika.

pg_layout <- Sys.getenv("PG_UKLAD", "a")
stopifnot(pg_layout %in% c("a", "b"))
in_a <- pg_layout == "a"
in_b <- !in_a

# Kolejny numer ryciny w rozdziale; układy mają różną liczbę rycin.
.ryc_state <- new.env()
ryc <- function(chapter) {
  key <- as.character(chapter)
  n <- (if (is.null(.ryc_state[[key]])) 0L else .ryc_state[[key]]) + 1L
  .ryc_state[[key]] <- n
  sprintf("Ryc. %s.%d", key, n)
}
