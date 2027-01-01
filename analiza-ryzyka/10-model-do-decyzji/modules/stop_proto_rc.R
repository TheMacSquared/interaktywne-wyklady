# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa rc: P5A i P5B (karta detekcji) ----
#
#   i10p_5a_ui — Scena „10 000 okresów pracy, dwa pytania” (P5A, kadry policzone w R): ta sama
#                tabela 2 × 2 czytana dwa razy. Operator czyta kolumnę alarmów
#                (P(I | alarm)), analityk wiersz przegrzań (P(D | I) = liść drzewa).
#   i10p_5b_ui — Piaskownica (P5B): scena JS „detektor” (modules/proto_rc.js), operator
#                z ekranem alarmów i drzewo błędów; suwaki FPR, czułości i P(I).
# Wymaga: stop_proto_common.R (i10p_cfg, i10p_p, i10p_num, i10p_frames_ui, i10p_scene_ui,
# i10p_slider), R/risk_math.R (risk_bayes).

# Populacja porównywalnych okresów pracy dla częstości naturalnych (10 000 okresów pracy).
i10p5_n <- 10000

# Liczebności tabeli 2 × 2 na i10p5_n okresów pracy (wszystkie liczone z i10p_cfg).
i10p5_t <- list(
  need     = i10p5_n * i10p_cfg$init,                          # przegrzanie
  no_need  = i10p5_n * (1 - i10p_cfg$init),                    # brak przegrzania
  true_al  = i10p5_n * i10p_cfg$init * i10p_cfg$sens,          # alarm prawdziwy
  miss     = i10p5_n * i10p_cfg$init * (1 - i10p_cfg$sens),    # przeoczenie
  false_al = i10p5_n * (1 - i10p_cfg$init) * i10p_cfg$fpr,     # alarm fałszywy
  calm     = i10p5_n * (1 - i10p_cfg$init) * (1 - i10p_cfg$fpr) # spokój
)
i10p5_post <- risk_bayes(i10p_cfg$init, i10p_cfg$sens, i10p_cfg$fpr)  # P(I | alarm)
i10p5_dI   <- 1 - i10p_cfg$sens                                        # P(D | I), liść drzewa
stopifnot(
  abs(i10p5_t$true_al / (i10p5_t$true_al + i10p5_t$false_al) - i10p5_post) < 1e-12,
  abs(i10p5_t$miss / i10p5_t$need - i10p5_dI) < 1e-12
)

# Liczba z kropką, tysiące spacją w tekstach („10 000”).
i10p5_thou <- function(x) format(x, big.mark = " ", scientific = FALSE, trim = TRUE)

# ============================================================================
# P5A — SCENA „10 000 OKRESÓW PRACY, DWA PYTANIA”
# ============================================================================

# Geometria tabeli: kolumny (alarm, brak alarmu), wiersze (przegrzanie, brak).
i10p5_col_x <- c(196, 424)
i10p5_col_w <- 220
i10p5_row_y <- c(50, 168)
i10p5_row_h <- 110

# Komórka tabeli: prostokąt, liczba (mono) i podpis. dim = przygaszona (kadry 3–4).
i10p5_cell <- function(row, col, cls, num = NULL, cap = NULL, dim = FALSE) {
  x <- i10p5_col_x[col]; y <- i10p5_row_y[row]
  w <- i10p5_col_w; h <- i10p5_row_h
  cx <- x + w / 2; cy <- y + h / 2
  body <- sprintf('<rect class="%s" x="%g" y="%g" width="%g" height="%g" rx="6"/>', cls, x, y, w, h)
  if (!is.null(num)) body <- paste0(body,
    sprintf('<text class="i10p-mono" x="%g" y="%g" font-size="26" font-weight="700" text-anchor="middle">%s</text>', cx, cy + 4, num),
    sprintf('<text class="i10p-subtle" x="%g" y="%g" font-size="13" text-anchor="middle">%s</text>', cx, cy + 28, cap))
  if (dim) sprintf('<g opacity=".4">%s</g>', body) else body
}

i10p5a_svg <- function(step) {
  t <- i10p5_t
  num <- i10p_num
  # Komórki: (wiersz, kolumna) → liczba i podpis.
  cell_val <- list(
    "1_1" = list(num = num(t$true_al), cap = "alarm prawdziwy"),
    "1_2" = list(num = num(t$miss), cap = "przeoczenie"),
    "2_1" = list(num = num(t$false_al), cap = "alarm fałszywy"),
    "2_2" = list(num = num(t$calm), cap = "spokój")
  )
  cell <- function(row, col) {
    v <- cell_val[[paste0(row, "_", col)]]
    if (step == 1) return(i10p5_cell(row, col, "i10p-fill-idle"))
    cls <- "i10p-paper"; dim <- FALSE
    if (step == 3) {
      if (col == 1) {
        cls <- if (row == 1) "i10p-box-ok" else "i10p-box-hit"
      } else {
        dim <- TRUE
      }
    }
    if (step == 4) {
      if (row == 1) {
        cls <- if (col == 1) "i10p-box-ok" else "i10p-box-hit"
      } else {
        dim <- TRUE
      }
    }
    i10p5_cell(row, col, cls, v$num, v$cap, dim)
  }
  # Nagłówki kolumn i sumy kolumn (od kadru 2); druga kolumna przygaszona w kadrze 3.
  col_names <- c("alarm", "brak alarmu")
  col_sums <- c(num(t$true_al + t$false_al), num(t$miss + t$calm))
  col_head <- function(col) {
    x <- i10p5_col_x[col] + i10p5_col_w / 2
    dim <- step == 3 && col == 2
    s <- sprintf('<text class="i10p-name" x="%g" y="34" font-size="15" text-anchor="middle">%s</text>', x, col_names[col])
    sum_txt <- sprintf('<text class="i10p-mono i10p-subtle" x="%g" y="306" font-size="16" text-anchor="middle">%s</text>', x, col_sums[col])
    if (dim) {
      c(sprintf('<g opacity=".4">%s</g>', s), sprintf('<g opacity=".4">%s</g>', sum_txt))
    } else {
      c(s, sum_txt)
    }
  }
  # Etykiety wierszy i sumy wierszy (od kadru 1).
  row_names <- c("przegrzanie", "brak przegrzania")
  row_sums <- c(num(t$need), num(t$no_need))
  row_part <- function(row) {
    cy <- i10p5_row_y[row] + i10p5_row_h / 2
    dim <- step == 4 && row == 2
    s <- c(
      sprintf('<text class="i10p-name" x="12" y="%g" font-size="14">%s</text>', cy + 5, row_names[row]),
      sprintf('<text class="i10p-mono" x="668" y="%g" font-size="18" font-weight="700">%s</text>', cy + 6, row_sums[row])
    )
    if (dim) sprintf('<g opacity=".4">%s</g>', paste(s, collapse = "")) else paste(s, collapse = "")
  }
  body <- c(
    sprintf('<text class="i10p-subtle" x="668" y="34" font-size="12">suma</text>'),
    if (step >= 2) c(col_head(1), col_head(2), sprintf('<text class="i10p-subtle" x="186" y="306" font-size="12" text-anchor="end">suma</text>')),
    vapply(1:2, row_part, character(1)),
    vapply(1:2, function(r) paste(vapply(1:2, function(c) cell(r, c), character(1)), collapse = ""), character(1))
  )
  # Kolejność: najpierw tło i sumy, potem komórki (komórki nie nachodzą na napisy).
  aria <- c(
    "Tabela z sumami: przegrzanie 50 i brak przegrzania 9950 okresów pracy.",
    sprintf("Tabela 2 na 2 z liczbami: alarm prawdziwy %s, przeoczenie %s, alarm fałszywy %s, spokój %s.",
      num(t$true_al), num(t$miss), num(t$false_al), num(t$calm)),
    sprintf("Tabela z kolumną alarmów wyróżnioną: %s alarmów prawdziwych i %s fałszywych z %s alarmów.",
      num(t$true_al), num(t$false_al), num(t$true_al + t$false_al)),
    sprintf("Tabela z wierszem przegrzań wyróżnionym: %s alarmów i %s przeoczeń z %s okresów pracy.",
      num(t$true_al), num(t$miss), num(t$need))
  )[step]
  i10p_svg(750, 312, aria, paste(unlist(body), collapse = ""))
}

i10p5a_frames <- list(
  list(name = "Okresy pracy",
    text = sprintf("Na %s porównywalnych okresów pracy komora przegrzewa się w %s.",
      i10p5_thou(i10p5_n), i10p_num(i10p5_t$need)),
    read = NULL),
  list(name = "Alarmy",
    text = sprintf("Detektor alarmuje w %s z %s okresów pracy z przegrzaniem i w %s z %s pozostałych.",
      i10p_num(i10p5_t$true_al), i10p_num(i10p5_t$need), i10p_num(i10p5_t$false_al), i10p_num(i10p5_t$no_need)),
    read = NULL),
  list(name = "Pytanie operatora",
    text = "Operator widzi alarm i pyta, jak mu wierzyć. Czyta kolumnę alarmów.",
    read = sprintf("P(I | alarm) = %s / %s ≈ %s",
      i10p_num(i10p5_t$true_al), i10p_num(i10p5_t$true_al + i10p5_t$false_al), i10p_p(i10p5_post))),
  list(name = "Pytanie analityka",
    text = "Analityk pyta, jak często detektor milczy, gdy powinien alarmować. Czyta wiersz przegrzań.",
    read = sprintf("P(D | I) = %s / %s = %s → liść drzewa",
      i10p_num(i10p5_t$miss), i10p_num(i10p5_t$need), i10p_p(i10p5_dI)))
)

i10p_5a_ui <- i10p_frames_ui("P5A", "pojęcie", "Detektor przegrzania komory: czułość a wartość predykcyjna",
  i10p5a_frames, i10p5a_svg, proto = FALSE)

# ============================================================================
# P5B — PIASKOWNICA „CO ZMIENIA FPR, A CO CZUŁOŚĆ”
# ============================================================================

# Scena „detektor” w modules/proto_rc.js. P(I) zaczyna od 0.05, czyli dziesięć razy wyżej
# niż w Bananpolu: przy 0.005 prawie każdy alarm jest fałszywy i suwaki FPR i czułości
# niewiele pokazują. Ma własne id, więc nie zmienia dalszych rozdziałów; czułość jest wspólna.
i10p5_start <- 0.05
i10p5_slider <- function(id, label, symbol, key, min, max, value, step) tags$div(class = "i10p5-ctl",
  tags$label(`for` = id, paste0(label, " (", symbol, ")")),
  tags$div(class = "i10p5-n", `data-i10p-out` = paste0("n_", key)),
  tags$input(id = id, type = "range", min = min, max = max, value = value, step = step))

i10p5_css <- tags$style(HTML("
  .i10p5-stage { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(19em, 100%), 1fr)); gap: 1em; }
  .i10p5-stage > * { min-width: 0; }
  .i10p5-hit { fill: #d7633c; } .i10p5-idle { fill: #ffdfa8; stroke: #e0b25e; stroke-width: 1.2; }
  .i10p5-leaf { fill: #fffdf3; stroke: #8a9aa6; stroke-width: 1.4; } .i10p5-leaf.is-on { stroke: #d7633c; stroke-width: 3.5; }
  .i10p5-edge { fill: none; stroke: #8a9aa6; stroke-width: 2; } .i10p5-edge.is-on { stroke: #d7633c; stroke-width: 4; }
  .i10p5-say { min-height: 3.2em; margin: .6em 0; }
  .i10p5-controls { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(14em, 100%), 1fr)); gap: .8em 1.6em; margin-bottom: .9em; }
  .i10p5-ctl { min-width: 0; } .i10p5-ctl label { font-weight: 600; margin: 0; }
  .i10p5-n { color: var(--upwr-ink-subtle); font-size: .92em; } .i10p5-n b { font-size: 1.35em; color: var(--upwr-ink); }
  .i10p5-ctl input[type='range'] { width: 100%; margin: .3em 0 0; cursor: pointer; }
"))

i10p_5b_ui <- i10p_scene_ui("P5B", "piaskownica", "Co wpływa na wiarygodność alarmu i ryzyko przeoczenia?", "detektor", proto = FALSE,
  c(i10p_cfg, list(start = i10p5_start, system_r = i10p_mission()$system_r,
    operator = lapply(c(low = "tired", mid = "doubtful", high = "alert"),
      function(m) as.character(rs_profile("#39798a", "#204855", mood = m))))),
  i10p5_css,
  tags$div(class = "i10p5-stage", i10p_out("operator"), i10p_out("tree")),
  i10p_out("say", class = "i10p5-say", `aria-live` = "polite"),
  tags$div(class = "i10p5-controls",
    i10p5_slider("i10_fpr", "Fałszywe alarmy", "FPR", "fpr", 0, 0.2, i10p_cfg$fpr, 0.01),
    i10p5_slider("i10_sens", "Wykryte przegrzania", "czułość", "sens", 0.5, 1, i10p_cfg$sens, 0.01),
    i10p5_slider("i10p5_prev", "Częstość przegrzań", "P(I)", "init", i10p_cfg$init, 0.1, i10p5_start, 0.005)),
  i10p_button("base", "Dane Bananpolu"))
