# PUNKTY STOP — notatka decyzyjna i zakończenie wykładu 10 ----------------------------
#
#   i10p_17_ui  — „Notatka decyzyjna na jednej stronie” (P17): kartka z pięcioma punktami;
#                 treść składa rycina i10m_memo (modules/wykresy.js) z ustawień wykładu.
#   i10p_18b_ui — „Kartki zarządu po analizie” (P18B): biurko ze sceny P1, przełącznik
#                 pokazuje kartki z początku wykładu i po uzupełnieniu (sam CSS).
# Wymaga: stop_proto_common.R (i10p_cfg, i10p_mission, i10p_p, i10p_css) oraz
# stop_proto_ra.R (i10p1_notes, i10p1_post, i10p1_card, i10p1_office — dane sceny P1).

# ============================================================================
# WSPÓLNE LICZBY
# ============================================================================

i10pf_base <- i10p_mission()
# Roczne ryzyko: 1 − (1 − P(TOP))^(liczba okresów pracy w roku), wzór 4.6.
i10pf_year <- 1 - (1 - i10pf_base$top)^i10p_cfg$missions
i10pf_prev <- i10p_top("prevention")
i10pf_worst <- i10p_top("prevention", stress = 1 + i10p_cfg$u)
stopifnot(i10pf_worst <= i10p_cfg$limit)  # tekst kartki analityka mówi, że limit jest spełniony

# Liczba słowna dla „z trzech okresów pracy” (odmiana dopasowana do tekstu).
i10pf_word <- function(n) c("1" = "jednej", "2" = "dwóch", "3" = "trzech", "4" = "czterech")[[as.character(n)]]

# ============================================================================
# P17 — NOTATKA NA JEDNEJ STRONIE
# ============================================================================

i10p17_css <- tags$style(HTML("
  .i10memo { background: #fffdf8; color: #142842; border: 1px solid #d9cfb8; border-top: 4px solid #142842;
    border-radius: 6px; padding: 1em 1.3em; margin: 1em 0 .6em; }
  .i10memo-head { display: flex; flex-wrap: wrap; gap: .5em 1em; align-items: center; justify-content: space-between;
    border-bottom: 1px solid #d9cfb8; padding-bottom: .7em; }
  .i10memo-title { font-weight: 700; }
  .i10memo-verdict { font-weight: 700; border-radius: 6px; padding: .25em .8em; background: #f6cdb8; }
  .i10memo-verdict.is-ok { background: #b9dadd; }
  .i10memo-rows { list-style: none; margin: 0; padding: 0; }
  .i10memo-rows > li { display: grid; grid-template-columns: 1.4em 8.5em minmax(0, 1fr); gap: .2em .8em;
    padding: .7em 0; border-bottom: 1px solid #d9cfb8; line-height: 1.45; margin: 0; }
  .i10memo-rows > li:last-child { border-bottom: none; }
  .i10memo-rows strong { font-weight: 700; }
  .i10memo-num { font-family: var(--upwr-mono); font-weight: 700; color: #365475; }
  .i10memo-rows small { display: block; color: #4f6478; font-size: .82em; }
  @media (max-width: 720px) {
    .i10memo-rows > li { grid-template-columns: 1.4em minmax(0, 1fr); }
    .i10memo-rows > li > :last-child { grid-column: 2; }
  }
"))

i10p17_row <- function(i, label, key, src = NULL) tags$li(
  tags$span(class = "i10memo-num", i), tags$strong(label),
  tags$div(lc_sf_value(key), if (!is.null(src)) tags$small(src)))

i10p_17_ui <- function(config) figure_panel(label = "Piaskownica", title = "Notatka decyzyjna na jednej stronie", full_width = TRUE,
  tags$div(`data-proto` = "P17", i10p_css, i10p17_css,
    i10_reads_figure("i10m_memo", config = c(config, list(missions = i10p_cfg$missions, efficacy = i10p_cfg$efficacy)),
      lc_toolbar(
        # lc-sf-ctl: bez tej klasy silnik rycin nie zauważa zmiany wyboru.
        htmltools::tagAppendAttributes(class = "lc-sf-ctl",
          lc_segmented("i10_recommend", "Działanie", setNames(bananpol$interventions$id, bananpol$interventions$label),
            selected = "prevention", toggle = "vertical")),
        lc_sf_slider("i10_target", "Limit P(TOP) na okres pracy (ćwiczeniowy)", .0005, .003, i10p_cfg$limit, .0001),
        lc_caption(lc_sf_value("memo_settings"))),
      tags$div(class = "i10memo", `aria-live` = "polite",
        tags$div(class = "i10memo-head",
          tags$span(class = "i10memo-title", "Ochrona komory chłodniczej, Bananpol"),
          tags$span(class = "i10memo-verdict", `data-role` = "verdict", lc_sf_value("memo_verdict"))),
        tags$ol(class = "i10memo-rows",
          i10p17_row(1, "Wynik", "memo_1", "wzory (9.4) i (4.6)"),
          i10p17_row(2, "Rekomendacja", "memo_2", "wzory (10.2) i (10.3)"),
          i10p17_row(3, "Kryterium", "memo_3", "limit ćwiczeniowy, nie norma bezpieczeństwa"),
          i10p17_row(4, "Założenia i granice", "memo_4"),
          i10p17_row(5, "Właściciel i kontrola", "memo_5"))))))

# ============================================================================
# P18B — KARTKI Z BIURKA ZARZĄDU PO ANALIZIE
# ============================================================================

i10p18b_css <- tags$style(HTML("
  .i10p18b { margin-top: .8em; }
  .i10p18b .case-slip p { margin: 0; line-height: 1.4; }
  .i10p18b-wrap:has(input[value='start']:checked) .i10p18b-now,
  .i10p18b-wrap:has(input[value='now']:checked) .i10p18b-start { display: none; }
  .i10p18b-wrap:has(input[value='start']:checked) .case-slip.is-analyst { outline: none; }
  .i10p18b .case-slip.is-analyst { outline-color: #347789; }
"))

i10p18b_say <- c(
  sprintf("Wśród alarmów %s jest fałszywych. To mówi, czy wierzyć alarmowi. Do drzewa trafia inna liczba: detektor przeocza %s przegrzań.",
    i10p1_notes[[1]]$num, i10p1_pct(1 - i10p_cfg$sens)),
  sprintf("Gdy komora się przegrzeje, chłodzenie nie wytrzymuje do końca okresu pracy w %s przypadków. To koło S w drzewie.",
    i10p1_notes[[2]]$num),
  sprintf("Tyle byłoby tylko wtedy, gdyby chłodzenie było potrzebne w każdym z %s okresów pracy. Ochronę tracimy rocznie z prawdopodobieństwem około %s%%.",
    i10pf_word(i10p_cfg$missions), i10p_num(100 * i10pf_year, 1)),
  sprintf("Tyle okresów pracy na 10 000 kończy się bez ochrony. Po ograniczeniu źródła ciepła będzie ich %s, a w scenariuszu ostrożnym %s. Limit wynosi %s.",
    i10p_num(1e4 * i10pf_prev, 0), i10p_num(1e4 * i10pf_worst, 0), i10p_num(1e4 * i10p_cfg$limit, 0))
)

i10p_18b_ui <- i10p_panel("P18B", "Scena", "Kartki z biurka zarządu przed analizą i po niej", i10p_css, i10p18b_css,
  tags$div(class = "i10p18b-wrap",
    lc_segmented("i10p18b_when", NULL, c("Na początku wykładu" = "start", "Po analizie" = "now"), toggle = TRUE),
    tags$div(class = "i10p18b", i10p1_office,
      tags$div(class = "case-desk", lapply(seq_along(i10p1_notes), function(j) {
        n <- i10p1_notes[[j]]
        i10p1_card(j, highlight = n$ok,
          tags$p(class = "i10p18b-start", paste(n$says, collapse = " ")),
          tags$p(class = "i10p18b-now", i10p18b_say[j]))
      }))),
    tags$p(class = "i10p-caption i10p18b-start", "Te cztery kartki zarząd dostał na początku. Jakiego zdania brakuje na każdej z nich?"),
    tags$p(class = "i10p-caption i10p18b-now", "Zarząd pytał, czy ryzyko jest akceptowalne. Przy przyjętym limicie tak, jeśli Bananpol ograniczy źródło ciepła, a pilotaż potwierdzi, że to działanie usuwa połowę przegrzań.")),
  proto = FALSE)
