# PROTOTYPY PUNKTÓW STOP (2026-11-14) — P1 i P7 (wzorzec dla pozostałych) ---------
#
#   i10p_1_ui — Scena „Cztery liczby na biurku” (P1), kartki → głosowanie →
#               pytania → warunki → która odpowiada zarządowi. Liczby z i10p_cfg:
#               1 − P(I | alarm), P(S | I), 1 − R_sys³ i P(TOP) na 10 000 okresów pracy.
#               Dane kartek (i10p1_notes) wracają w domknięciu P18B.
#   i10p_7_ui — „Wybór wentylatora przy tej samej średniej” (P7), scena JS „zywotnosc”
#               (modules/proto_ra.js). Krzywe R(t) rysuje panel karty 2 (i10m_life).
# Wymaga: stop_proto_common.R, R/lc_stat_figures.R.

# ============================================================================
# P1 — SCENA „CZTERY LICZBY NA BIURKU”
# ============================================================================

i10p1_base <- i10p_mission()
i10p1_post <- risk_bayes(i10p_cfg$init, i10p_cfg$sens, i10p_cfg$fpr)
i10p1_year_sys <- 1 - i10p1_base$system_r^i10p_cfg$missions
i10p1_pct <- function(p) paste0(round(100 * p), "%")

# Kartki: kto pisze, liczba, zdanie z kartki, pytanie, czego na niej brakuje, w którym rozdziale
# zajmujemy się tą liczbą, czy odpowiada na pytanie zarządu (pieczątka).
i10p1_notes <- list(
  list(who = "OPERATOR", num = i10p1_pct(1 - i10p1_post), says = c("alarmów jest", "fałszywych"),
    ask = c("Czy wierzyć", "alarmowi?"), miss = "że liczono wśród alarmów, a nie wśród okresów pracy", back = "Tę liczbę wyjaśnimy w rozdziale 2.", ok = FALSE),
  list(who = "SERWIS", num = i10p1_pct(i10p1_base$cooling_failure), says = c("okresów pracy kończy się", "awarią chłodzenia"),
    ask = c("Czy układ wytrzyma", "okres pracy, gdy jest potrzebny?"), miss = "że dotyczy okresów, w których chłodzenie jest potrzebne", back = "Ta liczba będzie częścią rachunku w rozdziale 3.", ok = FALSE),
  list(who = "UTRZYMANIE", num = i10p1_pct(i10p1_year_sys), says = c("rocznie: ryzyko", "awarii chłodzenia"),
    ask = c("Czy układ przepracuje", "trzy okresy pracy bez awarii?"), miss = sprintf("że rok to %s okresy po %s %s, każdy z nowymi elementami i stale potrzebnym chłodzeniem",
      i10p_cfg$missions, i10p_cfg$time, i10p_cfg$unit), back = "W rozdziale 3 pokażemy, dlaczego ta liczba myli.", ok = FALSE),
  list(who = "ANALITYK", num = as.character(round(1e4 * i10p1_base$top)), says = c("na 10 000 okresów pracy", "kończy się bez ochrony"),
    ask = c("Jak często okres pracy", "zostaje bez ochrony?"), miss = "skąd są dane i jak bardzo są pewne", back = "Tę liczbę policzymy w rozdziale 3.", ok = TRUE)
)

i10p1_frames <- list(
  list(name = "Biurko",
    text = "Zarząd pyta, czy ryzyko w komorze chłodniczej jest akceptowalne. Dostaje cztery kartki o tej samej komorze, każdą od kogoś innego.",
    read = NULL),
  list(name = "Pytania",
    text = "Każda liczba jest poprawnie policzona. Każda odpowiada jednak na inne pytanie.",
    read = NULL),
  list(name = "Czego brakuje na kartkach",
    text = "Przy każdej liczbie zabrakło informacji, bez której łatwo ją źle zrozumieć: wśród czego liczono, za jaki czas, przy jakim stanie początkowym i na jakich danych.",
    read = NULL),
  list(name = "Kartka dla zarządu",
    text = "Odrzucone kartki są policzone poprawnie, ale nie odpowiadają na pytanie zarządu. Kartka analityka mówi o utracie ochrony wśród wszystkich okresów pracy. Żeby ocenić, czy to ryzyko jest akceptowalne, potrzebny jest jeszcze limit. Ustalimy go w rozdziale 5.",
    read = sprintf("P(TOP) ≈ %s na okres pracy %s %s", i10p_p(i10p1_base$top), i10p_cfg$time, i10p_cfg$unit))
)

# Identyczne nagłówki notatek w otwarciu i w domknięciu P18B.
i10p1_card <- function(j, ..., highlight = FALSE) {
  n <- i10p1_notes[[j]]
  tags$article(class = paste("case-slip", if (highlight) "is-analyst"),
    tags$span(class = "case-author", n$who),
    tags$strong(class = "case-value", n$num), ...)
}

i10p1_office <- HTML('<svg viewBox="0 0 800 164" style="display:block;width:100%" role="img" aria-label="Kierownik przy biurku zarządu. Za oknem hala Bananpolu.">
<g stroke="#243c50" stroke-width="2.6" stroke-linejoin="round" stroke-linecap="round" fill="none">
<path fill="#ebdfc4" stroke="none" d="M0 0H800V164H0Z"/>
<path fill="#9dc8d9" d="M16 0H542V144H16Z"/>
<circle cx="414" cy="39" r="31" fill="#ffdb8d" stroke="none"/>
<path fill="#749ba0" stroke="none" d="M16 75Q98 2 194 59T371 63Q455 20 542 60V144H16Z"/>
<path fill="#c4d2cc" d="M41 142V68L136 36V68L231 36V68L326 36V68H462L514 92V142Z"/>
<path stroke="#b65c3e" stroke-width="6" d="M41 68L136 36M136 68L231 36M231 68L326 36M326 68H462L514 92"/>
<path fill="#496880" d="M57 81H225V100H57ZM359 91H443V143H359Z"/>
<path stroke="#97b1b8" d="M359 102H443M359 113H443M359 124H443M86 81V100M114 81V100M142 81V100M170 81V100M198 81V100"/>
<text x="250" y="100" font-size="16" font-weight="800" fill="#233e56" stroke="none">BANANPOL</text>
<path stroke="#fff9e3" stroke-width="7" d="M16 22H542M158 0V144M344 0V144M16 140H542"/>
<path fill="#41647b" d="M570 152V66Q570 52 585 52H659Q679 52 679 73V152Z"/>
<path fill="#416384" d="M548 149L561 112Q568 97 602 91H634Q679 96 685 123L692 151Z"/>
<path fill="#fdf8e8" d="M593 96L612 149L643 94Z"/>
<path fill="#8a3440" d="M611 109L620 108L618 117L622 139L612 149L607 135L614 117Z"/>
<path fill="#e6a674" d="M632 94V70Q655 38 627 20L589 30L585 54L576 66L586 67Q585 83 596 84L606 83V97L616 107Z"/>
<path fill="#42454e" d="M635 79L626 72Q637 51 625 55L618 60L615 40L588 42Q570 30 589 20Q603 6 620 16Q648 10 650 38Q655 59 635 79Z"/>
<path stroke="#a0a9ac" stroke-width="5" d="M639 42L634 56"/>
<path d="M590 74l9-2M584 49H604L602 61H586ZM604 51L624 48M594 54v1"/>
<path fill="#2c4864" d="M595 91L573 106L587 112L579 119L611 149ZM638 91L658 106L644 113L651 119L613 149Z"/>
<path fill="#faf2d9" d="M733 99H783L777 150H739Z"/>
<path fill="#5b8579" d="M756 99Q712 90 708 47Q747 50 756 99ZM756 99Q742 41 770 15Q784 57 756 99ZM758 99Q772 61 800 63Q796 91 758 99Z"/>
<path fill="#b8784e" d="M0 146H800V164H0Z"/>
<path fill="#fbf4d8" d="M44 145L28 63H138L157 145Z"/>
<path fill="#47647a" d="M20 64H137L154 143H37Z"/><path stroke-width="6" d="M35 145H209"/>
<path fill="#f3b84e" d="M417 147L396 115H459L467 124H537L547 147Z"/>
<path fill="#fffdf3" d="M421 144L411 119H452L468 130H530L540 144Z"/>
<path fill="#efb345" d="M416 149L426 130H556L549 149Z"/>
</g></svg>')

i10p_1_ui <- i10p_panel("P1", "Scena", "Cztery wyniki analizy i pytania, na które odpowiadają",
  i10p_css, proto = FALSE,
  tags$div(class = "i10p-scene", `data-scene` = "desk",
    i10p_out("head"),
    tags$div(`data-desk` = "0", i10p1_office),
    tags$div(class = "case-desk", lapply(seq_along(i10p1_notes), function(j) {
      n <- i10p1_notes[[j]]
      i10p1_card(j, tags$span(paste(n$says, collapse=" ")),
        tags$em(`data-from` = "2", paste(n$ask, collapse=" ")),
        tags$div(class = "case-missing", `data-from` = "3", tags$strong("Nie napisano:"), " ", n$miss),
        tags$span(`data-from` = "4", n$back),
        tags$span(class = paste("case-stamp", if (n$ok) "is-ok"), `data-from` = "4", if (n$ok) "Przyjęte" else "Odrzucone"))
    })),
    lapply(seq_along(i10p1_frames), function(i) tags$div(`data-desk` = c(0,2,3,4)[i],
      `data-name` = i10p1_frames[[i]]$name, i10p_frame_body(i10p1_frames[[i]]))),
    tags$div(`data-desk` = "1", `data-name` = "Głosowanie",
      tags$h4("Która kartka jest najbliżej pytania zarządu?"),
      # Głosuje się kliknięciem kartki; odpowiedź sprawdza od razu sceny.js.
      tags$div(`aria-live` = "polite", lapply(0:4, function(j) tags$div(`data-vote` = j,
        lc_caption(c("Kliknij wybraną kartkę.",
          "Operator: ta liczba mówi, jak wierzyć alarmowi. Nie mówi, jak często komora zostaje bez ochrony.",
          "Serwis: ta liczba dotyczy tylko układu chłodzenia, i to wtedy, gdy jest potrzebny. Pomija, jak rzadko się to zdarza i czy detektor zadziałał.",
          "Utrzymanie: ta liczba zakłada, że chłodzenie jest potrzebne w każdym okresie pracy, a tak nie jest.",
          "Analityk: tak, tylko ta kartka mówi o utracie ochrony wśród wszystkich okresów pracy.")[j + 1]))))),
    tags$div(class="i10p-nav", i10p_prev_next())))


# ============================================================================
# P7 — SCENA „WYBÓR WENTYLATORA PRZY TEJ SAMEJ ŚREDNIEJ”
# ============================================================================

# Przecięcie krzywych: t/mttf = (t/η)^β; potrzebne też panelowi karty 2.
i10p7_cross <- (i10p_cfg$eta^i10p_cfg$beta / i10p_cfg$mttf)^(1 / (i10p_cfg$beta - 1))
i10p7_times <- c(1000, 3000)
stopifnot(abs(i10p_cfg$eta * gamma(1 + 1 / i10p_cfg$beta) - i10p_cfg$mttf) < 1,
          i10p7_times[1] < i10p7_cross, i10p7_times[2] > i10p7_cross)

i10p7_css <- tags$style(HTML("
  .i10p7-pair { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(19em, 100%), 1fr)); gap: 1em; margin-top: .8em; }
  .i10p7-fan { min-width: 0; padding: 0; border: 0; background: none; border-radius: 8px; cursor: pointer; font: inherit; }
  .i10p7-fan .i10p-svg { margin: 0; }
  .i10p7-fan:hover, .i10p7-fan[aria-pressed='true'] { box-shadow: 0 0 0 3px #d7633c; }
  .i10p7-fan:focus-visible { outline: 3px solid var(--upwr-ink); outline-offset: 4px; }
  .i10p7-say { min-height: 4.8em; margin: .8em 0 0; }
"))

i10p_7_ui <- i10p_scene_ui("P7", "Scena", "Wybór wentylatora przy tej samej średniej czasu życia", "zywotnosc", proto = FALSE,
  c(i10p_cfg, list(times = i10p7_times)),
  i10p7_css,
  i10p_seg("time", "Wymagany czas pracy", setNames(as.character(i10p7_times), paste(i10p7_times, "h"))),
  tags$div(class = "i10p7-pair", lapply(c("exp", "weibull"), function(m) tags$button(type = "button",
    class = "i10p7-fan", `data-i10p` = "pick", `data-value` = m, `aria-pressed` = "false", i10p_out(m)))),
  i10p_out("say", class = "i10p7-say", `aria-live` = "polite"))
