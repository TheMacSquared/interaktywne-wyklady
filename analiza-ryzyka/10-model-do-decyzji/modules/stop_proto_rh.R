# PUNKTY STOP — grupa rh: P9A (wykład 10) --------------------------------------
#
#   i10p_9a_ui — Scena „Od szczegółowego schematu do czterech bloków” (P9A): 29 elementów
#                układu chłodzenia, te same elementy w kolorowych grupach i cztery bloki,
#                od których zaczyna się P9. Obok stoją osoby zainteresowane wynikami grup.
#
# Całą rycinę rysuje R (jeden SVG z warstwami), krok i wybraną grupę przełącza scena
# „szczegoly” w modules/proto_rh.js. Niezawodności grup są takie jak w i10p_mission();
# liczby elementów są przykładowe, a ostatni element każdej grupy domyka iloczyn.
# Wymaga: stop_proto_common.R, stop_proto_re.R (i10re_m_exp) i shared/lc_story.R (rs_*).

# ---- Dane: elementy i rachunek -----------------------------------------------

i10rh_num <- function(x) sprintf("%.3f", x)
i10rh_any <- function(...) 1 - prod(1 - c(...))

# lanes: dwie równoległe linie elementów; pair: dwa jednakowe elementy; zwykła liczba: szereg.
i10rh_power <- list(
  grid = c("Przyłącze" = .970, "Transformator" = .980, "Wyłącznik" = .985),
  gen = c("Zbiornik paliwa" = .950, "Silnik agregatu" = .900, "Prądnica" = .960),
  rest = c("Przełącznik" = .996, "Rozdzielnica" = .997))
i10rh_power$lanes <- i10rh_any(prod(i10rh_power$grid), prod(i10rh_power$gen))
i10rh_power$rest["Kabel główny"] <- i10re_m_exp$power_r / (i10rh_power$lanes * prod(i10rh_power$rest))

i10rh_ctrl <- list(psu = .930, out = .940,
  mid = c("Procesor" = .985, "Pamięć" = .990, "Moduł wejść" = .988))
i10rh_ctrl$contactor <- i10re_m_exp$controller_r /
  (i10rh_any(i10rh_ctrl$psu, i10rh_ctrl$psu) * prod(i10rh_ctrl$mid) * i10rh_any(i10rh_ctrl$out, i10rh_ctrl$out))

i10rh_fan <- c("Silnik" = .880, "Kondensator" = .900, "Łożysko 1" = .900, "Łożysko 2" = .900, "Pas klinowy" = .870)
i10rh_fan["Wirnik"] <- i10re_m_exp$fan_r / prod(i10rh_fan)

i10rh_count <- length(i10rh_power$grid) + length(i10rh_power$gen) + length(i10rh_power$rest) +
  4 + length(i10rh_ctrl$mid) + 1 + 2 * length(i10rh_fan)
stopifnot(i10rh_count == 29, i10rh_power$rest < 1, i10rh_ctrl$contactor < 1, i10rh_fan < 1)

i10rh_mul <- function(x) paste(i10rh_num(x), collapse = " · ")
i10rh_groups <- list(
  Z = list(name = "Zasilanie", r = i10re_m_exp$power_r, fill = "#ffdfa8", who = "Energetyk",
    ask = c("Czy prąd dotrze", "do wentylatorów?"),
    calc = sprintf("[1 − (1 − %s)(1 − %s)] · %s", i10rh_mul(i10rh_power$grid), i10rh_mul(i10rh_power$gen), i10rh_mul(i10rh_power$rest))),
  C = list(name = "Sterownik", r = i10re_m_exp$controller_r, fill = "#c5dfe6", who = "Automatyk",
    ask = c("Czy wentylatory", "dostaną polecenie?"),
    calc = sprintf("[1 − (1 − %s)²] · %s · [1 − (1 − %s)²] · %s", i10rh_num(i10rh_ctrl$psu), i10rh_mul(i10rh_ctrl$mid),
      i10rh_num(i10rh_ctrl$out), i10rh_num(i10rh_ctrl$contactor))),
  W = list(name = "Każdy wentylator", r = i10re_m_exp$fan_r, fill = "#f6cdb8", who = "Mechanik",
    ask = c("Czy wentylator", "przetrwa 1000 h?"), calc = i10rh_mul(i10rh_fan)))

# ---- Rysunek -----------------------------------------------------------------
# viewBox 1000 × 590: schemat do x = 700, osoby od x = 726. Sześć kolumn elementów.

i10rh_col <- function(k) 30 + (k - 1) * 112   # lewy brzeg elementu w kolumnie k
i10rh_w <- 98
i10rh_h <- 44
i10rh_y <- c(Z = 92, C = 276, W = 474)        # środki wierszy
i10rh_dy <- 33                                # odchylenie linii równoległych

i10rh_line <- function(d) sprintf('<path class="i10p-link" d="%s"/>', d)
i10rh_el <- function(k, cy, name, r) {
  x <- i10rh_col(k)
  paste0(sprintf('<rect class="i10p-box" x="%g" y="%g" width="%g" height="%g" rx="5"/>', x, cy - i10rh_h / 2, i10rh_w, i10rh_h),
    rs_text(x + i10rh_w / 2, cy - 5, name, 12, weight = 400),
    sprintf('<text class="i10p-mono" x="%g" y="%g" font-size="13" font-weight="700" text-anchor="middle">%s</text>',
      x + i10rh_w / 2, cy + 13, i10rh_num(r)))
}
i10rh_row <- function(from, cy, v) paste0(
  i10rh_line(sprintf("M%g,%g H%g", i10rh_col(from), cy, i10rh_col(from + length(v) - 1) + i10rh_w)),
  paste(mapply(i10rh_el, from + seq_along(v) - 1, cy, names(v), v), collapse = ""))
# Rozgałęzienie od kolumny a do b: linia rozdziela się przed a i schodzi za b.
i10rh_fork <- function(a, b, cy, dy = i10rh_dy) {
  l <- i10rh_col(a) - 7; r <- i10rh_col(b) + i10rh_w + 7
  i10rh_line(sprintf("M%g,%g V%g M%g,%g V%g M%g,%g H%g M%g,%g H%g M%g,%g H%g M%g,%g H%g",
    l, cy - dy, cy + dy, r, cy - dy, cy + dy,
    l, cy - dy, l + 7, l, cy + dy, l + 7, r - 7, cy - dy, r, r - 7, cy + dy, r))
}

i10rh_detail <- local({
  y <- i10rh_y; d <- i10rh_dy; cx <- i10rh_col; w <- i10rh_w
  dot <- function(x, cy) sprintf('<circle class="i10p-ink" cx="%g" cy="%g" r="6"/>', x, cy)
  turn <- function(a, b, mid) i10rh_line(sprintf("M%g,%g H704 V%g H10 V%g H%g", cx(6) + w, a, mid, b, cx(1) - 7))
  list(
    wires = paste0(
      dot(10, y[["Z"]]), i10rh_line(sprintf("M10,%g H%g", y[["Z"]], cx(1) - 7)),
      turn(y[["Z"]], y[["C"]], 184), turn(y[["C"]], y[["W"]], 370),
      i10rh_line(sprintf("M%g,%g H704", cx(6) + w + 7, y[["W"]])), dot(706, y[["W"]])),
    Z = paste0(i10rh_fork(1, 3, y[["Z"]], d), i10rh_row(1, y[["Z"]] - d, i10rh_power$grid), i10rh_row(1, y[["Z"]] + d, i10rh_power$gen),
      i10rh_line(sprintf("M%g,%g H%g", cx(3) + w + 7, y[["Z"]], cx(4))), i10rh_row(4, y[["Z"]], i10rh_power$rest)),
    C = paste0(i10rh_fork(1, 1, y[["C"]]), i10rh_el(1, y[["C"]] - d, "Zasilacz 1", i10rh_ctrl$psu), i10rh_el(1, y[["C"]] + d, "Zasilacz 2", i10rh_ctrl$psu),
      i10rh_line(sprintf("M%g,%g H%g", cx(1) + w + 7, y[["C"]], cx(5) - 7)), i10rh_row(2, y[["C"]], i10rh_ctrl$mid),
      i10rh_fork(5, 5, y[["C"]]), i10rh_el(5, y[["C"]] - d, "Moduł wyjść 1", i10rh_ctrl$out), i10rh_el(5, y[["C"]] + d, "Moduł wyjść 2", i10rh_ctrl$out),
      i10rh_line(sprintf("M%g,%g H%g", cx(5) + w + 7, y[["C"]], cx(6))), i10rh_el(6, y[["C"]], "Stycznik", i10rh_ctrl$contactor)),
    W1 = i10rh_row(1, y[["W"]] - 46, i10rh_fan), W2 = i10rh_row(1, y[["W"]] + 46, i10rh_fan),
    fork = i10rh_fork(1, 6, y[["W"]], 46))
})

# Tło grupy z nazwą; wentylatory to dwie osobne grupy jednej osoby.
i10rh_zone <- function(key, y, h, label) sprintf(
  '<g class="i10rh-zone"><rect x="18" y="%g" width="676" height="%g" rx="10" fill="%s"/>%s</g>',
  y, h, i10rh_groups[[key]]$fill, rs_text(28, y + 15, label, 13, weight = 700, anchor = "start"))

# Duży blok po zwinięciu: środek (x, y) na końcu, (fx, fy) w chwili znikania szczegółów.
i10rh_block <- function(key, x, y, from_y, label) {
  g <- i10rh_groups[[key]]
  sprintf('<g class="i10rh-block" data-i10p="group" data-value="%s" style="--dx:%gpx;--dy:%gpx">%s%s%s</g>', key, 356 - x, from_y - y,
    sprintf('<rect x="%g" y="%g" width="176" height="92" rx="9" fill="%s" stroke="#365475" stroke-width="1.8"/>', x - 88, y - 46, g$fill),
    rs_text(x, y - 12, label, 16),
    sprintf('<text class="i10p-mono" x="%g" y="%g" font-size="26" font-weight="700" text-anchor="middle">%s</text>', x, y + 24, i10rh_num(g$r)))
}

i10rh_people <- local({
  coats <- list(Z = c(rs_col$rust, rs_col$brick), C = c(rs_col$steel, rs_col$navy), W = c(rs_col$teal, rs_col$deep))
  hair <- c(Z = "#472733", C = "#142842", W = "#ba6541")
  paste(vapply(names(i10rh_groups), function(k) {
    g <- i10rh_groups[[k]]; y <- i10rh_y[[k]]
    sprintf('<g class="i10rh-person" data-i10p="group" data-value="%s" role="button" tabindex="0" aria-label="%s: %s">%s</g>', k, g$who, paste(g$ask, collapse = " "), paste0(
      sprintf('<rect class="i10rh-card" x="726" y="%g" width="268" height="158" rx="10" style="--tone:%s"/>', y - 79, g$fill),
      rs_at(768, y + 70, rs_person(top = coats[[k]][1], shade = coats[[k]][2], hair = hair[[k]], arms = "hold", mood = "calm",
        extra = '<rect x="-14" y="-104" width="28" height="20" rx="2" fill="#fffdf3" stroke="#365475"/>'), sx = .88),
      rs_text(812, y - 44, g$who, 17, weight = 700, anchor = "start"),
      rs_text(812, y - 20, g$ask[1], 15, weight = 400, anchor = "start"), rs_text(812, y, g$ask[2], 15, weight = 400, anchor = "start"),
      sprintf('<text class="i10p-mono i10rh-answer" x="812" y="%g" font-size="27" font-weight="700">%s</text>', y + 44, i10rh_num(g$r))))
  }, ""), collapse = "")
})

i10rh_svg <- local({
  d <- i10rh_detail; y <- i10rh_y; yc <- 284
  part <- function(key, zone, body) sprintf('<g class="i10rh-part" data-i10p="group" data-value="%s">%s%s</g>', key, zone, body)
  HTML(paste0('<svg class="i10p-svg i10rh" viewBox="0 0 1000 570" role="group" aria-label="Schemat układu chłodzenia z 29 elementów, podzielony na zasilanie, sterownik i dwa wentylatory.">',
    '<g class="i10rh-fine"><g class="i10rh-wires">', d$wires, '</g>',
    part("Z", i10rh_zone("Z", y[["Z"]] - 82, 160, "Zasilanie"), d$Z),
    part("C", i10rh_zone("C", y[["C"]] - 82, 160, "Sterownik"), d$C),
    part("W", paste0(i10rh_zone("W", y[["W"]] - 91, 88, "Wentylator 1"), i10rh_zone("W", y[["W"]] + 3, 88, "Wentylator 2")), paste0(d$fork, d$W1, d$W2)),
    '</g><g class="i10rh-coarse"><g class="i10rh-wires">',
    i10rh_line(sprintf("M10,%d H470 M470,%d V%d M470,%d H660 M470,%d H660 M686,%d V%d M650,%d H686 M650,%d H686 M686,%d H704",
      yc, yc - 66, yc + 66, yc - 66, yc + 66, yc - 66, yc + 66, yc - 66, yc + 66, yc)),
    sprintf('<circle class="i10p-ink" cx="10" cy="%d" r="6"/><circle class="i10p-ink" cx="706" cy="%d" r="6"/>', yc, yc), '</g>',
    i10rh_block("Z", 130, yc, y[["Z"]], "Zasilanie Z"), i10rh_block("C", 342, yc, y[["C"]], "Sterownik C"),
    i10rh_block("W", 578, yc - 66, y[["W"]] - 46, "Wentylator 1"), i10rh_block("W", 578, yc + 66, y[["W"]] + 46, "Wentylator 2"),
    '</g>', i10rh_people, '</svg>'))
})

i10rh_css <- tags$style(HTML("
  .i10rh-wrap { overflow-x: auto; }
  .i10rh-wrap .i10p-svg { min-width: 660px; }
  .i10rh [data-i10p] { cursor: pointer; }
  .i10rh g { transition: opacity .5s, transform .7s; }
  .i10rh-zone { opacity: 0; }
  .i10rh-card { fill: var(--upwr-surface); stroke: var(--upwr-rule); stroke-width: 1.4; transition: fill .5s; }
  .i10rh-answer { opacity: 0; transition: opacity .5s; }
  .i10rh-person:focus-visible { outline: none !important; }
  .i10rh-person:focus-visible .i10rh-card { stroke: var(--upwr-ink); stroke-width: 3; }
  .i10rh-coarse { opacity: 0; pointer-events: none; }
  .i10rh-block { transform: translate(var(--dx), var(--dy)); }
  [data-step='1'] .i10rh-zone { opacity: 1; }
  [data-step='1'] .i10rh-card, [data-step='2'] .i10rh-card { fill: var(--tone); }
  [data-step='2'] .i10rh-fine { opacity: 0; pointer-events: none; }
  [data-step='2'] .i10rh-coarse { opacity: 1; pointer-events: auto; }
  [data-step='2'] .i10rh-block { transform: none; }
  [data-step='2'] .i10rh-answer { opacity: 1; }
  [data-pick] .i10rh [data-i10p]:not(.is-picked), [data-pick] .i10rh-wires { opacity: .18; }
  [data-pick] .i10rh .is-picked .i10rh-answer { opacity: 1; }
  .i10rh-say { min-height: 5.6em; margin: .6em 0 .4em; }
  @media (prefers-reduced-motion: reduce) { .i10rh g, .i10rh-card, .i10rh-answer { transition: none; } }
"))

i10rh_steps <- list(
  list(name = "Wszystkie elementy", say = sprintf("Tak wygląda układ chłodzenia Bananpolu narysowany w szczegółach: %d elementów, każdy z niezawodnością na 1000 h. Rachunek jest możliwy, ale żadna z trzech osób nie znajdzie tu szybko odpowiedzi na swoje pytanie.", i10rh_count)),
  list(name = "Grupy elementów", say = "Kolory pokazują, które elementy pracują na wspólny wynik. Energetyka interesuje tylko zasilanie, automatyka sterownik, a mechanika wentylatory. Kliknij osobę albo grupę, aby zobaczyć jej rachunek."),
  list(name = "Cztery bloki", say = "Każda grupa jest teraz jednym blokiem z jedną liczbą. Każda osoba ma swoją odpowiedź, a cały układ mieści się w czterech blokach. Kliknij osobę albo blok, aby zobaczyć, z czego wynika liczba."))

i10p_9a_ui <- i10p_scene_ui("P9A", "scena", "Od szczegółowego schematu do czterech bloków", "szczegoly",
  list(steps = i10rh_steps, groups = lapply(i10rh_groups, function(g) list(name = g$name, calc = g$calc, r = i10rh_num(g$r)))),
  i10rh_css,
  i10p_out("head"),
  tags$div(class = "i10rh-wrap", i10rh_svg),
  i10p_out("say", class = "i10rh-say", `aria-live` = "polite"),
  tags$div(class = "i10p-nav", i10p_prev_next()))
