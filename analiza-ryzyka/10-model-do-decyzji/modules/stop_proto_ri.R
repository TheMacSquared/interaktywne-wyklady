# PUNKTY STOP — grupa ri: łączenie modeli --------------------------------------
#
#   i10ri_chain(stage) — „Łańcuch wyników”: stały rysunek w tekście na początku wykładu
#                i na końcu rozdziałów 2, 3 i 4; stage mówi, które pola mają już liczbę.
#   i10p_19_ui — „Nowe dane: co trzeba policzyć od nowa?” (P19), scena JS „lancuch”:
#                ten sam rysunek; krok 1: student wskazuje pole, do którego wchodzi nowa
#                informacja, krok 2: zaznacza wyniki, które od niego zależą.
#   i10p_20_ui — „Czy analityk dostał te liczby, o które prosił?” (P20), scena JS „prosba”.
# Wszystkie liczby liczy i10ri_calc() z parametrów i10p_cfg; modules/proto_ri.js tylko
# przełącza klasy i gotowe napisy z data-config.

# Wyniki całego łańcucha. ...: argumenty i10p_mission(); fpr potrzebne tylko do P(I | alarm).
i10ri_calc <- function(..., fpr = i10p_cfg$fpr) {
  m <- i10p_mission(...)
  sens <- 1 - m$miss
  list(I = m$initiation, D = m$miss, fan = m$fan_r, S = m$cooling_failure, R = m$system_r, top = m$top,
    rok = 1 - (1 - m$top)^i10p_cfg$missions,
    al = sens * m$initiation / (sens * m$initiation + fpr * (1 - m$initiation)))
}
i10ri_base <- i10ri_calc()

i10ri_text <- function(r) list(
  I = i10p_num(r$I, 4), D = sprintf("%.3f", r$D), fan = sprintf("%.3f", r$fan), S = sprintf("%.3f", r$S),
  top = sprintf("%.5f", r$top), rok = sprintf("%.2f%%", 100 * r$rok),
  dec = if (r$top <= i10p_cfg$limit) "w limicie" else "za dużo", al = sprintf("%.3f", r$al))

# Pola łańcucha: położenie, nazwa, zapis, źródło, kolor.
i10ri_w <- 160; i10ri_h <- 92
i10ri_nodes <- list(
  I   = list(x = 215, y = 8,   name = "Przegrzanie komory", sym = "P(I)", src = "dane zakładu", fill = "#ffdca8"),
  D   = list(x = 215, y = 110, name = "Brak alarmu", sym = "P(D | I)", src = "wykład 03", fill = "#cfe3ea"),
  fan = list(x = 10,  y = 212, name = "Jeden wentylator", sym = sprintf("R(%g h)", i10p_cfg$time), src = "wykład 07", fill = "#f8e6bf"),
  S   = list(x = 215, y = 212, name = "Awaria chłodzenia", sym = "P(S | I)", src = "wykład 08", fill = "#f8e6bf"),
  top = list(x = 420, y = 110, name = "Utrata ochrony", sym = "P(TOP)", src = "wykład 09", fill = "#f3c9b4"),
  rok = list(x = 625, y = 30,  name = "Ryzyko w roku", sym = "3 okresy", src = "wykład 04", fill = "#cfdfd5"),
  dec = list(x = 830, y = 110, name = "Decyzja", sym = paste("limit", i10p_num(i10p_cfg$limit)), src = "wykład 10", fill = "#cfdfd5"),
  al  = list(x = 10,  y = 59,  name = "Alarm prawdziwy", sym = "P(I | alarm)", src = "operator", fill = "#cfe3ea"))
i10ri_edges <- list(c("fan", "S"), c("I", "top"), c("D", "top"), c("S", "top"), c("top", "rok"), c("rok", "dec"), c("top", "dec"))
i10ri_side <- list(c("I", "al"), c("D", "al"))   # wynik dla operatora, poza drzewem

# Wyniki, które zależą od danego pola (wszystko, do czego prowadzą strzałki).
i10ri_reach <- function(from) {
  all <- c(i10ri_edges, i10ri_side); out <- character(); q <- from
  while (length(q)) {
    nxt <- unlist(lapply(all, function(e) if (e[1] %in% q) e[2]))
    q <- setdiff(nxt, out); out <- union(out, nxt)
  }
  out
}

i10ri_edge <- function(e, cls = "") {
  a <- i10ri_nodes[[e[1]]]; b <- i10ri_nodes[[e[2]]]
  back <- b$x < a$x; low <- if (identical(e, c("top", "dec"))) 12 else 0
  x1 <- if (back) a$x else a$x + i10ri_w; x2 <- if (back) b$x + i10ri_w + 11 else b$x - 11
  y1 <- a$y + i10ri_h / 2 + low; y2 <- b$y + i10ri_h / 2 + low; m <- (x1 + x2) / 2; d <- if (back) 1 else -1
  sprintf('<g class="i10ri-edge %s" data-from="%s" data-to="%s"><path d="M%g %gC%g %g %g %g %g %g"/><path class="tip" d="M%g %gl%g -6v12z"/></g>',
    cls, e[1], e[2], x1, y1, m, y1, m, y2, x2, y2, x2 - d * 10, y2, d * 11)
}
i10ri_node <- function(k, value = NULL, sub = NULL, pick = FALSE) {
  n <- i10ri_nodes[[k]]; cx <- n$x + i10ri_w / 2
  paste0(sprintf('<g class="i10ri-node%s" data-node="%s"%s>', if (is.null(value)) " is-empty" else "", k,
      if (pick) sprintf(' data-i10p="node" data-value="%s" role="button" aria-pressed="false" tabindex="0" aria-label="%s"', k, n$name) else ""),
    sprintf('<rect class="body" x="%g" y="%g" width="%g" height="%g" rx="8" style="--tone:%s"/>', n$x, n$y, i10ri_w, i10ri_h, n$fill),
    sprintf('<text x="%g" y="%g" font-size="15" font-weight="600" text-anchor="middle">%s</text>', cx, n$y + 21, n$name),
    sprintf('<text class="i10p-mono num" x="%g" y="%g" font-weight="700" text-anchor="middle">%s</text>', cx, n$y + 53, if (is.null(value)) "?" else value),
    sprintf('<text class="sub" x="%g" y="%g" font-size="13.5" text-anchor="middle">%s</text>', cx, n$y + 78, if (is.null(sub)) n$sym else sub),
    if (pick) sprintf('<g class="tick"><rect x="%g" y="%g" width="18" height="18" rx="3"/><path d="M%g %gl4 5 7-10"/></g>', n$x + i10ri_w - 24, n$y + 66, n$x + i10ri_w - 20, n$y + 75),
    "</g>")
}
i10ri_svg <- function(aria, body, role = "img") HTML(sprintf(
  '<div class="i10ri-wrap"><svg class="i10p-svg i10ri" viewBox="0 0 1000 312" role="%s" aria-label="%s">%s</svg></div>', role, aria, body))

i10ri_css <- tags$style(HTML("
  .i10ri-wrap { overflow-x: auto; }
  .i10ri-wrap .i10p-svg { min-width: 720px; }
  .i10ri-edge path { fill: none; stroke: #7d98a6; stroke-width: 2.5; }
  .i10ri-edge .tip { fill: #7d98a6; stroke: none; }
  .i10ri-edge.is-side path:not(.tip) { stroke-dasharray: 5 5; }
  .i10ri-edge.is-empty { opacity: .45; }
  .i10ri-edge.is-hot path { stroke: #d7633c; stroke-width: 4; }
  .i10ri-edge.is-hot .tip { fill: #d7633c; stroke: none; }
  .i10ri-node .body { fill: var(--tone); stroke: #7d98a6; stroke-width: 1.4; }
  /* Napisy na kolorowych polach są ciemne także w trybie ciemnym. */
  .i10ri-node:not(.is-empty) text { fill: #142842 !important; }
  .i10ri-node.is-empty .body { fill: var(--upwr-surface); stroke-dasharray: 5 4; }
  .i10ri-node .num { font-size: 23px; }
  .i10ri-node .num.is-mid { font-size: 14.2px; }
  .i10ri-node .num.is-long { font-size: 12.8px; }
  .i10ri-node .tick rect { fill: #fff; stroke: #142842; stroke-width: 1.6; }
  .i10ri-node .tick path { fill: none; stroke: #142842; stroke-width: 3; opacity: 0; }
  .i10ri-node.is-on .tick path { opacity: 1; }
  .i10ri-node.is-on .body { stroke: #142842; stroke-width: 3.5; }
  .i10ri-node[data-i10p] { cursor: pointer; }
  .i10ri-node.is-source, .is-checked .i10ri-node { cursor: default; }
  .i10ri-node.is-source .tick, .is-checked .i10ri-node .tick, .is-locating .i10ri-node .tick { display: none; }
  .i10ri-node.is-source .body { stroke: #d7633c; stroke-width: 4; }
  .is-locating .i10ri-node:hover .body { stroke: #142842; stroke-width: 3; }
  .i10ri-step { min-height: 3.2em; margin: .6em 0; }
  .i10ri-node.is-good .body { stroke: #1f7a54; stroke-width: 4; }
  .i10ri-node.is-miss .body { stroke: #b3213f; stroke-width: 4; }
  .i10ri-node:focus { outline: none; }
  .i10ri-node:focus-visible .body { stroke: var(--upwr-accent); stroke-width: 5; }
  .i10ri-task { background: #f8e6bf; color: #142842; border-radius: 8px; padding: .6em 1em; margin: .7em 0; }
  .i10ri-task strong { display: block; }
  .i10ri-task p { margin: 0; }
  .i10ri-say { min-height: 5em; margin: .6em 0; }
  .i10ri-cards { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: .8em; margin: .8em 0; }
  .i10ri-card { font: inherit; line-height: 1.35; color: var(--upwr-ink); background: var(--upwr-surface); text-align: left; cursor: pointer;
    border: 1.5px solid var(--upwr-rule); border-radius: 8px; padding: 0; overflow: hidden; display: grid; grid-template-rows: auto 1fr 1fr auto; }
  .i10ri-card > span { display: block; padding: .45em .8em; border-top: 1px solid var(--upwr-rule); }
  .i10ri-card > span:first-child { border: 0; font-weight: 700; }
  .i10ri-card small { display: block; color: var(--upwr-ink-subtle); }
  .i10ri-card b { display: block; font-family: var(--upwr-mono); font-size: 1.4em; }
  .i10ri-card em { display: block; font-style: normal; font-weight: 700; min-height: 1.4em; }
  .i10ri-card:hover { border-color: var(--upwr-ink); }
  .i10ri-card:focus-visible { outline: 3px solid var(--upwr-accent); outline-offset: 2px; }
  .i10ri-card.is-fine { border-color: var(--upwr-sage); }
  .i10ri-card.is-fine em { color: var(--upwr-sage); }
  .i10ri-card.is-wrong { border-color: var(--upwr-accent); box-shadow: 0 0 0 2px var(--upwr-accent); }
  .i10ri-card.is-wrong em { color: var(--upwr-accent); }
  .i10ri-card.is-wrong .got { background: color-mix(in srgb, var(--upwr-accent) 14%, var(--upwr-surface)); }
  .i10ri-result { min-height: 13em; }
  .i10ri-out { margin: .6em 0; display: grid; grid-template-columns: 1fr 1fr; gap: .8em; }
  .i10ri-out > div { background: #f8e6bf; color: #142842; border-radius: 8px; padding: .5em 1em; }
  .i10ri-out b { display: block; font-family: var(--upwr-mono); font-size: 1.35em; }
  @media (max-width: 700px) { .i10ri-cards, .i10ri-out { grid-template-columns: minmax(0, 1fr); } .i10ri-card { grid-template-rows: none; } }
"))

# ============================================================================
# ŁAŃCUCH WYNIKÓW (rysunek w tekście)
# ============================================================================

# known: pola z liczbą; r: wyniki; hot: pola, które właśnie się zmieniły.
i10ri_chain <- function(title, known = character(), r = i10ri_base, hot = character(), caption = NULL) {
  txt <- i10ri_text(r)
  figure_panel(label = "Łańcuch wyników", title = title, width_mode = "wide", i10p_css, i10ri_css,
    i10ri_svg(if (length(known)) paste0("Łańcuch wyników. ", paste(vapply(known, function(k) paste0(i10ri_nodes[[k]]$name, ": ", txt[[k]]), ""), collapse = "; "), ".")
        else "Łańcuch wyników bez liczb: wentylator, układ chłodzenia, detektor i przegrzanie prowadzą do drzewa błędów, ryzyka rocznego i decyzji.",
      paste0(paste(vapply(i10ri_edges, function(e) i10ri_edge(e, paste(c(if (!e[1] %in% known) "is-empty", if (e[1] %in% hot) "is-hot"), collapse = " ")), ""), collapse = ""),
        paste(vapply(setdiff(names(i10ri_nodes), "al"), function(k)
          i10ri_node(k, if (k %in% known) txt[[k]], paste0(i10ri_nodes[[k]]$sym, ", ", i10ri_nodes[[k]]$src)), ""), collapse = ""))),
    if (!is.null(caption)) lc_caption(caption))
}
i10ri_ch3 <- c("I", "D", "fan", "S", "top", "rok")
i10p_chain0_ui <- i10ri_chain("Co z czego policzymy",
  caption = "Każde pole to narzędzie z innego wykładu. Strzałka oznacza, że wynik z jednego pola jest daną w następnym.")
i10p_chain2_ui <- i10ri_chain("Co już wiemy po rozdziale 2", c("I", "D", "fan"))
i10p_chain3_ui <- i10ri_chain("Od wentylatora do ryzyka w roku", i10ri_ch3)
i10p_chain4_ui <- i10ri_chain("Po ograniczeniu źródła ciepła", c(i10ri_ch3, "dec"),
  r = i10ri_calc(intervention = "prevention"), hot = c("I", "top", "rok"),
  caption = "Model wykładniczy, jeden okres pracy trwa 1000 h. Pomarańczowe strzałki prowadzą przez wyniki, które zmieniło działanie. Limit 0.002 omawia rozdział 5.")

# ============================================================================
# P19 — CO TRZEBA POLICZYĆ OD NOWA
# ============================================================================

# Co stoi w danym polu (odpowiedź na błędne wskazanie w kroku 1).
i10ri_says <- list(
  I = "jak często komora się przegrzewa", D = "jak często detektor milczy, gdy komora się przegrzeje",
  fan = "czy jeden wentylator przepracuje cały okres", S = "jak często zawodzi cały układ chłodzenia",
  top = "jak często Bananpol traci ochronę w jednym okresie pracy", rok = "jakie jest ryzyko w całym roku",
  dec = "czy ryzyko mieści się w limicie", al = "jak często alarm oznacza prawdziwe przegrzanie")

i10ri_case <- function(what, source, r, where, why) {
  new <- i10ri_text(r); old <- i10ri_text(i10ri_base)
  need <- i10ri_reach(source)
  # Liczba zmienia się w polu z nową informacją i najwyżej tam, dokąd prowadzą strzałki.
  moved <- names(old)[unlist(new) != unlist(old)]
  stopifnot(source %in% moved, all(moved %in% c(source, need)))
  list(what = what, source = source, need = as.list(need), old = old, new = new, where = where, why = why)
}
i10ri_cases <- local({
  sens <- i10ri_calc(sens = .9)
  list(
    i10ri_case("Komora przegrzewa się dwa razy częściej, niż zakładaliśmy.", "I", i10ri_calc(init = 2 * i10p_cfg$init),
      "Nowa informacja zmienia wprost częstość przegrzań, P(I).",
      "Ryzyko rośnie dwa razy i przekracza limit, więc zmienia się też decyzja. Zmienia się nawet wiarygodność alarmu, choć detektor jest ten sam."),
    i10ri_case("Serwis ustalił, że wentylatory się zużywają. Zamiast modelu wykładniczego bierzemy model Weibulla.", "fan", i10ri_calc(model = "weibull"),
      "Model czasu życia opisuje jeden wentylator. Układ chłodzenia dopiero z niego korzysta.",
      "Zmiana w wyniku z wykładu 07 przechodzi przez układ i drzewo aż do ryzyka rocznego. Detektora nie dotyczy, więc jego wyniki zostają."),
    i10ri_case("Detektor wykrywa 90% przegrzań zamiast 95%.", "D", sens,
      "Detektor przeoczy teraz 10% przegrzań, więc zmienia się P(D | I).",
      sprintf("Brak alarmu zdarza się dwa razy częściej, a ryzyko rośnie tylko o około %.0f%%, bo więcej zależy od chłodzenia. Decyzję trzeba sprawdzić, ale zostaje taka sama.", 100 * (sens$top / i10ri_base$top - 1))),
    i10ri_case("Detektor zaczął częściej alarmować bez powodu: w 20% okresów bez przegrzania zamiast w 5%.", "al", i10ri_calc(fpr = .2),
      "Fałszywe alarmy zmieniają tylko to, jak bardzo można wierzyć alarmowi. Przegrzania detektor wykrywa tak samo jak wcześniej.",
      "Z tego pola nie wychodzi żadna strzałka, więc dalej nic się nie zmienia. To ważna liczba dla operatora, ale ryzyko utraty ochrony zostaje takie samo."))
})
stopifnot(i10ri_text(i10ri_calc(init = 2 * i10p_cfg$init))$dec == "za dużo")

i10p_19_ui <- i10p_scene_ui("P19", "zadanie", "Nowe dane: co trzeba policzyć od nowa?", "lancuch", proto = FALSE,
  list(cases = i10ri_cases, sym = lapply(i10ri_nodes, function(n) n$sym), says = i10ri_says),
  i10ri_css,
  i10p_seg("case", "Nowa informacja", setNames(as.character(seq_along(i10ri_cases) - 1L), paste("Przykład", seq_along(i10ri_cases)))),
  i10p_out("what", class = "i10ri-task", `aria-live` = "polite"),
  i10p_out("task", class = "i10ri-step", `aria-live` = "polite"),
  i10ri_svg("Łańcuch wyników do zaznaczania", role = "group", paste0(
    paste(vapply(i10ri_side, i10ri_edge, "", cls = "is-side"), collapse = ""), paste(vapply(i10ri_edges, i10ri_edge, ""), collapse = ""),
    paste(vapply(names(i10ri_nodes), function(k) i10ri_node(k, i10ri_text(i10ri_base)[[k]], pick = TRUE), ""), collapse = ""))),
  i10p_out("say", class = "i10ri-say", `aria-live` = "polite"),
  tags$div(class = "i10p-nav", i10p_button("check", "Sprawdź", variant = "solid")))

# ============================================================================
# P20 — CZY ANALITYK DOSTAŁ TE LICZBY, O KTÓRE PROSIŁ
# ============================================================================

i10ri_sets <- local({
  b <- i10ri_base; year <- i10p_cfg$missions * i10p_cfg$time
  good <- list(list(t = sprintf("Komora przegrzewa się w %g okresach pracy na 1000.", 1000 * b$I), p = b$I),
    list(t = sprintf("Na 1000 przegrzań detektor nie dał alarmu %g razy.", 1000 * b$D), p = b$D),
    list(t = sprintf("Układ chłodzenia zawodzi w ciągu %g h z prawdopodobieństwem %.3f.", i10p_cfg$time, b$S), p = b$S))
  ys <- i10ri_calc(time = year)$S
  set <- function(bad, t, p, why) {
    cards <- good; cards[[bad]] <- list(t = t, p = p)
    top <- risk_fta_top(cards[[1]]$p, cards[[2]]$p, cards[[3]]$p)
    list(bad = bad - 1L, why = why, wrong = sprintf("%.5f", top), ratio = sprintf("%.1f", top / b$top),
      cards = lapply(cards, function(x) list(t = x$t, p = sprintf("%.3f", x$p))))
  }
  list(
    set(3, sprintf("Układ chłodzenia zawodzi w ciągu roku, czyli %g h, z prawdopodobieństwem %.3f.", year, ys), ys,
      "Analityk liczy jeden okres pracy, a dostał liczbę dla całego roku. Do drzewa trzeba wziąć 1000 h, a rok policzyć dopiero na końcu."),
    set(2, sprintf("Na 1000 alarmów %.0f było fałszywych.", 1000 * (1 - b$al)), 1 - b$al,
      "Ta liczba mówi, co wynika z alarmu. Analityk pytał odwrotnie: czy alarm będzie, gdy komora się przegrzeje."),
    set(3, sprintf("Układ chłodzenia wytrzymuje %g h z prawdopodobieństwem %.3f.", i10p_cfg$time, b$R), b$R,
      sprintf("Analityk prosił o szansę awarii, a dostał szansę, że układ działa. Do drzewa trzeba wpisać 1 - %.3f = %.3f.", b$R, b$S)))
})
i10ri_need <- list(
  list(who = "Komora", t = "szansę, że komora się przegrzeje w jednym okresie pracy (1000 h)"),
  list(who = "Detektor", t = "szansę, że nie będzie alarmu, gdy komora się przegrzeje"),
  list(who = "Chłodzenie", t = "szansę, że układ chłodzenia zawiedzie w ciągu 1000 h"))

i10p_20_ui <- i10p_scene_ui("P20", "zadanie", "Czy analityk dostał te liczby, o które prosił?", "prosba", proto = FALSE,
  list(sets = i10ri_sets, top = sprintf("%.5f", i10ri_base$top)),
  i10p_seg("set", "Zestaw liczb", c("Zestaw 1" = "0", "Zestaw 2" = "1", "Zestaw 3" = "2")),
  tags$div(class = "i10ri-task", tags$strong("Sytuacja"), tags$p("Analityk liczy, jak często Bananpol traci ochronę w jednym okresie pracy. Poprosił trzy osoby o trzy liczby. Jedna z nich przysłała coś innego.")),
  tags$p(tags$strong("Zadanie:"), " porównaj prośbę z odpowiedzią i kliknij kartę z niewłaściwą liczbą."),
  tags$div(class = "i10ri-cards", role = "group", `aria-label` = "Trzy odpowiedzi", lapply(seq_along(i10ri_need), function(i)
    tags$button(type = "button", class = "i10ri-card", `data-i10p` = "card", `data-value` = i - 1L,
      tags$span(i10ri_need[[i]]$who), tags$span(tags$small("Analityk prosił o"), i10ri_need[[i]]$t),
      tags$span(class = "got", tags$small("Dostał"), tags$span(class = "t")), tags$span(tags$b(), tags$em())))),
  i10p_out("result", class = "i10ri-result", `aria-live` = "polite"))
