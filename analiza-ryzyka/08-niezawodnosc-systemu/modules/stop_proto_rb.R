# PROTOTYPY PUNKTÓW STOP (2026-11-14) — kafle stanów: P6, P8, P12, P13, P14, P20 ---
#
# Jeden obraz w sześciu rolach: wszystkie stany elementów jako małe schematy
# blokowe. Kafel świeci, gdy w tym stanie system działa (lampka na wyjściu).
#   s8p_6_ui  — „Osiem stanów, jedna wygrana” (szereg trzech elementów)
#   s8p_8_ui  — „Cztery stany, jedna przegrana” (dwa wentylatory; przełącznik na szereg)
#   s8p_12_ui — „Tabela stanów jako osiem schematów” (układ mieszany, przykład 8.7)
#   s8p_13_ui — „Między szeregiem a układem równoległym” (oszacowanie 8.9)
#   s8p_14_ui — „Naprawa, która gasi system” (układ niekoherentny)
#   s8p_25_ui — „Piętra napraw” (system koherentny: monotoniczność i istotność na ośmiu stanach)
#   s8p_20_ui — „k z n na kaflach” (trzy czujniki, r = 0.9)
# Wszystko liczone w R; przełączniki obsługuje scena „widoki” (modules/sceny.js).
# Wymaga: stop_proto_common.R.

# Mały schemat do kafla: krótkie nazwy bloków, bez podpisu lampki.
s8pb_mini <- function(cx, y, stages, labels, up, k = NULL, scale = .72) {
  s8p_rbd_center(cx, y, stages = stages, labels = labels, up = up, k = k, scale = scale,
    lamp = NULL, bw = 48, bh = 30, vgap = 8, lead = 14, gap = 14, pad = 12)
}

# Siatka kafli. states: macierz stanów (wiersz = stan); lit: czy system działa;
# mini(cx, y, up): rysunek w kaflu; probs: prawdopodobieństwa stanów (NULL = bez);
# order: kolejność współrzędnych w napisie stanu (np. c(1, 2, 3)).
s8pb_tiles <- function(states, lit, mini, probs = NULL, ncol = 4, tw = 188, th = 150, gap = 12,
                       x0 = 6, y0 = 6, digits = 5) {
  paste(vapply(seq_len(nrow(states)), function(i) {
    x <- x0 + ((i - 1) %% ncol) * (tw + gap); y <- y0 + ((i - 1) %/% ncol) * (th + gap)
    up <- states[i, ]
    paste0(
      sprintf('<rect class="s8p-tile %s" x="%g" y="%g" width="%g" height="%g" rx="8"/>', if (lit[i]) "is-lit" else "is-out", x, y, tw, th),
      s8p_text(x + 12, y + 22, sprintf("(%s)", paste(as.integer(up), collapse = ", ")), 13, "s8p-mono s8p-subtle"),
      s8p_text(x + tw - 12, y + 22, if (lit[i]) "φ = 1" else "φ = 0", 13, paste("s8p-mono", if (lit[i]) "s8p-ok" else "s8p-bad"), "end", 700),
      mini(x + tw / 2, y + th / 2 + 4, up),
      if (!is.null(probs)) s8p_text(x + tw / 2, y + th - 12, s8p_fix(probs[i], digits), 15,
        paste("s8p-mono", if (lit[i]) "s8p-ok" else "s8p-subtle"), "middle", if (lit[i]) 700 else 400) else ""
    )
  }, character(1)), collapse = "")
}
# Wysokość siatki kafli.
s8pb_height <- function(n, ncol = 4, th = 150, gap = 12) 12 + ceiling(n / ncol) * (th + gap) - gap

# Prawdopodobieństwo każdego stanu przy niezależnych elementach (wzór 8.8).
s8pb_probs <- function(states, r) apply(states, 1, function(up) prod(ifelse(up, r, 1 - r)))

s8pb_st3 <- s8p_states(3)
s8pb_st2 <- s8p_states(2)

# ============================================================================
# P6 — OSIEM STANÓW, JEDNA WYGRANA (szereg)
# ============================================================================

s8p6_stages <- list(1, 2, 3)
s8p6_lab <- c("Cz", "St", "W")
s8p6_lit <- apply(s8pb_st3, 1, function(up) s8p_rbd_works(s8p6_stages, up))

s8p_6_ui <- s8p_panel("P6", "galeria", "Układ szeregowy: osiem stanów trzech elementów", s8p_css,
  s8p_svg(800, s8pb_height(8), "Osiem stanów szeregu czujnik, sterownik, wentylator jako osiem małych schematów. Lampka świeci tylko w stanie, w którym działają wszystkie trzy elementy.",
    s8pb_tiles(s8pb_st3, s8p6_lit, function(cx, y, up) s8pb_mini(cx, y, s8p6_stages, s8p6_lab, up))),
  tags$p(class = "s8p-caption", "Trzy elementy mogą być w ośmiu stanach. Nawias podaje stany czujnika (Cz), sterownika (St) i wentylatora (W): 1 działa, 0 zawiódł. W szeregu lampka świeci w jednym kaflu."),
  tags$p(class = "s8p-read", sprintf("świeci %d z %d kafli", sum(s8p6_lit), length(s8p6_lit)))
)

# ============================================================================
# P8 — CZTERY STANY, JEDNA PRZEGRANA (dwa wentylatory, przykład 8.4)
# ============================================================================

s8p8_r <- c(s8p_r_a, s8p_r_b)
s8p8_lab <- c("1", "2")
s8p8_prob <- s8pb_probs(s8pb_st2, s8p8_r)
s8p8_view <- function(stages, text, read) {
  lit <- apply(s8pb_st2, 1, function(up) s8p_rbd_works(stages, up))
  list(svg = s8p_svg(800, s8pb_height(4),
      sprintf("Cztery stany dwóch wentylatorów; lampka świeci w %d z nich.", sum(lit)),
      s8pb_tiles(s8pb_st2, lit, function(cx, y, up) s8pb_mini(cx, y, stages, s8p8_lab, up, scale = .85), probs = s8p8_prob, digits = 3)),
    text = text, read = read, r = sum(s8p8_prob[lit]))
}
s8p8_views <- list(
  parallel = s8p8_view(list(c(1, 2)),
    "Wentylatory 1 (0.92) i 2 (0.95) równolegle. Pod każdym kaflem stoi prawdopodobieństwo tego stanu. Gaśnie jeden kafel, więc łatwiej policzyć jego niż trzy pozostałe.",
    "zgaszony: 0.08 · 0.05 = 0.004;  R = 1 − 0.004 = 0.996"),
  series = s8p8_view(list(1, 2),
    "Te same wentylatory w szeregu. Teraz świeci jeden kafel i to jego prawdopodobieństwo jest niezawodnością systemu.",
    "świeci: 0.92 · 0.95 = 0.874")
)

s8p_8_ui <- s8p_views_ui("P8", "galeria", "Układ równoległy: cztery stany dwóch wentylatorów",
  s8p_seg("view", "Układ", c("Równoległy" = "parallel", "Szeregowy" = "series")), s8p8_views)

# ============================================================================
# P12 i P13 — UKŁAD MIESZANY NA KAFLACH (przykład 8.7, oszacowanie 8.9)
# ============================================================================

# Bloki: 1 = C, 2 = A, 3 = B; napis stanu w kolejności (x_C, x_1, x_2), jak na schemacie i w przykładzie 8.7.
s8p12_r <- c(s8p_r_c, s8p_r_a, s8p_r_b)
s8p12_lab <- c("C", "1", "2")
s8p12_prob <- s8pb_probs(s8pb_st3, s8p12_r)
s8p12_structs <- list(
  series = list(stages = list(1, 2, 3), name = "szeregowy"),
  mixed = list(stages = list(1, c(2, 3)), name = "mieszany"),
  parallel = list(stages = list(c(1, 2, 3)), name = "równoległy")
)
s8p12_lit <- function(key) apply(s8pb_st3, 1, function(up) s8p_rbd_works(s8p12_structs[[key]]$stages, up))
s8p12_r_of <- function(key) sum(s8p12_prob[s8p12_lit(key)])
s8p12_svg <- function(key, probs = s8p12_prob) {
  st <- s8p12_structs[[key]]; lit <- s8p12_lit(key)
  s8p_svg(800, s8pb_height(8),
    sprintf("Osiem stanów elementów C, 1, 2 dla układu: %s. Lampka świeci w %d kaflach, suma ich prawdopodobieństw to %s.",
      st$name, sum(lit), s8p_num(sum(s8p12_prob[lit]), 5)),
    s8pb_tiles(s8pb_st3, lit, function(cx, y, up) s8pb_mini(cx, y, st$stages, s8p12_lab, up,
      scale = if (key == "parallel") .7 else .72), probs = probs))
}

s8p_12_ui <- s8p_panel("P12", "pojęcie", "Tabela stanów jako osiem schematów", s8p_css,
  s8p12_svg("mixed"),
  tags$p(class = "s8p-caption", "Sterownik C (0.98) w szeregu z wentylatorami 1 (0.92) i 2 (0.95). Nawias to (x_C, x_1, x_2), liczba pod schematem to prawdopodobieństwo stanu. Niezawodność systemu jest sumą liczb ze świecących kafli."),
  tags$p(class = "s8p-read", sprintf("%s = %s", paste(s8p_fix(s8p12_prob[s8p12_lit("mixed")], 5), collapse = " + "), s8p_fix(s8p12_r_of("mixed"), 5)))
)

# Panel otwierający rozdział o funkcji struktury: te same kafle bez prawdopodobieństw.
s8p_12_open_ui <- figure_panel(label = "Stany", title = "Osiem stanów układu mieszanego", width_mode = "wide",
  s8p_css, s8p12_svg("mixed", probs = NULL),
  lc_caption("Sterownik C w szeregu z wentylatorami 1 i 2. Nawias to stany (x_C, x_1, x_2): 1 działa, 0 zawiódł. Napis w rogu kafla to stan systemu φ."))

s8p13_views <- lapply(names(s8p12_structs), function(key) {
  n <- sum(s8p12_lit(key))
  list(svg = s8p12_svg(key),
    text = c(
      series = "Szereg tych samych trzech elementów: świeci jeden kafel. To dolna granica dla każdego układu koherentnego.",
      mixed = "Układ mieszany: świecą trzy kafle. Do kafla szeregu doszły dwa stany, w których jeden wentylator zastępuje drugi.",
      parallel = "Układ równoległy: gaśnie tylko kafel, w którym zawiodło wszystko. To górna granica."
    )[[key]],
    read = sprintf("świeci %d z 8;  R = %s", n, s8p_num(s8p12_r_of(key), 5)))
})
names(s8p13_views) <- names(s8p12_structs)

s8p_13_ui <- s8p_views_ui("P13", "galeria", "Oszacowanie R systemu koherentnego: między szeregiem a układem równoległym",
  s8p_seg("view", "Układ tych samych elementów", c("Szeregowy" = "series", "Mieszany" = "mixed", "Równoległy" = "parallel"), selected = "series"),
  s8p13_views)

# Panel „Dwa warunki koherentności” (rozdział 5): statyczne karty przed panelem P25.
s8p_koh_ui <- figure_panel(label = "System koherentny", title = "Dwa warunki koherentności", width_mode = "wide",
  s8p_css,
  s8p_cards_svg(list(
    list("Monotoniczność", "Naprawa nigdy nie szkodzi.", "φ nie maleje, gdy element zaczyna działać"),
    list("Istotność", "Każdy element kiedyś rozstrzyga.", "jest sytuacja, w której jego stan zmienia wynik")),
    "Dwa warunki koherentności: monotoniczność i istotność każdego elementu."),
  lc_caption("Układ szeregowy, równoległy i mieszany spełniają oba warunki. Naruszenie któregoś zwykle oznacza błąd w modelu."))

# ============================================================================
# P25 — PIĘTRA NAPRAW (system koherentny na ośmiu stanach układu mieszanego)
# ============================================================================

# Osiem stanów ułożonych piętrami według liczby działających elementów; kreska
# łączy stany różniące się jednym elementem; grot wskazuje w górę (naprawa elementu).
# Widok „mono”: wszystkie kreski; widok elementu: jego naprawy, grube tam,
# gdzie naprawa zapala lampkę (element rozstrzyga).
s8p25_lit <- s8p12_lit("mixed")
s8p25_pos <- local({
  n_up <- rowSums(s8pb_st3)
  x <- numeric(8); y <- (3 - n_up) * 120 + 8
  for (lev in 0:3) {
    idx <- which(n_up == lev)
    # w piętrze kolejność jak w s8p_states: od stanu z działającym C
    x[idx] <- if (length(idx) == 1) 455 else c(215, 455, 695)[seq_along(idx)]
  }
  list(x = x, y = y)
})
s8p25_edges <- local({
  out <- list()
  for (i in 1:8) for (j in 1:8) {
    d <- which(s8pb_st3[i, ] != s8pb_st3[j, ])
    if (length(d) == 1 && s8pb_st3[i, d] && !s8pb_st3[j, d]) {
      out[[length(out) + 1]] <- list(hi = i, lo = j, el = d, crit = s8p25_lit[i] && !s8p25_lit[j])
    }
  }
  out
})
s8p25_crit <- vapply(1:3, function(e) sum(vapply(s8p25_edges, function(g) g$el == e && g$crit, logical(1))), 0)
s8p25_svg <- function(view) {
  tw <- 170; th <- 84
  el <- match(view, c("C", "A", "B"))
  edges <- paste(vapply(s8p25_edges, function(g) {
    x1 <- s8p25_pos$x[g$lo]; y1 <- s8p25_pos$y[g$lo]; x2 <- s8p25_pos$x[g$hi]; y2 <- s8p25_pos$y[g$hi] + th
    # kolor, grubość, przerywanie, rozmiar grotu
    st <- if (is.na(el)) list("var(--upwr-ink-subtle)", 1.6, "", 9)
      else if (g$el != el) list("var(--upwr-rule)", 1.2, "", 0)
      else if (g$crit) list("var(--upwr-sage)", 5, "", 15)
      else list("var(--upwr-ink-soft)", 2, ' stroke-dasharray="5 5"', 10)
    # Grot na górnym końcu: kreskę czyta się w górę, jako naprawę jednego elementu.
    len <- sqrt((x2 - x1)^2 + (y2 - y1)^2); ux <- (x2 - x1) / len; uy <- (y2 - y1) / len
    h <- st[[4]]; bx <- x2 - ux * h; by <- y2 - uy * h
    paste0(
      sprintf('<line x1="%g" y1="%g" x2="%g" y2="%g" stroke="%s" stroke-width="%g"%s/>', x1, y1,
        if (h > 0) bx else x2, if (h > 0) by else y2, st[[1]], st[[2]], st[[3]]),
      if (h > 0) sprintf('<polygon points="%g,%g %g,%g %g,%g" fill="%s"/>', x2, y2,
        bx - uy * h * .45, by + ux * h * .45, bx + uy * h * .45, by - ux * h * .45, st[[1]]) else "")
  }, character(1)), collapse = "")
  nodes <- paste(vapply(1:8, function(i) {
    x <- s8p25_pos$x[i] - tw / 2; y <- s8p25_pos$y[i]; up <- s8pb_st3[i, ]
    paste0(
      sprintf('<rect class="s8p-tile %s" x="%g" y="%g" width="%g" height="%g" rx="8"/>', if (s8p25_lit[i]) "is-lit" else "is-out", x, y, tw, th),
      s8p_text(x + 10, y + 20, sprintf("(%s)", paste(as.integer(up), collapse = ", ")), 12.5, "s8p-mono s8p-subtle"),
      s8p_text(x + tw - 10, y + 20, if (s8p25_lit[i]) "φ = 1" else "φ = 0", 12.5,
        paste("s8p-mono", if (s8p25_lit[i]) "s8p-ok" else "s8p-bad"), "end", 700),
      s8pb_mini(s8p25_pos$x[i], y + th / 2 + 12, s8p12_structs$mixed$stages, s8p12_lab, up, scale = .62))
  }, character(1)), collapse = "")
  s8p_svg(800, 460, c(
      mono = "Osiem stanów układu mieszanego piętrami: na górze działają wszystkie elementy, na dole żaden. Kreski łączą stany różniące się jednym elementem.",
      C = "Naprawy sterownika C: w trzech z czterech zapala się lampka.",
      A = "Naprawy wentylatora 1: lampka zapala się w jednej z czterech.",
      B = "Naprawy wentylatora 2: lampka zapala się w jednej z czterech.")[[view]],
    # Oś po lewej: liczba działających elementów na piętrze i kierunek czytania.
    '<line x1="30" y1="440" x2="30" y2="34" stroke="var(--upwr-ink-soft)" stroke-width="2"/>',
    '<polygon points="30,18 23,36 37,36" fill="var(--upwr-ink-soft)"/>',
    '<text x="18" y="240" font-size="13" font-weight="600" text-anchor="middle" transform="rotate(-90 18 240)" style="fill:var(--upwr-ink-soft)">naprawa elementu</text>',
    paste(vapply(0:3, function(k) s8p_text(42, (3 - k) * 120 + 8 + 47, c("0 działa", "1 działa", "2 działają", "3 działają")[k + 1], 12, "s8p-subtle"),
      character(1)), collapse = ""),
    edges, nodes)
}
s8p25_el_text <- function(e, who, when) sprintf(
  "Cztery wyróżnione strzałki to naprawy %s przy czterech układach stanów pozostałych elementów. Gruba zielona strzałka: naprawa zapala lampkę, czyli stan tego elementu rozstrzyga. Dzieje się tak, %s.", who, when)
s8p25_views <- list(
  mono = list(svg = s8p25_svg("mono"),
    text = "Czytamy od dołu do góry: każda strzałka to naprawa jednego elementu. Żadna strzałka nie prowadzi z kafla świecącego do zgaszonego, więc naprawa nie może zaszkodzić. To monotoniczność funkcji struktury.",
    read = "12 napraw, żadna nie gasi lampki"),
  C = list(svg = s8p25_svg("C"), text = s8p25_el_text(1, "sterownika C", "gdy działa co najmniej jeden wentylator"),
    read = sprintf("C rozstrzyga w %d z 4 sytuacji", s8p25_crit[1])),
  A = list(svg = s8p25_svg("A"), text = s8p25_el_text(2, "wentylatora 1", "gdy sterownik działa, a wentylator 2 stoi"),
    read = sprintf("Wentylator 1 rozstrzyga w %d z 4 sytuacji", s8p25_crit[2])),
  B = list(svg = s8p25_svg("B"), text = s8p25_el_text(3, "wentylatora 2", "gdy sterownik działa, a wentylator 1 stoi"),
    read = sprintf("Wentylator 2 rozstrzyga w %d z 4 sytuacji", s8p25_crit[3]))
)
s8p_25_ui <- s8p_views_ui("P25", "pojęcie", "System koherentny: monotoniczność na ośmiu stanach",
  s8p_seg("view", "Pokaż", c("Naprawa nie szkodzi" = "mono", "Czy C jest istotny?" = "C", "Czy 1?" = "A", "Czy 2?" = "B")),
  s8p25_views,
  lc_caption("System jest koherentny, gdy spełnia oba warunki: żadna strzałka nie gasi lampki i każdy element ma choć jedną grubą strzałkę."))

# ============================================================================
# P14 — NAPRAWA, KTÓRA GASI SYSTEM (φ = x_1 · (1 − x_2))
# ============================================================================

# Stany w kolejności, w której naprawa wentylator 2 stoi obok: (1, 0) → (1, 1).
s8p14_st <- rbind(c(FALSE, FALSE), c(FALSE, TRUE), c(TRUE, FALSE), c(TRUE, TRUE))
s8p14_lit <- s8p14_st[, 1] & !s8p14_st[, 2]
# Dwa bloki obok siebie bez przewodów (takiego układu nie ma jak połączyć) i lampka.
s8p14_mini <- function(cx, y, up) {
  blk <- function(x, lab, ok) paste0(
    sprintf('<g class="s8p-blk%s"><rect x="%g" y="%g" width="44" height="30" rx="6"/>', if (ok) "" else " is-down", x, y - 15),
    sprintf('<text class="s8p-blk-name" x="%g" y="%g" font-size="14">%s</text></g>', x + 22, y + 5, lab))
  on <- up[1] && !up[2]
  paste0(blk(cx - 74, "1", up[1]), blk(cx - 22, "2", up[2]),
    if (on) sprintf('<circle class="s8p-halo" cx="%g" cy="%g" r="15"/>', cx + 56, y) else "",
    sprintf('<circle class="s8p-lamp%s" cx="%g" cy="%g" r="9"/>', if (on) " is-on" else "", cx + 56, y))
}

s8p_14_ui <- s8p_panel("P14", "przypadek brzegowy", "Układ niekoherentny: naprawa elementu psuje system", s8p_css,
  s8p_svg(800, 196, "Cztery stany elementów 1 i 2 dla funkcji fi równej x 1 razy jeden minus x 2. Lampka świeci tylko, gdy element 1 działa, a 2 zawiódł; po naprawie elementu 2 gaśnie.",
    s8pb_tiles(s8p14_st, s8p14_lit, s8p14_mini, th = 130),
    # strzałka „naprawa 2” od kafla (1, 0) do kafla (1, 1)
    '<path d="M500,160 C540,186 660,186 700,160" fill="none" stroke="var(--upwr-accent)" stroke-width="2.2"/>',
    '<path d="M700,160 l-12,1 l7,9 z" fill="var(--upwr-accent)"/>',
    s8p_text(600, 192, "naprawa 2", 13, "s8p-bad", "middle", 700)),
  tags$p(class = "s8p-caption", "φ(x_1, x_2) = x_1 · (1 − x_2). W stanie (1, 0) lampka świeci; naprawa 2 przenosi układ do stanu (1, 1) i ją gasi. Bloków nie łączy żaden przewód, bo takiej logiki nie da się narysować schematem blokowym."),
  tags$p(class = "s8p-read", "φ(1, 0) = 1 · φ(1, 1) = 0")
)

# ============================================================================
# P20 — k Z n NA KAFLACH (trzy czujniki, r = 0.9)
# ============================================================================

s8p20_r <- 0.9
s8p20_lab <- c("Cz₁", "Cz₂", "Cz₃")
s8p20_prob <- s8pb_probs(s8pb_st3, rep(s8p20_r, 3))
s8p20_views <- lapply(1:3, function(k) {
  lit <- rowSums(s8pb_st3) >= k
  r <- sum(s8p20_prob[lit])
  list(svg = s8p_svg(800, s8pb_height(8, th = 170),
      sprintf("Osiem stanów trzech czujników dla układu %d z 3. Lampka świeci w %d kaflach, suma prawdopodobieństw %s.", k, sum(lit), s8p_num(r, 3)),
      s8pb_tiles(s8pb_st3, lit, function(cx, y, up) s8pb_mini(cx, y, list(c(1, 2, 3)), s8p20_lab, up, k = k, scale = .8),
        probs = s8p20_prob, th = 170, digits = 3)),
    text = c("Wystarcza jeden czujnik z trzech: to układ równoległy. Gaśnie tylko kafel, w którym zawiodły wszystkie.",
      "Głosowanie 2 z 3: alarm uznajemy, gdy zgłoszą go co najmniej dwa czujniki. Świecą cztery kafle.",
      "Potrzebne wszystkie trzy: to szereg. Świeci jeden kafel.")[[k]],
    read = sprintf("świeci %d z 8;  R = %s", sum(lit), s8p_fix(r, 3)), r = r)
})
names(s8p20_views) <- c("1", "2", "3")

s8p_20_ui <- s8p_views_ui("P20", "galeria", "k z n: od układu równoległego do szeregu",
  s8p_seg("view", "Ile czujników musi działać", c("1 z 3" = "1", "2 z 3" = "2", "3 z 3" = "3"), selected = "2"),
  s8p20_views)
