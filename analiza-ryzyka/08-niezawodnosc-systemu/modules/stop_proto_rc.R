# PROTOTYPY PUNKTÓW STOP (2026-11-14) — P2A, P5A, P21, P22 ---------------
#
#   s8p_2a_ui — Galeria „Sto okresów pracy, trzy logiki” (P2A): najpierw dziennik stu
#               okresów pracy w kolejności zdarzeń (kratki dwukolorowe: E₁ nad przekątną,
#               E₂ pod nią), potem kratki 81 / 9 / 9 / 1 z przełącznikiem logiki;
#               19, 10 i 1 nieudany okres pracy (przykład 8.1).
#   s8p_5a_ui — Piaskownica „Zepsuj blok, szukaj drogi” (P5A): klikalny schemat,
#               trzy architektury pod przełącznikiem.
#   s8p_21_ui — Scena „Trzy kopie, jedna serwerownia” (P21): układ kopii × zdarzenie.
#   s8p_22_ui — Galeria „Kiedy element rozstrzyga?” (P22): istotność Birnbauma
#               na schemacie układu mieszanego (przykład 8.11).
# Wymaga: stop_proto_common.R.

# ============================================================================
# P2A — STO OKRESÓW PRACY, TRZY LOGIKI
# ============================================================================

s8p2_r <- 0.9
# Sto okresów pracy według stanu dwóch elementów: oba działają, tylko E₁, tylko E₂, żaden.
s8p2_n <- round(100 * c(both = s8p2_r^2, e1 = s8p2_r * (1 - s8p2_r), e2 = (1 - s8p2_r) * s8p2_r, none = (1 - s8p2_r)^2))
s8p2_logic <- list(
  series = list(stages = list(1, 2), fail = c("e1", "e2", "none"), text = "System wymaga obu elementów. Nieudany jest każdy okres pracy, w którym zawiódł choć jeden."),
  single = list(stages = list(1), fail = c("e2", "none"), text = "System wymaga tylko E₁. Nieudane są okresy pracy, w których E₁ stał, bez względu na E₂."),
  parallel = list(stages = list(c(1, 2)), fail = "none", text = "Wystarczy którykolwiek element. Nieudany jest tylko okres pracy, w którym stały oba.")
)
s8p2_failed <- function(key) sum(s8p2_n[s8p2_logic[[key]]$fail])

# Stan pary (E₁, E₂) w każdej grupie i kratka dwukolorowa: trójkąt nad przekątną to E₁,
# pod przekątną E₂; zielony działał, czerwony stał.
s8p2_state <- list(both = c(TRUE, TRUE), e1 = c(TRUE, FALSE), e2 = c(FALSE, TRUE), none = c(FALSE, FALSE))
s8p2_pair <- function(x, y, size, group) {
  cls <- ifelse(s8p2_state[[group]], "s8p-cell-ok", "s8p-cell-bad")
  d <- size - 1.5
  sprintf('<path class="%s" d="M%g,%g h%g l%g,%g z"/><path class="%s" d="M%g,%g v%g h%g z"/>',
    cls[1], x, y, d, -d, d, cls[2], x + size, y + 1.5, d, -d)
}
# Dziennik: te same sto okresów pracy w stałej, nieuporządkowanej kolejności
# (i³ mod 101 jest permutacją 1..100, więc obraz nie zależy od generatora losowego).
s8p2_log <- local({
  g <- rep(names(s8p2_n), s8p2_n)
  g[order((seq_along(g)^3) %% 101)]
})
s8p2_log_svg <- function() {
  # 20 kolumn × 5 wierszy na całą szerokość panelu; legenda w jednym wierszu pod spodem.
  size <- 31; gap <- 6; ncol <- 20; i <- seq_along(s8p2_log) - 1
  cells <- paste(vapply(seq_along(s8p2_log), function(k) s8p2_pair(
    33 + (i[k] %% ncol) * (size + gap), 28 + (i[k] %/% ncol) * (size + gap), size, s8p2_log[[k]]), character(1)), collapse = "")
  labs <- c(both = "oba działały", e1 = "stał E₂", e2 = "stał E₁", none = "stały oba")
  legend <- paste(vapply(seq_along(labs), function(k) { g <- names(labs)[k]; x <- 33 + (k - 1) * 190; paste0(
    s8p2_pair(x, 234, 26, g),
    s8p_text(x + 62, 253, s8p2_n[[g]], 18, "s8p-mono", "end", 700),
    s8p_text(x + 72, 253, labs[[g]], 16)) }, character(1)), collapse = "")
  s8p_svg(800, 278, "Dziennik stu okresów pracy w kolejności zdarzeń: w 81 działały oba elementy, w 9 stał element 2, w 9 stał element 1, w jednym stały oba.",
    s8p_text(33, 16, "sto okresów pracy po kolei, wiersz po wierszu", 13, "s8p-subtle"),
    s8p_text(767, 16, "kratka: E₁ nad przekątną, E₂ pod nią", 13, "s8p-subtle", "end"),
    cells, legend)
}

s8p2_svg <- function(key) {
  lg <- s8p2_logic[[key]]
  cls <- function(g) if (g %in% lg$fail) "s8p-cell-bad" else "s8p-cell-ok"
  cols <- c(both = 9, e1 = 1, e2 = 1, none = 1)
  xs <- c(both = 30, e1 = 256, e2 = 326, none = 396)
  heads <- c(both = "oba działały", e1 = "stał E₂", e2 = "stał E₁", none = "stały oba")
  groups <- paste(vapply(names(s8p2_n), function(g) paste0(
    s8p2_pair(xs[[g]] + cols[[g]] * 10 - 9, -16, 14, g),
    s8p_text(xs[[g]] + cols[[g]] * 10 - 2, 28, heads[[g]], 13, "s8p-subtle", "middle"),
    s8p_cells(stats::setNames(s8p2_n[[g]], cls(g)), cols[[g]], xs[[g]], 42, size = 16, gap = 4),
    s8p_text(xs[[g]] + cols[[g]] * 10 - 2, 244, s8p2_n[[g]], 15, "s8p-mono", "middle", 700)
  ), character(1)), collapse = "")
  # Treść przesunięta o 22 w dół: nad nagłówkiem grupy stoi jej kratka z dziennika.
  s8p_svg(800, 278, sprintf("Sto okresów pracy w czterech grupach: 81, 9, 9 i 1. W tej logice nieudanych jest %d.", s8p2_failed(key)),
    '<g transform="translate(0,22)">',
    groups,
    s8p_rbd(lg$stages, c("E₁", "E₂"), x = 480, y = 80, scale = .85, lamp = NULL),
    s8p_text(480, 190, s8p2_failed(key), 54, "s8p-mono s8p-bad", weight = 700),
    s8p_text(480 + if (s8p2_failed(key) > 9) 76 else 44, 190, "na 100 nieudanych okresów pracy", 15, "s8p-subtle"),
    '</g>')
}
s8p2_views <- lapply(names(s8p2_logic), function(key) list(svg = s8p2_svg(key), text = s8p2_logic[[key]]$text,
  read = sprintf("R = %s", s8p_fix(1 - s8p2_failed(key) / 100, 2))))
names(s8p2_views) <- names(s8p2_logic)
s8p2_views <- c(list(log = list(svg = s8p2_log_svg(),
  text = "Dziennik stu okresów pracy dwóch elementów, w kolejności zdarzeń. W kratce E₁ leży nad przekątną, E₂ pod nią: zielona połowa działała, czerwona stała. Żadnej logiki sukcesu jeszcze nie ma.",
  read = NULL)),
  s8p2_views)

s8p_2a_ui <- s8p_views_ui("P2A", "galeria", "Trzy logiki sukcesu na stu okresach pracy",
  s8p_seg("view", "Widok", c("Dziennik" = "log", "Oba wymagane" = "series", "Tylko E₁" = "single", "Wystarczy jeden" = "parallel")),
  s8p2_views,
  lc_caption("Kratka to jeden okres pracy dwóch elementów o R = 0.9. Logiki porządkują dziennik w cztery grupy; przełącznik zmienia tylko to, które grupy liczą się jako porażka."))

# ============================================================================
# P5A — ZEPSUJ BLOK, SZUKAJ DROGI
# ============================================================================

s8p5_archs <- list(
  series = list(title = "Szeregowy", labels = c("Czujnik", "Sterownik", "Wentylator"), stages = list(1, 2, 3)),
  parallel = list(title = "Równoległy", labels = c("Wentylator 1", "Wentylator 2"), stages = list(c(1, 2))),
  mixed = list(title = "Mieszany", labels = c("Sterownik C", "Wentylator 1", "Wentylator 2"), stages = list(1, c(2, 3)))
)
s8p5_arch <- function(key, h = 190) {
  a <- s8p5_archs[[key]]
  list(n = length(a$labels),
    draw = function(up) s8p_svg(680, h, sprintf("Schemat blokowy, układ %s. %s", tolower(a$title),
        if (s8p_rbd_works(a$stages, up)) "Lampka świeci." else "Lampka zgaszona."),
      s8p_rbd_center(340, h / 2 - 8, stages = a$stages, labels = a$labels, up = up, click = TRUE, bw = 132)),
    status = function(up) {
      ok <- s8p_rbd_works(a$stages, up); down <- sum(!up)
      tags$p(class = "s8p-read", sprintf("zepsute bloki: %d;  %s", down,
        if (ok) "droga istnieje, lampka świeci" else "nie ma drogi, lampka zgaszona"))
    })
}
s8p5_keys <- stats::setNames(names(s8p5_archs), vapply(s8p5_archs, function(a) a$title, ""))

s8p_5a_ui <- s8p_panel("P5A", "piaskownica", "Schemat blokowy: droga sukcesu po awarii bloku", s8p_css,
  s8p_rbd_scene_multi(lapply(stats::setNames(nm = names(s8p5_archs)), s8p5_arch), s8p_seg("arch", "Układ", s8p5_keys)),
  lc_caption("Kliknij blok, żeby go zepsuć; drugi klik go naprawia. Linia świeci tam, dokąd da się dojść od wejścia przez działające bloki."))

# ============================================================================
# P21 — TRZY KOPIE, JEDNA SERWEROWNIA
# ============================================================================

# Kopie: nośnik podłączony do sieci (online) i miejsce (site = w serwerowni).
s8p21_setups <- list(
  same = list(sub = rep("dysk", 3), online = c(TRUE, TRUE, TRUE), site = c(TRUE, TRUE, TRUE)),
  rule = list(sub = c("dysk", "dysk zewnętrzny", "chmura"), online = c(TRUE, FALSE, TRUE), site = c(TRUE, TRUE, FALSE))
)
s8p21_setups$same$icon <- rep("disk", 3)
s8p21_setups$rule$icon <- c("disk", "ext", "cloud")
# Ikona nośnika (pole 28 × 24 wokół cx, cy): dysk, dysk zewnętrzny z odłączonym kablem, chmura.
s8p21_icon <- function(kind, cx, cy, up = TRUE) {
  col <- if (up) "var(--upwr-ink-soft)" else "var(--upwr-accent)"
  body <- switch(kind,
    disk = paste0('<ellipse cx="0" cy="-7" rx="10" ry="4"/><path d="M-10,-7 V7 A10,4 0 0 0 10,7 V-7"/>',
      '<path d="M-10,0 A10,4 0 0 0 10,0"/>'),
    ext = paste0('<rect x="-12" y="-9" width="17" height="18" rx="3"/><circle cx="-3.5" cy="4" r="1.3"/><path d="M-8,-4.5 H1"/>',
      '<path d="M9,-9 V-3 M7,-3 H11 V1 H7 Z M8,1 V3 M10,1 V3"/>'),
    cloud = '<path d="M-8,8 H8 A5.5,5.5 0 0 0 9,-3 A7,7 0 0 0 -4.5,-5.5 A5,5 0 0 0 -10,-1 A4.6,4.6 0 0 0 -8,8 Z"/>')
  sprintf('<g transform="translate(%g,%g)" fill="none" stroke="%s" stroke-width="1.8" stroke-linejoin="round" stroke-linecap="round">%s</g>', cx, cy, col, body)
}
# Mała szafa serwerowa przy podpisie ramki.
s8p21_rack <- function(x, y) sprintf(paste0('<g transform="translate(%g,%g)" fill="none" stroke="var(--upwr-ink-subtle)" stroke-width="1.4">',
  '<rect x="0" y="-12" width="11" height="13" rx="1.5"/><path d="M2.5,-8.5 H8.5 M2.5,-5.5 H8.5 M2.5,-2.5 H8.5"/></g>'), x, y)
# Mały domek przy podpisie drugiego miejsca.
s8p21_house <- function(x, y) sprintf(paste0('<g transform="translate(%g,%g)" fill="none" stroke="var(--upwr-ink-subtle)" stroke-width="1.4" stroke-linejoin="round">',
  '<path d="M0,-6 L6.5,-12.5 L13,-6 M2,-7.5 V1 H11 V-7.5"/></g>'), x, y)
s8p21_frame <- function(x, w, top, bottom) sprintf('<rect x="%g" y="%g" width="%g" height="%g" rx="10" fill="none" stroke="var(--upwr-ink-subtle)" stroke-width="1.4" stroke-dasharray="6 5"/>',
  x, top, w, bottom - top)
# Które kopie przeżywają zdarzenie.
s8p21_up <- function(setup, event) {
  s <- s8p21_setups[[setup]]
  switch(event, none = rep(TRUE, 3), disk = c(FALSE, TRUE, TRUE), fire = !s$site, ransom = !s$online)
}
s8p21_text <- list(
  same = c(none = "Trzy kopie na trzech dyskach w jednej serwerowni. Na schemacie to trzy gałęzie równoległe.",
    disk = "Pada dysk z kopią 1. Pozostałe dwie kopie tego nie odczuwają: to awaria niezależna.",
    fire = "Pożar serwerowni niszczy wszystkie trzy kopie naraz. Trzy gałęzie miały jedną wspólną przyczynę.",
    ransom = "Ransomware szyfruje wszystko, co jest podłączone do sieci: trzy dyski naraz."),
  rule = c(none = "Trzy kopie, różne nośniki, jedna poza serwerownią. Liczba gałęzi ta sama.",
    disk = "Pada dysk z kopią 1. Pozostałe dwie kopie tego nie odczuwają: to awaria niezależna.",
    fire = "Pożar niszczy obie kopie w serwerowni. Kopia w chmurze, w innym mieście, zostaje.",
    ransom = "Ransomware szyfruje dysk i kopię w chmurze, bo obie są podłączone do sieci. Dysk zewnętrzny leży odłączony w szafie i zostaje.")
)
s8p21_svg <- function(setup, event) {
  s <- s8p21_setups[[setup]]; up <- s8p21_up(setup, event)
  ok <- any(up)
  # geometria jak w s8p_rbd(): blok j na wysokości y + (j − 2)·(bh + vgap), lewa krawędź x + lead + pad
  x <- 170; y <- 126; bw <- 220; bh <- 48; vgap <- 24; pad <- 9
  fx <- x + 30 + 24 - 16; fw <- bw + 32
  edge <- function(j, side) y + (j - 2) * (bh + vgap) + side * (bh / 2 + pad)
  inside <- which(s$site); outside <- which(!s$site)
  s8p_svg(800, 262, sprintf("Trzy kopie zapasowe jako układ równoległy. %s", if (ok) "Dane ocalały." else "Dane utracone."),
    s8p21_frame(fx, fw, edge(min(inside), -1), edge(max(inside), 1)),
    s8p21_rack(fx, edge(min(inside), -1) - 6), s8p_text(fx + 16, edge(min(inside), -1) - 6, "serwerownia", 12, "s8p-subtle"),
    if (length(outside)) paste0(s8p21_frame(fx, fw, edge(min(outside), -1), edge(max(outside), 1)),
      s8p21_house(fx, edge(max(outside), 1) + 15), s8p_text(fx + 18, edge(max(outside), 1) + 15, "inne miasto", 12, "s8p-subtle")),
    s8p_rbd(list(c(1, 2, 3)), paste("Kopia", 1:3), sub = s$sub, up = up, x = x, y = y, bw = bw, vgap = vgap, lamp = "dane"),
    paste(vapply(1:3, function(j) s8p21_icon(s$icon[[j]], x + 30 + 24 + 26, y + (j - 2) * (bh + vgap), up[[j]]), character(1)), collapse = ""),
    s8p_chip(600, 132, if (ok) "dane ocalały" else "dane utracone", if (ok) "ok" else "bad", w = 170))
}
s8p21_views <- list()
for (.setup in names(s8p21_setups)) for (.event in c("none", "disk", "fire", "ransom")) {
  s8p21_views[[paste(.setup, .event, sep = "|")]] <- list(svg = s8p21_svg(.setup, .event),
    text = s8p21_text[[.setup]][[.event]],
    read = sprintf("ocalałe kopie: %d z 3", sum(s8p21_up(.setup, .event))))
}

s8p_21_ui <- s8p_views_ui("P21", "scena", "Redundancja a wspólna przyczyna: trzy kopie w jednej serwerowni",
  tagList(s8p_seg("view", "Gdzie leżą kopie", c("Trzy w serwerowni" = "same", "Reguła 3-2-1" = "rule")),
    s8p_seg("view", "Zdarzenie", c("Spokój" = "none", "Awaria dysku" = "disk", "Pożar serwerowni" = "fire", "Ransomware" = "ransom"))),
  s8p21_views)

# ============================================================================
# P22 — KIEDY ELEMENT ROZSTRZYGA? (istotność Birnbauma, przykład 8.11)
# ============================================================================

# Bloki: 1 = C, 2 = A, 3 = B.
s8p22_lab <- c("Sterownik C", "Wentylator 1", "Wentylator 2")
s8p22_sub <- s8p_fix(c(s8p_r_c, s8p_r_a, s8p_r_b), 2)
s8p22_stages <- list(1, c(2, 3))
s8p22_ib <- c(C = s8p_r_ab, A = s8p_r_c * (1 - s8p_r_b), B = s8p_r_c * (1 - s8p_r_a))   # 0.996, 0.049, 0.0784
# Stan pozostałych, w którym wybrany element rozstrzyga (dla C: najczęstszy z trzech).
s8p22_others <- list(C = c(NA, TRUE, TRUE), A = c(TRUE, NA, FALSE), B = c(TRUE, FALSE, NA))
s8p22_text <- c(
  C = "Sterownik leży na każdej drodze. Rozstrzyga zawsze, gdy działa choć jeden wentylator: I_B(C) = R_rów = 0.996.",
  A = "Wentylator 1 rozstrzyga tylko wtedy, gdy sterownik działa, a wentylator 2 już stoi: I_B(1) = 0.98 · 0.05 = 0.049.",
  B = "Wentylator 2 rozstrzyga tylko wtedy, gdy sterownik działa, a wentylator 1 już stoi: I_B(2) = 0.98 · 0.08 = 0.0784."
)
s8p22_svg <- function(el) {
  i <- match(el, c("C", "A", "B")); base <- s8p22_others[[el]]
  one <- function(cx, state, head) {
    up <- base; up[i] <- state
    paste0(s8p_text(cx, 22, head, 13, "s8p-subtle", "middle"),
      s8p_rbd_center(cx, 100, stages = s8p22_stages, labels = s8p22_lab, sub = s8p22_sub, up = up, mark = i,
        scale = .78, lamp = NULL, bw = 128))
  }
  bars <- paste(vapply(seq_along(s8p22_ib), function(j) {
    y <- 196 + (j - 1) * 30; sel <- j == i; w <- 440 * s8p22_ib[[j]]
    paste0(
      s8p_text(150, y + 5, s8p22_lab[c(1, 2, 3)][j], 14, if (!sel) "s8p-subtle", "end", if (sel) 700),
      sprintf('<rect class="s8p-sunken" x="164" y="%g" width="440" height="16" rx="3"/>', y - 8),
      sprintf('<rect x="164" y="%g" width="%g" height="16" rx="3" fill="%s"/>', y - 8, max(w, 2),
        if (sel) "var(--upwr-single-alt)" else "var(--upwr-ink-subtle)"),
      s8p_text(616, y + 5, s8p_num(s8p22_ib[[j]], 4), 14, "s8p-mono", weight = if (sel) 700))
  }, character(1)), collapse = "")
  s8p_svg(800, 290, sprintf("Układ mieszany z zaznaczonym elementem %s w stanie, w którym rozstrzyga o systemie. Istotność Birnbauma %s.", el, s8p_num(s8p22_ib[[el]], 4)),
    one(210, TRUE, "element działa: lampka świeci"), one(590, FALSE, "element stoi: lampka gaśnie"),
    '<line class="s8p-rule" x1="400" x2="400" y1="14" y2="160"/>',
    s8p_text(164, 180, "istotność Birnbauma: jak często ten element rozstrzyga", 12, "s8p-subtle"),
    bars)
}
s8p22_views <- lapply(c(C = "C", A = "A", B = "B"), function(el) list(svg = s8p22_svg(el), text = s8p22_text[[el]],
  read = sprintf("zysk z poprawy tego elementu o 0.01: %s", s8p_fix(0.01 * s8p22_ib[[el]], 5))))

s8p_22_ui <- s8p_views_ui("P22", "galeria", "Istotność Birnbauma: kiedy element rozstrzyga o stanie systemu",
  s8p_seg("view", "Element w złotej ramce", c("Sterownik C" = "C", "Wentylator 1" = "A", "Wentylator 2" = "B")),
  s8p22_views)

# ============================================================================
# P26 — ISTOTNOŚĆ BIRNBAUMA W TRZECH UKŁADACH (porównanie po wzorze 8.15)
# ============================================================================

# Każdy układ: schemat, a pod nim wiersz na element: istotność i warunek,
# przy którym element rozstrzyga o systemie.
s8p26_arch <- list(
  series = list(stages = list(1, 2, 3), lab = c("Wentylator", "Czujnik", "Zasilanie"), r = c(0.92, 0.95, 0.98),
    ib = c(0.95 * 0.98, 0.92 * 0.98, 0.92 * 0.95),
    when = c("gdy działają czujnik i zasilanie", "gdy działają wentylator i zasilanie", "gdy działają wentylator i czujnik"),
    text = "W układzie szeregowym każdy element rozstrzyga prawie zawsze, bo wystarczy, że działają pozostałe. Istotności są wysokie i zbliżone, a najwyższą ma element najsłabszy."),
  parallel = list(stages = list(c(1, 2)), lab = c("Wentylator 1", "Wentylator 2"), r = c(s8p_r_a, s8p_r_b),
    ib = c(1 - s8p_r_b, 1 - s8p_r_a),
    when = c("gdy wentylator 2 stoi", "gdy wentylator 1 stoi"),
    text = "W układzie równoległym element rozstrzyga rzadko: tylko wtedy, gdy jego zastępca już stoi. Wyższą istotność ma tu element mocniejszy, bo jego zastępca zawodzi częściej."),
  mixed = list(stages = s8p22_stages, lab = s8p22_lab, r = c(s8p_r_c, s8p_r_a, s8p_r_b), ib = unname(s8p22_ib),
    when = c("gdy działa choć jeden wentylator", "gdy sterownik działa, a wentylator 2 stoi", "gdy sterownik działa, a 1 stoi"),
    text = "W układzie mieszanym sterownik zachowuje się jak element szeregu, a wentylatory jak para równoległa. Te same trzy urządzenia mają istotności różniące się dwudziestokrotnie.")
)
s8p26_svg <- function(a) {
  n <- length(a$lab); best <- which.max(a$ib)
  rows <- paste(vapply(seq_len(n), function(j) {
    y <- 188 + (j - 1) * 32; sel <- j == best
    paste0(
      s8p_text(150, y + 5, a$lab[[j]], 14.5, anchor = "end", weight = if (sel) 700),
      sprintf('<rect class="s8p-sunken" x="164" y="%g" width="280" height="16" rx="3"/>', y - 8),
      sprintf('<rect x="164" y="%g" width="%g" height="16" rx="3" fill="%s"/>', y - 8, max(280 * a$ib[[j]], 2),
        if (sel) "var(--upwr-accent)" else "var(--upwr-ink-subtle)"),
      s8p_text(456, y + 5, s8p_num(a$ib[[j]], 4), 14.5, "s8p-mono", weight = if (sel) 700),
      s8p_text(530, y + 5, a$when[[j]], 13.5, "s8p-subtle"))
  }, character(1)), collapse = "")
  s8p_svg(800, 188 + n * 32, sprintf("Istotności Birnbauma elementów: %s.", paste(a$lab, s8p_num(a$ib, 4), collapse = ", ")),
    s8p_rbd_center(400, 78, stages = a$stages, labels = a$lab, sub = s8p_fix(a$r, 2), up = rep(TRUE, n), scale = .85, lamp = NULL, bw = 128),
    s8p_text(164, 166, "istotność Birnbauma", 12, "s8p-subtle"), s8p_text(530, 166, "element rozstrzyga…", 12, "s8p-subtle"),
    rows)
}
s8p26_views <- lapply(s8p26_arch, function(a) {
  best <- which.max(a$ib)
  list(svg = s8p26_svg(a), text = a$text,
    read = sprintf("najwyższa istotność: %s (%s)", a$lab[[best]], s8p_num(a$ib[[best]], 4)))
})
s8p_26_ui <- s8p_views_ui("P26", "galeria", "Istotność Birnbauma w trzech układach",
  s8p_seg("view", "Układ", c("Szeregowy" = "series", "Równoległy" = "parallel", "Mieszany" = "mixed")),
  s8p26_views)
