# PROTOTYPY PUNKTÓW STOP (2026-11-14) — grupa „dr”: kadry i widoki drzewa ---------
#
# Wszystkie obiekty to sceny „drzewo” (modules/sceny.js): R podaje opis drzewa
# i kadrów, rysunek SVG powstaje w przeglądarce (lcF9.util.tree).
#   f9p_3_ui   — P3  pojęcie (kadry): trzy piętra drzewa i to, co zostaje poza nim
#   f9p_6b_ui  — P6B galeria: osiem kombinacji liści obok siebie
#   f9p_7_ui   — P7  pojęcie: schemat blokowy i drzewo błędów tego samego systemu
#   f9p_8_ui   — P8  pojęcie (kadry): rachunek od liści do korzenia i skala 10 000
#   f9p_11a_ui — P11A galeria: przekroje w przełączniku
#   f9p_13_ui  — P13 pojęcie (kadry): dwa wentylatory, jedna rozdzielnica (system z wykładu 08)
#   f9p_15_ui  — P15 pojęcie: dwa światy jednego liścia (istotność Birnbauma)
#   f9p_17_ui  — P17 przypadek brzegowy (kadry): zapomniany zawór
#   f9p_19a_ui — P19A domknięcie: jedno drzewo, pięć warstw
# Wymaga: stop_proto_common.R (f9p_*), R/risk_math.R, R/bananpol.R.

# ============================================================================
# P3 — TRZY PIĘTRA DRZEWA
# ============================================================================

# Czynniki poza granicą systemu (akapit po definicji 9.2) jako blade kartki obok drzewa.
f9p3_outside <- f9p_svg(230, 300, "Poza granicą systemu: zachowanie ludzi, dostęp straży, rozmieszczenie towaru.",
  '<rect class="f9p-line-dash" x="6" y="6" width="218" height="288" rx="8"/>',
  '<text class="f9p-subtle" x="115" y="34" font-size="13" text-anchor="middle" font-weight="700">POZA GRANICĄ SYSTEMU</text>',
  paste(sprintf('<rect class="f9p-paper" x="28" y="%d" width="174" height="52" rx="5"/><text class="f9p-subtle" x="115" y="%d" font-size="14" text-anchor="middle">%s</text>',
    c(56, 130, 204), c(56, 130, 204) + 31, c("zachowanie ludzi", "dostęp straży", "rozmieszczenie towaru")), collapse = ""))

f9p_3_ui <- f9p_tree_ui("P3", "pojęcie", "Zdarzenie szczytowe, pośrednie i bazowe", list(
  f9p_frame("Szczyt", "Na szczycie stoi jeden niepożądany stan: nieopanowany pożar magazynu w ciągu roku.",
    f9p_view(hide = c("I", "M", "D", "S")), read = "zdarzenie szczytowe (TOP)"),
  f9p_frame("Mechanizm", "Piętro niżej: co musiało się stać? Zapłon oraz zawiedzione zabezpieczenia. „Zabezpieczenia zawiodły” to zdarzenie pośrednie, wynik bramki.",
    f9p_view(hide = c("D", "S"), mark = "M"), read = "zdarzenie pośrednie = wynik bramki"),
  f9p_frame("Liście", "Na dole zdarzenia bazowe: nie rozwijamy ich dalej i przypisujemy im prawdopodobieństwa.",
    f9p_view(mark = c("I", "D", "S"), p = f9p_p_bananpol), read = "zdarzenia bazowe: I, D, S"),
  f9p_frame("Granica", "Tych czynników w drzewie nie ma. Nie są nieistotne, tylko zostały poza granicą systemu z definicji 9.1.",
    f9p_view(p = f9p_p_bananpol, grow = 2), f9p_view(svg = f9p3_outside), read = "gdzie kończy się drzewo, decyduje analityk")
))

# ============================================================================
# P8 — LICZBY WCHODZĄ OD DOŁU
# ============================================================================

# Siatka 100 × 100 magazyno-lat: n_init kratek z zapłonem, z nich n_top nieopanowanych.
# Zaznaczone kratki stoją w lewym górnym rogu w bloku o szerokości 10 kratek.
f9p_grid_svg <- function(n_init, n_top, cell = 3, aria = NULL) {
  side <- 100 * cell
  idx <- seq_len(n_init) - 1L
  rects <- function(i, cls) if (!length(i)) "" else paste(sprintf('<rect class="%s" x="%g" y="%g" width="%g" height="%g"/>',
    cls, (i %% 10) * cell + 1, (i %/% 10) * cell + 1, cell, cell), collapse = "")
  f9p_svg(side + 2, side + 2, aria %||% sprintf("Siatka 10 000 magazyno-lat: %d z zapłonem, %d z nieopanowanym pożarem.", n_init, n_top),
    sprintf('<rect class="f9p-grid-bg" x="1" y="1" width="%d" height="%d"/>', side, side),
    paste(sprintf('<path class="f9p-grid-line" d="M%g,1 V%d M1,%g H%d"/>', 1 + (1:9) * 10 * cell, side + 1, 1 + (1:9) * 10 * cell, side + 1), collapse = ""),
    rects(idx[idx >= n_top], "f9p-grid-init"), rects(idx[idx < n_top], "f9p-grid-top"))
}
# Przybliżenie: siatka 10 000 w miniaturze z ramką wokół kratek z zapłonem,
# obok te same kratki powiększone (10 × 5), nieopanowane wyróżnione.
f9p_zoom_svg <- function(n_init = 50, n_top = 6) {
  mc <- 1.8; mx <- 1; my <- 34; ms <- 100 * mc
  zc <- 26; zx <- 250; zy <- 34; zcols <- 10; zrows <- ceiling(n_init / zcols)
  i <- seq_len(n_init) - 1L
  mini <- paste0(
    sprintf('<rect class="f9p-grid-bg" x="%g" y="%g" width="%g" height="%g"/>', mx, my, ms, ms),
    paste(sprintf('<rect class="%s" x="%g" y="%g" width="%g" height="%g"/>', ifelse(i < n_top, "f9p-grid-top", "f9p-grid-init"),
      mx + (i %% 10) * mc, my + (i %/% 10) * mc, mc, mc), collapse = ""))
  bx <- mx - 2; by <- my - 2; bw <- 10 * mc + 4; bh <- zrows * mc + 4
  box <- sprintf('<rect class="f9p-zoom-box" x="%g" y="%g" width="%g" height="%g"/>', bx, by, bw, bh)
  zw <- zcols * zc; zh <- zrows * zc
  links <- sprintf('<path class="f9p-zoom-link" d="M%g,%g L%g,%g M%g,%g L%g,%g"/>',
    bx + bw, by, zx, zy, bx + bw, by + bh, zx, zy + zh)
  big <- paste(sprintf('<rect class="%s" x="%g" y="%g" width="%g" height="%g" rx="2"/>', ifelse(i < n_top, "f9p-grid-top", "f9p-grid-init"),
    zx + (i %% zcols) * zc + 1.5, zy + (i %/% zcols) * zc + 1.5, zc - 3, zc - 3), collapse = "")
  frame <- sprintf('<rect class="f9p-zoom-box" x="%g" y="%g" width="%g" height="%g"/>', zx - 2, zy - 2, zw + 4, zh + 4)
  ly <- zy + zh + 30
  legend <- paste0(
    sprintf('<rect class="f9p-grid-top" x="%g" y="%g" width="14" height="14" rx="2"/><text class="f9p-zoom-lab f9p-mono" x="%g" y="%g">nieopanowany pożar: %d</text>', zx, ly - 11, zx + 22, ly, n_top),
    sprintf('<rect class="f9p-grid-init" x="%g" y="%g" width="14" height="14" rx="2"/><text class="f9p-zoom-lab f9p-mono" x="%g" y="%g">zapłon opanowany: %d</text>', zx, ly + 13, zx + 22, ly + 24, n_init - n_top))
  heads <- paste0(
    sprintf('<text class="f9p-zoom-head" x="%g" y="20" text-anchor="middle">10 000 magazyno-lat</text>', mx + ms / 2),
    sprintf('<text class="f9p-zoom-head" x="%g" y="20" text-anchor="middle">%d magazyno-lat z zapłonem</text>', zx + zw / 2, n_init))
  f9p_svg(zx + zw + 4, max(my + ms + 4, ly + 34),
    sprintf("Przybliżenie siatki 10 000 magazyno-lat: %d kratek z zapłonem, z nich %d z nieopanowanym pożarem i %d z pożarem opanowanym.", n_init, n_top, n_init - n_top),
    heads, mini, box, links, frame, big, legend)
}
f9p_grid_css <- tags$style(HTML("
  .f9p-zoom-box { fill: none; stroke: var(--upwr-ink); stroke-width: 1.2; }
  .f9p-zoom-link { fill: none; stroke: var(--upwr-ink-subtle); stroke-width: 1; stroke-dasharray: 4 3; }
  .f9p-zoom-head { font-size: 14px; font-weight: 600; }
  .f9p-zoom-lab { font-size: 13px; font-family: var(--upwr-mono) !important; }
  .f9p-grid-bg { fill: var(--upwr-surface-sunken); stroke: var(--upwr-rule); stroke-width: 1; }
  .f9p-grid-line { stroke: var(--upwr-rule); stroke-width: .6; fill: none; }
  .f9p-grid-init { fill: var(--upwr-cat-kurkuma); }
  .f9p-grid-top { fill: var(--upwr-accent); }
"))

f9p_8_ui <- tagList(f9p_grid_css, f9p_tree_ui("P8", "pojęcie", "Obliczanie P(TOP) od liści do szczytu", list(
  f9p_frame("Liście", "Struktura jest gotowa, więc liczby wchodzą od dołu: każdy liść dostaje swoje prawdopodobieństwo.",
    f9p_view(p = f9p_p_bananpol), read = "P(I) = 0.005;  P(D | I) = 0.05;  P(S | I) = 0.08"),
  f9p_frame("Bramka OR", "Najniższa bramka zamienia się w jedną liczbę: bariery zawodzą przy zapłonie, gdy zawiedzie co najmniej jedna.",
    f9p_view(p = f9p_p_bananpol, mark = "M", values = c(M = "0.126")), read = "1 − 0.95 · 0.92 = 0.126"),
  f9p_frame("Bramka AND", "Wynik bramki OR jest wejściem bramki AND piętro wyżej, razem z zapłonem.",
    f9p_view(p = f9p_p_bananpol, mark = "TOP", values = c(M = "0.126", TOP = "0.00063")), read = "0.005 · 0.126 = 0.00063"),
  f9p_frame("Skala", "Kratka to jeden magazyno-rok. Zapłon zdarza się w 50 z 10 000, a bariery zawodzą w 12.6% z nich.",
    f9p_view(p = f9p_p_bananpol, values = c(M = "0.126", TOP = "0.00063"), grow = 2),
    f9p_view(svg = f9p_grid_svg(50, 6), title = "10 000 magazyno-lat", note = "50 z zapłonem, około 6 nieopanowanych"),
    read = "50 · 0.126 = 6.3 na 10 000 magazyno-lat"),
  f9p_frame("Przybliżenie", "Te same 10 000 kratek, ale powiększone tylko te z zapłonem. Wśród 50 magazyno-lat z ogniem bariery zawodzą w około 6, w pozostałych 44 pożar zostaje opanowany.",
    f9p_view(svg = f9p_zoom_svg(50, 6)),
    read = "50 z zapłonem: 6 nieopanowanych, 44 opanowanych")
)))

# ============================================================================
# P20 — ILE SKŁADNIKÓW MA P(TOP)? (trzy drzewa i ich wzory włączeń i wyłączeń)
# ============================================================================

f9p_tree_dwa_zaplony <- f9p_gate("TOP", c("Nieopanowany pożar", "magazynu w roku"), "and",
  f9p_gate("Z", c("Zapłon"), "or",
    f9p_leaf("I1", c("Zwarcie", "w instalacji"), sym = "I₁"),
    f9p_leaf("I2", c("Iskra przy", "ładowaniu wózka"), sym = "I₂"), short = "I₁ ∪ I₂"),
  f9p_gate("M", c("Zabezpieczenia", "zawiodły"), "or",
    f9p_leaf("D", c("Czujka", "milczy")),
    f9p_leaf("S", c("Instalacja", "nie gasi")), short = "D ∪ S"))

f9p_tree_trzy_zaplony <- f9p_gate("TOP", c("Nieopanowany pożar", "magazynu w roku"), "and",
  f9p_gate("Z", c("Zapłon"), "or",
    f9p_leaf("I1", c("Zwarcie", "w instalacji"), sym = "I₁"),
    f9p_leaf("I2", c("Iskra przy", "ładowaniu wózka"), sym = "I₂"),
    f9p_leaf("I3", c("Prace", "spawalnicze"), sym = "I₃"), short = "I₁ ∪ I₂ ∪ I₃"),
  f9p_gate("M", c("Zabezpieczenia", "zawiodły"), "or",
    f9p_leaf("D", c("Czujka", "milczy")),
    f9p_leaf("T", c("Sygnał", "nie dociera")),
    f9p_leaf("S", c("Instalacja", "nie gasi")), short = "D ∪ T ∪ S"))

# Wzór jako rysunek: wiersze (tekst, liczba składników w wierszu).
f9p_formula_svg <- function(rows, aria, w = 640, lh = 34) {
  h <- length(rows) * lh + 10
  txt <- vapply(seq_along(rows), function(i) {
    r <- rows[[i]]; y <- i * lh
    paste0(sprintf('<text class="f9p-fx" x="%d" y="%d">%s</text>', if (i == 1) 0 else 96, y, htmltools::htmlEscape(r[1])),
      if (length(r) > 1) sprintf('<text class="f9p-fx-n f9p-mono" x="%d" y="%d" text-anchor="end">%s</text>', w, y, r[2]) else "")
  }, "")
  f9p_svg(w, h, aria, txt)
}
f9p_fx_css <- tags$style(HTML("
  .f9p-fx { font-family: 'STIX Two Math', 'Cambria Math', 'Times New Roman', serif !important; font-size: 21px; font-style: italic; }
  .f9p-fx-n { font-size: 14px; fill: var(--upwr-ink-subtle) !important; }
  /* Drzewo, na prawo od niego szkic przekrojów (kadry 1 i 2), pod nimi wzór na całą szerokość. */
  [data-proto=P20] .f9p-cell:nth-child(1) { flex: 1 1 60%; }
  [data-proto=P20] .f9p-cell:nth-child(2):not(:last-child) { flex: 0 1 11em; align-self: center; }
  [data-proto=P20] .f9p-cell:last-child { flex: 1 1 100%; }
  [data-proto=P20] .f9p-cell > .f9p-note { font-family: var(--upwr-sans); line-height: 1.35; }
  @container lc-fig (max-width: 600px) { [data-proto=P20] .f9p-cell:nth-child(n):nth-child(n) { flex: 1 1 100%; } }
"))

# Szkic przypominający część wspólną: dwa przecinające się koła K₁ i K₂ (kolory
# jak w diagramie Venna z wykładu 01).
f9p20_venn <- local({
  r <- 58; cy <- 64; x1 <- 70; x2 <- 130; mid <- (x1 + x2) / 2
  dy <- sqrt(r^2 - ((x2 - x1) / 2)^2)
  circle <- function(cx, token) sprintf(
    '<circle cx="%g" cy="%g" r="%g" style="fill:var(--upwr-cat-%s);fill-opacity:.35;stroke:var(--upwr-ink-soft);stroke-width:1.6"/>',
    cx, cy, r, token)
  label <- function(x, text, size) sprintf(
    '<text x="%g" y="%g" font-size="%g" font-weight="700" text-anchor="middle">%s</text>', x, cy + 5, size, text)
  f9p_svg(200, 128, "Dwa przecinające się koła K₁ i K₂ z zaznaczoną częścią wspólną K₁ ∩ K₂.",
    circle(x1, "niebo"), circle(x2, "bursztyn"),
    sprintf('<path d="M%g %g A%g %g 0 0 1 %g %g A%g %g 0 0 1 %g %g Z" style="fill:color-mix(in srgb, var(--upwr-accent) 30%%, var(--upwr-surface));stroke:var(--upwr-accent);stroke-width:2"/>',
      mid, cy - dy, r, r, mid, cy + dy, r, r, mid, cy - dy),
    label(42, "K₁", 16), label(158, "K₂", 16), label(mid, "K₁ ∩ K₂", 12))
})

# Cztery przekroje drzewa z dwoma źródłami zapłonu, dokładnie: kolumny siatki 3 × 3
# to bariery (D, obie, S), wiersze to źródła (I₁, oba, I₂), przekrój zajmuje 2 × 2 pola.
# Kwadraty, nie koła: cztery koła dałyby osobne obszary trójek, a trzy przekroje naraz
# wymagają wszystkich czterech liści, więc zachodzi wtedy także czwarty.
f9p20_venn4 <- local({
  u <- 64; o <- 4
  square <- function(col, row, token) sprintf(
    '<rect x="%g" y="%g" width="%g" height="%g" rx="9" style="fill:var(--upwr-cat-%s);fill-opacity:.35;stroke:var(--upwr-ink-soft);stroke-width:1.6"/>',
    o + col * u, o + row * u, 2 * u, 2 * u, token)
  label <- function(col, row, text, size, dy = 5) sprintf(
    '<text x="%g" y="%g" font-size="%g" font-weight="700" text-anchor="middle">%s</text>',
    o + (col + .5) * u, o + (row + .5) * u + dy, size, text)
  svg <- f9p_svg(200, 200, "Cztery zachodzące na siebie kwadraty K₁, K₂, K₃, K₄. Sąsiednie mają część wspólną, a w środku zachodzą wszystkie cztery przekroje.",
    square(0, 0, "niebo"), square(1, 0, "bursztyn"), square(0, 1, "szalwia"), square(1, 1, "wrzos"),
    sprintf('<rect x="%g" y="%g" width="%g" height="%g" style="fill:color-mix(in srgb, var(--upwr-accent) 30%%, var(--upwr-surface));stroke:var(--upwr-accent);stroke-width:2"/>',
      o + u, o + u, u, u),
    label(0, 0, "K₁", 16), label(2, 0, "K₂", 16), label(0, 2, "K₃", 16), label(2, 2, "K₄", 16),
    label(1, 0, "K₁ ∩ K₂", 12), label(0, 1, "K₁ ∩ K₃", 12), label(2, 1, "K₂ ∩ K₄", 12), label(1, 2, "K₃ ∩ K₄", 12),
    label(1, 1, "wszystkie", 11.5, -2), label(1, 1, "cztery", 11.5, 12))
  # Więcej napisów niż przy dwóch kołach, więc rysunek może urosnąć.
  HTML(sub("max-width:200px", "max-width:260px", svg, fixed = TRUE))
})

f9p20_fx1 <- f9p_formula_svg(list(
  c("P(TOP) = P(K₁) + P(K₂)", "2"),
  c("− P(K₁ ∩ K₂)", "1")), "Wzór: P(TOP) równa się P(K1) plus P(K2) minus P(K1 i K2); 3 składniki.")
f9p20_fx2 <- f9p_formula_svg(list(
  c("P(TOP) = P(K₁) + P(K₂) + P(K₃) + P(K₄)", "4"),
  c("− P(K₁ ∩ K₂) − P(K₁ ∩ K₃) − P(K₁ ∩ K₄)", ""),
  c("− P(K₂ ∩ K₃) − P(K₂ ∩ K₄) − P(K₃ ∩ K₄)", "6"),
  c("+ P(K₁ ∩ K₂ ∩ K₃) + P(K₁ ∩ K₂ ∩ K₄)", ""),
  c("+ P(K₁ ∩ K₃ ∩ K₄) + P(K₂ ∩ K₃ ∩ K₄)", "4"),
  c("− P(K₁ ∩ K₂ ∩ K₃ ∩ K₄)", "1")), "Wzór włączeń i wyłączeń dla czterech przekrojów: 15 składników.")
f9p20_fx3 <- f9p_formula_svg(list(
  c("P(TOP) = P(K₁) + P(K₂) + … + P(K₉)", "9"),
  c("− P(K₁ ∩ K₂) − P(K₁ ∩ K₃) − … − P(K₈ ∩ K₉)", "36"),
  c("+ P(K₁ ∩ K₂ ∩ K₃) + … + P(K₇ ∩ K₈ ∩ K₉)", "84"),
  c("− … (części wspólne czwórek)", "126"),
  c("+ … (części wspólne piątek)", "126"),
  c("− … (szóstek)", "84"),
  c("+ … (siódemek)", "36"),
  c("− … (ósemek)", "9"),
  c("+ P(K₁ ∩ K₂ ∩ … ∩ K₉)", "1")), "Wzór włączeń i wyłączeń dla dziewięciu przekrojów: 511 składników, pokazane tylko początki wierszy.")

f9p_20_ui <- tagList(f9p_fx_css, f9p_tree_ui("P20", "przypadek", "Liczba składników wzoru włączeń i wyłączeń",
  trees = list(main = f9p_tree_bananpol, mid = f9p_tree_dwa_zaplony, big = f9p_tree_trzy_zaplony), list(
  f9p_frame("Drzewo Bananpolu", "Dwa przekroje, oba z zapłonem. Wzór ma trzy składniki: oba przekroje i ich część wspólną. Liczba po prawej mówi, ile składników ma wiersz.",
    f9p_view(p = f9p_p_bananpol),
    f9p_view(svg = f9p20_venn, note = "Suma P(K₁) + P(K₂) liczy część wspólną dwa razy, więc raz ją odejmujemy."),
    f9p_view(svg = f9p20_fx1),
    read = "K₁ = {I, D}; K₂ = {I, S}; 3 składniki"),
  f9p_frame("Dwa źródła zapłonu", "Drugie źródło zapłonu podwaja liczbę przekrojów, bo każde źródło łączy się z każdą barierą. Wzór potrzebuje części wspólnej każdej pary, każdej trójki i całej czwórki.",
    f9p_view(tree = "mid", p = c(I1 = "0.005", I2 = "0.003", D = "0.05", S = "0.08")),
    f9p_view(svg = f9p20_venn4, grow = 1, note = "Środek: wszystkie cztery przekroje naraz. To także część wspólna każdej trójki oraz par K₁, K₄ i K₂, K₃."), f9p_view(svg = f9p20_fx2),
    read = "K₁ = {I₁, D}; K₂ = {I₁, S}; K₃ = {I₂, D}; K₄ = {I₂, S}; 15 składników"),
  f9p_frame("Trzy źródła, trzy bariery", "Trzecie źródło (prace spawalnicze) i trzecie ogniwo ochrony (sygnał z czujki do instalacji) dają 3 · 3 = 9 przekrojów. Z każdego wiersza wzoru widać tylko początek.",
    f9p_view(tree = "big", p = c(I1 = "0.005", I2 = "0.003", I3 = "0.002", D = "0.05", T = "0.02", S = "0.08")), f9p_view(svg = f9p20_fx3),
    read = "9 przekrojów; 511 składników")
)))

# ============================================================================
# P6B — OSIEM KOMBINACJI LIŚCI
# ============================================================================

f9p6_sets <- list(character(0), "D", "S", c("D", "S"), "I", c("I", "D"), c("I", "S"), c("I", "D", "S"))
f9p6_name <- function(s) if (!length(s)) "∅" else paste0("{", paste(s, collapse = ", "), "}")
f9p6_hit <- function(s) "I" %in% s && any(c("D", "S") %in% s)

f9p_6b_ui <- f9p_tree_ui("P6B", "galeria", "Kombinacje stanów, w których zachodzi TOP", nav = "none", list(
  list(name = "Osiem kombinacji", panels = lapply(f9p6_sets, function(s)
      f9p_view(title = f9p6_name(s), lit = s, mini = TRUE, hit = f9p6_hit(s))),
    body = as.character(f9p_frame_body(list(
      text = "Każde drzewko to jedna kombinacja liści (I po lewej, D i S pod bramką OR). Szczyt zapala się w trzech z ośmiu i w każdej z nich zachodzi zapłon.",
      read = "pożar (TOP) przy: {I, D};  {I, S};  {I, D, S}"))))
))

# ============================================================================
# P7 — SCHEMAT BLOKOWY I DRZEWO BŁĘDÓW
# ============================================================================

# Schemat blokowy dwóch wentylatorów z wykładu 08: szeregowy albo równoległy (język sukcesu).
f9p7_rbd <- function(type) {
  box <- function(x, y, name, r) paste0(
    sprintf('<rect class="f9p-paper" x="%g" y="%g" width="130" height="54" rx="5"/>', x, y),
    sprintf('<text x="%g" y="%g" font-size="14" text-anchor="middle" font-weight="600">%s</text>', x + 65, y + 23, name),
    sprintf('<text class="f9p-mono f9p-ok" x="%g" y="%g" font-size="13" text-anchor="middle">działa: %s</text>', x + 65, y + 42, r))
  ends <- '<circle class="f9p-dot" cx="14" cy="110" r="5"/><circle class="f9p-dot" cx="406" cy="110" r="5"/>'
  if (type == "series") {
    f9p_svg(420, 220, "Schemat blokowy: wentylatory 1 i 2 w szeregu.",
      '<path class="f9p-line" d="M14,110 H406"/>', ends, box(55, 83, "Wentylator 1", "0.92"), box(235, 83, "Wentylator 2", "0.95"))
  } else {
    f9p_svg(420, 220, "Schemat blokowy: wentylatory 1 i 2 równolegle.",
      '<path class="f9p-line" d="M14,110 H70 M70,50 V170 M70,50 H350 M70,170 H350 M350,50 V170 M350,110 H406"/>', ends,
      box(145, 23, "Wentylator 1", "0.92"), box(145, 143, "Wentylator 2", "0.95"))
  }
}
f9p7_css <- tags$style(HTML(".f9p-dot { fill: var(--upwr-ink-soft); }"))
f9p7_tree <- function(gate) f9p_gate("M", c("Chłodzenie", "zawodzi"), gate,
  f9p_leaf("A", c("Wentylator 1", "zawodzi"), sym = "W₁"), f9p_leaf("B", c("Wentylator 2", "zawodzi"), sym = "W₂"))
f9p7_p <- c(A = "0.08", B = "0.05")

f9p_7_ui <- tagList(f9p7_css, f9p_tree_ui("P7", "pojęcie", "Schemat blokowy i drzewo błędów jednego systemu", nav = "seg", seg_label = "Architektura",
  trees = list(or = f9p7_tree("or"), and = f9p7_tree("and")), list(
  f9p_frame("Potrzebne oba wentylatory", "Układ szeregowy działa, gdy działają oba wentylatory. Zawodzi, gdy zawiedzie którykolwiek: to bramka OR awarii.",
    f9p_view(svg = f9p7_rbd("series"), title = "Schemat blokowy: kiedy działa", note = "R = 0.92 · 0.95 = 0.874"),
    f9p_view(tree = "or", title = "Drzewo błędów: kiedy zawodzi", p = f9p7_p, values = c(M = "0.126"), note = "1 − 0.874 = 0.126"),
    read = "szereg ↔ OR awarii: 0.126"),
  f9p_frame("Wystarczy jeden wentylator", "Układ równoległy działa, gdy działa choć jeden wentylator. Zawodzi dopiero, gdy zawiodą oba: to bramka AND awarii.",
    f9p_view(svg = f9p7_rbd("parallel"), title = "Schemat blokowy: kiedy działa", note = "R = 1 − 0.08 · 0.05 = 0.996"),
    f9p_view(tree = "and", title = "Drzewo błędów: kiedy zawodzi", p = f9p7_p, values = c(M = "0.004"), note = "0.08 · 0.05 = 0.004"),
    read = "równoległy ↔ AND awarii: 0.004")
)))

# ============================================================================
# P11A — PRZEKRÓJ JAKO ZAPALONA ŚCIEŻKA
# ============================================================================

f9p_11a_ui <- f9p_tree_ui("P11A", "galeria", "Przekroje drzewa Bananpolu", nav = "seg", seg_label = "Zbiór liści", list(
  f9p_frame("{I, D}", "Zapłon i milcząca czujka wystarczają, żeby zapalić szczyt. Zgaś którykolwiek z tych liści, a szczyt gaśnie: przekrój jest minimalny.",
    f9p_view(lit = c("I", "D"), p = f9p_p_bananpol), read = "P(K₁) = 0.005 · 0.05 = 0.00025"),
  f9p_frame("{I, S}", "Druga droga: zapłon i instalacja, która nie gasi. Też minimalna, i też przechodzi przez zapłon.",
    f9p_view(lit = c("I", "S"), p = f9p_p_bananpol), read = "P(K₂) = 0.005 · 0.08 = 0.0004"),
  f9p_frame("{I, D, S}", "Trzy liście też zapalają szczyt, ale jeden jest zbędny: po zgaszeniu S albo D szczyt świeci dalej. To przekrój, lecz nie minimalny.",
    f9p_view(lit = c("I", "D", "S"), p = f9p_p_bananpol), read = "część wspólna K₁ ∩ K₂: 0.005 · 0.05 · 0.08 = 0.00002")
))

# ============================================================================
# P13 — DWA WENTYLATORY, JEDNA ROZDZIELNICA (przykład 9.6)
# ============================================================================

# Chłodzenie dojrzewalni z wykładu 08: dwa wentylatory (R = 0.92 i 0.95), każdy sam
# wystarcza, oba zasila jedna rozdzielnica (q = 0.01).
f9p13_naive <- f9p_gate("ND", c("Chłodzenie", "zawodzi"), "and",
  f9p_gate("K1", c("Tor 1", "zawodzi"), "or", f9p_leaf("Z1", "Rozdzielnica", sym = "Z", ev = "Z"), f9p_leaf("A", "Wentylator 1", sym = "W₁")),
  f9p_gate("K2", c("Tor 2", "zawodzi"), "or", f9p_leaf("Z2", "Rozdzielnica", sym = "Z", ev = "Z"), f9p_leaf("B", "Wentylator 2", sym = "W₂")))
f9p13_reduced <- f9p_gate("ND", c("Chłodzenie", "zawodzi"), "or",
  f9p_leaf("Z", "Rozdzielnica"),
  f9p_gate("G", c("Oba wentylatory", "zawodzą"), "and", f9p_leaf("A", "Wentylator 1", sym = "W₁"), f9p_leaf("B", "Wentylator 2", sym = "W₂")))
f9p13_q <- 0.01; f9p13_a <- 0.08; f9p13_b <- 0.05
f9p13_p <- c(Z = "0.01", A = "0.08", B = "0.05")
# Liczby z przykładu 9.6 policzone, nie przepisane.
f9p13_ka <- risk_gate_or(c(f9p13_q, f9p13_a))                # 0.0892
f9p13_kb <- risk_gate_or(c(f9p13_q, f9p13_b))                # 0.0595
f9p13_wrong <- f9p13_ka * f9p13_kb                           # 0.00531
f9p13_right <- risk_gate_or(c(f9p13_q, risk_gate_and(c(f9p13_a, f9p13_b))))  # 0.01396
f9p13_naive_vals <- c(K1 = f9p_num(f9p13_ka, 4), K2 = f9p_num(f9p13_kb, 4), ND = f9p_num(f9p13_wrong, 5))

# Przypomnienie z wykładu 08: schemat blokowy (rozdzielnica szeregowo, wentylatory równolegle).
f9p13_rbd <- local({
  blk <- function(x, y, name, r) paste0(
    sprintf('<rect class="f9p13-blk" x="%d" y="%d" width="150" height="52" rx="6"/>', x, y),
    sprintf('<text x="%d" y="%d" text-anchor="middle" font-size="15" font-weight="600">%s</text>', x + 75, y + 22, name),
    sprintf('<text class="f9p-mono" x="%d" y="%d" text-anchor="middle" font-size="14">R = %s</text>', x + 75, y + 42, r))
  f9p_svg(620, 220, "Schemat blokowy z wykładu 08: rozdzielnica (R = 0.99) szeregowo przed dwoma równoległymi wentylatorami 1 (R = 0.92) i 2 (R = 0.95).",
    '<path class="f9p13-wire" d="M4,110 H40 M190,110 H240 M240,51 V169 M240,51 H290 M240,169 H290 M440,51 H490 M440,169 H490 M490,51 V169 M490,110 H612"/>',
    '<circle class="f9p13-dot" cx="240" cy="110" r="3.5"/><circle class="f9p13-dot" cx="490" cy="110" r="3.5"/>',
    blk(40, 84, "Rozdzielnica", "0.99"), blk(290, 25, "Wentylator 1", "0.92"), blk(290, 143, "Wentylator 2", "0.95"))
})
f9p13_css <- tags$style(HTML("
  .f9p13-blk { fill: var(--upwr-surface); stroke: var(--upwr-ink); stroke-width: 1.6; }
  .f9p13-wire { fill: none; stroke: var(--upwr-ink); stroke-width: 1.6; }
  .f9p13-dot { fill: var(--upwr-ink); }
"))

f9p_13_ui <- tagList(f9p13_css, f9p_tree_ui("P13", "pojęcie", "Powtórzone zdarzenie: wspólna rozdzielnica",
  trees = list(naive = f9p13_naive, red = f9p13_reduced), list(
  f9p_frame("Przypomnienie: wykład 08", "W wykładzie 08 (przykład 8.8) komorę dojrzewalni chłodziły dwa wentylatory połączone równolegle, bo każdy sam wystarcza. Oba zasila jedna rozdzielnica, połączona z nimi szeregowo: gdy ona zawiedzie, stają oba wentylatory naraz. Niezawodność liczyliśmy ze schematu blokowego.",
    f9p_view(svg = f9p13_rbd),
    read = "R = 0.99 · (1 − 0.08 · 0.05) = 0.98604; ryzyko 1 − 0.98604 = 0.01396"),
  f9p_frame("Rysunek", "To samo chłodzenie jako drzewo błędów. Tor zawodzi, gdy stanie jego wentylator albo zabraknie zasilania z rozdzielnicy; chłodzenie zawodzi, gdy zawiodą oba tory. Liście to teraz prawdopodobieństwa awarii: 1 − 0.99 = 0.01, 1 − 0.92 = 0.08, 1 − 0.95 = 0.05. Rozdzielnica Z jest na rysunku dwa razy.",
    f9p_view(tree = "naive", p = f9p13_p), read = "(Z ∪ W₁) ∩ (Z ∪ W₂)"),
  f9p_frame("Naiwnie", "Rachunek bramka po bramce traktuje dwa koła Z jak dwa niezależne zdarzenia.",
    f9p_view(tree = "naive", p = f9p13_p, mark = c("Z1", "Z2"), values = f9p13_naive_vals),
    read = sprintf("%s · %s = %s", f9p_num(f9p13_ka, 4), f9p_num(f9p13_kb, 4), f9p_num(f9p13_wrong, 5))),
  f9p_frame("Jedno zdarzenie", "Rozdzielnica jest jedna. Gdy zawiedzie, zapalają się oba koła Z naraz, oba tory i szczyt.",
    f9p_view(tree = "naive", p = f9p13_p, lit = "Z"), read = "Z samo wystarcza: pojedynczy punkt awarii"),
  f9p_frame("Po redukcji", "To samo drzewo po uporządkowaniu: Z występuje raz i prowadzi wprost do szczytu, obok pary wentylatorów.",
    f9p_view(tree = "red", p = f9p13_p, values = c(G = "0.004", ND = f9p_num(f9p13_right, 5))),
    read = sprintf("0.01 + 0.004 − 0.01 · 0.004 = %s", f9p_num(f9p13_right, 5))),
  f9p_frame("Porównanie", "Rysunek z dwoma torami obiecywał redundancję. Wynik naiwny jest ponad dwa i pół raza za mały, a poprawny to dopełnienie niezawodności 0.98604 z wykładu 08.",
    f9p_view(tree = "naive", title = "Naiwnie", p = f9p13_p, values = f9p13_naive_vals, note = f9p_num(f9p13_wrong, 5), grow = 4),
    f9p_view(tree = "red", title = "Po redukcji", p = f9p13_p, lit = "Z", values = c(G = "0.004", ND = f9p_num(f9p13_right, 5)), note = f9p_num(f9p13_right, 5), hit = TRUE, grow = 3),
    read = sprintf("%s / %s ≈ %.1f", f9p_num(f9p13_right, 5), f9p_num(f9p13_wrong, 5), f9p13_right / f9p13_wrong))
)))

# ============================================================================
# P15 — DWA ŚWIATY JEDNEGO LIŚCIA (przykład 9.8)
# ============================================================================

# P(TOP) w świecie, w którym liść na pewno zachodzi (1) albo na pewno nie (0).
f9p15_world <- function(leaf, state) {
  p <- c(I = f9p_pi, D = f9p_d, S = f9p_s); p[leaf] <- state
  risk_fta_top(p[["I"]], p[["D"]], p[["S"]])
}
f9p15_frame <- function(leaf, name, text) {
  a <- f9p15_world(leaf, 1); b <- f9p15_world(leaf, 0)
  p_a <- f9p_p_bananpol; p_a[leaf] <- "1"; p_b <- f9p_p_bananpol; p_b[leaf] <- "0"
  f9p_frame(name, text,
    f9p_view(title = paste(leaf, "na pewno zachodzi"), lit = leaf, p = p_a, values = c(TOP = f9p_num(a)), note = paste("P(TOP) =", f9p_num(a))),
    f9p_view(title = paste(leaf, "na pewno nie zachodzi"), no = leaf, p = p_b, values = c(TOP = f9p_num(b)), note = paste("P(TOP) =", f9p_num(b))),
    read = sprintf("I_B(%s) = %s − %s = %s", leaf, f9p_num(a), f9p_num(b), f9p_num(a - b)))
}

f9p_15_ui <- f9p_tree_ui("P15", "pojęcie", "Istotność Birnbauma: liść pewny i liść niemożliwy", nav = "seg", seg_label = "Liść", list(
  f9p15_frame("I", "Zapłon I", "Ze zapłonem szczyt zależy już tylko od barier. Bez zapłonu nie zapali się nigdy."),
  f9p15_frame("D", "Czujka milczy D", "Gdy czujka na pewno milczy, każdy zapłon kończy się pożarem. Gdy na pewno działa, zostaje droga przez tłumienie."),
  f9p15_frame("S", "Instalacja nie gasi S", "Gdy instalacja na pewno nie gasi, każdy zapłon kończy się pożarem. Gdy na pewno działa, zostaje droga przez detekcję.")
))

# ============================================================================
# P17 — ZAPOMNIANY ZAWÓR (przykład 9.9)
# ============================================================================

f9p17_tree <- f9p_gate("TOP", c("Nieopanowany pożar", "magazynu w roku"), "and",
  f9p_leaf("I", "Zapłon"),
  f9p_gate("M", c("Zabezpieczenia", "zawiodły"), "or",
    f9p_leaf("D", c("Czujka", "milczy")), f9p_leaf("S", c("Instalacja", "nie gasi")), f9p_leaf("V", c("Zawór", "zamknięty"))))
f9p17_p <- c(f9p_p_bananpol, V = "0.02")
f9p17_or <- risk_gate_or(c(f9p_d, f9p_s, .02))   # 0.14348
f9p17_top <- f9p_pi * f9p17_or                   # 0.000717

f9p_17_ui <- f9p_tree_ui("P17", "przypadek brzegowy", "Pominięte zdarzenie bazowe", trees = list(main = f9p17_tree), list(
  f9p_frame("Przed przeglądem", "Drzewo, które zna zespół. Rachunek jest bezbłędny dla drzewa, które dostał.",
    f9p_view(hide = "V", p = f9p_p_bananpol, values = c(M = "0.126", TOP = "0.00063")), read = "P(TOP) = 0.00063"),
  f9p_frame("Przegląd", "Ekspert spoza zespołu przypomina protokół nr 2 z pierwszego rozdziału: zawór instalacji tłumienia bywa po przeglądzie zostawiany zamknięty. Tego liścia w drzewie nie było, więc w rachunku miał prawdopodobieństwo zero.",
    f9p_view(ghost = "V", p = f9p_p_bananpol, values = c(M = "0.126", TOP = "0.00063")), read = "brakujący liść = prawdopodobieństwo zero"),
  f9p_frame("Dopisany", "Zamknięty zawór wystarcza, żeby tłumienie zawiodło, więc dołącza do bramki OR. Obie liczby rosną.",
    f9p_view(mark = "V", p = f9p17_p, values = c(M = f9p_num(f9p17_or), TOP = sprintf("%.6f", f9p17_top))),
    read = sprintf("0.005 · %s = %.6f (+%.0f%%)", f9p_num(f9p17_or), f9p17_top, 100 * (f9p17_top / f9p_top - 1))),
  f9p_frame("Nowa droga", "Lista minimalnych przekrojów zyskuje {I, V}. Niekompletne drzewo zawsze zaniża ryzyko.",
    f9p_view(lit = c("I", "V"), p = f9p17_p, values = c(M = f9p_num(f9p17_or), TOP = sprintf("%.6f", f9p17_top))),
    read = "przekroje: {I, D};  {I, S};  {I, V}")
))

# ============================================================================
# P19A — DOMKNIĘCIE: JEDNO DRZEWO, PIĘĆ PYTAŃ
# ============================================================================

f9p19_vals <- c(M = "0.126", TOP = "0.00063")

f9p_19a_ui <- f9p_tree_ui("P19A", "domknięcie", "Pięć analiz drzewa Bananpolu", nav = "seg", seg_label = "Pytanie", list(
  f9p_frame("Co?", "Najpierw zdanie: stan, granice, kryterium, horyzont. Bez niego drzewo nie ma szczytu.",
    f9p_view(hide = c("I", "M", "D", "S")), read = "zdarzenie szczytowe (definicja 9.1)"),
  f9p_frame("Jak?", "Potem logika bez liczb: zapłon oraz co najmniej jedna zawiedziona bariera. Trzy z ośmiu kombinacji zapalają szczyt.",
    f9p_view(lit = c("I", "D")), read = "TOP = I ∩ (D ∪ S) (definicja 9.3)"),
  f9p_frame("Ile?", "Liczby wchodzą od dołu, bramka po bramce.",
    f9p_view(p = f9p_p_bananpol, values = f9p19_vals), read = "0.005 · 0.126 = 0.00063 (wzór 9.4)"),
  f9p_frame("Którędy?", "Dwie najkrótsze drogi do szczytu, obie przez zapłon.",
    f9p_view(title = "{I, D}", lit = c("I", "D"), p = f9p_p_bananpol, note = "0.00025"),
    f9p_view(title = "{I, S}", lit = c("I", "S"), p = f9p_p_bananpol, note = "0.0004"), read = "minimalne przekroje (wzór 9.5)"),
  f9p_frame("Co najpierw?", "Ta sama redukcja o połowę: zapłon zabiera 50% ryzyka, tłumienie 30%, detekcja 18%. Ranking otwiera rozmowę o kosztach.",
    f9p_view(mark = "I", p = c(I = "TOP −50%", S = "TOP −30%", D = "TOP −18%"), values = f9p19_vals), read = "istotność (wzór 9.10)")
))

# ============================================================================
# P26 — PRZEGLĄD EKSPERCKI SZKICU DRZEWA (scena: pięć pytań na jednym drzewie)
# ============================================================================
# Szkic „od praktykanta” z pięcioma błędami; każdy kadr podświetla jedno miejsce,
# następny pokazuje drzewo już po poprawce.

f9p26_top <- function(label, ...) f9p_gate("TOP", label, "and", ...)
f9p26_i <- f9p_leaf("I", "Zapłon")
f9p26_draft <- function(label) f9p26_top(label, f9p26_i,
  f9p_gate("M", c("Zabezpieczenia", "zawiodły"), "or",
    f9p_gate("D", c("Czujka", "milczy"), "or",
      f9p_leaf("C1", c("Brak prądu", "czujki"), sym = "C₁"),
      f9p_leaf("D0", c("Czujka", "uszkodzona"), sym = "D₀")),
    f9p_gate("S", c("Instalacja", "nie gasi"), "or",
      f9p_leaf("C2", c("Brak prądu", "pompy"), sym = "C₂"),
      f9p_leaf("S0", c("Instalacja", "uszkodzona"), sym = "S₀")), short = "D ∪ S"))
f9p26_label_bad <- c("Pożar", "w magazynie")
f9p26_label_ok <- c("Nieopanowany pożar", "hali 2 w roku")
f9p26_t2 <- f9p26_top(f9p26_label_ok, f9p26_i,
  f9p_gate("M", c("Zabezpieczenia", "zawiodły"), "or",
    f9p_gate("D", c("Czujka", "milczy"), "or",
      f9p_leaf("C1", c("Brak prądu", "czujki"), sym = "C₁"),
      f9p_leaf("D0", c("Czujka", "uszkodzona"), sym = "D₀")),
    f9p_gate("S", c("Instalacja", "nie gasi"), "or",
      f9p_leaf("C2", c("Brak prądu", "pompy"), sym = "C₂"),
      f9p_leaf("S0", c("Instalacja", "uszkodzona"), sym = "S₀"),
      f9p_leaf("Z", c("Zawór", "zamknięty"))), short = "D ∪ S"))
f9p26_t3 <- f9p26_top(f9p26_label_ok, f9p26_i,
  f9p_gate("M", c("Zabezpieczenia", "zawiodły"), "or",
    f9p_leaf("C", c("Brak", "zasilania")),
    f9p_leaf("D0", c("Czujka", "uszkodzona"), sym = "D₀"),
    f9p_gate("S", c("Instalacja", "nie gasi"), "or",
      f9p_leaf("S0", c("Instalacja", "uszkodzona"), sym = "S₀"),
      f9p_leaf("Z", c("Zawór", "zamknięty"))), short = "C ∪ D₀ ∪ S"))

# Liczby szkicu (C₁ i C₂ jak niezależne, P(I) miesięczne) i po przeglądzie.
f9p26_d <- risk_gate_or(c(.01, f9p_d)); f9p26_s <- risk_gate_or(c(.01, f9p_s))
f9p26_m_draft <- risk_gate_or(c(f9p26_d, f9p26_s))
f9p26_top_draft <- 0.0004 * f9p26_m_draft
f9p26_sz <- risk_gate_or(c(f9p_s, .02))
f9p26_m <- function(d0) risk_gate_or(c(.01, d0, f9p26_sz))
f9p26_top_ok <- f9p_pi * f9p26_m(f9p_d)
f9p26_lo <- f9p_pi * f9p26_m(.02); f9p26_hi <- f9p_pi * f9p26_m(.10)
f9p26_p_draft <- c(I = "0.0004", C1 = "0.01", D0 = "0.05", C2 = "0.01", S0 = "0.08")
f9p26_p_ok <- c(I = "0.005", C = "0.01", D0 = "0.05", S0 = "0.08", Z = "0.02")

f9p_26_ui <- f9p_tree_ui("P26", "scena", "Przegląd ekspercki szkicu drzewa",
  trees = list(d0 = f9p26_draft(f9p26_label_bad), d1 = f9p26_draft(f9p26_label_ok), t2 = f9p26_t2, t3 = f9p26_t3), list(
  f9p_frame("Szkic do przeglądu", "Praktykant oddał drzewo pożaru i wynik roczny. Na oko wszystko się zgadza: bramki są na miejscu, liczby wpisane, rachunek policzony od dołu. Przejdziemy je pięcioma pytaniami recenzenta.",
    f9p_view(tree = "d0", p = f9p26_p_draft, values = c(D = f9p_num(f9p26_d, 4), S = f9p_num(f9p26_s, 4), M = f9p_num(f9p26_m_draft, 4), TOP = f9p_num(f9p26_top_draft, 6))),
    read = sprintf("wynik szkicu: P(TOP) = 0.0004 · %s ≈ %s", f9p_num(f9p26_m_draft, 4), f9p_num(f9p26_top_draft, 6))),
  f9p_frame("1. Zdarzenie szczytowe", "Czy zdarzenie szczytowe jest jednoznaczne? „Pożar w magazynie” nie mówi, w której hali, w jakim czasie ani od kiedy pożar się liczy: czy każde zadymienie, czy dopiero straty. Poprawka: nieopanowany pożar hali 2 w ciągu roku, straty powyżej 100 tys. zł.",
    f9p_view(tree = "d0", p = f9p26_p_draft, mark = "TOP"),
    read = "brakuje: granic systemu, horyzontu i kryterium (definicja 9.1)"),
  f9p_frame("2. Lista przyczyn", "Czego w drzewie brakuje? Instalacja nie gasi także wtedy, gdy zawór po przeglądzie został zamknięty, jak w panelu P17. Brakującego liścia nie zauważy żaden rachunek: wynik jest wtedy zaniżony po cichu. Poprawka: liść Z, P(Z | I) = 0.02.",
    f9p_view(tree = "t2", p = c(f9p26_p_draft, Z = "0.02"), ghost = "Z", mark = "Z"),
    read = "brakujący liść: zawór zamknięty po przeglądzie (Z)"),
  f9p_frame("3. Niezależność", "Gdzie założono niezależność? Brak prądu czujki i brak prądu pompy to dwa liście z osobnymi liczbami, więc rachunek traktuje je jak niezależne. Obie biorą prąd z tej samej rozdzielnicy: to jedno zdarzenie. Poprawka: jeden liść C, jak w panelu P14.",
    f9p_view(tree = "t2", p = c(f9p26_p_draft, Z = "0.02"), mark = c("C1", "C2")),
    read = "C₁ i C₂ to ta sama rozdzielnica: jeden liść C zamiast dwóch"),
  f9p_frame("4. Jednostki i horyzonty", "Czy jednostki są zgodne? P(I) = 0.0004 pochodzi z raportu miesięcznego, a wynik podano jako roczny. Prawdopodobieństwa barier dotyczą jednego zapłonu, więc horyzont całego wyniku wyznacza P(I). Poprawka: P(I) = 0.005 na rok.",
    f9p_view(tree = "t3", p = replace(f9p26_p_ok, "I", "0.0004 / mies."), mark = "I"),
    read = "0.0004 na miesiąc · 12 ≈ 0.005 na rok"),
  f9p_frame("5. Dane", "Które liczby są niepewne? P(D₀ | I) = 0.05 wzięto z karty katalogowej czujki, czyli z warunków testowych. Raporty z pożarów dają od 0.02 do 0.10, jak w panelu P18. Poprawka: przedział zamiast jednej liczby i wynik jako przedział.",
    f9p_view(tree = "t3", p = replace(f9p26_p_ok, "D0", "0.02–0.10"), mark = "D0"),
    read = "P(D₀ | I) od 0.02 do 0.10 zamiast 0.05"),
  f9p_frame("Po przeglądzie", sprintf("Te same bramki AND i OR co w szkicu, a wynik około %.0f razy większy. Żaden z pięciu błędów nie był błędem rachunkowym: każdy siedział w opisie, w liście przyczyn albo w danych.", f9p26_top_ok / f9p26_top_draft),
    f9p_view(tree = "t3", p = f9p26_p_ok, values = c(S = f9p_num(f9p26_sz, 4), M = f9p_num(f9p26_m(f9p_d), 4), TOP = f9p_num(f9p26_top_ok, 5))),
    read = sprintf("P(TOP) ≈ %s na rok (przedział %s–%s) zamiast %s", f9p_num(f9p26_top_ok, 5), f9p_num(f9p26_lo, 5), f9p_num(f9p26_hi, 5), f9p_num(f9p26_top_draft, 6)))
))
