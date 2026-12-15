# Studia przypadków (rozdział 8): trzy drzewa spoza Bananpolu.
#   P21 — That’s a Lot of Nuts: jeden czujnik w dwóch barierach (powtórzone zdarzenie)
#   P22 — szpital: niewłaściwy lek (przekroje i istotność)
#   P23 — baza paliw: przelanie zbiornika (dane w liściach; wzorowane na Buncefield 2005)
# Liczby są ilustracyjne; wszystkie wyniki liczone tutaj, nie przepisane.

# ============================================================================
# EKSPLORATOR DRZEWA BŁĘDÓW (scena „eksplorator”, modules/proto_cs.js)
# ============================================================================
# trees: nazwane zapisy drzewa; variants: nazwy zapisów w kolejności trees;
# p: prawdopodobieństwa zdarzeń bazowych (według ev); per: list(n, what) do
# przeliczenia na lata; mode: tryb na start.

f9p_explorer_modes <- c("Stany" = "stany", "Przekroje" = "przekroje", "Rachunek" = "rachunek",
  "Istotność" = "istotnosc", "Parametry" = "parametry")

f9p_explorer_ui <- function(num, title, trees, variants = names(trees), p, top_name, unit, per = NULL, mode = "przekroje") {
  cfg <- list(trees = trees, variants = lapply(seq_along(trees), function(i) list(key = names(trees)[i], name = variants[i])),
    p = as.list(p), topName = top_name, unit = unit, per = per, mode = mode)
  f9p_scene_ui(num, "piaskownica", title, "eksplorator", cfg,
    tags$div(class = "f9p-nav f9p-ex-nav",
      if (length(trees) > 1) f9p_seg("variant", "Zapis drzewa", stats::setNames(as.character(seq_along(trees) - 1L), variants)),
      f9p_seg("mode", "Pokaż", f9p_explorer_modes, selected = mode)),
    f9p_slider(paste0(tolower(num), "_mult"), "Zmiana P(liścia) w rzędach wielkości (−2: 100 razy mniej; 2: 100 razy więcej)", -2, 2, 0, 0.1),
    f9p_out("stage"), f9p_out("body"),
    lc_caption("Stany: klikane liście. Przekroje: lista minimalnych przekrojów z udziałami. Rachunek: wartości przy bramkach. Istotność: I_B i I_CR każdego liścia. Parametry: zmiana prawdopodobieństwa jednego liścia."))
}

f9p_ex_css <- tags$style(HTML("
  .f9p-ex-nav { display: flex; flex-wrap: wrap; gap: .6em 1.4em; align-items: flex-end; }
  .f9p-ex-row { display: flex; flex-direction: column; gap: .4em; }
  .f9p-ex-side { min-height: 4em; }
  .f9p-ex-cuts { display: grid; grid-template-columns: repeat(auto-fill, minmax(19em, 1fr)); gap: .35em .6em; }
  .f9p-ex-tbl { max-width: 34em; }
  .f9p-ex-cut { position: relative; display: flex; justify-content: space-between; gap: .8em; text-align: left; padding: .35em .6em;
    border: 1.5px solid var(--upwr-rule); border-radius: 4px; background: var(--upwr-surface); cursor: pointer; overflow: hidden; font: inherit; }
  .f9p-ex-cut:hover { border-color: var(--upwr-ink-soft); }
  .f9p-ex-cut.is-sel { border-color: var(--upwr-accent); background: var(--upwr-accent-tint); }
  .f9p-ex-set { font-family: var(--upwr-mono); font-weight: 700; position: relative; z-index: 1; }
  .f9p-ex-p { font-family: var(--upwr-mono); font-size: .9em; position: relative; z-index: 1; }
  .f9p-ex-bar { position: absolute; left: 0; bottom: 0; height: 4px; background: var(--upwr-accent); opacity: .7; }
  .f9p-ex-big { font-weight: 700; font-size: 1.15em; margin: .2em 0 .4em; font-family: var(--upwr-mono); }
  .f9p-ex-big.is-bad { color: var(--upwr-accent); } .f9p-ex-big.is-good { color: var(--upwr-sage); }
  .f9p-ex-hint { font-size: .92em; color: var(--upwr-ink-soft); margin: .2em 0 .5em; }
  .f9p-ex-warn { font-size: .95em; border-left: 3px solid var(--upwr-accent); padding: .2em .6em; background: var(--upwr-accent-tint); }
  .f9p-ex-tbl { width: 100%; font-size: .92em; }
  .f9p-ex-tbl td, .f9p-ex-tbl th { padding: .2em .4em; }
  .f9p-ex-tbl tr.is-sel td { background: var(--upwr-accent-tint); }
  .f9p-ex-ibar { display: inline-block; height: .7em; background: var(--upwr-secondary); margin-right: .4em; vertical-align: middle; max-width: 6em; }
  .f9p-ex-tbl td:last-child { white-space: nowrap; }
"))

# ============================================================================
# P21 — THAT’S A LOT OF NUTS: SKAŻONA PARTIA MASŁA ORZECHOWEGO
# ============================================================================

f9p21_tree <- f9p_gate("TOP", c("Skażona partia", "trafia do sklepów"), "and",
  f9p_gate("G1", c("Skażenie", "w produkcji"), "or",
    f9p_leaf("A", c("Orzechy", "skażone")),
    f9p_leaf("W", c("Skażenie", "na linii")), short = "A ∪ W"),
  f9p_gate("G2", c("Prażenie", "nie zabija"), "or",
    f9p_leaf("X1", c("Czujnik", "zawyża"), sym = "X", ev = "X"),
    f9p_leaf("N", c("Nastawa", "za niska")), short = "X ∪ N"),
  f9p_gate("G3", c("Kontrola", "przepuszcza"), "and",
    f9p_gate("G4", c("Dziennik HACCP", "bez alarmu"), "or",
      f9p_leaf("X2", c("Czujnik", "zawyża"), sym = "X", ev = "X"),
      f9p_leaf("R", c("Przegląd", "pominięty")), short = "X ∪ R"),
    f9p_leaf("L", c("Badanie", "nie wykrywa")), short = "G4 ∩ L"))

# To samo zdarzenie szczytowe narysowane tak, by czujnik X występował raz:
# TOP = (A ∪ W) ∩ (X ∪ (N ∩ R)) ∩ L. Rachunek bramka po bramce jest tu dokładny.
f9p21_tree1 <- f9p_gate("TOP", c("Skażona partia", "trafia do sklepów"), "and",
  f9p_gate("G1", c("Skażenie", "w produkcji"), "or",
    f9p_leaf("A", c("Orzechy", "skażone")),
    f9p_leaf("W", c("Skażenie", "na linii")), short = "A ∪ W"),
  f9p_gate("G5", c("Za słabe prażenie", "niezauważone"), "or",
    f9p_leaf("X", c("Czujnik", "zawyża")),
    f9p_gate("G6", c("Zła nastawa", "i brak przeglądu"), "and",
      f9p_leaf("N", c("Nastawa", "za niska")),
      f9p_leaf("R", c("Przegląd", "pominięty")), short = "N ∩ R"), short = "X ∪ (N ∩ R)"),
  f9p_leaf("L", c("Badanie", "nie wykrywa")))

f9p21_pv <- c(A = 0.01, W = 0.005, X = 0.003, N = 0.002, R = 0.1, L = 0.3)
f9p21_p <- vapply(f9p21_pv, f9p_num, "")
f9p21_s <- with(as.list(f9p21_pv), risk_gate_or(c(A, W)))
f9p21_roast <- with(as.list(f9p21_pv), risk_gate_or(c(X, N)))
f9p21_log <- with(as.list(f9p21_pv), risk_gate_or(c(X, R)))
f9p21_ctrl <- f9p21_log * f9p21_pv[["L"]]
f9p21_naive <- f9p21_s * f9p21_roast * f9p21_ctrl
# Poprawnie: TOP = S ∩ L ∩ (X ∪ (N ∩ R)).
f9p21_right <- with(as.list(f9p21_pv), f9p21_s * L * risk_gate_or(c(X, N * R)))
f9p21_cuts <- with(as.list(f9p21_pv), c(AXL = A * X * L, WXL = W * X * L, ANRL = A * N * R * L, WNRL = W * N * R * L))
f9p21_share_x <- sum(f9p21_cuts[c("AXL", "WXL")]) / sum(f9p21_cuts)
f9p21_batches <- 500

f9p_21_ui <- tagList(f9p_ex_css, f9p_explorer_ui("P21", "That’s a Lot of Nuts: eksplorator drzewa",
  trees = list(main = f9p21_tree, one = f9p21_tree1), variants = c("Czujnik w dwóch gałęziach", "Czujnik raz"),
  p = f9p21_pv, top_name = "Skażona partia w sklepie", unit = "na partię",
  per = list(n = f9p21_batches, what = "partiach")))

# ============================================================================
# P22 — SZPITAL: PACJENT DOSTAJE NIEWŁAŚCIWY LEK
# ============================================================================

f9p22_tree <- f9p_gate("TOP", c("Pacjent dostaje", "niewłaściwy lek"), "or",
  f9p_gate("B1", c("Błąd zlecenia", "przepuszczony"), "and",
    f9p_leaf("E1", c("Lekarz", "źle zleca"), sym = "E₁"),
    f9p_leaf("F", c("Farmaceuta", "nie wyłapuje"))),
  f9p_gate("B2", c("Błąd apteki", "przepuszczony"), "and",
    f9p_leaf("E2", c("Apteka wydaje", "inny lek"), sym = "E₂"),
    f9p_leaf("K1", c("Skan", "pominięty"), sym = "K", ev = "K")),
  f9p_gate("B3", c("Pomyłka", "przy łóżku"), "and",
    f9p_leaf("E3", c("Lek z innej", "szuflady"), sym = "E₃"),
    f9p_leaf("K2", c("Skan", "pominięty"), sym = "K", ev = "K")))

f9p22_pv <- c(E1 = 0.002, F = 0.2, E2 = 0.001, K = 0.05, E3 = 0.003)
f9p22_p <- vapply(f9p22_pv, f9p_num, "")
f9p22_top <- function(v) with(as.list(v), risk_gate_or(c(E1 * F, K * risk_gate_or(c(E2, E3)))))
f9p22_right <- f9p22_top(f9p22_pv)
f9p22_cuts <- with(as.list(f9p22_pv), c(E1F = E1 * F, E2K = E2 * K, E3K = E3 * K))
f9p22_share_f <- f9p22_cuts[["E1F"]] / sum(f9p22_cuts)
f9p22_half_f <- f9p22_top(replace(f9p22_pv, "F", f9p22_pv[["F"]] / 2))
f9p22_half_k <- f9p22_top(replace(f9p22_pv, "K", f9p22_pv[["K"]] / 2))
f9p22_drop <- function(x) round(100 * (f9p22_right - x) / f9p22_right)

f9p_22_ui <- f9p_explorer_ui("P22", "Szpital: eksplorator drzewa",
  trees = list(main = f9p22_tree), p = f9p22_pv, top_name = "Niewłaściwy lek", unit = "na podanie")

# ============================================================================
# P23 — BAZA PALIW: PRZELANIE ZBIORNIKA (wzorowane na Buncefield, 2005)
# ============================================================================

# Drzewo w głąb: pięć poziomów bramek zamiast szerokiego rzędu liści.
f9p23_tree <- f9p_gate("TOP", c("Przelanie zbiornika", "przy napełnianiu"), "and",
  f9p_leaf("N", c("Dostawa większa", "niż wolne miejsce")),
  f9p_gate("T1", c("Napełnianie", "trwa dalej"), "and",
    f9p_gate("T2", c("Operator", "nie przerywa"), "or",
      f9p_leaf("O", c("Operator", "nie patrzy")),
      f9p_gate("T4", c("Wskaźnik pokazuje", "za mało"), "or",
        f9p_leaf("G", c("Pływak", "się zacina")),
        f9p_leaf("K", c("Błąd", "kalibracji")))),
    f9p_gate("T3", c("Wyłącznik", "nie odcina"), "or",
      f9p_leaf("H", c("Wyłącznik", "uszkodzony")),
      f9p_gate("T5", c("Wyłącznik zablokowany", "po teście"), "and",
        f9p_leaf("T", c("Niedawny", "test")),
        f9p_leaf("Z", c("Blokada", "niezdjęta"))))))

f9p23_pv <- c(N = 0.02, O = 0.01, G = 0.001, K = 0.0005, H = 0.01, T = 0.1, Z = 0.05)
f9p23_op <- function(v) with(as.list(v), risk_gate_or(c(O, risk_gate_or(c(G, K)))))
f9p23_sw <- function(v) with(as.list(v), risk_gate_or(c(H, T * Z)))
f9p23_top <- function(v) v[["N"]] * f9p23_op(v) * f9p23_sw(v)
f9p23_sum <- function(v) with(as.list(v), N * (O + G + K) * (H + T * Z))
f9p23_fills <- 300
f9p23_right <- f9p23_top(f9p23_pv)
f9p23_pv2 <- replace(f9p23_pv, "G", 0.1)
f9p23_right2 <- f9p23_top(f9p23_pv2)
f9p23_vals <- function(v) c(T4 = f9p_num(risk_gate_or(v[c("G", "K")]), 5), T2 = f9p_num(f9p23_op(v), 5),
  T5 = f9p_num(v[["T"]] * v[["Z"]], 4), T3 = f9p_num(f9p23_sw(v), 4), T1 = f9p_num(f9p23_op(v) * f9p23_sw(v), 6), TOP = f9p_num(f9p23_top(v), 8))
f9p23_years <- function(x) format(signif(1 / (f9p23_fills * x), 1), big.mark = " ", scientific = FALSE)

f9p_23_ui <- f9p_explorer_ui("P23", "Baza paliw: eksplorator drzewa",
  trees = list(main = f9p23_tree), p = f9p23_pv, top_name = "Przelanie", unit = "na napełnienie",
  per = list(n = f9p23_fills, what = "napełnieniach"))
