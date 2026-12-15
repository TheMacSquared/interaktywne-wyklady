# Studia przypadków (rozdział 8): trzy drzewa spoza Bananpolu.
#   P21 — That’s a Lot of Nuts: jeden czujnik w dwóch barierach (powtórzone zdarzenie)
#   P22 — szpital: niewłaściwy lek (przekroje i istotność)
#   P23 — baza paliw: przelanie zbiornika (dane w liściach; wzorowane na Buncefield 2005)
# Liczby są ilustracyjne; wszystkie wyniki liczone tutaj, nie przepisane.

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

f9p_21_ui <- f9p_tree_ui("P21", "przypadek", "That’s a Lot of Nuts: powtórzony czujnik",
  trees = list(main = f9p21_tree, one = f9p21_tree1), list(
  f9p_frame("Drzewo", "Skażona partia trafia do sklepów, gdy skażenie wejdzie do produkcji, prażenie go nie zabije i kontrola końcowa je przepuści. Kontrola ma dwa ogniwa: dziennik temperatur HACCP i badanie laboratoryjne próbki.",
    f9p_view(p = f9p21_p),
    read = "prawdopodobieństwa na jedną partię"),
  f9p_frame("Jeden czujnik", "Ten sam czujnik X steruje piecem i zapisuje dziennik. Gdy zawyża odczyt, piec grzeje za słabo, a dziennik pokazuje poprawną temperaturę: jedno zdarzenie przechodzi przez dwie bariery naraz.",
    f9p_view(p = f9p21_p, lit = "X", mark = c("X1", "X2")),
    read = "TOP = (A ∪ W) ∩ L ∩ (X ∪ (N ∩ R))"),
  f9p_frame("Przekroje", sprintf("Minimalne przekroje mają rząd 3 albo 4. Dwa przekroje z czujnikiem dają %.0f%% ryzyka; pozostałe wymagają naraz złej nastawy i pominiętego przeglądu.", 100 * f9p21_share_x),
    f9p_view(p = f9p21_p, mark = c("X1", "X2", "L")),
    read = "{A, X, L}; {W, X, L}; {A, N, R, L}; {W, N, R, L}"),
  f9p_frame("Drzewo z jednym czujnikiem", sprintf("Ten sam warunek można narysować tak, żeby czujnik występował raz: prażenie jest za słabe i nikt tego nie widzi, gdy zawyża czujnik albo gdy jednocześnie nastawa jest za niska i przegląd pominięty. W takim drzewie rachunek bramka po bramce jest dokładny. Przy %d partiach rocznie to skażona partia w sklepie raz na około %s lat.",
      f9p21_batches, format(round(1 / (f9p21_batches * f9p21_right), -1), big.mark = " ")),
    f9p_view(tree = "one", p = f9p21_p, mark = "X", values = c(G1 = f9p_num(f9p21_s, 5), G6 = f9p_num(f9p21_pv[["N"]] * f9p21_pv[["R"]], 4),
      G5 = f9p_num(with(as.list(f9p21_pv), risk_gate_or(c(X, N * R))), 5), TOP = f9p_num(f9p21_right, 7))),
    read = sprintf("P(TOP) = %s · %s · 0.3 ≈ %s na partię", f9p_num(f9p21_s, 5),
      f9p_num(with(as.list(f9p21_pv), risk_gate_or(c(X, N * R))), 5), f9p_num(f9p21_right, 7)))
))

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

f9p_22_ui <- f9p_tree_ui("P22", "przypadek", "Szpital: ranking przyczyn podania złego leku",
  trees = list(main = f9p22_tree), list(
  f9p_frame("Drzewo", "Niewłaściwy lek może powstać w trzech miejscach: przy zleceniu, w aptece szpitalnej i przy łóżku pacjenta. Każdy błąd ma swoją barierę: zlecenie sprawdza farmaceuta, a wydanie i podanie skaner kodów kreskowych.",
    f9p_view(p = f9p22_p),
    read = "prawdopodobieństwa na jedno podanie leku"),
  f9p_frame("Przekroje", "Skaner K jest w dwóch przekrojach, więc wygląda na najważniejszą barierę. Błędu zlecenia jednak nie widzi: lek na wózku zgadza się ze zleceniem, tylko zlecenie jest złe.",
    f9p_view(p = f9p22_p, lit = "K", mark = c("K1", "K2")),
    read = "{E₁, F}; {E₂, K}; {E₃, K}"),
  f9p_frame("Udziały", sprintf("Przekrój {E₁, F} daje %.0f%% ryzyka, oba przekroje ze skanerem razem %.0f%%. Na 10 000 podań to około %s pomyłek.",
      100 * f9p22_share_f, 100 * (1 - f9p22_share_f), f9p_num(10000 * f9p22_right, 1)),
    f9p_view(p = f9p22_p, mark = c("E1", "F"), values = c(B1 = f9p_num(f9p22_cuts[["E1F"]], 5), B2 = f9p_num(f9p22_cuts[["E2K"]], 5), B3 = f9p_num(f9p22_cuts[["E3K"]], 5), TOP = f9p_num(f9p22_right, 5))),
    read = sprintf("P(TOP) = %s na podanie", f9p_num(f9p22_right, 5))),
  f9p_frame("Co poprawić", "Budżet starcza na jedną zmianę: wsparcie farmaceuty (system sprawdzający dawki i interakcje) albo pilnowanie skanowania. Każda zmiana zmniejsza o połowę prawdopodobieństwo jednej bariery.",
    f9p_view(p = f9p22_p, mark = c("F", "K1", "K2")),
    read = sprintf("P(F) o połowę: %s (−%d%%); P(K) o połowę: %s (−%d%%)",
      f9p_num(f9p22_half_f, 5), f9p22_drop(f9p22_half_f), f9p_num(f9p22_half_k, 5), f9p22_drop(f9p22_half_k)))
))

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

f9p_23_ui <- f9p_tree_ui("P23", "przypadek", "Baza paliw: drzewo wielopoziomowe",
  trees = list(main = f9p23_tree), list(
  f9p_frame("Drzewo", "To drzewo rośnie w głąb: każda bramka pyta „dlaczego?” o poziom niżej. Zbiornik przelewa się, gdy dostawa jest większa niż wolne miejsce, a napełnianie trwa dalej. Trwa, gdy nie przerwie go ani operator, ani wyłącznik wysokiego poziomu; operator nie przerywa, bo nie patrzy albo wskaźnik pokazuje za mało; wyłącznik nie odcina, bo jest uszkodzony albo po teście został zablokowany.",
    f9p_view(p = vapply(f9p23_pv, f9p_num, "")),
    read = "prawdopodobieństwa na jedno napełnienie"),
  f9p_frame("Przekroje", sprintf("Pięć poziomów bramek spłaszcza się do sześciu przekrojów rzędu 3 i 4, każdy z błędnym planem dostawy. Suma przekrojów to %s wobec dokładnego %s: przybliżenie rzadkich zdarzeń wystarcza. Przy %d napełnieniach rocznie to przelanie raz na około %s lat.",
      f9p_num(f9p23_sum(f9p23_pv), 8), f9p_num(f9p23_right, 8), f9p23_fills, f9p23_years(f9p23_right)),
    f9p_view(p = vapply(f9p23_pv, f9p_num, ""), values = f9p23_vals(f9p23_pv)),
    read = "{N, O, H}; {N, G, H}; {N, K, H}; {N, O, T, Z}; {N, G, T, Z}; {N, K, T, Z}"),
  f9p_frame("Dane z eksploatacji", sprintf("W Buncefield wskaźnik poziomu zacinał się wielokrotnie w miesiącach przed wypadkiem. Przy P(G) = 0.1 zamiast 0.001 wynik rośnie około %.0f razy: przelanie raz na około %s lat. Struktura drzewa się nie zmieniła, zmieniła się jedna liczba w liściu.",
      f9p23_right2 / f9p23_right, f9p23_years(f9p23_right2)),
    f9p_view(p = vapply(f9p23_pv2, f9p_num, ""), values = f9p23_vals(f9p23_pv2), mark = "G"),
    read = sprintf("P(TOP): %s → %s na napełnienie", f9p_num(f9p23_right, 8), f9p_num(f9p23_right2, 8)))
))
