# Gotowe rozdziały; podmieniają wpisy szkicu w .chapters (modules/szkic.R).

.hero <- function(num, title, lead) {
  lc_chapter_hero(kicker = paste("Rozdział", num, "· Wyznacznik i macierz odwrotna"),
                  num = num, title = title, lead = lead)
}
.plane_ratio <- "3/2"
.plane_height <- "440px"

.chapters[[1]] <- lecture_chapter(lc_draft_id(1), "01", "Wyznacznik jako pole", tagList(
  .hero("01", "Wyznacznik jako pole", "Wyznacznik mówi, ile razy zmienia się pole."),
  lc_p("Kwadrat jednostkowy o polu 1 przekształcony macierzą \\(A\\) staje się
    równoległobokiem. Jego pole to \\(|\\det A|\\), gdzie"),
  lc_formula_box(withMathJax("$$\\det\\begin{bmatrix} a & b \\\\ c & d \\end{bmatrix} = ad - bc$$")),
  lc_p("Znak wyznacznika mówi o orientacji. Gdy \\(\\det A < 0\\), przekształcenie odbija
    figurę jak w lustrze. Gdy \\(\\det A = 0\\), figura zapada się do odcinka albo punktu
    i pole wynosi zero."),
  figure_panel("Ryc. 1.1", title = "Pole równoległoboku",
    lc_sf_figure("al_pole", ratio = .plane_ratio, max_height = .plane_height,
      toolbar = al_matrix_sliders("m5", rbind(c(1.5, 0.5), c(0.5, 1)), title = "Macierz A"),
      selected = "plus",
      notes = list(
        plus  = lc_status(tags$strong("Wyznacznik dodatni."), " Orientacja zachowana, pole równoległoboku wynosi det A."),
        minus = lc_status(tags$strong("Wyznacznik ujemny."), " Figura została odbita (orientacja się odwróciła), ale pole nadal wynosi |det A|."),
        zero  = lc_status(tags$strong("Pole zero."), " Kwadrat zapadł się do odcinka lub punktu.")),
      after = al_live_formula())),
  lc_note("Pytanie", "Ustaw kolumny równoległe (np. drugi wiersz to dwukrotność pierwszego).
    Co dzieje się z polem i dlaczego?"),
  lc_chapter_next("02", "Wyznacznik 3×3: reguła Sarrusa", target_id = lc_draft_id(2))
))

.chapters[[2]] <- lecture_chapter(lc_draft_id(2), "02", "Wyznacznik 3×3: reguła Sarrusa", tagList(
  .hero("02", "Wyznacznik 3×3: reguła Sarrusa",
        "Trzy iloczyny z plusem, trzy z minusem."),
  lc_p("Dla macierzy 3×3 wyznacznik to suma trzech iloczynów wzdłuż przekątnych (z plusem)
    minus suma trzech iloczynów wzdłuż przekątnych przeciwnych (z minusem). Reguła Sarrusa
    pokazuje to schematycznie: dopisz dwie pierwsze kolumny z prawej strony i mnóż po przekątnych."),
  lc_p("Wpisz własne liczby do macierzy. Poniżej widzisz sześć iloczynów i wynik."),
  figure_panel("Ryc. 2.1", title = "Sześć przekątnych",
    lc_sf_figure("al_sarrus", ratio = "2/1", max_height = "300px", legend = TRUE,
      toolbar = al_matrix_input("m7", rbind(c(2, 1, -1), c(-3, -1, 2), c(-2, 1, 2))),
      after = al_live_formula())),
  lc_note("Uwaga", "Reguła Sarrusa działa tylko dla macierzy 3×3. Dla większych macierzy stosuje się
    rozwinięcie Laplace'a albo eliminację Gaussa."),
  lc_note("Pytanie", "Ustaw wiersz drugi jako sumę wierszy pierwszego i trzeciego. Co wychodzi?"),
  lc_chapter_next("03", "Własności wyznacznika", target_id = lc_draft_id(3))
))

.chapters[[5]] <- lecture_chapter(lc_draft_id(5), "05", "Macierz odwrotna 2×2", tagList(
  .hero("05", "Macierz odwrotna 2×2", "Macierz odwrotna cofa działanie macierzy."),
  lc_p("Macierz odwrotna \\(A^{-1}\\) cofa działanie macierzy \\(A\\):
    \\(A^{-1}(A\\vec{x}) = \\vec{x}\\). Dla macierzy 2×2 istnieje wzór:"),
  lc_formula_box(withMathJax("$$A^{-1} = \\frac{1}{ad - bc}\\begin{bmatrix} d & -b \\\\ -c & a \\end{bmatrix}$$")),
  lc_p("Wzór działa tylko wtedy, gdy \\(ad - bc \\neq 0\\). Dlaczego? Jeśli wyznacznik wynosi
    zero, to kwadrat zapada się do odcinka i różne punkty trafiają w to samo miejsce.
    Nie da się wtedy jednoznacznie cofnąć przekształcenia."),
  figure_panel("Ryc. 5.1", title = "Kiedy przekształcenie da się cofnąć",
    lc_sf_figure("al_odwrotna", ratio = .plane_ratio, max_height = .plane_height,
      toolbar = al_matrix_input("m6", rbind(c(2, 1), c(1, 2))),
      notes = list(zero = lc_status(tags$strong("Brak macierzy odwrotnej."), " Wyznacznik wynosi 0.")),
      after = al_live_formula())),
  lc_note("Co warto zauważyć", "Iloczyn \\(A\\cdot A^{-1}\\) daje macierz jednostkową \\(I\\).
    Ustaw wpisy tak, żeby \\(ad - bc\\) wyszło zero, i sprawdź, że odwrotnej nie ma."),
  lc_note("Pytanie", "Dlaczego w wzorze wyznacznik występuje w mianowniku?"),
  lc_chapter_next("06", "Wzory Cramera", target_id = lc_draft_id(6))
))
