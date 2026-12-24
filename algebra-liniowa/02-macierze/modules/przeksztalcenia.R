# Rozdziały 01–04: obraz wektora, kolumny macierzy, składanie, obrót.

.hero <- function(num, title, lead) {
  lc_chapter_hero(kicker = paste("Rozdział", num, "· Macierz jako przekształcenie"),
                  num = num, title = title, lead = lead)
}
.plane_ratio <- "3/2"
.plane_height <- "440px"

ch1_ui <- lecture_chapter("ch-wektor", "01", "Macierz działa na wektor", tagList(
  .hero("01", "Macierz działa na wektor",
        "Macierz to przepis: bierze wektor i zwraca nowy wektor."),
  lc_p("Macierz \\(A\\) bierze wektor \\(\\vec{x}\\) i zwraca nowy wektor \\(A\\vec{x}\\).
    Każdy wiersz daje jedną współrzędną wyniku: pierwszy wiersz to pierwsza
    współrzędna, drugi to druga."),
  lc_p("Zmieniaj wpisy macierzy \\(A\\) i współrzędne \\(\\vec{x}\\). Niebieska strzałka
    to \\(\\vec{x}\\), bordowa to \\(A\\vec{x}\\)."),
  figure_panel("Ryc. 1.1", title = "Wektor i jego obraz",
    lc_sf_figure("al_wektor", ratio = .plane_ratio, max_height = .plane_height,
      toolbar = tagList(
        al_matrix_sliders("m1", rbind(c(2, 1), c(0, 1)), -3, 3, 0.5, title = "Macierz A"),
        tags$div(class = "al-entries", role = "group", `aria-label` = "Wektor x", style = "--al-cols:1",
          tags$div(class = "al-entries-title", "Wektor x"),
          lc_sf_slider("m1_x1", "x₁", -3, 3, 1, 0.5),
          lc_sf_slider("m1_x2", "x₂", -3, 3, 2, 0.5))),
      after = al_live_formula())),
  lc_note("Co warto zauważyć", "Szara siatka pokazuje, jak macierz przekształca całą płaszczyznę.
    Linie proste pozostają proste, a punkt zero zostaje w miejscu."),
  lc_note("Pytanie", "Ustaw macierz tak, żeby \\(A\\vec{x} = \\vec{0}\\) dla \\(\\vec{x} \\neq \\vec{0}\\).
    Co wtedy dzieje się z siatką?"),
  lc_chapter_next("02", "Siatka i kolumny macierzy", target_id = "ch-kolumny")
))

ch2_ui <- lecture_chapter("ch-kolumny", "02", "Siatka i kolumny macierzy", tagList(
  .hero("02", "Siatka i kolumny macierzy", "Kolumny macierzy to obrazy wektorów bazowych."),
  lc_p("Pierwsza kolumna to obraz \\(\\vec{e}_1 = (1,0)\\), druga to obraz
    \\(\\vec{e}_2 = (0,1)\\). Całe przekształcenie wynika z tych dwóch kolumn."),
  lc_p("Fioletowy kwadrat ma wierzchołki w punktach (0,0), (1,0), (1,1), (0,1).
    Po przekształceniu staje się równoległobokiem. Niebieska strzałka to pierwsza
    kolumna, bordowa to druga."),
  figure_panel("Ryc. 2.1", title = "Obraz kwadratu jednostkowego",
    lc_sf_figure("al_kolumny", ratio = .plane_ratio, max_height = .plane_height,
      toolbar = al_matrix_sliders("m2", rbind(c(1, 1), c(0, 1)), title = "Macierz A"),
      after = al_live_formula())),
  lc_note("Co warto zauważyć", "Pole kwadratu zmienia się ze względu na wpisy macierzy.
    Jeśli kolumny są równoległe, kwadrat zapada się do odcinka."),
  lc_note("Pytanie", "Ustaw \\(a_{21} = 0\\) i \\(a_{12} = 0\\). Dlaczego kwadrat zostaje
    kwadratem (albo prostokątem)?"),
  lc_chapter_next("03", "Składanie przekształceń", target_id = "ch-skladanie")
))

ch3_ui <- lecture_chapter("ch-skladanie", "03", "Składanie przekształceń", tagList(
  .hero("03", "Składanie przekształceń", "Mnożenie macierzy nie jest przemienne."),
  lc_p("Wykonanie najpierw \\(B\\), a potem \\(A\\), to przekształcenie \\(A \\cdot B\\).
    Odwrotna kolejność, \\(B \\cdot A\\), często daje inny wynik."),
  lc_p("Poniżej obie kolejności działają na ten sam kwadrat. Porównaj, gdzie wyląduje."),
  figure_panel("Ryc. 3.1", title = "Dwie kolejności, ten sam kwadrat",
    lc_sf_figure("al_skladanie", charts = 2, pair = TRUE, ratio = "1/1", max_height = .plane_height,
      headings = list("Najpierw B, potem A: A·B", "Najpierw A, potem B: B·A"),
      toolbar = tagList(
        al_matrix_sliders("m3a", rbind(c(1, 1), c(0, 1)), title = "Macierz A"),
        al_matrix_sliders("m3b", rbind(c(0, -1), c(1, 0)), symbol = "b", title = "Macierz B")),
      after = al_live_formula())),
  lc_note("Co warto zauważyć", "Jeśli \\(A\\cdot B = B\\cdot A\\), obie figury się pokrywają.
    Dla większości par macierzy tak nie jest."),
  lc_note("Pytanie", "Ustaw \\(A\\) na obrót i \\(B\\) na ścinanie. Czy wynik zależy od kolejności?"),
  lc_chapter_next("04", "Obrót o kąt", target_id = "ch-obrot")
))

ch4_ui <- lecture_chapter("ch-obrot", "04", "Obrót o kąt", tagList(
  .hero("04", "Obrót o kąt", "Obrót to przekształcenie, które nie zmienia długości wektorów."),
  lc_p("Macierz obrotu o kąt \\(\\theta\\) przeciwnie do ruchu wskazówek zegara ma postać"),
  lc_formula_box(withMathJax("$$R_\\theta = \\begin{bmatrix} \\cos\\theta & -\\sin\\theta \\\\ \\sin\\theta & \\cos\\theta \\end{bmatrix}$$")),
  lc_p("Suwak ustawia kąt. Siatka obraca się jako całość, a kwadrat zachowuje kształt i pole."),
  figure_panel("Ryc. 4.1", title = "Obrót siatki, kwadratu i wektora",
    lc_sf_figure("al_obrot", ratio = .plane_ratio, max_height = .plane_height,
      control = lc_sf_slider("m4_deg", "kąt θ (°)", -180, 180, 30, 5),
      after = al_live_formula())),
  lc_note("Co warto zauważyć", "Długość wektora \\(\\vec{x}\\) i długość \\(R\\vec{x}\\) są takie same,
    bo obrót nie zmienia odległości. Pole kwadratu też się nie zmienia."),
  lc_note("Pytanie", "Dla jakiego kąta obrót nie ma żadnego rzeczywistego wektora własnego,
    czyli żaden wektor nie zostaje na swojej prostej?"),
  lc_chapter_next("05", "Wyznacznik jako pole", target_id = "ch-pole")
))
