# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Działające ryciny są w figures.js; widgety bez `figure` są do zbudowania.

.plane_ratio <- "3/2"
.plane_height <- "440px"

.chapters <- lc_draft_chapters("Macierz jako przekształcenie", list(

  list(title = "Macierz działa na wektor", flow = list(
    "W edytorze grafiki łapiesz zdjęcie za róg i je rozciągasz. Każdy punkt trafia w nowe miejsce,
     a wszystkie według tego samego przepisu.",
    lc_draft_widget("Scena", "Rozciągnij zdjęcie",
      see    = "Zdjęcie na siatce, a na nim jeden zaznaczony punkt: gdzie był i gdzie trafił.",
      action = "ciągnie za róg zdjęcia i zaznacza inne punkty.",
      point  = "Jeden przepis przenosi wszystkie punkty."),
    "Taki przepis można zapisać czterema liczbami. Sprawdźmy go na jednym punkcie: wchodzą dwie
     współrzędne, wychodzą dwie nowe.",
    lc_draft_widget("Piaskownica", "Wektor i jego obraz",
      point  = "Każdy wiersz macierzy daje jedną współrzędną wyniku.",
      figure = lc_sf_figure("al_wektor", ratio = .plane_ratio, max_height = .plane_height,
        toolbar = tagList(
          al_matrix_input("m1", rbind(c(2, 1), c(0, 1))),
          tags$div(class = "al-entries", role = "group", `aria-label` = "Wektor x", style = "--al-cols:1",
            tags$div(class = "al-entries-title", "Wektor x"),
            lc_sf_slider("m1_x1", "x₁", -3, 3, 1, 0.5),
            lc_sf_slider("m1_x2", "x₂", -3, 3, 2, 0.5))),
        after = al_live_formula())),
    lc_draft_formal("Iloczyn macierzy i wektora \\(A\\vec{x}\\), liczony wiersz po wierszu."),
    "Macierz nie musi być kwadratowa. Rysując bryłę na kartce, zamieniasz trzy liczby na dwie.",
    lc_draft_widget("Pojęcie", "Trzy wejścia, dwa wyjścia", weight = "A",
      see    = "Macierz 2×3 jako przyrząd z trzema wejściami i dwoma wyjściami, a obok bryła i jej płaski rysunek.",
      point  = "Rozmiar macierzy mówi, ile liczb wchodzi i ile wychodzi."),
    "Jeden punkt umiemy policzyć. Zdjęcie ma ich miliony. Czy trzeba liczyć każdy osobno?"
  )),

  list(title = "Siatka i kolumny macierzy", flow = list(
    "Nie trzeba. Wystarczy wiedzieć, dokąd trafiają dwie strzałki: jedna w prawo, druga w górę.
     Reszta siatki idzie za nimi.",
    lc_draft_widget("Piaskownica", "Dwie strzałki i kwadrat",
      point  = "Dwie strzałki wyznaczają całe przekształcenie, a ich końce to kolumny macierzy.",
      figure = lc_sf_figure("al_kolumny", ratio = .plane_ratio, max_height = .plane_height,
        toolbar = al_matrix_sliders("m2", rbind(c(1, 1), c(0, 1)), title = "Macierz A"),
        after = al_live_formula())),
    "Skoro kolumny mówią, dokąd idą strzałki, macierz można czytać jak rysunek.",
    lc_draft_widget("Galeria", "Co zrobi ta macierz?",
      see    = "Sześć macierzy i to samo zdjęcie po każdej z nich: rozciągnięcie, odbicie, ścinanie, obrót, rzut na prostą, zero.",
      action = "najpierw zgaduje z kolumn, potem odsłania wynik.",
      point  = "Działanie macierzy widać w jej kolumnach, bez liczenia."),
    lc_draft_formal("Wektory bazowe \\(\\vec{e}_1, \\vec{e}_2\\); kolumny \\(A\\) to \\(A\\vec{e}_1\\) i \\(A\\vec{e}_2\\).")
  )),

  list(title = "Kiedy przekształcenie jest liniowe", flow = list(
    "Telefon ma różne filtry: obrót, pochylenie, przesunięcie, rybie oko. Czy każdy z nich jest jakąś macierzą?",
    lc_draft_widget("Galeria", "Cztery filtry",
      see    = "Ta sama siatka ze zdjęciem po obrocie, ścinaniu, przesunięciu i po filtrze „rybie oko”.",
      action = "typuje, które filtry są macierzami, i sprawdza odpowiedź.",
      point  = "Macierz zostawia zero w miejscu i nie wygina linii siatki. Przesunięcie i rybie oko odpadają."),
    "Rysunek podpowiada, ale nie dowodzi. Potrzebny jest warunek, który da się sprawdzić rachunkiem:
     czy można najpierw dodać wektory, a potem przekształcić, i odwrotnie?",
    lc_draft_widget("Pojęcie", "Dwie drogi do tego samego punktu",
      see    = "Po lewej wektory są dodane, a potem przekształcone. Po prawej przekształcone, a potem dodane.",
      action = "zmienia filtr i patrzy, czy obie drogi kończą się w tym samym punkcie.",
      point  = "Przy filtrze liniowym kolejność nie ma znaczenia, przy przesunięciu drogi się rozchodzą."),
    lc_draft_formal("Operator liniowy: \\(T(\\vec{x}+\\vec{y}) = T\\vec{x}+T\\vec{y}\\) oraz
      \\(T(c\\vec{x}) = c\\,T\\vec{x}\\). Każdy taki operator na płaszczyźnie ma swoją macierz."),
    "Programy graficzne przesuwają jednak obrazy macierzami. Jak to robią?",
    lc_draft_widget("Pojęcie", "Sztuczka z jedynką", weight = "B", moment = "przypadek brzegowy",
      see    = "Przesunięcie zdjęcia zapisane macierzą 3×3 dzięki dopisanej jedynce.",
      point  = "Grafika komputerowa omija zakaz przesuwania, dokładając jeden wymiar.")
  )),

  list(title = "Składanie przekształceń", flow = list(
    "Dwie osoby używają tych samych dwóch filtrów. Jedna najpierw obraca, potem pochyla. Druga odwrotnie.
     Czy dostaną to samo zdjęcie?",
    lc_draft_widget("Piaskownica", "Dwie kolejności, ten sam kwadrat",
      point  = "Kolejność przekształceń zwykle zmienia wynik.",
      figure = lc_sf_figure("al_skladanie", charts = 2, pair = TRUE, ratio = "1/1", max_height = .plane_height,
        headings = list("Najpierw B, potem A: A·B", "Najpierw A, potem B: B·A"),
        toolbar = tagList(
          al_matrix_input("m3a", rbind(c(1, 1), c(0, 1))),
          al_matrix_input("m3b", rbind(c(0, -1), c(1, 0)), name = "B")),
        after = al_live_formula())),
    "Dwa filtry po kolei to znowu jeden filtr, więc ma swoją macierz. Żeby ją znaleźć, wystarczy
     śledzić dwie strzałki z rozdziału 2.",
    lc_draft_widget("Pojęcie", "Kolumna po kolumnie",
      see    = "Strzałka trafia w kolumnę macierzy B, a potem A przenosi ją dalej, do kolumny iloczynu.",
      action = "przechodzi kroki dla pierwszej i drugiej strzałki.",
      point  = "Reguła mnożenia macierzy wynika ze śledzenia dwóch strzałek."),
    lc_draft_formal("Iloczyn macierzy \\(AB\\): najpierw działa \\(B\\), potem \\(A\\). Na ogół \\(AB \\neq BA\\)."),
    "Są jednak pary, przy których kolejność nie gra roli.",
    lc_draft_widget("Galeria", "Kiedy kolejność nie gra roli",
      see    = "Trzy pary: dwa obroty, dwa rozciągnięcia wzdłuż osi, obrót i ścinanie.",
      action = "typuje, w której parze wyniki będą różne.",
      point  = "Przemienność to wyjątek, który ma powód, a nie reguła.")
  )),

  list(title = "Obrót o kąt", flow = list(
    "Prostujesz krzywe zdjęcie. Suwak w telefonie to kąt, a pod nim pracuje macierz.",
    lc_draft_widget("Piaskownica", "Obrót siatki, kwadratu i wektora",
      point  = "Obrót nie zmienia długości ani pól.",
      figure = lc_sf_figure("al_obrot", ratio = .plane_ratio, max_height = .plane_height,
        control = lc_sf_slider("m4_deg", "kąt θ (°)", -180, 180, 30, 5),
        after = al_live_formula())),
    "Skąd w tej macierzy sinus i cosinus? Znowu wystarczą dwie strzałki, tym razem na okręgu.",
    lc_draft_widget("Pojęcie", "Dwie strzałki na okręgu",
      see    = "Okrąg jednostkowy, obie strzałki po obrocie i ich współrzędne zaznaczone na osiach.",
      action = "zmienia kąt i odczytuje współrzędne końców.",
      point  = "Kolumny macierzy obrotu to współrzędne punktów na okręgu."),
    lc_draft_formal("Macierz obrotu \\(R_\\theta = \\begin{bmatrix} \\cos\\theta & -\\sin\\theta \\\\ \\sin\\theta & \\cos\\theta \\end{bmatrix}\\)."),
    "Co się stanie po dwóch obrotach z rzędu?",
    lc_draft_widget("Piaskownica", "Dwa obroty",
      see    = "Strzałka obrócona o kąt α, a potem o kąt β. Obok mnożenie odpowiednich liczb zespolonych.",
      action = "ustawia oba kąty.",
      point  = "Kąty się dodają, tak samo jak przy mnożeniu liczb zespolonych z wykładu 04."),
    "Obrót zachowuje pole figury. Inne macierze je zmieniają. O ile, mówi wyznacznik w wykładzie 07.",
    "Zestawmy poznane przekształcenia i to, co każde z nich zachowuje.",
    lc_draft_widget("Galeria", "Mapa przekształceń", weight = "A", moment = "domknięcie",
      see    = "Mapa: rozciąganie, odbicie, ścinanie, obrót i rzut z informacją, czy zachowują długości, kąty i pola.",
      point  = "Przekształcenia rozpoznaje się po tym, co zostawiają bez zmian.")
  ))
), sketches = .szkice)
