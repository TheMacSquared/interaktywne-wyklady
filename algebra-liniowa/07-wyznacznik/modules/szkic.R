# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.plane_ratio <- "3/2"
.plane_height <- "440px"

.chapters <- lc_draft_chapters("Wyznacznik i macierz odwrotna", list(

  list(title = "Wyznacznik jako pole", flow = list(
    "Drukarnia liczy farbę od pola. Zdjęcie zostało przekształcone macierzą. Ile razy więcej farby potrzeba?",
    lc_draft_widget("Piaskownica", "Pole równoległoboku",
      point  = "Wyznacznik mówi, ile razy zmienia się pole, a jego znak, czy obraz został odbity.",
      figure = lc_sf_figure("al_pole", ratio = .plane_ratio, max_height = .plane_height,
        toolbar = al_matrix_sliders("m5", rbind(c(1.5, 0.5), c(0.5, 1)), title = "Macierz A"),
        selected = "plus",
        notes = list(
          plus  = lc_status("Wyznacznik dodatni: orientacja zachowana, pole wynosi det A."),
          minus = lc_status("Wyznacznik ujemny: figura odbita, pole wynosi |det A|."),
          zero  = lc_status("Pole zero: kwadrat zapadł się do odcinka lub punktu.")),
        after = al_live_formula())),
    "Liczba na rysunku zawsze zgadza się z prostym wzorem. Skąd on się bierze?",
    lc_draft_widget("Pojęcie", "Skąd ad − bc",
      see    = "Równoległobok wpisany w prostokąt i kawałki, które trzeba odciąć.",
      action = "przesuwa odcięte kawałki, aż zostanie sama różnica dwóch prostokątów.",
      point  = "Wzór na wyznacznik to rachunek na polach."),
    lc_draft_formal("\\(\\det\\begin{bmatrix} a & b \\\\ c & d \\end{bmatrix} = ad - bc\\), pole to \\(|\\det A|\\), a znak opisuje orientację.")
  )),

  list(title = "Wyznacznik 3×3 i większy", flow = list(
    "W przestrzeni pytanie brzmi tak samo, tylko zamiast pola jest objętość.",
    lc_draft_widget("Piaskownica", "Pochylone pudełko",
      see    = "Równoległościan rozpięty na trzech wektorach i jego objętość.",
      action = "przesuwa trzeci wektor, aż wpadnie w płaszczyznę dwóch pierwszych.",
      point  = "Wyznacznik zeruje się wtedy, gdy trzeci wektor nie wychodzi poza płaszczyznę pozostałych.",
      similar = "algebra 08, „Podstawa razy wysokość”"),
    "Do obliczenia objętości wystarczy sześć iloczynów.",
    lc_draft_widget("Pojęcie", "Sześć przekątnych",
      point  = "Trzy iloczyny z plusem i trzy z minusem dają wyznacznik 3×3.",
      figure = lc_sf_figure("al_sarrus", ratio = "2/1", max_height = "300px", legend = TRUE,
        toolbar = al_matrix_input("m7", rbind(c(2, 1, -1), c(-3, -1, 2), c(-2, 1, 2))),
        after = al_live_formula())),
    "Ten schemat działa tylko dla macierzy 3×3. Większy wyznacznik trzeba rozłożyć na mniejsze.",
    lc_draft_widget("Pojęcie", "Rozwinięcie wzdłuż wiersza",
      see    = "Macierz 4×4, wybrany wiersz lub kolumna i mniejsze wyznaczniki, które z niego powstają.",
      action = "wybiera wiersz albo kolumnę i patrzy, ile składników zostaje.",
      point  = "Opłaca się rozwijać tam, gdzie jest najwięcej zer."),
    lc_draft_formal("Reguła Sarrusa dla macierzy 3×3 i rozwinięcie Laplace’a dla dowolnego stopnia.")
  )),

  list(title = "Własności wyznacznika", flow = list(
    "Połóż talię kart na stole i pochyl ją dłonią. Kształt boku się zmienia. A pole?",
    lc_draft_widget("Scena", "Pochylona talia",
      see    = "Talia kart widziana z boku: prostokąt, który staje się równoległobokiem.",
      action = "pochyla talię i porównuje podstawę, wysokość i pole.",
      point  = "Pochylenie nie zmienia pola, bo podstawa i wysokość zostają takie same."),
    "Pochylenie talii to dokładnie ta operacja, którą wykonuje się w eliminacji Gaussa.",
    lc_draft_widget("Galeria", "Trzy operacje na wierszach",
      see    = "Równoległobok po zamianie wierszy, po pomnożeniu wiersza przez liczbę i po dodaniu wielokrotności drugiego wiersza.",
      action = "typuje, jak zmieni się wyznacznik, i sprawdza na rysunku.",
      point  = "Zamiana zmienia znak, mnożenie skaluje, a dodanie wielokrotności nie zmienia niczego."),
    lc_draft_formal("Wpływ operacji elementarnych na \\(\\det A\\). Wyznacznik macierzy trójkątnej to iloczyn wyrazów na przekątnej, więc duże wyznaczniki liczy się eliminacją."),
    "Oba sposoby dają ten sam wynik. Sprawdźmy, ile kosztują.",
    lc_draft_widget("Pojęcie", "Wyścig rachunków", weight = "B",
      see    = "Dwa liczniki działań dla macierzy od 3×3 do 20×20: pełne rozwinięcie i eliminacja.",
      point  = "Wzór dobry na kartce jest bezużyteczny dla dużych macierzy, a eliminacja nie.")
  )),

  list(title = "Twierdzenie Cauchy’ego", flow = list(
    "Jeden filtr powiększa pole dwa razy, drugi trzy razy. Co się stanie po użyciu obu?",
    lc_draft_widget("Piaskownica", "Dwa kroki, dwie skale",
      see    = "Figura na starcie, po pierwszym przekształceniu i po drugim, a pod każdą jej pole.",
      action = "zmienia obie macierze i kolejność.",
      point  = "Skale pól się mnożą, a kolejność nie wpływa na końcowe pole."),
    lc_draft_formal("\\(\\det(AB) = \\det A \\cdot \\det B\\)."),
    "Znaki wyznaczników też się mnożą.",
    lc_draft_widget("Galeria", "Dwa lustra", weight = "B",
      see    = "Litera F po jednym odbiciu w lustrze i po dwóch.",
      point  = "Dwa odbicia znoszą zmianę orientacji, tak jak minus razy minus."),
    "Z tego jednego wzoru wynika kilka następnych.",
    lc_draft_widget("Przykłady", "Wnioski z jednego wzoru",
      see    = "Cztery wyrażenia: \\(\\det(A^2)\\), \\(\\det(A^{-1})\\), \\(\\det(2A)\\) i \\(\\det(A+B)\\), każde obok rysunku pola.",
      action = "przewiduje wynik i sprawdza go na rysunku.",
      point  = "Skale można mnożyć i odwracać, ale dla sumy macierzy takiego wzoru nie ma.")
  )),

  list(title = "Macierz odwrotna i równania macierzowe", flow = list(
    "Zdjęcie zostało zniekształcone znaną macierzą. Czy da się je przywrócić?",
    lc_draft_widget("Piaskownica", "Przekształcenie i jego cofnięcie",
      point  = "Macierz odwrotna cofa przekształcenie, o ile wyznacznik nie jest zerem.",
      figure = lc_sf_figure("al_odwrotna", ratio = .plane_ratio, max_height = .plane_height,
        toolbar = al_matrix_input("m6", rbind(c(2, 1), c(1, 2))),
        notes = list(zero = lc_status("Brak macierzy odwrotnej: wyznacznik wynosi 0.")),
        after = al_live_formula())),
    "Dlaczego zero wszystko psuje?",
    lc_draft_widget("Galeria", "Czego nie da się cofnąć",
      see    = "Zdjęcie po obrocie, po ścinaniu i po rzucie na prostą, a pod każdym próba powrotu.",
      action = "wybiera punkt na wyniku i szuka, skąd przyszedł.",
      point  = "Po rzucie wiele punktów trafia w to samo miejsce, więc nie wiadomo, dokąd wrócić."),
    lc_draft_formal("\\(A^{-1}\\) istnieje wtedy i tylko wtedy, gdy \\(\\det A \\neq 0\\), a wtedy \\(AA^{-1} = A^{-1}A = I\\)."),
    "To, czy przekształcenie da się cofnąć, można poznać na wiele sposobów.",
    lc_draft_widget("Pojęcie", "Sześć zdań o jednej macierzy", weight = "A", moment = "domknięcie",
      see    = "Sześć zdań o macierzy: niezerowy wyznacznik, odwracalność, pełny rząd, niezależne kolumny, jedno rozwiązanie dla każdego b, brak zgniatania. Zmiana macierzy gasi je lub zapala razem.",
      point  = "To sześć opisów jednej własności."),
    "Cofanie przydaje się też w równaniach, w których niewiadomą jest cała macierz.",
    lc_draft_widget("Przykłady", "Z której strony mnożyć",
      see    = "Trzy równania: \\(AX = B\\), \\(XA = B\\) i \\(AXB = C\\).",
      action = "wybiera, z której strony pomnożyć przez odwrotność.",
      point  = "Strona mnożenia ma znaczenie, bo mnożenie macierzy nie jest przemienne.")
  )),

  list(title = "Wzory Cramera", flow = list(
    "Czasem nie potrzeba całego rozwiązania układu, tylko jednej niewiadomej. Można ją odczytać z pól.",
    lc_draft_widget("Pojęcie", "Dwa równoległoboki",
      see    = "Równoległobok z kolumn macierzy i drugi, w którym jedną kolumnę zastąpił wektor prawej strony.",
      action = "zmienia prawą stronę i porównuje oba pola.",
      point  = "Niewiadoma to stosunek dwóch pól liczonych ze znakiem."),
    lc_draft_formal("\\(x_i = \\frac{\\det A_i}{\\det A}\\) dla \\(\\det A \\neq 0\\)."),
    "Mianownik nie może być zerem. Co się dzieje, gdy jest od niego tylko trochę większy?",
    lc_draft_widget("Piaskownica", "Mały mianownik",
      see    = "Dwie prawie równoległe proste i ich punkt przecięcia.",
      action = "minimalnie przesuwa jedną z prostych.",
      point  = "Gdy proste są prawie równoległe, drobna zmiana danych przesuwa rozwiązanie bardzo daleko."),
    "A gdy w mianowniku naprawdę stoi zero?",
    lc_draft_widget("Galeria", "Gdy wyznacznik jest zerem", weight = "A", moment = "przypadek brzegowy",
      see    = "Dwa układy z zerowym wyznacznikiem: sprzeczny i o nieskończenie wielu rozwiązaniach.",
      point  = "Przy zerze wzory Cramera milczą, a rozstrzyga rząd.")
  ))
), sketches = .szkice)
