# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Całka oznaczona", list(

  list(title = "Od sumy do całki", flow = list(
    "Licznik kilometrów się zepsuł, ale prędkościomierz działa. Co minutę zapisujesz prędkość. Jaką drogę przejechał samochód?",
    lc_draft_widget("Scena", "Droga z prędkości",
      see    = "Zapisy prędkości jako słupki i szacowana droga.",
      action = "zapisuje prędkość co 10 minut, co 5 minut i co minutę.",
      point  = "Droga to suma prędkości razy czas, a częstsze zapisy dają lepszy wynik."),
    "Ten sam prostokąt może oznaczać drogę, energię albo wodę.",
    lc_draft_widget("Galeria", "Co znaczy prostokąt", weight = "A",
      see    = "Jeden prostokąt w trzech sytuacjach: km/h razy h, kW razy h, litry na minutę razy minuty.",
      point  = "Jednostka pola mówi, co właściwie zostało zsumowane."),
    "Każdy słupek to prostokąt, więc droga jest polem pod wykresem prędkości.",
    lc_draft_widget("Piaskownica", "Coraz węższe prostokąty",
      see    = "Wykres funkcji z prostokątami dolnymi i górnymi oraz ich sumy.",
      action = "zwiększa liczbę prostokątów.",
      point  = "Suma dolna i górna schodzą się do jednej liczby."),
    lc_draft_formal("Suma Riemanna \\(\\sum f(\\xi_i)\\Delta x_i\\) i całka oznaczona \\(\\int_a^b f(x)\\,dx\\) jako jej granica. Liniowość i addytywność względem przedziału."),
    "Pole można też oszacować zupełnie inaczej: rzucając punkty na ślepo.",
    lc_draft_widget("Symulacja", "Losowe punkty", weight = "B",
      see    = "Losowe punkty w prostokącie i odsetek tych, które trafiły pod wykres.",
      point  = "Pole można oszacować bez całkowania, a dokładność rośnie z liczbą punktów, choć powoli."),
    "Czy suma dolna i górna zawsze się zejdą?",
    lc_draft_widget("Piaskownica", "Sumy, które się nie spotkają", weight = "B", moment = "przypadek brzegowy",
      see    = "Funkcja równa 1 dla liczb wymiernych i 0 dla pozostałych, z sumą dolną i górną.",
      point  = "Bywa, że obie sumy nigdy się nie spotkają i całki Riemanna nie ma.")
  )),

  list(title = "Pole ze znakiem i średnia", flow = list(
    "Panele na dachu w dzień oddają prąd do sieci, a wieczorem dom go pobiera. Jaki jest bilans doby?",
    lc_draft_widget("Scena", "Bilans doby",
      see    = "Wykres mocy w ciągu doby: nad osią oddawanie, pod osią pobór.",
      action = "zmienia pogodę i zużycie, a potem porównuje oba pola.",
      point  = "Całka odejmuje pola pod osią od pól nad osią."),
    "Ten sam bilans można oddać jedną liczbą: stałą mocą, która dałaby taki sam wynik.",
    lc_draft_widget("Piaskownica", "Wyrównaj poziom",
      see    = "Wykres funkcji i pozioma linia, którą można przesuwać.",
      action = "ustawia linię tak, żeby nadmiar nad nią wypełnił braki pod nią.",
      point  = "Średnia to wysokość prostokąta o tym samym polu co obszar pod wykresem."),
    lc_draft_formal("Wartość średnia \\(\\frac{1}{b-a}\\int_a^b f(x)\\,dx\\)."),
    "A gdy pytamy o pole obszaru między dwiema krzywymi?",
    lc_draft_widget("Piaskownica", "Między krzywymi",
      see    = "Dwie krzywe, ich punkty przecięcia i pionowy pasek między nimi.",
      action = "przesuwa pasek i patrzy, która krzywa jest wyżej.",
      point  = "Wysokość paska to różnica funkcji, a w punkcie przecięcia zmienia się kolejność odejmowania."),
    lc_draft_formal("Pole obszaru między krzywymi \\(\\int_a^b |f(x) - g(x)|\\,dx\\).")
  )),

  list(title = "Wzór Newtona–Leibniza", flow = list(
    "Liczenie prostokątów jest żmudne. Zamiast pytać, ile wynosi pole, zapytajmy, jak szybko go przybywa.",
    lc_draft_widget("Piaskownica", "Pole w ruchu",
      see    = "U góry funkcja z polem do punktu x, na dole wykres tego pola.",
      action = "przesuwa prawy koniec i porównuje tempo przyrostu pola z wysokością wykresu.",
      point  = "Pole rośnie tym szybciej, im wyższa jest funkcja w tym miejscu."),
    "Dokładnie tak samo zachowuje się pochodna. Zobaczmy to na jednym cienkim pasku.",
    lc_draft_widget("Pojęcie", "Cienki pasek",
      see    = "Przyrost pola o szerokości h i prostokąt o wysokości f(x).",
      action = "zmniejsza h i obserwuje stosunek obu pól.",
      point  = "Przyrost pola podzielony przez h zbliża się do f(x)."),
    lc_draft_formal("Dla \\(f\\) ciągłej \\(\\left(\\int_a^x f(t)\\,dt\\right)' = f(x)\\), a stąd \\(\\int_a^b f(x)\\,dx = F(b) - F(a)\\), gdzie \\(F' = f\\)."),
    lc_draft_widget("Przykłady", "Dwie wartości zamiast tysiąca prostokątów",
      see    = "Trzy całki, każda policzona sumą prostokątów i wzorem.",
      action = "podaje funkcję pierwotną i odejmuje wartości na końcach.",
      point  = "Całe pole zależy od wartości funkcji pierwotnej tylko w dwóch punktach."),
    "Pochodna i całka zawsze występują w parach.",
    lc_draft_widget("Galeria", "Licznik i prędkościomierz", weight = "A", moment = "domknięcie",
      see    = "Pary: droga i prędkość, zużycie i moc, ilość wody i przepływ. Strzałka w jedną stronę to pochodna, w drugą całka.",
      point  = "Pochodna i całka to ta sama zależność czytana w dwie strony.")
  ))
), sketches = .szkice)
