# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Układy równań liniowych", list(

  list(title = "Dwie proste", flow = list(
    "Na jednym rachunku są dwie kawy i ciastko, na drugim kawa i dwa ciastka. Czy z samych sum da się odczytać ceny?",
    lc_draft_widget("Scena", "Dwa rachunki",
      see    = "Dwa rachunki z kawiarni i możliwe ceny, które do nich pasują.",
      action = "dobiera ceny, a potem wymienia drugi rachunek na podwojony pierwszy albo na sprzeczny z nim.",
      point  = "Drugi rachunek może ustalić ceny, nic nie wnieść albo wykluczyć wszystkie."),
    "Każdy rachunek to prosta złożona z par cen, które do niego pasują.",
    lc_draft_widget("Piaskownica", "Dwie proste",
      see    = "Dwie proste i ich równania.",
      action = "zmienia współczynniki, aż proste się przetną, będą równoległe albo się pokryją.",
      point  = "Liczbę rozwiązań widać z położenia prostych."),
    lc_draft_formal("Układ równań liniowych: oznaczony, nieoznaczony i sprzeczny.")
  )),

  list(title = "Eliminacja Gaussa", flow = list(
    "Układ rozwiązuje się przez upraszczanie. Trzeba tylko pilnować, żeby rozwiązanie przy tym nie uciekło.",
    lc_draft_widget("Pojęcie", "Proste się obracają, punkt stoi",
      see    = "Układ dwóch równań w zapisie macierzowym, a obok dwie proste.",
      action = "wykonuje kolejne operacje na wierszach.",
      point  = "Proste się zmieniają, ale ich punkt przecięcia zostaje w miejscu."),
    lc_draft_formal("Macierz układu, macierz rozszerzona i operacje elementarne na wierszach."),
    "Które operacje na wierszach są bezpieczne?",
    lc_draft_widget("Galeria", "Dozwolone i zakazane ruchy", weight = "A", moment = "przypadek brzegowy",
      see    = "Trzy dozwolone ruchy na wierszach i jeden zakazany: pomnożenie wiersza przez zero.",
      point  = "Dozwolony jest tylko ruch, który da się cofnąć."),
    "Rysunek działa dla dwóch niewiadomych, a operacje na wierszach dla dowolnej ich liczby.",
    lc_draft_widget("Przykłady", "Trzy zakończenia",
      see    = "Trzy układy 3×3 doprowadzone do postaci schodkowej.",
      action = "wybiera kolejną operację i odczytuje ostatni wiersz.",
      point  = "Ostatni wiersz mówi, czy rozwiązanie jest jedno, czy jest ich wiele, czy nie ma żadnego.")
  )),

  list(title = "Wektory i kombinacje liniowe", flow = list(
    "Masz dwie gotowe mieszanki orzechów i zamówienie na trzecią, o podanym składzie. Czy da się ją z nich zrobić?",
    lc_draft_widget("Scena", "Trzecia mieszanka",
      see    = "Dwie mieszanki, waga i skład zamówienia.",
      action = "dosypuje porcje obu mieszanek i porównuje skład.",
      point  = "Nie każde zamówienie da się złożyć z tego, co jest na półce."),
    "Skład mieszanki to wektor, a dosypywanie porcji to mnożenie przez liczbę i dodawanie.",
    lc_draft_widget("Piaskownica", "Złóż wektor z dwóch innych",
      see    = "Dwie strzałki, cel i łamana z ich wielokrotności.",
      action = "zmienia oba współczynniki, a potem ustawia strzałki równolegle.",
      point  = "Dwie strzałki o różnych kierunkach sięgają całej płaszczyzny, a równoległe tylko jednej prostej."),
    lc_draft_formal("Kombinacja liniowa \\(\\alpha\\vec{u} + \\beta\\vec{v}\\) i liniowa niezależność."),
    "Czy trzecia strzałka na płaszczyźnie może wnieść coś nowego?",
    lc_draft_widget("Piaskownica", "Trzecia strzałka", weight = "B", moment = "przypadek brzegowy",
      see    = "Trzy strzałki na płaszczyźnie i próba ustawienia ich tak, by żadna nie wynikała z pozostałych.",
      point  = "Na płaszczyźnie trzecia strzałka zawsze jest zbędna.")
  )),

  list(title = "Rząd macierzy", flow = list(
    "Trzech świadków składa zeznania. Trzeci mówi tylko to, co wynika z dwóch pierwszych. Ile naprawdę wiemy?",
    lc_draft_widget("Scena", "Trzech świadków",
      see    = "Trzy zeznania zapisane jako równania i zbiór możliwości, które po nich zostają.",
      action = "dopuszcza kolejnych świadków i zmienia trzecie zeznanie.",
      point  = "Liczy się liczba niezależnych informacji, a nie liczba równań."),
    "Przy większej macierzy trudno od razu zauważyć, które wiersze coś wnoszą. Pokazuje to schodkowanie.",
    lc_draft_widget("Przykłady", "Schodki",
      see    = "Trzy macierze sprowadzane do postaci schodkowej.",
      action = "przewiduje rząd, wykonuje kroki i liczy niezerowe wiersze.",
      point  = "Rząd to liczba wierszy, które zostają po schodkowaniu."),
    "Jest też druga droga, bez zmieniania macierzy.",
    lc_draft_widget("Pojęcie", "Okno na minor",
      see    = "Macierz i ruchome okno, które wycina z niej mniejszy kwadrat.",
      action = "szuka największego okna o niezerowym wyznaczniku.",
      point  = "Rząd to rozmiar największego niezerowego minora."),
    lc_draft_formal("\\(\\mathrm{rz}\\,A\\) jako liczba liniowo niezależnych wierszy, równa liczbie liniowo niezależnych kolumn. Wyznaczniki dokładniej w wykładzie 07.")
  )),

  list(title = "Twierdzenie Kroneckera–Capellego", flow = list(
    "Wróćmy do mieszanek. Pytanie „czy układ ma rozwiązanie” to pytanie, czy zamówienie da się złożyć z kolumn macierzy.",
    lc_draft_widget("Piaskownica", "Czy cel jest w zasięgu?",
      see    = "Kolumny macierzy, płaszczyzna lub prosta, którą rozpinają, i wektor b.",
      action = "przesuwa b, żeby trafił w zasięg kolumn albo z niego wypadł.",
      point  = "Układ ma rozwiązanie wtedy, gdy b nie wnosi nowego kierunku."),
    "„Nie wnosi nowego kierunku” znaczy tyle, że po dopisaniu b rząd się nie zmienia.",
    lc_draft_formal("Układ \\(A\\vec{x} = \\vec{b}\\) ma rozwiązanie wtedy i tylko wtedy, gdy \\(\\mathrm{rz}\\,A = \\mathrm{rz}\\,[A|b]\\). Rozwiązania zależą wtedy od \\(n - \\mathrm{rz}\\,A\\) parametrów."),
    lc_draft_widget("Galeria", "Trzy przypadki w języku rzędu",
      see    = "Proste przecinające się, równoległe i pokrywające się, a przy każdej parze dwa rzędy.",
      action = "dopasowuje rzędy do rysunku.",
      point  = "Dwie liczby zastępują oglądanie rysunku, także tam, gdzie narysować się nie da."),
    "Prawdziwe pomiary mają błędy. Co się stanie, gdy równań jest więcej niż niewiadomych?",
    lc_draft_widget("Scena", "Trzy pomiary", weight = "A", moment = "przypadek brzegowy",
      see    = "Trzy pomiary tego samego położenia: trzy proste, które prawie się przecinają.",
      point  = "Nadmiar niedokładnych danych zwykle daje układ sprzeczny. Zamiast rozwiązania szuka się wtedy najlepszego przybliżenia (wykład 09).")
  )),

  list(title = "Fundamentalny układ rozwiązań", flow = list(
    "Na sieci ulic zmierzono, ile aut wjeżdża i wyjeżdża. Ruchu na poszczególnych odcinkach nie da się z tego ustalić jednoznacznie. Czego dokładnie nie wiemy?",
    lc_draft_widget("Scena", "Auta w kółko",
      see    = "Mała sieć jednokierunkowych ulic z liczbą aut na wjazdach, wyjazdach i odcinkach.",
      action = "dodaje auta krążące wokół kwartału i sprawdza bilans na skrzyżowaniach.",
      point  = "Do każdego rozwiązania można dołożyć ruch w kółko, bo nie zmienia on żadnego pomiaru."),
    "Ruch w kółko to rozwiązanie układu z samymi zerami po prawej stronie.",
    lc_draft_widget("Piaskownica", "Prosta rozwiązań i jej przesunięcie",
      see    = "Prosta rozwiązań układu jednorodnego i równoległa do niej prosta rozwiązań całego układu.",
      action = "zmienia prawą stronę i przesuwa punkt wzdłuż prostej.",
      point  = "Wszystkie rozwiązania to jedno znalezione plus rozwiązania układu jednorodnego."),
    lc_draft_formal("Układ jednorodny \\(A\\vec{x} = \\vec{0}\\), baza jego rozwiązań złożona z \\(n - \\mathrm{rz}\\,A\\) wektorów oraz \\(\\vec{x} = \\vec{x}_s + \\vec{x}_j\\)."),
    lc_draft_widget("Przykłady", "Od schodków do bazy",
      see    = "Postać schodkowa układu z zaznaczonymi zmiennymi swobodnymi.",
      action = "podstawia za jedną zmienną swobodną jedynkę, a za pozostałe zera.",
      point  = "Każda zmienna swobodna daje jeden wektor bazy."),
    "Cały wykład mieści się w jednej drodze.",
    lc_draft_widget("Pojęcie", "Od układu do odpowiedzi", weight = "B", moment = "domknięcie",
      see    = "Droga jednego układu: macierz, schodki, dwa rzędy, parametry, zapis rozwiązania.",
      point  = "Jedna procedura odpowiada na wszystkie pytania z tego wykładu.")
  ))
), sketches = .szkice)
