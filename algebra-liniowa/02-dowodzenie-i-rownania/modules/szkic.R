# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Dowodzenie i równania", list(

  list(title = "Po co dowód", flow = list(
    "Weź wzór n² + n + 41. Dla n = 0 daje 41, dla n = 1 daje 43, dla n = 2 daje 47. Same liczby pierwsze. Ile sprawdzeń wystarczy, żeby uwierzyć?",
    lc_draft_widget("Scena", "Czterdzieści trafień z rzędu",
      see    = "Kolejne n, wartość wzoru i znak, czy jest to liczba pierwsza. Obok licznik trafień.",
      action = "sprawdza po jednym n albo od razu dziesięć.",
      point  = "Czterdzieści trafień niczego nie dowodzi, a jedna porażka dla n = 40 wystarcza."),
    "Zanim zaczniemy dowodzić, nazwijmy części, z których składa się twierdzenie.",
    lc_draft_widget("Pojęcie", "Anatomia twierdzenia", weight = "B",
      see    = "Karty: założenie, teza, dowód, kontrprzykład, każda na przykładzie n² + n + 41.",
      point  = "Twierdzenie to obietnica z warunkami, a kontrprzykład ją łamie."),
    "Żeby mieć pewność dla każdego n, potrzebny jest powód, a nie kolejne przykłady.",
    lc_draft_widget("Pojęcie", "Suma liczb nieparzystych",
      see    = "Kwadrat z klocków, do którego dokładane są narożniki po 1, 3, 5, 7 klocków.",
      action = "dokłada kolejne narożniki.",
      point  = "Obraz pokazuje powód, dlaczego suma n kolejnych liczb nieparzystych to zawsze n²."),
    lc_draft_formal("Twierdzenie, założenie, teza, dowód i kontrprzykład.")
  )),

  list(title = "Dowód wprost i nie wprost", flow = list(
    "Czy √2 jest ułamkiem? Nie da się sprawdzić wszystkich ułamków. Można jednak założyć, że jest, i zobaczyć, dokąd to prowadzi.",
    lc_draft_widget("Pojęcie", "Łańcuch do sprzeczności",
      see    = "Ułamek nieskracalny p/q równy √2 i kolejne wnioski: p jest parzyste, q też jest parzyste.",
      action = "odsłania ogniwa i wskazuje to, które kłóci się z początkiem.",
      point  = "Jeśli założenie prowadzi do sprzeczności, było fałszywe."),
    "Dobry dowód powinien się zepsuć tam, gdzie teza jest fałszywa. Sprawdźmy.",
    lc_draft_widget("Pojęcie", "Ten sam dowód dla √4", weight = "A", moment = "przypadek brzegowy",
      see    = "Ten sam łańcuch wniosków uruchomiony dla √4 zamiast √2, z ogniwem, które pęka.",
      point  = "Dobry dowód nie dowodzi za dużo: dla √4 nie da się już wywnioskować, że q jest parzyste."),
    "Droga przez sprzeczność to jedna z trzech.",
    lc_draft_widget("Galeria", "Trzy drogi do tezy",
      see    = "Trzy schematy strzałek od założenia do tezy: wprost, przez kontrapozycję i przez sprzeczność. Każdy z krótkim przykładem.",
      action = "dopasowuje twierdzenie do drogi, która wydaje się najkrótsza.",
      point  = "To samo twierdzenie można atakować z różnych stron, a wybór drogi ułatwia dowód."),
    lc_draft_formal("Dowód wprost, kontrapozycja \\((p \\Rightarrow q) \\Leftrightarrow (\\neg q \\Rightarrow \\neg p)\\) i dowód przez sprzeczność.")
  )),

  list(title = "Indukcja matematyczna", flow = list(
    "Rząd domina ciągnie się bez końca. Co musi być prawdą, żeby upadł każdy klocek?",
    lc_draft_widget("Scena", "Domino",
      see    = "Długi rząd klocków, z którego można jeden wyjąć albo nie popchnąć pierwszego.",
      action = "psuje rząd na różne sposoby i puszcza domino.",
      point  = "Potrzebne są dwie rzeczy: pierwszy klocek upada i każdy przewraca następny."),
    "Tak samo można dowodzić wzorów. Klockami są kolejne liczby n.",
    lc_draft_widget("Pojęcie", "Od n do n + 1",
      see    = "Schodki z klocków o łącznej liczbie 1 + 2 + … + n i dokładana kolumna.",
      action = "dokłada kolumnę i porównuje wzór przed i po.",
      point  = "Krok indukcyjny pokazuje, że wzór dla n pociąga wzór dla n + 1."),
    lc_draft_formal("Zasada indukcji: krok bazowy oraz krok indukcyjny \\(T(n) \\Rightarrow T(n+1)\\)."),
    "A gdyby klocki były ustawione tak, że każdy sięga dalej niż do sąsiada?",
    lc_draft_widget("Scena", "Domino co drugi klocek", weight = "B", moment = "przypadek brzegowy",
      see    = "Domino, w którym każdy klocek omija sąsiada i przewraca dopiero następny za nim.",
      point  = "Długość kroku mówi, ile klocków trzeba popchnąć na początku."),
    "Jeśli brakuje jednego z tych kroków, można „udowodnić” bzdurę.",
    lc_draft_widget("Galeria", "Gdzie pęka dowód",
      see    = "Dwa fałszywe dowody: jeden bez kroku bazowego, drugi z krokiem, który zawodzi przy przejściu od 1 do 2.",
      action = "szuka miejsca, w którym rząd domina ma przerwę.",
      point  = "Oba kroki są konieczne, a przerwa bywa dobrze ukryta.")
  )),

  list(title = "Równania i nierówności", flow = list(
    "Rozwiąż nierówność 1/x < 1. Mnożysz obie strony przez x i dostajesz x > 1. Ale x = −5 też ją spełnia.",
    lc_draft_widget("Piaskownica", "Zgubione rozwiązania",
      see    = "Wykresy obu stron nierówności i zbiór rozwiązań na osi, przed mnożeniem i po nim.",
      action = "wykonuje przekształcenie i porównuje oba zbiory.",
      point  = "Mnożenie przez wyrażenie o nieznanym znaku zmienia zbiór rozwiązań."),
    lc_draft_formal("Dziedzina i przekształcenia równoważne, czyli takie, które nie zmieniają zbioru rozwiązań."),
    "Rozwiązanie można zgubić, ale można też dostać o jedno za dużo.",
    lc_draft_widget("Piaskownica", "Fałszywe rozwiązanie", weight = "A", moment = "przypadek brzegowy",
      see    = "Równanie √x = x − 2 przed podniesieniem do kwadratu i po nim.",
      point  = "Przekształcenie może też dodać rozwiązania: x = 1 jest fałszywe, a x = 4 prawdziwe."),
    "Wartość bezwzględna też wygląda na źródło kłopotów, dopóki nie zobaczy się jej na osi.",
    lc_draft_widget("Piaskownica", "Moduł to odległość",
      see    = "Oś z punktem a i wszystkimi liczbami oddalonymi od niego o mniej niż r.",
      action = "przesuwa a i zmienia r.",
      point  = "Nierówność |x − a| < r opisuje przedział wokół punktu a."),
    lc_draft_formal("\\(|x-a| < r \\Leftrightarrow a-r < x < a+r\\). Ten sam zapis wróci przy granicy ciągu."),
    "Skąd wiadomo, po którą metodę sięgnąć?",
    lc_draft_widget("Galeria", "Która metoda do której tezy?", weight = "B", moment = "domknięcie",
      see    = "Kilka tez i pasujące do nich metody: wprost, kontrapozycja, sprzeczność, indukcja, kontrprzykład.",
      point  = "Kształt tezy podpowiada metodę.")
  ))
), sketches = .szkice)
