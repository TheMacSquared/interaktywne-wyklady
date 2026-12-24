# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Logika i zbiory", list(

  list(title = "Zdania i spójniki", flow = list(
    "W regulaminie stoi: „Zalicza, kto oddał projekt i zdał kolokwium lub zdał egzamin”. Dwie osoby czytają to zdanie i wychodzą im różne listy zaliczonych.",
    lc_draft_widget("Scena", "Kto zaliczył?",
      see    = "Cztery osoby z wynikami i zdanie z regulaminu, obok lista zaliczonych.",
      action = "przestawia nawias w regulaminie i patrzy, komu zmienia się wynik.",
      point  = "Spójniki i nawiasy decydują o tym, co zdanie naprawdę mówi."),
    "Osobny kłopot sprawia „jeśli”. Ktoś obiecuje: „jeśli będzie padać, wezmę parasol”. Kiedy złamał słowo?",
    lc_draft_widget("Pojęcie", "Cztery dni i jedna obietnica",
      see    = "Cztery dni: z deszczem i bez, z parasolem i bez.",
      action = "wskazuje dni, w których obietnica została złamana.",
      point  = "Obietnica jest złamana tylko wtedy, gdy pada, a parasola nie ma."),
    lc_draft_formal("Zdanie logiczne oraz \\(p \\land q\\), \\(p \\lor q\\), \\(p \\Rightarrow q\\), \\(p \\Leftrightarrow q\\) z tabelą wartości."),
    "Tę samą obietnicę można odwrócić albo zaprzeczyć. Czy nadal mówi to samo?",
    lc_draft_widget("Pojęcie", "Cztery zdania z jednej obietnicy", weight = "A",
      see    = "Cztery zdania z jednej obietnicy o parasolu: sama obietnica, odwrócona, z zaprzeczeniami i odwrócona z zaprzeczeniami.",
      point  = "Tylko ostatnie mówi to samo co pierwsze, a odwrócone już nie.")
  )),

  list(title = "Prawa rachunku zdań", flow = list(
    "„Nieprawda, że oddał projekt i zdał test”. Czy to znaczy, że nie zrobił ani jednego, ani drugiego?",
    lc_draft_widget("Galeria", "Co wynika z zaprzeczenia",
      see    = "Trzy zaprzeczone wypowiedzi: ze słowem „i”, ze słowem „lub” i z „jeśli”. Pod każdą kilka możliwych odczytań.",
      action = "wybiera odczytanie i sprawdza je na przykładowych osobach.",
      point  = "Zaprzeczenie zamienia „i” na „lub”, a zaprzeczona obietnica to obietnica złamana."),
    "Żeby nie sprawdzać osób po kolei, można wypisać wszystkie możliwości naraz.",
    lc_draft_widget("Piaskownica", "Dwa zdania, wspólna tabela",
      see    = "Dwa wzory ze zdaniami p i q oraz ich kolumny wartości obok siebie.",
      action = "zmienia spójniki w obu wzorach, aż kolumny będą takie same.",
      point  = "Dwa zdania znaczą to samo, gdy mają identyczne kolumny."),
    lc_draft_formal("Tautologia, prawa De Morgana \\(\\neg(p \\land q) \\Leftrightarrow \\neg p \\lor \\neg q\\) i \\(\\neg(p \\lor q) \\Leftrightarrow \\neg p \\land \\neg q\\), a także \\(\\neg(p \\Rightarrow q) \\Leftrightarrow p \\land \\neg q\\).")
  )),

  list(title = "Zbiory i działania", flow = list(
    "W sklepie internetowym zaznaczasz filtry „czarne” i „przecenione”. Sklep musi zdecydować, co z nimi zrobić.",
    lc_draft_widget("Scena", "Filtry w sklepie",
      see    = "Półka z butami i dwa filtry, a między nimi słowo: „i”, „lub” albo „bez”.",
      action = "zmienia słowo i patrzy, które buty zostają.",
      point  = "Każde słowo łączące filtry to inne działanie na zbiorach."),
    "Przy trzech filtrach półka przestaje wystarczać. Lepiej narysować koła.",
    lc_draft_widget("Piaskownica", "Obszary na diagramie",
      see    = "Diagram Venna dla trzech zbiorów i zapis zaznaczonego obszaru.",
      action = "zaznacza obszary albo wpisuje działanie i porównuje.",
      point  = "Ten sam obszar można zapisać na kilka sposobów, i to właśnie mówią prawa rachunku zbiorów."),
    lc_draft_formal("Suma \\(A \\cup B\\), przecięcie \\(A \\cap B\\), różnica \\(A \\setminus B\\), dopełnienie \\(A'\\) i prawa De Morgana dla zbiorów."),
    "Czasem filtr nie zostawia niczego. Co można powiedzieć o butach, których nie ma?",
    lc_draft_widget("Piaskownica", "Pusta półka", weight = "B", moment = "przypadek brzegowy",
      see    = "Pusta półka po filtrze „czarne i nieczarne” oraz zdanie „każdy but na tej półce jest za darmo”.",
      point  = "Zdanie o każdym elemencie pustego zbioru jest prawdziwe, bo nie ma kontrprzykładu.")
  )),

  list(title = "Funkcje zdaniowe i zbiory", flow = list(
    "„Liczba x jest większa od 3”. Prawda czy fałsz? Nie wiadomo, dopóki nie znamy x. Taki warunek wybiera liczby, które go spełniają.",
    lc_draft_widget("Pojęcie", "Warunek i jego zbiór",
      see    = "Oś liczbowa, dwa warunki i zbiory liczb, które je spełniają.",
      action = "zmienia warunki i łączy je słowem „i” albo „lub”.",
      point  = "„I” między warunkami to przecięcie zbiorów, a „lub” to ich suma."),
    "Zdania o wszystkich elementach mają jeszcze jedną pułapkę: kolejność słów.",
    lc_draft_widget("Scena", "Każdy i istnieje",
      see    = "Studenci i promotorzy połączeni strzałkami, a pod nimi dwa zdania: „każdy student ma promotora” i „jest promotor, którego mają wszyscy”.",
      action = "przestawia strzałki i sprawdza oba zdania.",
      point  = "Zamiana kolejności „każdy” i „istnieje” zmienia sens zdania."),
    lc_draft_formal("Funkcja zdaniowa \\(\\varphi(x)\\), zbiór \\(\\{x : \\varphi(x)\\}\\), kwantyfikatory \\(\\forall\\) i \\(\\exists\\). Wrócą w definicji granicy."),
    "Zdanie o wszystkich brzmi mocno, ale do jego obalenia wystarczy niewiele.",
    lc_draft_widget("Pojęcie", "Jak obalić „każdy”", weight = "A",
      see    = "Sala studentów i zdanie „każdy zdał”. Student wskazuje najmniejszą zmianę, która je obala.",
      point  = "Zaprzeczeniem „każdy” jest „istnieje taki, który nie”, a nie „żaden”."),
    "Na koniec zestawmy oba języki obok siebie.",
    lc_draft_widget("Pojęcie", "Słownik: zdanie i zbiór", weight = "B", moment = "domknięcie",
      see    = "Zestawienie par: „i” z przecięciem, „lub” z sumą, „nie” z dopełnieniem, „jeśli” z zawieraniem.",
      point  = "Logika i zbiory to dwa zapisy tego samego.")
  ))
), sketches = .szkice)
