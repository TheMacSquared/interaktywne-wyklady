# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Wzory Taylora i Maclaurina", list(

  list(title = "Od stycznej do wielomianu", flow = list(
    "Policz √4.1 bez kalkulatora. Wiadomo, że √4 = 2, a tuż obok wykres prawie nie różni się od prostej.",
    lc_draft_widget("Piaskownica", "Styczna zamiast pierwiastka",
      see    = "Wykres √x, styczna w punkcie 4 i różnica między nimi.",
      action = "odsuwa x od punktu 4 i odczytuje błąd.",
      point  = "Blisko punktu styczna wystarcza, a dalej błąd szybko rośnie."),
    "Fizycy używają stycznej do sinusa niemal bez zastanowienia.",
    lc_draft_widget("Przypadek", "Wahadło", weight = "B",
      see    = "Wahadło i przybliżenie sin x ≈ x, z różnicą dla małego i dużego wychylenia.",
      point  = "Prosty wzór na okres wahadła działa tylko dla małych kątów."),
    "Prosta nie umie się wygiąć. Dajmy przybliżeniu jeszcze jeden wyraz.",
    lc_draft_widget("Piaskownica", "Dołóż wygięcie",
      see    = "Ta sama funkcja, styczna i parabola o tej samej drugiej pochodnej.",
      action = "zmienia współczynnik paraboli, aż najlepiej przylgnie do wykresu.",
      point  = "Najlepsza parabola ma w tym punkcie tę samą wartość, nachylenie i wygięcie."),
    lc_draft_formal("\\(f(x) \\approx f(a) + f'(a)(x-a) + \\frac{f''(a)}{2}(x-a)^2\\).")
  )),

  list(title = "Wzór Taylora i Maclaurina", flow = list(
    "Parabola wykorzystała dwie pochodne. Co będzie, gdy użyjemy pięciu albo dziesięciu?",
    lc_draft_widget("Piaskownica", "Kolejne stopnie",
      see    = "Wykres sin x i wielomian, którego stopień można zwiększać.",
      action = "zwiększa stopień i przesuwa punkt, wokół którego przybliża.",
      point  = "Każdy kolejny wyraz wydłuża odcinek, na którym wielomian trzyma się wykresu."),
    "We wzorze pojawiają się silnie. Nie są ozdobą.",
    lc_draft_widget("Pojęcie", "Skąd silnia",
      see    = "Wielomian i jego kolejne pochodne w zerze.",
      action = "różniczkuje krok po kroku i patrzy, jaki mnożnik zostaje przy każdym współczynniku.",
      point  = "Dzielenie przez k! usuwa mnożnik, który powstaje przy k-krotnym różniczkowaniu."),
    lc_draft_formal("Wielomian Taylora \\(\\sum_{k=0}^{n} \\frac{f^{(k)}(a)}{k!}(x-a)^k\\), a dla \\(a = 0\\) Maclaurina."),
    "Kilka rozwinięć wraca tak często, że warto znać je z widzenia.",
    lc_draft_widget("Galeria", "Cztery rozwinięcia",
      see    = "Funkcje \\(e^x\\), \\(\\sin x\\), \\(\\cos x\\) i \\(\\ln(1+x)\\) z ich wielomianami.",
      action = "dopasowuje wielomian do funkcji po znakach i potęgach.",
      point  = "Parzystość i znaki pochodnych widać od razu we wzorze."),
    "Czy dokładanie wyrazów zawsze pomaga?",
    lc_draft_widget("Piaskownica", "Więcej znaczy gorzej", weight = "A", moment = "przypadek brzegowy",
      see    = "Funkcja ln(1 + x) i kolejne wielomiany w punkcie x = 2.",
      point  = "Za daleko od środka każdy kolejny wyraz pogarsza przybliżenie. Dlaczego, wyjaśnia wykład 08.")
  )),

  list(title = "Reszta i dokładność", flow = list(
    "Prosty sterownik umie tylko dodawać i mnożyć, a potrzebuje wartości sinusa z błędem mniejszym niż 0.001. Ile wyrazów trzeba mu zaprogramować?",
    lc_draft_widget("Scena", "Sterownik bez sinusa",
      see    = "Ramię robota ustawiane według przybliżonego sinusa i jego odchyłka od celu.",
      action = "dodaje wyrazy wielomianu i zmienia kąt.",
      point  = "Potrzebna liczba wyrazów zależy od kąta i od wymaganej dokładności."),
    "Sterownik nie zna prawdziwego wyniku, więc nie może po prostu sprawdzić błędu. Musi go z góry oszacować.",
    lc_draft_widget("Piaskownica", "Korytarz błędu",
      see    = "Funkcja, wielomian i korytarz, z którego błąd na pewno nie wyjdzie.",
      action = "zmienia stopień i przedział, porównując oszacowanie z prawdziwym błędem.",
      point  = "Oszacowanie bywa ostrożne, ale nigdy nie zaniża błędu."),
    lc_draft_formal("\\(f(x) = T_n(x) + \\frac{f^{(n+1)}(c)}{(n+1)!}(x-a)^{n+1}\\) dla pewnego \\(c\\) między \\(a\\) i \\(x\\)."),
    lc_draft_widget("Przykłady", "Tolerancja i liczba wyrazów",
      see    = "Trzy sytuacje: funkcja, przedział i dopuszczalny błąd.",
      action = "szacuje pochodną i wybiera najmniejszy wystarczający stopień.",
      point  = "Z tolerancji da się wyznaczyć stopień wielomianu jeszcze przed obliczeniami."),
    "Rozwinięcia przydają się także do liczenia granic.",
    lc_draft_widget("Przykłady", "Co zostaje w granicy", weight = "B",
      see    = "Granica (sin x − x) / x³ policzona przez podstawienie rozwinięcia.",
      point  = "Rozwinięcie pokazuje, co zostaje, gdy główne wyrazy się zniosą."),
    "Każde przybliżenie to trzy decyzje.",
    lc_draft_widget("Pojęcie", "Środek, stopień, przedział", weight = "B", moment = "domknięcie",
      see    = "Trzy decyzje przy każdym przybliżeniu: środek, stopień i przedział.",
      point  = "Dokładność zależy od wszystkich trzech naraz.")
  ))
), sketches = .szkice)
