# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Twierdzenie Lagrange’a i reguła de L’Hospitala", list(

  list(title = "Twierdzenie Lagrange’a", flow = list(
    "Dwie kamery na trasie zmierzyły czas przejazdu. Średnia prędkość wyszła 100 km/h, a dozwolone jest 90. Kierowca mówi, że nikt go nie widział w chwili przekroczenia. Czy to coś zmienia?",
    lc_draft_widget("Scena", "Dwie kamery",
      see    = "Trasa między kamerami i wykres drogi od czasu.",
      action = "rysuje własny przejazd i próbuje uniknąć prędkości 100 km/h.",
      point  = "W pewnej chwili prędkość musiała być równa średniej."),
    "Na wykresie średnia to nachylenie siecznej, a prędkość w danej chwili to nachylenie stycznej.",
    lc_draft_widget("Piaskownica", "Styczna równoległa do siecznej",
      see    = "Wykres funkcji, sieczna przez końce przedziału i ruchoma styczna.",
      action = "zmienia końce przedziału i szuka punktów, w których obie proste są równoległe.",
      point  = "Taki punkt zawsze się znajdzie, a czasem jest ich kilka."),
    lc_draft_formal("Jeśli \\(f\\) jest ciągła na \\([a,b]\\) i różniczkowalna w \\((a,b)\\), to istnieje \\(c \\in (a,b)\\), że \\(f'(c) = \\frac{f(b)-f(a)}{b-a}\\). Gdy \\(f(a) = f(b)\\), jest to twierdzenie Rolle’a."),
    "Skąd wiadomo, że taki punkt zawsze istnieje?",
    lc_draft_widget("Pojęcie", "Wyprostuj wykres", weight = "B",
      see    = "Wykres, od którego odejmuje się sieczną, aż oba końce znajdą się na tej samej wysokości.",
      point  = "Twierdzenie Lagrange’a to twierdzenie Rolle’a na pochylonym wykresie."),
    lc_draft_widget("Galeria", "Gdy brakuje założenia",
      see    = "Wykres z ostrzem i wykres ze skokiem na końcu przedziału.",
      action = "szuka stycznej równoległej do siecznej.",
      point  = "Jedno ostrze albo jeden skok wystarczy, żeby punktu c nie było.")
  )),

  list(title = "Znak pochodnej a monotoniczność", flow = list(
    "Masz tylko wykres prędkości samochodu. Kiedy jechał do przodu, a kiedy się cofał?",
    lc_draft_widget("Piaskownica", "Funkcja i pochodna jedna pod drugą",
      see    = "U góry położenie samochodu, na dole jego prędkość, na wspólnej osi czasu.",
      action = "przesuwa czas i zaznacza przedziały cofania.",
      point  = "Gdzie pochodna jest dodatnia, funkcja rośnie, a gdzie ujemna, tam maleje."),
    lc_draft_formal("Jeśli \\(f' > 0\\) na przedziale, to \\(f\\) na nim rośnie, jeśli \\(f' < 0\\), to maleje, a jeśli \\(f' = 0\\) na całym przedziale, to jest stała. Wszystko wynika z twierdzenia Lagrange’a."),
    "Słowo „przedział” jest tu ważne, podobnie jak pojedyncze zera pochodnej.",
    lc_draft_widget("Galeria", "Trzy pułapki",
      see    = "Funkcje \\(x^3\\), \\(\\frac{1}{x}\\) oraz funkcja stała na dwóch osobnych przedziałach.",
      action = "ocenia, czy zdanie o monotoniczności jest prawdziwe.",
      point  = "Jedno zero pochodnej nie psuje wzrostu, a przerwa w dziedzinie może zepsuć cały wniosek."),
    "Znak pochodnej potrafi też dowodzić nierówności.",
    lc_draft_widget("Przypadek", "Nierówność z pochodnej", weight = "A",
      see    = "Wykresy eˣ i 1 + x oraz pochodna ich różnicy.",
      point  = "Ze znaku pochodnej wynika nierówność dla wszystkich x naraz.")
  )),

  list(title = "Reguła de L’Hospitala", flow = list(
    "Dwa zbiorniki opróżniają się w tej samej chwili. Tuż przed końcem w obu prawie nic nie ma. Ile razy więcej jest wtedy w jednym niż w drugim?",
    lc_draft_widget("Scena", "Dwa zbiorniki",
      see    = "Dwa zbiorniki, ich poziomy, tempa wypływu i stosunek ilości wody.",
      action = "zmienia tempa wypływu i cofa czas od chwili opróżnienia.",
      point  = "Gdy obie ilości maleją do zera, o ich stosunku decydują tempa."),
    "Na wykresie widać to pod lupą: obie krzywe zamieniają się w swoje styczne.",
    lc_draft_widget("Pojęcie", "Iloraz krzywych, iloraz stycznych",
      see    = "Dwie funkcje, które w tym samym punkcie mają wartość zero, i ich styczne.",
      action = "powiększa okolicę punktu i porównuje oba ilorazy.",
      point  = "Blisko punktu iloraz funkcji jest prawie taki jak iloraz nachyleń.",
      similar = "analiza 03, „Wykres pod lupą”"),
    lc_draft_formal("Dla symboli \\(\\frac{0}{0}\\) i \\(\\frac{\\infty}{\\infty}\\): \\(\\lim\\frac{f}{g} = \\lim\\frac{f'}{g'}\\), o ile granica po prawej istnieje, a \\(g' \\neq 0\\) w pobliżu punktu."),
    "Zacznijmy od krótkiej kontroli.",
    lc_draft_widget("Pojęcie", "Zanim użyjesz reguły", weight = "B",
      see    = "Trzy pytania kontrolne przed użyciem reguły.",
      point  = "Najpierw symbol nieoznaczony, potem pochodne."),
    "Reguła jest wygodna, więc łatwo użyć jej tam, gdzie nie działa.",
    lc_draft_widget("Galeria", "Kiedy reguła zawodzi",
      see    = "Trzy granice: bez symbolu nieoznaczonego, \\(\\frac{x+\\sin x}{x}\\) w nieskończoności oraz \\(\\frac{\\sqrt{x^2+1}}{x}\\), przy której rachunek się zapętla.",
      action = "sprawdza założenia, zanim zacznie różniczkować.",
      point  = "Brak granicy ilorazu pochodnych nie znaczy, że nie ma granicy wyjściowej."),
    "Wróćmy do wyścigu z wykładu 01. Teraz mamy narzędzie, żeby go rozstrzygnąć.",
    lc_draft_widget("Galeria", "Wyścig z dowodem", weight = "A", moment = "domknięcie",
      see    = "Wyścig z wykładu 01 raz jeszcze: logarytm, potęga i funkcja wykładnicza, tym razem z rachunkiem.",
      point  = "To, co było widać na wykresie, można teraz udowodnić.")
  ))
), sketches = .szkice)
