# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Przebieg zmienności funkcji", list(

  list(title = "Ekstrema", flow = list(
    "Z kwadratowego arkusza kartonu wycinasz rogi i składasz pudełko. Małe wycięcie daje płaską tackę, duże wąski kominek. Gdzie jest środek?",
    lc_draft_widget("Scena", "Pudełko z kartonu",
      see    = "Arkusz z zaznaczonymi rogami, złożone pudełko i wykres objętości.",
      action = "zmienia wielkość wycięcia.",
      point  = "Największa objętość wypada tam, gdzie wykres przestaje rosnąć i zaczyna maleć."),
    "W tym miejscu styczna jest pozioma. Nie każde ekstremum wygląda jednak tak samo.",
    lc_draft_widget("Galeria", "Gdzie szukać ekstremum",
      see    = "Cztery wykresy: gładki szczyt, ostrze, kraniec przedziału oraz \\(x^3\\), gdzie pochodna jest zerem, a ekstremum nie ma.",
      action = "zaznacza podejrzane punkty i sprawdza znak pochodnej po obu stronach.",
      point  = "Zero pochodnej to tylko kandydat. Decyduje zmiana znaku, a krańce trzeba sprawdzić osobno."),
    lc_draft_formal("Warunek konieczny \\(f'(x_0) = 0\\) (gdy pochodna istnieje) i warunek wystarczający: zmiana znaku \\(f'\\). Wartości największa i najmniejsza na \\([a,b]\\)."),
    "Czasem zamiast zmiany znaku sprawdza się drugą pochodną. Nie zawsze to wystarcza.",
    lc_draft_widget("Galeria", "Gdy druga pochodna milczy", weight = "A", moment = "przypadek brzegowy",
      see    = "Wykresy x³, x⁴ i −x⁴, z pierwszą i drugą pochodną równą zeru w tym samym punkcie.",
      point  = "Gdy druga pochodna jest zerem, nie rozstrzyga o ekstremum."),
    "Ekstremum rozstrzyga też pytania, w których nie ma żadnego wykresu.",
    lc_draft_widget("Przypadek", "Ratownik", weight = "A",
      see    = "Ratownik na plaży: część drogi biegnie po piasku, część płynie.",
      point  = "Najkrótsza droga nie jest najszybsza, a najszybszą wskazuje zero pochodnej.")
  )),

  list(title = "Wypukłość i punkty przegięcia", flow = list(
    "W komunikacie słychać: „zachorowań wciąż przybywa, ale coraz wolniej”. Czy to dobra wiadomość?",
    lc_draft_widget("Scena", "Krzywa epidemii",
      see    = "Łączna liczba zachorowań, liczba nowych przypadków dziennie i zmiana tej liczby.",
      action = "przesuwa dzień i dopasowuje do niego zdanie z komunikatu.",
      point  = "Moment przełomu widać w tempie wcześniej niż w samej liczbie zachorowań."),
    "Wzrost i wygięcie wykresu słychać w codziennych zdaniach.",
    lc_draft_widget("Galeria", "Cztery nagłówki", weight = "A",
      see    = "Cztery kształty łuku i cztery nagłówki prasowe, na przykład „inflacja spada, ceny nadal rosną”.",
      point  = "Znak pierwszej i drugiej pochodnej da się usłyszeć w zwykłym zdaniu."),
    "Przed przełomem krzywa wygina się w górę, po nim w dół. Tę różnicę widać po stycznych.",
    lc_draft_widget("Pojęcie", "Styczna pod wykresem i nad nim",
      see    = "Wykres z ruchomą styczną oraz znak drugiej pochodnej.",
      action = "przesuwa punkt styczności przez punkt przegięcia.",
      point  = "Styczna przechodzi z jednej strony wykresu na drugą."),
    lc_draft_formal("\\(f'' > 0\\): wykres wypukły, leży nad stycznymi. \\(f'' < 0\\): wklęsły. Punkt przegięcia: zmiana znaku \\(f''\\).")
  )),

  list(title = "Pełne badanie funkcji", flow = list(
    "Znasz kilka faktów: dziedzinę, granice, znak pierwszej i drugiej pochodnej. Czy to wystarczy, żeby narysować wykres?",
    lc_draft_widget("Piaskownica", "Wykres z poszlak",
      see    = "Karty z faktami i kilka wykresów, które do nich pasują.",
      action = "odsłania kolejne fakty i odrzuca wykresy.",
      point  = "Każdy fakt zawęża możliwości, a wszystkie razem niemal ustalają kształt."),
    "Teraz w drugą stronę: od wzoru do faktów, na funkcji, która coś opisuje.",
    lc_draft_widget("Przypadek", "Stężenie leku po tabletce",
      see    = "Funkcja \\(f(t) = te^{-t}\\) dla \\(t \\geq 0\\): dziedzina, granica, pochodne, tabela przebiegu i wykres.",
      action = "przechodzi kolejne kroki i po każdym dorysowuje fragment wykresu.",
      point  = "Szczyt mówi, kiedy lek działa najmocniej, a punkt przegięcia, kiedy spada najszybciej."),
    lc_draft_formal("Schemat badania: dziedzina, granice i asymptoty, \\(f'\\), \\(f''\\), tabela, wykres."),
    "Po co badać funkcję, skoro wykres narysuje program?",
    lc_draft_widget("Piaskownica", "Czego nie widać w oknie", weight = "A", moment = "przypadek brzegowy",
      see    = "Wykres z programu w zwykłym oknie i drobne ekstremum widoczne dopiero po powiększeniu.",
      point  = "Badanie funkcji znajduje to, co okno wykresu ukrywa."),
    "Zobaczmy na koniec funkcję i obie pochodne razem.",
    lc_draft_widget("Pojęcie", "Trzy wykresy, jedna kreska", weight = "B", moment = "domknięcie",
      see    = "Trzy wykresy jeden pod drugim: funkcja, pierwsza i druga pochodna, ze wspólną pionową kreską.",
      point  = "Każda ważna cecha wykresu ma swój ślad w pochodnych.")
  ))
), sketches = .szkice)
