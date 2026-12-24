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
    lc_draft_formal("Warunek konieczny \\(f'(x_0) = 0\\) (gdy pochodna istnieje) i warunek wystarczający: zmiana znaku \\(f'\\). Wartości największa i najmniejsza na \\([a,b]\\).")
  )),

  list(title = "Wypukłość i punkty przegięcia", flow = list(
    "W komunikacie słychać: „zachorowań wciąż przybywa, ale coraz wolniej”. Czy to dobra wiadomość?",
    lc_draft_widget("Scena", "Krzywa epidemii",
      see    = "Łączna liczba zachorowań, liczba nowych przypadków dziennie i zmiana tej liczby.",
      action = "przesuwa dzień i dopasowuje do niego zdanie z komunikatu.",
      point  = "Moment przełomu widać w tempie wcześniej niż w samej liczbie zachorowań."),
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
    lc_draft_formal("Schemat badania: dziedzina, granice i asymptoty, \\(f'\\), \\(f''\\), tabela, wykres.")
  ))
))
