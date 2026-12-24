# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Całki niewłaściwe", list(

  list(title = "Przedział nieskończony", flow = list(
    "Rakieta ma oddalić się od Ziemi tak daleko, jak zechcemy. Każdy kolejny kilometr kosztuje mniej energii, ale kilometrów jest nieskończenie wiele. Czy wystarczy skończony zapas paliwa?",
    lc_draft_widget("Scena", "Ucieczka z Ziemi",
      see    = "Rakieta, siła przyciągania malejąca z kwadratem odległości i zużyta energia.",
      action = "oddala rakietę i patrzy na licznik energii.",
      point  = "Potrzebna energia ma granicę, mimo że droga jej nie ma."),
    "Nie każda malejąca siła byłaby tak łaskawa.",
    lc_draft_widget("Piaskownica", "Dwa ogony",
      see    = "Pola pod \\(\\frac{1}{x^2}\\) i pod \\(\\frac{1}{x}\\) od 1 do ruchomego punktu b.",
      action = "przesuwa b w prawo i zmienia wykładnik.",
      point  = "Sam spadek do zera nie wystarcza, funkcja musi maleć odpowiednio szybko."),
    lc_draft_formal("\\(\\int_a^{\\infty} f(x)\\,dx = \\lim_{b\\to\\infty}\\int_a^b f(x)\\,dx\\). Całka \\(\\int_1^{\\infty}\\frac{dx}{x^p}\\) jest zbieżna dla \\(p > 1\\)."),
    "Hiperbola 1/x potrafi zaskoczyć jeszcze bardziej, gdy ją obrócimy.",
    lc_draft_widget("Scena", "Trąbka", weight = "A", moment = "przypadek brzegowy",
      see    = "Trąbka powstała z obrotu wykresu 1/x, napełniana farbą i malowana od zewnątrz.",
      point  = "Objętość jest skończona, a powierzchnia nie."),
    "Gdy oba końce uciekają do nieskończoności, kusi, żeby się skróciły.",
    lc_draft_widget("Galeria", "Zdradliwa symetria", weight = "B", moment = "przypadek brzegowy",
      see    = "Całka z x po całej osi z końcami rozsuwanymi równo i nierówno.",
      point  = "Każdy koniec trzeba zbadać osobno, bo symetria potrafi ukryć rozbieżność.")
  )),

  list(title = "Funkcja nieograniczona", flow = list(
    "Obszar pod wykresem może być nieskończenie wysoki. Czy da się go pomalować skończoną ilością farby?",
    lc_draft_widget("Galeria", "Dwa kominy",
      see    = "Pola pod \\(\\frac{1}{\\sqrt{x}}\\) i \\(\\frac{1}{x}\\) od punktu ε do 1.",
      action = "zbliża ε do zera i patrzy na oba pola.",
      point  = "Nieskończenie wysoki komin może mieć skończone pole, jeśli zwęża się dość szybko."),
    lc_draft_formal("\\(\\int_0^1 f(x)\\,dx = \\lim_{\\varepsilon\\to 0^+}\\int_\\varepsilon^1 f(x)\\,dx\\). Całka \\(\\int_0^1\\frac{dx}{x^p}\\) jest zbieżna dla \\(p < 1\\)."),
    "Oba progi łatwo pomylić, więc postawmy je obok siebie.",
    lc_draft_widget("Pojęcie", "Dwa progi", weight = "A", moment = "domknięcie",
      see    = "Wykresy 1/xᵖ po obu stronach punktu x = 1, z polem przy zerze i polem przy nieskończoności.",
      point  = "Przy zerze pomaga małe p, przy nieskończoności duże, a p = 1 zawodzi w obu miejscach."),
    "Najłatwiej pomylić się wtedy, gdy kłopotliwy punkt leży w środku przedziału.",
    lc_draft_widget("Przypadek", "Ujemne pole dodatniej funkcji",
      see    = "Rachunek \\(\\int_{-1}^{1}\\frac{dx}{x^2} = -2\\) i wykres funkcji, która jest wszędzie dodatnia.",
      action = "szuka błędu, dzieli przedział w zerze i liczy obie części.",
      point  = "Przed użyciem wzoru Newtona–Leibniza trzeba sprawdzić, czy funkcja nie ucieka do nieskończoności wewnątrz przedziału.")
  )),

  list(title = "Zbieżność bez liczenia", flow = list(
    "Krzywej dzwonowej ze statystyki nie da się scałkować znanymi funkcjami. Skąd więc wiadomo, że pole pod nią jest skończone?",
    lc_draft_widget("Piaskownica", "Schowaj ogon pod znaną krzywą",
      see    = "Funkcja \\(e^{-x^2}\\) i kilka prostszych funkcji, które mogą leżeć nad nią dla x większych od 1.",
      action = "wybiera ograniczenie i sprawdza jego pole.",
      point  = "Jeśli większe pole jest skończone, to mniejsze też."),
    lc_draft_formal("Kryterium porównawcze: jeśli \\(0 \\leq f \\leq g\\) i \\(\\int_a^{\\infty} g\\) jest zbieżna, to \\(\\int_a^{\\infty} f\\) też."),
    "To samo porównanie łączy całki z szeregami z wykładu 07.",
    lc_draft_widget("Pojęcie", "Słupki i krzywa",
      see    = "Słupki szeregu \\(\\sum\\frac{1}{n^p}\\) i wykres \\(\\frac{1}{x^p}\\): raz słupki pod krzywą, raz nad nią.",
      action = "zmienia wykładnik i przesuwa słupki o jeden.",
      point  = "Szereg i całka są albo jednocześnie zbieżne, albo jednocześnie rozbieżne."),
    lc_draft_formal("Kryterium całkowe dla \\(f\\) dodatniej i malejącej: \\(\\sum f(n)\\) i \\(\\int_1^{\\infty} f(x)\\,dx\\) zachowują się tak samo."),
    "Przed każdą całką niewłaściwą warto zadać te same pytania.",
    lc_draft_widget("Pojęcie", "Trzy pytania", weight = "B", moment = "domknięcie",
      see    = "Trzy pytania: gdzie jest kłopot, czy trzeba podzielić przedział i z czym porównać.",
      point  = "Zbieżność często da się rozstrzygnąć bez liczenia całki.")
  ))
), sketches = .szkice)
