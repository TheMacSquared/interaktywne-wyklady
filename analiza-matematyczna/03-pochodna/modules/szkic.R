# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Pochodna", list(

  list(title = "Od siecznej do stycznej", flow = list(
    "Prędkościomierz pokazuje prędkość w tej chwili. Ale w jednej chwili samochód nie przejeżdża żadnej drogi.
     Co więc pokazuje?",
    lc_draft_widget("Scena", "Dwa kadry z nagrania",
      see    = "Samochód na dwóch kadrach nagrania, droga i czas między nimi oraz średnia prędkość.",
      action = "wybiera kadry coraz bliżej siebie.",
      point  = "Droga i czas maleją do zera, a ich iloraz zbliża się do konkretnej liczby."),
    "Na wykresie drogi dwa kadry to dwa punkty, a średnia prędkość to nachylenie prostej, która je łączy.",
    lc_draft_widget("Piaskownica", "Sieczna staje się styczną",
      see    = "Wykres funkcji, dwa punkty odległe o h, sieczna i jej nachylenie.",
      action = "zmniejsza h, także od strony ujemnej, i przesuwa punkt po wykresie.",
      point  = "Gdy h maleje do zera, sieczna układa się w styczną."),
    lc_draft_formal("Iloraz różnicowy, pochodna \\(f'(a) = \\lim_{h \\to 0} \\frac{f(a+h)-f(a)}{h}\\)
      i styczna \\(y = f(a) + f'(a)(x-a)\\)."),
    "Prędkość w chwili bywa myląca, gdy wynosi zero.",
    lc_draft_widget("Scena", "Piłka w najwyższym punkcie", weight = "A", moment = "przypadek brzegowy",
      see    = "Piłka rzucona pionowo w górę, zatrzymana w najwyższym punkcie, z wykresem wysokości.",
      point  = "Prędkość zero w jednej chwili nie znaczy, że piłka przestała się poruszać."),
    "W każdym punkcie nachylenie może być inne. Zapiszmy je wszystkie na jednym wykresie.",
    lc_draft_widget("Piaskownica", "Nachylenie rysuje nowy wykres",
      see    = "U góry funkcja ze styczną, na dole ślad nachylenia tej stycznej.",
      action = "prowadzi punkt po górnym wykresie, a dolny rysuje się sam.",
      point  = "Pochodna sama jest funkcją."),
    "Zanim zaczniemy liczyć, sprawdźmy, w czym mierzy się nachylenie.",
    lc_draft_widget("Galeria", "Jednostka mówi wszystko", weight = "B",
      see    = "Trzy wykresy z jednostkami: km i godziny, złotówki i sztuki, stopnie i minuty.",
      point  = "Jednostka pochodnej od razu mówi, co ona znaczy.")
  )),

  list(title = "Reguły różniczkowania", flow = list(
    "Liczenie granicy za każdym razem byłoby żmudne. Wystarczy kilka pochodnych i reguły, które je łączą.",
    lc_draft_widget("Galeria", "Dopasuj pochodną",
      see    = "Wykresy \\(x^2\\), \\(x^3\\), \\(\\sin x\\), \\(e^x\\) i \\(\\ln x\\), a obok wymieszane wykresy ich pochodnych.",
      action = "łączy w pary, patrząc tylko na nachylenie.",
      point  = "Kształt pochodnej widać na wykresie, zanim padnie wzór."),
    "Wśród funkcji wykładniczych jedna jest wyjątkowa.",
    lc_draft_widget("Piaskownica", "Funkcja, która jest swoją pochodną", weight = "A",
      see    = "Wykres aˣ i wykres jego pochodnej, z podstawą do ustawienia.",
      point  = "Dla podstawy e funkcja i jej pochodna to ten sam wykres."),
    "Pochodna sumy to suma pochodnych. Z iloczynem jest inaczej. Pomyśl o prostokącie, którego oba boki rosną.",
    lc_draft_widget("Pojęcie", "Rosnący prostokąt",
      see    = "Prostokąt o bokach u i v, a przy nim dwa paski i mały narożnik, które przybyły.",
      action = "zmniejsza przyrost i porównuje pole narożnika z polem pasków.",
      point  = "Zostają dwa paski, bo narożnik znika szybciej niż one."),
    lc_draft_formal("\\((u+v)' = u' + v'\\), \\((uv)' = u'v + uv'\\), a dla \\(v \\neq 0\\) także
      \\(\\left(\\frac{u}{v}\\right)' = \\frac{u'v - uv'}{v^2}\\)."),
    "Zostaje pytanie praktyczne: od której reguły zacząć?",
    lc_draft_widget("Przykłady", "Rozbierz wzór na części",
      see    = "Trzy funkcje, każda rozłożona na sumę, iloczyn albo iloraz prostszych.",
      action = "wskazuje regułę, a potem odsłania kolejne kroki.",
      point  = "O wyborze reguły decyduje ostatnie działanie we wzorze.")
  )),

  list(title = "Funkcja złożona i odwrotna", flow = list(
    "Jedziesz rowerem. Korba obraca koło, a koło przesuwa rower. Ile metrów daje jeden obrót korby?",
    lc_draft_widget("Scena", "Przełożenie",
      see    = "Korba, tylne koło i droga roweru, każde ze swoim licznikiem.",
      action = "kręci korbą i zmienia bieg.",
      point  = "Tempa kolejnych etapów się mnożą."),
    "W rowerze przełożenie jest stałe. W funkcji złożonej zmienia się od punktu do punktu,
     ale dla małego kroku działa ta sama zasada.",
    lc_draft_widget("Piaskownica", "Trzy osie",
      see    = "Osie x, u oraz y jedna pod drugą. Mały odcinek przechodzi z osi na oś i po drodze zmienia długość.",
      action = "przesuwa punkt x i zmniejsza odcinek.",
      point  = "Każda funkcja mnoży mały odcinek przez swoją pochodną w odpowiednim punkcie."),
    lc_draft_formal("Reguła łańcuchowa: \\((f \\circ g)'(x) = f'(g(x)) \\cdot g'(x)\\)."),
    "Można też zapytać odwrotnie: ile obrotów korby potrzeba na jeden metr?",
    lc_draft_widget("Pojęcie", "Odbicie w prostej y = x",
      see    = "Wykres funkcji i funkcji odwrotnej z odpowiadającymi sobie stycznymi.",
      action = "przesuwa punkt, także do miejsca, w którym styczna jest pozioma.",
      point  = "Nachylenie a zamienia się w 1/a, a pozioma styczna w pionową."),
    lc_draft_formal("\\((f^{-1})'(y) = \\frac{1}{f'(x)}\\) dla \\(y = f(x)\\) i \\(f'(x) \\neq 0\\).")
  )),

  list(title = "Gdzie pochodnej nie ma", flow = list(
    "Podatek rośnie razem z dochodem, ale po przekroczeniu progu każda kolejna złotówka jest opodatkowana
     wyższą stawką.",
    lc_draft_widget("Scena", "Próg podatkowy",
      see    = "Wykres podatku od dochodu z załamaniem w progu, a pod nim podatek od kolejnej złotówki.",
      action = "przesuwa dochód przez próg.",
      point  = "Podatek nie skacze, ale jego tempo wzrostu tak: z lewej jest inne niż z prawej."),
    "Czy to na pewno załamanie, czy tylko ostry zakręt? Weźmy lupę.",
    lc_draft_widget("Piaskownica", "Wykres pod lupą",
      see    = "Okno wokół wybranego punktu: gładka krzywa i ostrze obok siebie.",
      action = "powiększa oba wykresy.",
      point  = "Gładka krzywa z bliska wygląda jak prosta. Ostrze zostaje ostrzem.",
      similar = "analiza 04, „Iloraz krzywych, iloraz stycznych”"),
    lc_draft_formal("Pochodne jednostronne. Pochodna istnieje, gdy obie istnieją i są równe.
      Funkcja różniczkowalna w punkcie jest w nim ciągła, ale nie odwrotnie."),
    "Ostrze to tylko jeden z powodów, dla których pochodnej może nie być.",
    lc_draft_widget("Galeria", "Cztery powody",
      see    = "Ostrze \\(|x|\\), pionowa styczna \\(\\sqrt[3]{x}\\), skok oraz zagęszczające się drgania \\(x \\sin\\frac{1}{x}\\) w zerze.",
      action = "przełącza przykłady i patrzy, co robi sieczna, gdy h maleje.",
      point  = "Sieczna nie dąży do jednego skończonego nachylenia, za każdym razem z innego powodu."),
    "Na koniec jedna liczba i trzy sposoby jej czytania.",
    lc_draft_widget("Galeria", "Trzy twarze pochodnej", weight = "B", moment = "domknięcie",
      see    = "Jedna sytuacja opisana trzy razy: jako prędkość, nachylenie i mnożnik małej zmiany.",
      point  = "To jedna liczba czytana na trzy sposoby.")
  ))
), sketches = .szkice)
