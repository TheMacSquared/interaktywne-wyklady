# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Geometria w przestrzeni", list(

  list(title = "Iloczyn skalarny", flow = list(
    "Ciągniesz walizkę za rączkę. Siła działa ukośnie, a walizka jedzie poziomo. Jaka część wysiłku ją przesuwa?",
    lc_draft_widget("Scena", "Walizka",
      see    = "Osoba z walizką, strzałka siły i jej cień na podłodze.",
      action = "zmienia kąt rączki i siłę.",
      point  = "Pracuje tylko ta część siły, która leży wzdłuż ruchu."),
    "Ten sam rachunek mówi, jak bardzo dwa wektory są zgodne.",
    lc_draft_widget("Piaskownica", "Zgodne, prostopadłe, przeciwne",
      see    = "Dwa wektory, kąt między nimi i wartość iloczynu skalarnego.",
      action = "obraca jeden z wektorów dookoła.",
      point  = "Znak iloczynu mówi, czy kąt jest ostry, prosty, czy rozwarty."),
    lc_draft_formal("\\(\\vec{u} \\cdot \\vec{v} = |\\vec{u}||\\vec{v}|\\cos\\varphi = u_1v_1 + u_2v_2 + u_3v_3\\). Dla niezerowych wektorów zero oznacza prostopadłość."),
    "Kąt między wektorami ma sens także wtedy, gdy współrzędne nie są kierunkami.",
    lc_draft_widget("Przypadek", "Podobny gust", weight = "B",
      see    = "Oceny filmów dwóch osób jako wektory i kąt między nimi.",
      point  = "Mały kąt oznacza podobny gust, więc iloczyn skalarny mierzy podobieństwo także poza geometrią.")
  )),

  list(title = "Iloczyn wektorowy i mieszany", flow = list(
    "Dokręcasz śrubę kluczem. Ręka porusza się w płaszczyźnie klucza, a śruba przesuwa się prostopadle do niej.",
    lc_draft_widget("Scena", "Klucz i śruba",
      see    = "Klucz, strzałka siły i strzałka momentu wzdłuż osi śruby.",
      action = "zmienia długość klucza, siłę, jej kąt i kierunek.",
      point  = "Dwa wektory wyznaczają trzeci, prostopadły do obu."),
    "Nie każda siła dokręci śrubę.",
    lc_draft_widget("Scena", "Pchanie wzdłuż klucza", weight = "A", moment = "przypadek brzegowy",
      see    = "Klucz pchany wzdłuż rączki, bez efektu.",
      point  = "Dla równoległych wektorów iloczyn wektorowy jest zerem."),
    "Długość tej strzałki też coś znaczy.",
    lc_draft_widget("Piaskownica", "Pole i strzałka",
      see    = "Równoległobok w przestrzeni i wektor prostopadły, który można obejrzeć z każdej strony.",
      action = "zmienia oba wektory i ich kolejność.",
      point  = "Długość iloczynu wektorowego to pole równoległoboku, a zamiana kolejności odwraca zwrot."),
    "Gdy dołożymy trzeci wektor, z pola zrobi się objętość.",
    lc_draft_widget("Pojęcie", "Podstawa razy wysokość",
      see    = "Równoległościan, jego podstawa i wysokość zaznaczona na wektorze prostopadłym.",
      action = "przesuwa trzeci wektor i obserwuje samą wysokość.",
      point  = "Iloczyn mieszany to objętość ze znakiem, czyli wyznacznik z wykładu 07.",
      similar = "algebra 07, „Pochylone pudełko”"),
    lc_draft_formal("\\(\\vec{u} \\times \\vec{v}\\), \\(|\\vec{u} \\times \\vec{v}| = |\\vec{u}||\\vec{v}|\\sin\\varphi\\) oraz \\((\\vec{u} \\times \\vec{v}) \\cdot \\vec{w} = \\det[\\vec{u}, \\vec{v}, \\vec{w}]\\).")
  )),

  list(title = "Płaszczyzny i proste", flow = list(
    "Chcesz ustawić blat stołu dokładnie tak, jak trzeba. Wystarczy wiedzieć, gdzie jest jeden jego punkt i w którą stronę patrzy.",
    lc_draft_widget("Piaskownica", "Płaszczyzna i jej strzałka",
      see    = "Płaszczyzna, jeden jej punkt i strzałka prostopadła, a obok równanie.",
      action = "obraca strzałkę i przesuwa punkt.",
      point  = "Współczynniki równania płaszczyzny to współrzędne prostopadłej strzałki."),
    lc_draft_formal("\\(A(x-x_0) + B(y-y_0) + C(z-z_0) = 0\\) z wektorem normalnym \\([A, B, C]\\)."),
    "Danych o płaszczyźnie może być różnie, ale cel jest zawsze ten sam.",
    lc_draft_widget("Galeria", "Trzy przepisy na płaszczyznę", weight = "A",
      see    = "Trzy przepisy na tę samą płaszczyznę: punkt i wektor normalny, trzy punkty, punkt i dwa kierunki.",
      point  = "Każdy zestaw danych prowadzi do wektora normalnego."),
    "Prostą opisuje się inaczej: skąd ruszyć i w którą stronę iść.",
    lc_draft_widget("Scena", "Dwa drony",
      see    = "Dwa drony lecące po prostych, ich ślady i zegar.",
      action = "przesuwa czas i sprawdza, czy drony się zderzą.",
      point  = "Ślady mogą się przecinać, choć drony mijają to miejsce w różnych chwilach."),
    lc_draft_formal("Postać parametryczna prostej \\(\\vec{r}(t) = \\vec{r}_0 + t\\vec{v}\\).")
  )),

  list(title = "Wzajemne położenie", flow = list(
    "Na budowie trzeba sprawdzić, czy krokiew leży w połaci dachu i czy ściana jest pionowa. Rysunek bywa mylący, rachunek nie.",
    lc_draft_widget("Scena", "Szkielet domu",
      see    = "Prosty model domu: połacie, krokwie i ściany z ich wektorami.",
      action = "wybiera dwa elementy, typuje położenie i sprawdza je rachunkiem.",
      point  = "Położenie płaszczyzn i prostych odczytuje się z ich wektorów."),
    lc_draft_widget("Galeria", "Dwie proste w przestrzeni",
      see    = "Cztery układy: proste równoległe, pokrywające się, przecinające się i skośne.",
      action = "obraca widok i szuka różnicy między prostymi przecinającymi się a skośnymi.",
      point  = "W przestrzeni proste mogą się nie przecinać, choć nie są równoległe."),
    "Zostaje pytanie, jak daleko jest punkt od płaszczyzny.",
    lc_draft_widget("Pojęcie", "Najkrótsza droga",
      see    = "Punkt, płaszczyzna i kilka dróg między nimi.",
      action = "wybiera miejsce na płaszczyźnie i mierzy odległość.",
      point  = "Najkrótsza droga biegnie wzdłuż wektora normalnego.",
      similar = "algebra 09, „Najbliższy punkt”"),
    lc_draft_formal("Warunki równoległości i prostopadłości, kąty oraz odległość \\(d = \\frac{|Ax_0 + By_0 + Cz_0 + D|}{\\sqrt{A^2+B^2+C^2}}\\)."),
    "Odległość mają też dwie proste, które się mijają.",
    lc_draft_widget("Piaskownica", "Mostek między prostymi", weight = "B",
      see    = "Dwie proste skośne i ruchomy odcinek, który je łączy.",
      point  = "Najkrótszy łącznik jest prostopadły do obu prostych.")
  )),

  list(title = "Trzy płaszczyzny", flow = list(
    "Układ trzech równań z trzema niewiadomymi to trzy płaszczyzny. Gdzie na rysunku jest rozwiązanie?",
    lc_draft_widget("Galeria", "Położenia trzech płaszczyzn",
      see    = "Płaszczyzny ze wspólnym punktem, ze wspólną prostą, tworzące „namiot” bez punktu wspólnego oraz równoległe.",
      action = "obraca układ i wskazuje zbiór rozwiązań.",
      point  = "Rozwiązania układu to miejsce wspólne wszystkich płaszczyzn."),
    "Najciekawsze jest przejście od jednego przypadku do drugiego.",
    lc_draft_widget("Piaskownica", "Ostatnia płaszczyzna",
      see    = "Dwie nieruchome płaszczyzny i trzecia, którą można obracać i przesuwać, a obok oba rzędy.",
      action = "ustawia trzecią płaszczyznę tak, by rozwiązań było jedno, wiele albo żadnego.",
      point  = "Każdemu położeniu płaszczyzn odpowiada inna para rzędów."),
    lc_draft_formal("Związek położenia płaszczyzn z \\(\\mathrm{rz}\\,A\\) i \\(\\mathrm{rz}\\,[A|b]\\) z wykładu 05."),
    "Trzy iloczyny, kilka pytań. Dopasujmy jedno do drugiego.",
    lc_draft_widget("Galeria", "Który iloczyn?", weight = "B", moment = "domknięcie",
      see    = "Pytania o kąt, pole, objętość, odległość i położenie oraz trzy iloczyny.",
      point  = "O wyborze iloczynu decyduje pytanie.")
  ))
), sketches = .szkice)
