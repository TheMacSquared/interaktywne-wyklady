# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Ciągi i granica", list(

  list(title = "Ciąg jako proces", flow = list(
    "Pacjent bierze codziennie 100 mg leku. Do następnej dawki organizm usuwa połowę tego, co w nim jest. Czy po miesiącu leku będzie niebezpiecznie dużo?",
    lc_draft_widget("Scena", "Dawka po dawce",
      see    = "Słupki pokazujące ilość leku tuż po każdej kolejnej dawce.",
      action = "dodaje kolejne dni, zmienia dawkę i część, która zostaje.",
      point  = "Ilość leku rośnie coraz wolniej i zbliża się do stałego poziomu."),
    "Ten sam ciąg można zapisać na dwa sposoby.",
    lc_draft_widget("Pojęcie", "Krok po kroku albo od razu", weight = "B",
      see    = "Ten sam ciąg dawek zapisany krok po kroku i jednym wzorem.",
      point  = "Rekurencja mówi, jak iść dalej, a wzór ogólny pozwala od razu skoczyć do setnego dnia."),
    "Każdy dzień wynika z poprzedniego. Taki zapis dzień po dniu to ciąg, a ciągi zachowują się na kilka sposobów.",
    lc_draft_widget("Galeria", "Charaktery ciągów",
      see    = "Ciąg rosnący, malejący, skaczący między dwiema wartościami i rosnący bez końca.",
      action = "dopasowuje wzór do wykresu i ocenia, czy ciąg mieści się w pasie.",
      point  = "Monotoniczność i ograniczoność to dwie różne cechy."),
    lc_draft_formal("Ciąg \\((a_n)\\), wzór ogólny i rekurencyjny, na przykład \\(a_{n+1} = \\frac{1}{2}a_n + 100\\), monotoniczność i ograniczoność.")
  )),

  list(title = "Granica ciągu", flow = list(
    "Mówimy, że ilość leku zbliża się do 200 mg. Lekarz zapyta: od którego dnia różnica będzie mniejsza niż 1 mg? A niż 0.1 mg?",
    lc_draft_widget("Piaskownica", "Pas wokół granicy",
      see    = "Wyrazy ciągu, poziomy pas o szerokości wybranej przez studenta i numer, od którego wyrazy z niego nie wychodzą.",
      action = "zwęża pas i szuka nowego numeru.",
      point  = "Dla każdego pasa, nawet bardzo wąskiego, znajdzie się taki numer."),
    lc_draft_formal("\\(\\lim a_n = g\\) oznacza: \\(\\forall \\varepsilon > 0\\ \\exists N\\ \\forall n > N:\\ |a_n - g| < \\varepsilon\\)."),
    "Definicję granicy można rozegrać jak grę.",
    lc_draft_widget("Scena", "Gra w ε i N", weight = "A",
      see    = "Gra dla dwóch osób: jedna podaje szerokość pasa, druga odpowiada numerem.",
      point  = "Kolejność w definicji to kolejność ruchów: najpierw ε, potem N."),
    "Każde słowo tej definicji jest potrzebne. Widać to na ciągach, które prawie ją spełniają.",
    lc_draft_widget("Galeria", "Prawie, ale nie",
      see    = "Ciąg skaczący między −1 i 1, ciąg uciekający do nieskończoności i ciąg, który co dziesiąty wyraz wyskakuje z pasa.",
      action = "szuka pasa, który obala granicę.",
      point  = "Nie wystarczy, że w pasie jest nieskończenie wiele wyrazów. Poza nim może zostać tylko skończona ich liczba.")
  )),

  list(title = "Obliczanie granic", flow = list(
    "Licznik rośnie bez końca i mianownik też. Czy ich iloraz rośnie, maleje, czy się ustala?",
    lc_draft_widget("Galeria", "Ten sam symbol, różne wyniki",
      see    = "Trzy ilorazy typu ∞/∞: jeden dąży do zera, drugi do 2, trzeci do nieskończoności.",
      action = "typuje wynik, a potem przesuwa n.",
      point  = "Symbol nieoznaczony to pytanie, a nie odpowiedź."),
    "Jeden symbol jest szczególnie zdradliwy, bo wygląda na oczywisty.",
    lc_draft_widget("Galeria", "Jeden do nieskończoności", weight = "A", moment = "przypadek brzegowy",
      see    = "Trzy ciągi typu 1 do potęgi ∞, które dążą do 1, do e i do nieskończoności.",
      point  = "„Jeden do nieskończoności” nie musi dawać jedynki."),
    "O wyniku decyduje tempo. Ustalmy więc, kto rośnie szybciej.",
    lc_draft_widget("Piaskownica", "Wyścig ciągów",
      see    = "Ciągi \\(\\ln n\\), \\(n\\), \\(n^2\\), \\(2^n\\) i \\(n!\\) na wspólnym wykresie, także w skali logarytmicznej.",
      action = "zwiększa n i przełącza skalę.",
      point  = "Od pewnego miejsca kolejność się nie zmienia, choć na początku bywa inna."),
    "Skoro wygrywa najszybszy wyraz, można wyłączyć go przed nawias.",
    lc_draft_widget("Przykłady", "Wyłącz najsilniejszy wyraz",
      see    = "Trzy granice liczone krok po kroku.",
      action = "wskazuje najszybciej rosnący wyraz i odsłania następny krok.",
      point  = "Po podzieleniu przez najsilniejszy wyraz reszta znika."),
    lc_draft_formal("Działania na granicach ciągów zbieżnych i symbole nieoznaczone: \\(\\frac{\\infty}{\\infty}\\), \\(\\frac{0}{0}\\), \\(\\infty - \\infty\\), \\(0 \\cdot \\infty\\), \\(1^\\infty\\).")
  )),

  list(title = "Kiedy granica istnieje", flow = list(
    "Niektórych granic nie da się policzyć wprost. Można je jednak złapać z dwóch stron.",
    lc_draft_widget("Piaskownica", "Ciąg w kleszczach",
      see    = "Ciąg \\(\\frac{\\sin n}{n}\\) między ciągami \\(-\\frac{1}{n}\\) i \\(\\frac{1}{n}\\).",
      action = "zwiększa n i dobiera własne ograniczenia dla drugiego ciągu.",
      point  = "Jeśli oba ograniczenia zmierzają do tej samej liczby, ciąg między nimi nie ma wyboru."),
    "Bywa też, że znamy tylko jedno ograniczenie, ale wiemy, że ciąg stale rośnie.",
    lc_draft_widget("Scena", "Ładowanie telefonu",
      see    = "Poziom baterii co minutę i linia 100%.",
      action = "zmienia szybkość ładowania i przesuwa czas.",
      point  = "Kto stale rośnie i nie może przekroczyć pewnego poziomu, musi się do czegoś zbliżać, choć niekoniecznie do tego poziomu."),
    lc_draft_formal("Twierdzenie o trzech ciągach. Ciąg monotoniczny i ograniczony jest zbieżny."),
    "Gdy wiemy, że granica istnieje, czasem można ją po prostu wyliczyć.",
    lc_draft_widget("Przypadek", "Przepis na √2", weight = "A",
      see    = "Pierwiastek z 2 liczony przez powtarzanie jednego przepisu, a obok ciąg podwajany w każdym kroku.",
      point  = "Granicę można wyliczyć z równania dopiero wtedy, gdy wiadomo, że istnieje.")
  )),

  list(title = "Liczba e", flow = list(
    "Bank daje 100% rocznie. Jeśli dopisze odsetki dwa razy w roku po 50%, zysk będzie większy. A gdyby dopisywał je co sekundę?",
    lc_draft_widget("Scena", "Coraz częstsze odsetki",
      see    = "Stan konta po roku przy kapitalizacji rocznej, miesięcznej, dziennej i jeszcze częstszej.",
      action = "zwiększa liczbę dopisań odsetek.",
      point  = "Zysk rośnie, ale nie bez końca: ze złotówki nigdy nie zrobi się więcej niż około 2.718 zł."),
    lc_draft_formal("\\(e = \\lim_{n\\to\\infty}\\left(1 + \\frac{1}{n}\\right)^n\\). Granica istnieje, bo ciąg rośnie i jest ograniczony."),
    lc_draft_widget("Piaskownica", "Ten sam przepis, inna stopa",
      see    = "Ciąg \\(\\left(1 + \\frac{x}{n}\\right)^n\\) i jego granica dla wybranego x.",
      action = "zmienia stopę x, także na ujemną.",
      point  = "Granicą jest \\(e^x\\), więc jedna liczba e obsługuje każdą stopę."),
    "Od czego zacząć, gdy trzeba policzyć granicę ciągu?",
    lc_draft_widget("Pojęcie", "Jak szukać granicy", weight = "B", moment = "domknięcie",
      see    = "Kolejne pytania przy liczeniu granicy: najsilniejszy wyraz, kleszcze, monotoniczność z ograniczeniem, wzorzec liczby e.",
      point  = "Budowa ciągu podpowiada metodę.")
  ))
), sketches = .szkice)
