# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Ciągi i szeregi funkcyjne, szeregi potęgowe", list(

  list(title = "Ciągi funkcyjne", flow = list(
    "Funkcje x, x², x³ i dalsze są na odcinku od 0 do 1 gładkie. Do czego zbliżają się ich wykresy?",
    lc_draft_widget("Galeria", "Punkt po punkcie",
      see    = "Wykresy \\(x^n\\) i kilka zaznaczonych punktów na osi.",
      action = "zwiększa n i śledzi wartości w wybranych punktach.",
      point  = "Każdy punkt zmierza do swojej granicy we własnym tempie, a w granicy powstaje skok."),
    "Czy da się wskazać jedno n, od którego cały wykres jest blisko granicy?",
    lc_draft_widget("Piaskownica", "Pas wokół całego wykresu",
      see    = "Wykres granicy otoczony pasem i kolejne funkcje ciągu.",
      action = "zwęża pas i zwiększa n, dla \\(x^n\\) oraz dla \\(\\frac{x^n}{n}\\).",
      point  = "Przy zbieżności jednostajnej cały wykres wchodzi w pas, a nie tylko pojedyncze punkty."),
    lc_draft_formal("Zbieżność punktowa i jednostajna, czyli \\(\\sup|f_n - f| \\to 0\\). Jednostajna granica funkcji ciągłych jest ciągła."),
    "Wróćmy do gry w ε i N. Tym razem gramy na całym odcinku naraz.",
    lc_draft_widget("Pojęcie", "Gra w dwóch wersjach", weight = "A",
      see    = "Gra z wykładu 01 w dwóch wersjach: numer wybierany dla każdego punktu osobno albo jeden dla wszystkich.",
      point  = "Różnica między zbieżnością punktową a jednostajną to kolejność ruchów.")
  )),

  list(title = "Szeregi funkcyjne", flow = list(
    "Syntezator buduje brzmienie z prostych fal. Ile fal trzeba dodać, żeby z gładkich sinusów powstał sygnał prostokątny?",
    lc_draft_widget("Scena", "Syntezator",
      see    = "Suma kilku fal sinusoidalnych, każda z własnym suwakiem.",
      action = "dodaje kolejne fale i zmienia ich głośność.",
      point  = "Suma gładkich funkcji może zbliżać się do kształtu, który ma skoki."),
    "Przyjrzyjmy się z bliska miejscu, w którym sygnał skacze.",
    lc_draft_widget("Piaskownica", "Uparty ząbek", weight = "A", moment = "przypadek brzegowy",
      see    = "Suma fal przy skoku sygnału prostokątnego i ząbek, który nie maleje.",
      point  = "Dokładanie fal zwęża ząbek, ale nie obniża go do zera."),
    "Kiedy można mieć pewność, że suma nieskończenie wielu funkcji zachowa się dobrze?",
    lc_draft_widget("Pojęcie", "Wspólny ogranicznik",
      see    = "Wykresy kolejnych składników i poziome linie, których żaden z nich nie przekracza, a obok suma tych poziomów.",
      action = "zmienia składniki i patrzy, czy suma poziomów się ustala.",
      point  = "Jeśli zbieżny jest szereg liczbowy ograniczeń, to szereg funkcji jest zbieżny jednostajnie."),
    lc_draft_formal("Kryterium Weierstrassa: jeśli \\(|f_n(x)| \\leq M_n\\) dla każdego \\(x\\) i \\(\\sum M_n < \\infty\\), to \\(\\sum f_n\\) jest zbieżny jednostajnie.")
  )),

  list(title = "Szeregi potęgowe", flow = list(
    "Suma 1 + x + x² + x³ + … ma sens dla x = 0.5, a dla x = 2 już nie. Gdzie przebiega granica?",
    lc_draft_widget("Piaskownica", "Szukaj granicy",
      see    = "Sumy częściowe w zależności od x i oś z zaznaczonym x.",
      action = "przesuwa x i dodaje wyrazy.",
      point  = "Zbieżność trzyma się przedziału wokół środka szeregu."),
    "Szerokość tego przedziału zależy od współczynników.",
    lc_draft_widget("Galeria", "Trzy promienie",
      see    = "Szeregi \\(\\sum n!\\,x^n\\), \\(\\sum x^n\\) i \\(\\sum\\frac{x^n}{n!}\\) z zaznaczonym obszarem zbieżności.",
      action = "typuje promień po współczynnikach.",
      point  = "Promień może być zerem, liczbą dodatnią albo nieskończonością."),
    "Zostają jeszcze same końce przedziału, a z nimi bywa różnie.",
    lc_draft_widget("Galeria", "Co na końcach?",
      see    = "Szeregi \\(\\sum x^n\\), \\(\\sum\\frac{x^n}{n}\\) i \\(\\sum\\frac{x^n}{n^2}\\) sprawdzane w punktach −1 i 1.",
      action = "podstawia końce i wybiera kryterium z wykładu 07.",
      point  = "Promień jest ten sam, a końce trzeba zbadać osobno."),
    lc_draft_formal("Promień zbieżności, na przykład \\(R = \\lim\\left|\\frac{a_n}{a_{n+1}}\\right|\\), gdy ta granica istnieje, i przedział zbieżności.")
  )),

  list(title = "Szereg Taylora", flow = list(
    "Wielomiany Taylora poprawiały się z każdym stopniem. Czy przy nieskończenie wielu wyrazach dostaniemy samą funkcję?",
    lc_draft_widget("Galeria", "Wszędzie albo na odcinku",
      see    = "Funkcje \\(e^x\\) i \\(\\frac{1}{1+x^2}\\) z wielomianami coraz wyższego stopnia.",
      action = "zwiększa stopień i zaznacza, gdzie wielomian trzyma się funkcji.",
      point  = "Funkcja może być gładka wszędzie, a jej szereg działać tylko na odcinku."),
    "Wykres funkcji 1/(1 + x²) nie ma w x = 1 nic podejrzanego. Przeszkoda leży poza osią.",
    lc_draft_widget("Pojęcie", "Przeszkoda na płaszczyźnie",
      see    = "Płaszczyzna zespolona z punktami i oraz −i i kołem zbieżności.",
      action = "powiększa koło, aż dotknie przeszkody.",
      point  = "Szereg wokół zera sięga do najbliższego punktu, w którym mianownik się zeruje, także zespolonego."),
    "Bywa też odwrotnie: szereg działa wszędzie, ale daje nie tę funkcję.",
    lc_draft_widget("Galeria", "Szereg z samych zer", weight = "A", moment = "przypadek brzegowy",
      see    = "Funkcja e^(−1/x²), uzupełniona zerem w x = 0, i jej szereg Taylora złożony z samych zer.",
      point  = "Szereg może być zbieżny wszędzie, a mimo to nie dawać funkcji, z której powstał."),
    "Gotowy szereg można różniczkować i całkować, a wtedy powstają następne.",
    lc_draft_widget("Przykłady", "Nowy szereg ze starego",
      see    = "Szereg geometryczny i trzy funkcje, które z niego wynikają: \\(\\ln(1+x)\\), \\(\\mathrm{arctg}\\,x\\) i \\(\\frac{1}{(1-x)^2}\\).",
      action = "wybiera podstawienie, różniczkowanie albo całkowanie.",
      point  = "Wewnątrz przedziału zbieżności szereg potęgowy traktuje się jak długi wielomian."),
    lc_draft_formal("Szereg Taylora jest zbieżny do \\(f\\) wtedy, gdy reszta \\(R_n(x) \\to 0\\). Różniczkowanie i całkowanie wyraz po wyrazie nie zmienia promienia."),
    "Spójrzmy na całą drogę od ciągów do szeregu Taylora.",
    lc_draft_widget("Pojęcie", "Od ciągu do szeregu Taylora", weight = "B", moment = "domknięcie",
      see    = "Droga pojęć: ciąg, szereg, ciąg funkcyjny, szereg potęgowy, szereg Taylora.",
      point  = "Na każdym kroku pytanie jest to samo: czy ogon jest mały.")
  ))
), sketches = .szkice)
