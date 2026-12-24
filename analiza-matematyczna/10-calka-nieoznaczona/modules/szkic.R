# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Całka nieoznaczona", list(

  list(title = "Funkcja pierwotna", flow = list(
    "Znasz prędkość samochodu w każdej chwili. Czy wiesz, gdzie on teraz jest?",
    lc_draft_widget("Scena", "Skąd ruszył samochód",
      see    = "Trzy samochody o tym samym wykresie prędkości, które startują z różnych miejsc.",
      action = "przesuwa miejsca startu i porównuje wykresy położenia.",
      point  = "Prędkość wyznacza przebytą drogę, ale nie mówi, skąd samochód ruszył."),
    "Na wykresie to cała rodzina krzywych o tym samym nachyleniu.",
    lc_draft_widget("Galeria", "Rodzina przesuniętych krzywych",
      see    = "Funkcja i jej funkcje pierwotne, różniące się tylko przesunięciem w pionie.",
      action = "przesuwa krzywą i wskazuje punkt, przez który ma przejść.",
      point  = "Jeden znany punkt wybiera z rodziny jedną krzywą."),
    lc_draft_formal("\\(\\int f(x)\\,dx = F(x) + C\\) na przedziale. Całki funkcji podstawowych."),
    "Uwaga na dziedzinę z przerwą.",
    lc_draft_widget("Galeria", "Dwie stałe", weight = "B", moment = "przypadek brzegowy",
      see    = "Funkcja 1/x i jej funkcje pierwotne, przesuwane osobno po obu stronach zera.",
      point  = "Na każdym kawałku dziedziny stała może być inna."),
    lc_draft_widget("Przykłady", "Zgadnij i sprawdź",
      see    = "Trzy proste całki i miejsce na odpowiedź, która od razu jest różniczkowana.",
      action = "proponuje funkcję i poprawia stały mnożnik.",
      point  = "Każdą całkę można sprawdzić przez różniczkowanie.")
  )),

  list(title = "Całkowanie przez części", flow = list(
    "Rosnący prostokąt z wykładu o pochodnej można czytać także od tyłu. Tym razem znamy cały prostokąt, a szukamy jednej z jego części.",
    lc_draft_widget("Pojęcie", "Dwa pola w prostokącie",
      see    = "Krzywa dzieli prostokąt na dwa obszary: jeden przy osi v, drugi przy osi u.",
      action = "przesuwa koniec krzywej i porównuje oba pola.",
      point  = "Znając jedno pole i cały prostokąt, dostajemy drugie pole."),
    lc_draft_formal("\\(\\int u\\,dv = uv - \\int v\\,du\\)."),
    "Wzór tylko zamienia jedną całkę na drugą. Czy na łatwiejszą, zależy od wyboru części.",
    lc_draft_widget("Przykłady", "Co wybrać za u?",
      see    = "Całki z \\(xe^x\\), \\(x\\ln x\\) i \\(\\ln x\\), każda z dwoma możliwymi wyborami.",
      action = "wybiera u i patrzy, czy nowa całka jest prostsza.",
      point  = "Dobre u po zróżniczkowaniu staje się prostsze."),
    "Bywa, że po dwóch krokach stoimy tam, gdzie zaczęliśmy.",
    lc_draft_widget("Przykłady", "Całka, która wraca", weight = "A", moment = "przypadek brzegowy",
      see    = "Całka z eˣ sin x, która po dwóch krokach wraca do początku.",
      point  = "Powrót nie jest porażką: szukaną całkę można wyliczyć z równania.")
  )),

  list(title = "Całkowanie przez podstawienie", flow = list(
    "Ten sam wykres narysowany w innej skali ma szersze i niższe słupki. Czy pole się zmieniło?",
    lc_draft_widget("Piaskownica", "Ta sama całka w dwóch zmiennych",
      see    = "Słupki nad osią x i odpowiadające im słupki nad osią u = g(x).",
      action = "zmienia podstawienie i śledzi jeden słupek na obu wykresach.",
      point  = "Szerokość i wysokość słupka się zmieniają, a jego pole zostaje takie samo."),
    lc_draft_formal("\\(\\int f(g(x))\\,g'(x)\\,dx = \\int f(u)\\,du\\), a w całce oznaczonej granice zmieniają się na \\(g(a)\\) i \\(g(b)\\)."),
    "Najczęstszy błąd przy podstawieniu zdradza się na wykresie.",
    lc_draft_widget("Przypadek", "Zapomniane granice", weight = "A",
      see    = "Rachunek z podstawieniem, w którym zostały stare granice, i wykres, który zdradza błąd.",
      point  = "Razem ze zmienną zmieniają się granice."),
    "W praktyce trzeba zauważyć funkcję wewnętrzną i jej pochodną.",
    lc_draft_widget("Przykłady", "Znajdź funkcję w środku",
      see    = "Trzy całki z ukrytą funkcją złożoną.",
      action = "zaznacza funkcję wewnętrzną i jej pochodną, a potem odsłania rachunek.",
      point  = "Podstawienie to reguła łańcuchowa czytana od tyłu.")
  )),

  list(title = "Funkcje wymierne", flow = list(
    "Wykres skomplikowanego ułamka ma dwie asymptoty pionowe. Wygląda tak, jakby złożono go z dwóch prostych hiperbol.",
    lc_draft_widget("Piaskownica", "Suma dwóch hiperbol",
      see    = "Wykres funkcji wymiernej i dwa ułamki proste, z których powstał.",
      action = "zmienia liczniki ułamków prostych, aż ich suma pokryje się z wykresem.",
      point  = "Trudny ułamek można rozłożyć na proste, a te już umiemy całkować."),
    "Współczynników nie trzeba zgadywać. Wystarczy porównać liczniki.",
    lc_draft_widget("Przykłady", "Rozkład krok po kroku",
      see    = "Trzy funkcje wymierne: o różnych pierwiastkach mianownika, o pierwiastku podwójnym i z ilorazem wielomianów do wykonania na początku.",
      action = "wybiera postać rozkładu i odsłania kolejne kroki.",
      point  = "O postaci rozkładu decyduje mianownik."),
    "Po rozkładzie zostaje tylko kilka typów całek.",
    lc_draft_widget("Galeria", "Co wyjdzie z całki?",
      see    = "Cztery ułamki: \\(\\frac{1}{x-a}\\), \\(\\frac{1}{(x-a)^2}\\), \\(\\frac{1}{x^2+1}\\) i \\(\\frac{x}{x^2+1}\\) z funkcjami pierwotnymi.",
      action = "dopasowuje ułamek do logarytmu, funkcji wymiernej albo arcusa tangensa.",
      point  = "Po mianowniku i liczniku widać, jakiego rodzaju funkcja będzie wynikiem."),
    lc_draft_formal("Ułamki proste pierwszego i drugiego rodzaju oraz ich całki."),
    "Czy każdą całkę da się policzyć taką czy inną metodą?",
    lc_draft_widget("Galeria", "Całki bez wzoru", weight = "A", moment = "przypadek brzegowy",
      see    = "Kilka prostych wzorów, w tym e^(−x²) i sin x / x, bez elementarnej funkcji pierwotnej.",
      point  = "Nie każdą całkę da się zapisać znanymi funkcjami, choć pole istnieje."),
    "Metod jest kilka. Wybór podpowiada wygląd wzoru.",
    lc_draft_widget("Pojęcie", "Od czego zacząć?", weight = "A", moment = "domknięcie",
      see    = "Mapa pytań: tablica, funkcja w środku, iloczyn, ułamek.",
      point  = "Metodę wybiera się po budowie wzoru, a nie po kolei.")
  ))
), sketches = .szkice)
