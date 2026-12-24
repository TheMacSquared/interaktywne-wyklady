# Plan rozdziałów: krótka narracja, między nią widgety, na końcu formalizm (shared/lc_draft.R).
# Widgety bez `figure` są do zbudowania.

.chapters <- lc_draft_chapters("Funkcje", list(

  list(title = "Funkcje potęgowe", flow = list(
    "Zbiornik w kształcie sześcianu ma być dwa razy większy w każdą stronę. Ile razy więcej farby i ile razy więcej wody potrzeba?",
    lc_draft_widget("Scena", "Powiększ zbiornik",
      see    = "Sześcian, licznik farby na ściany i licznik wody w środku.",
      action = "zmienia długość boku.",
      point  = "Farba rośnie z kwadratem boku, a woda z sześcianem."),
    "Wykładnik nie musi być równy 2 ani 3. Co się dzieje, gdy jest ułamkiem albo liczbą ujemną?",
    lc_draft_widget("Galeria", "Rodzina potęg",
      see    = "Wykresy \\(x^a\\) dla wykładników 3, 2, 1/2, 1/3, −1 i −2.",
      action = "typuje kształt i dziedzinę, a potem odsłania wykres.",
      point  = "Wykładnik decyduje o kształcie wykresu i o tym, dla jakich x funkcja ma sens."),
    lc_draft_formal("Własności potęg, dziedzina \\(x^a\\) zależna od \\(a\\), pierwiastek jako funkcja odwrotna do potęgi."),
    "Z pola kwadratu odczytasz bok. Z x² nie zawsze odczytasz x.",
    lc_draft_widget("Piaskownica", "Kiedy da się wrócić", weight = "A", moment = "przypadek brzegowy",
      see    = "Wykres x² i pozioma linia, a obok ten sam wykres ograniczony do połowy.",
      point  = "Odwrócić można tylko funkcję, która nie przyjmuje dwa razy tej samej wartości.")
  )),

  list(title = "Funkcja wykładnicza", flow = list(
    "Dwie oferty pracy z tą samą pensją na start. W jednej co roku stała kwota podwyżki, w drugiej stały procent.",
    lc_draft_widget("Scena", "Dwie oferty",
      see    = "Pensje z obu ofert rok po roku.",
      action = "ustala kwotę i procent, a potem przesuwa lata.",
      point  = "Stały procent na początku przegrywa, ale w końcu wyprzedza stałą kwotę."),
    "Stały procent może też oznaczać ubywanie.",
    lc_draft_widget("Scena", "Stygnąca herbata", weight = "B",
      see    = "Stygnąca herbata: co minutę znika stały procent różnicy do temperatury pokoju.",
      point  = "Stały procent w dół też nigdy nie dochodzi do końca."),
    "A gdyby zamiast stałej kwoty rywalem była szybko rosnąca potęga?",
    lc_draft_widget("Piaskownica", "Wyścig z potęgą",
      see    = "Funkcja wykładnicza i potęgowa w oknie, które można oddalać.",
      action = "wybiera wykładnik i podstawę, a potem oddala okno.",
      point  = "Funkcja wykładnicza o podstawie większej od 1 wyprzedzi w końcu każdą potęgę."),
    lc_draft_formal("Funkcja \\(a^x\\) dla \\(a > 0\\), \\(a \\neq 1\\): dziedzina, zbiór wartości, monotoniczność i \\(a^{x+y} = a^x a^y\\).")
  )),

  list(title = "Logarytm", flow = list(
    "Pieniądze na lokacie rosną o stały procent. Po ilu latach będzie ich dwa razy więcej?",
    lc_draft_widget("Scena", "Lata do podwojenia",
      see    = "Kapitał rok po roku i linia oznaczająca podwojenie.",
      action = "zmienia oprocentowanie i odczytuje liczbę lat.",
      point  = "Pytanie „po ilu latach” to pytanie o wykładnik."),
    "Zanim narysujemy wykres, spójrzmy na jedną znajomą równość.",
    lc_draft_widget("Pojęcie", "Trzy pytania o 2³ = 8", weight = "A",
      see    = "Równość 2³ = 8 z zasłoniętą kolejno każdą z trzech liczb.",
      point  = "Potęga, pierwiastek i logarytm to trzy pytania o tę samą równość."),
    "Na to samo pytanie odpowiada wykres funkcji wykładniczej czytany w drugą stronę.",
    lc_draft_widget("Pojęcie", "Ten sam wykres, zamienione osie",
      see    = "Wykres \\(a^x\\), prosta y = x i odbity wykres logarytmu.",
      action = "przesuwa punkt po jednym wykresie i śledzi jego odbicie.",
      point  = "Logarytm odwraca funkcję wykładniczą."),
    lc_draft_formal("\\(\\log_a x = y \\Leftrightarrow a^y = x\\), a stąd \\(\\log_a(xy) = \\log_a x + \\log_a y\\) dla dodatnich \\(x, y\\)."),
    "Ta własność tłumaczy, po co na wykresach używa się skali logarytmicznej.",
    lc_draft_widget("Piaskownica", "Od mrówki do góry",
      see    = "Oś z rozmiarami od mrówki do ośmiotysięcznika, w skali zwykłej i logarytmicznej.",
      action = "przełącza skalę i mierzy odległości na osi.",
      point  = "W skali logarytmicznej równe odległości oznaczają równe ilorazy.")
  )),

  list(title = "Miara łukowa i okrąg", flow = list(
    "Koło roweru obróciło się o pewien kąt. Jaką drogę przejechał rower? Stopnie w tym nie pomagają.",
    lc_draft_widget("Pojęcie", "Nawiń promień na okrąg",
      see    = "Okrąg i odcinek o długości promienia, który układa się wzdłuż łuku.",
      action = "nawija kolejne promienie i liczy, ile mieści się w pełnym obrocie.",
      point  = "Kąt w radianach mówi, ile promieni ma łuk."),
    "Teraz obróćmy koło i zapisujmy, jak wysoko jest jeden punkt na jego obwodzie.",
    lc_draft_widget("Scena", "Punkt na kole",
      see    = "Obracające się koło z zaznaczonym punktem, a obok wykres jego wysokości.",
      action = "obraca koło w obie strony.",
      point  = "Sinus to wysokość punktu na okręgu, a wykres to zapis jego ruchu."),
    lc_draft_formal("Radian, długość łuku \\(s = r\\theta\\), sinus i cosinus jako współrzędne punktu na okręgu jednostkowym."),
    "Zostaje trzecia funkcja: tangens. Ustawmy w środku koła latarkę.",
    lc_draft_widget("Pojęcie", "Latarka i ściana", weight = "A", moment = "przypadek brzegowy",
      see    = "Promień latarki pada ze środka okręgu na pionową ścianę, a plama światła wędruje w górę.",
      point  = "Tangens to wysokość plamy, a przy 90° plama ucieka do nieskończoności.")
  )),

  list(title = "Własności funkcji trygonometrycznych", flow = list(
    "Ten sam dźwięk może być głośniejszy, wyższy albo opóźniony. Na wykresie to trzy różne zmiany tej samej fali.",
    lc_draft_widget("Piaskownica", "Trzy pokrętła fali",
      see    = "Fala \\(A\\sin(\\omega t + \\varphi)\\) na tle fali wzorcowej.",
      action = "zmienia głośność, wysokość dźwięku i przesunięcie.",
      point  = "Amplituda, częstość i faza zmieniają wykres niezależnie od siebie."),
    "Pozostałe wzory z trygonometrii nie wymagają wkuwania. Są zapisane w symetrii okręgu.",
    lc_draft_widget("Galeria", "Symetrie okręgu",
      see    = "Punkt dla kąta θ oraz punkty dla −θ, π − θ, π + θ i θ + 2π.",
      action = "przełącza kąty i porównuje współrzędne.",
      point  = "Wzory redukcyjne to symetrie okręgu."),
    lc_draft_formal("Okres, parzystość cosinusa, nieparzystość sinusa i \\(\\sin^2 x + \\cos^2 x = 1\\)."),
    "Cztery rodziny funkcji opisują cztery rodzaje zmian.",
    lc_draft_widget("Galeria", "Mapa funkcji", weight = "B", moment = "domknięcie",
      see    = "Cztery rodziny funkcji i po jednym zjawisku: skala, wzrost, pytanie o czas, drganie.",
      point  = "Rodzaj zmiany podpowiada rodzaj funkcji.")
  ))
), sketches = .szkice)
