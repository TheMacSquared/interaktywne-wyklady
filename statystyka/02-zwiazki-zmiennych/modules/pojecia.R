# Szuflada pojęć wykładu 02 (shared/lc_drawer.js) ----------------------------
#
# Karta pojęcia pojawia się w szufladzie, gdy czytelnik dojdzie do kotwicy `at`.
# W statystyce nie ma numerowanych definicji ani wzorów, więc kotwicą jest id
# sekcji z lc_h2() (atrybut data-lc-section), w której pojęcie pada.
# Definicje są skrótem przypominajki, nie kopią tekstu wykładu; tam, gdzie
# hasło jest w statystyka/R/glossary.R, trzymamy się jego sformułowań.

zwiazki_terms <- list(
  lc_term("zwiazek", "Związek zmiennych", at = "ch1-mapa",
    def = "Znajomość wartości jednej zmiennej mówi coś o drugiej. Dzielimy obserwacje według jednej zmiennej i porównujemy rozkład drugiej w grupach: gdy się różnią, zmienne są związane."),
  lc_term("krzyzowa", "Tabela krzyżowa (kontyngencji)", at = "ch2-kontrola",
    def = "Wiersze to kategorie jednej zmiennej jakościowej, kolumny drugiej, a w komórce liczba obserwacji mających obie cechy naraz."),
  lc_term("wierszowe", "Procenty wierszowe", at = "ch2-kontrola",
    def = "Procenty liczone osobno w każdym wierszu tabeli krzyżowej; każdy wiersz sumuje się do 100%. Grupy różnej wielkości porównujemy procentami, nie liczebnościami."),
  lc_term("warunkowy", "Rozkład warunkowy", at = "ch2-kontrola",
    def = "Rozkład zmiennej w grupie obserwacji o ustalonej wartości innej zmiennej, np. wynik kontroli wśród kobiet albo pensje w jednej branży."),
  lc_term("grupy", "Porównanie grup", at = "ch3-branze",
    def = "Związek zmiennej ilościowej z jakościową opisują mediany lub średnie w grupach i różnica między nimi. Pudełka obok siebie pokazują też rozrzut i to, jak bardzo grupy się zachodzą."),
  lc_term("rozrzut", "Wykres rozrzutu", at = "ch4-staz",
    def = "Wykres dwóch zmiennych ilościowych: każda obserwacja to punkt o współrzędnych \\((x, y)\\). Linie średnich dzielą go na ćwiartki zgodne i niezgodne."),
  lc_term("r", "Korelacja Pearsona", at = "ch4-pearson", symbol = "r",
    def = "Siła i kierunek związku liniowego dwóch zmiennych ilościowych, od \\(-1\\) do \\(+1\\), bez jednostek. Znak to kierunek, \\(|r|\\) to ciasność punktów wokół prostej, nie jej nachylenie.",
    tex = "r = \\frac{\\sum (x_i - \\bar{x})(y_i - \\bar{y})}{\\sqrt{\\sum(x_i-\\bar{x})^2 \\cdot \\sum(y_i-\\bar{y})^2}}"),
  lc_term("r2", "Współczynnik determinacji", at = "ch4-pearson", symbol = "r^2",
    def = "Kwadrat \\(r\\): część zmienności \\(y\\), którą da się przypisać liniowemu związkowi z \\(x\\)."),
  lc_term("anscombe", "Kwartet Anscombe’a", at = "ch5-anscombe",
    def = "Cztery zbiory o niemal identycznych średnich, wariancjach i \\(r\\), a zupełnie różnych chmurach punktów. Przed interpretacją \\(r\\) obejrzyj wykres rozrzutu."),
  lc_term("nieliniowy", "Związek nieliniowy", at = "ch5-nieliniowosc",
    def = "Silny, ale zakrzywiony związek może dać \\(r\\) bliskie zeru. \\(r \\approx 0\\) oznacza brak związku liniowego, a nie brak związku."),
  lc_term("odstajaca", "Wartość odstająca", at = "ch5-odstajaca",
    def = "Obserwacja znacznie odbiegająca od pozostałych. Jeden taki punkt potrafi wyraźnie zmienić \\(r\\); podaje się wynik z nim i bez niego."),
  lc_term("zaklocajaca", "Zmienna zakłócająca", at = "ch5-pozorna",
    def = "Zmienna wpływająca na obie badane zmienne, np. temperatura na sprzedaż lodów i liczbę utonięć. Może wytworzyć korelację pozorną."),
  lc_term("pozorna", "Korelacja pozorna", at = "ch5-pozorna",
    def = "Związek dwóch zmiennych, który nie wynika z ich wzajemnej zależności, lecz np. ze wspólnej zmiennej zakłócającej. Korelacja to nie przyczyna."),
  lc_term("simpson", "Paradoks Simpsona", at = "ch5-simpson",
    def = "Związek w połączonych danych ma inny, nawet przeciwny kierunek niż w każdej z grup osobno. Odwrócenie bierze się z różnic między grupami.")
)

zwiazki_drawer <- lc_drawer(zwiazki_terms)
