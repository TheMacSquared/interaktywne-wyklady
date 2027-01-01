# Oznaczenia w wykładach 01–10

Wspólny słownik liter i zapisów (przyjęty 2027-01-01). Przed wprowadzeniem nowego oznaczenia sprawdź, czy pojęcie nie ma go już tutaj; nowe dopisz do tabeli.

## Zasady

1. Oznaczenie z wykładu, w którym pojęcie padło pierwszy raz, obowiązuje we wszystkich następnych.
2. Wielka litera w P(·) to zdarzenie. Parametr warunkowy zapisujemy w całości, np. P(D | I), bez skrótu d.
3. Znany wzór podajemy przez `risk_formula_known()`: z numerem i odsyłaczem do wykładu źródłowego, bez nowego numeru i bez objaśniania części.
4. Egzemplarze i warianty (wentylatory, hale, detektory, oferty, dostawcy, łożyska, audytorzy, instalacje) mają numery 1, 2, 3, nie litery A, B, C. Litery A i B zostają dla zdarzeń.
5. Wynik detektora zapisujemy słowem: P(A | alarm), P(Aᶜ | cisza), bez emoji. Zapis podręcznikowy + i − wspomina raz wykład 03.

## Słownik

| Oznaczenie | Znaczenie | Pierwszy raz | Wraca w |
|---|---|---|---|
| A, Aᶜ | zdarzenie, o które pytamy, i jego brak | 01 | 02, 03 |
| B; B₁, …, Bₖ | warunek; układ zupełny | 02 | 03 |
| alarm, cisza | wynik detektora | 03 | 10 |
| p* | próg reakcji | 03 | |
| p | prawdopodobieństwo zdarzenia w jednej próbie | 04 | 05, 06, 09 |
| n | liczba prób, obserwacji lub elementów | 01 | 04–08, 10 |
| X | zmienna losowa: liczba zdarzeń, liczba prób, pomiar | 04 | 05, 06 |
| F | dystrybuanta | 04 | 06, 07 |
| E(X), Var(X) | wartość oczekiwana, wariancja | 04 | 05, 07 |
| p_U | górna granica po serii bez zdarzeń | 04 | 10 |
| f | gęstość | 06 | 07 |
| μ, σ | średnia i odchylenie standardowe rozkładu normalnego | 06 | |
| T | czas życia | 07 | 08 |
| R(t) | niezawodność, P(T > t) | 07 | 08, 10 |
| R(t \| s) | niezawodność na kolejne t godzin przy wieku s | 07 | 10 |
| h(t), H(t) | hazard, hazard skumulowany | 07 | |
| λ; β, η | wykładniczy: intensywność; Weibull: kształt, skala | 07 | 08, 10 |
| MTTF | średni czas do awarii | 07 | 08, 10 |
| R_sys, T_sys | niezawodność i czas życia całego systemu | 08 | 10 |
| R_szer, R_rów | niezawodność układu szeregowego, równoległego | 08 | 09, 10 |
| R₁, R₂ | wentylator 1, wentylator 2 | 08 | 10 |
| R_C, R_Z | sterownik, zasilanie | 08, 10 | 10 |
| R bez indeksu | niezawodność jednego z jednakowych elementów | 08 | |
| E₁, E₂, …, Eₙ | zdarzenie „element i działa” | 08 | |
| q | prawdopodobieństwo wspólnej przyczyny | 08 | 09 |
| I_B(i) | istotność Birnbauma | 08 | 09 |
| TOP (pismem prostym) | zdarzenie szczytowe | 09 | 10 |
| I, D, S | zdarzenie inicjujące (zapłon, przegrzanie), brak wykrycia, niepowodzenie zabezpieczenia | 09 | 10 |
| S₁, S₂ | niepowodzenie instalacji gaśniczej 1, instalacji 2 | 09 | |
| D₀, S₀ | lokalne niepowodzenie, bez wspólnej przyczyny C | 09 | |
| W₁, W₂, Z | awaria wentylatora 1, wentylatora 2, rozdzielnicy | 09 | |
| K₁, …, Kₘ | minimalne przekroje | 09 | |
| r | względna redukcja parametru | 09 | 10 |

Gotowość (07) zapisujemy słowem, także we wzorze.

## Litery o kilku znaczeniach

Zapisy utrwalone w literaturze zostają; każde użycie ma definicję na miejscu.

| Litera | Znaczenia |
|---|---|
| β | indeks niezawodności (06), kształt Weibulla (07), współczynnik β wspólnej przyczyny (08) |
| α | rząd kwantyla (05, 06), kształt rozkładu gamma (07) |
| c | koszt reakcji (03), liczba dopuszczalna w planie odbioru (04), próg (06), czas cenzorowania (07) |
| L, S | obciążenie i wytrzymałość (06); L także strata (03), S także niepowodzenie zabezpieczenia (09, 10) |
| r | liczba sukcesów (05), względna redukcja (09, 10) |
| d | rozrzut dostawców (05), liczba awarii w danych (07) |
