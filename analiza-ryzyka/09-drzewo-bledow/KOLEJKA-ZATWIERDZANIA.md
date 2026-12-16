# Wykład 09 — kolejka zatwierdzania prototypów

Stan: 14 grudnia 2026 (decyzje na końcu pliku; inwentarz poniżej opisuje stan sprzed decyzji). Opis i uzasadnienie w
[PUNKTY-STOP-PROPOZYCJA.md](PUNKTY-STOP-PROPOZYCJA.md).

Oglądanie (z katalogu repo, osobny port, bez restartu huba):

```r
system("Rscript scripts/build_static.R analiza-ryzyka/09-drzewo-bledow")   # → dist/analiza-ryzyka/09-drzewo-bledow.html
```

Każdy prototyp ma złotą plakietkę „Prototyp Pn · rodzaj” i stoi w miejscu,
w którym miałby zostać. Tam, gdzie są warianty, nad panelem jest notka
„Wariant: …”. Istniejące widgety zostały obok do porównania.

## Inwentarz

| Rozdz. | Prototyp | Rodzaj | Plik | Decyzja do podjęcia |
|---|---|---|---|---|
| 1 | P1 „Protokół po pożarze” | scena | sc | przyjąć / odrzucić; historia ogólna czy prawdziwe zdarzenie |
| 1 | P2 „Od »awarii chłodni« do zdarzenia szczytowego” | pojęcie (kadry) | sc | przyjąć / odrzucić |
| 1 | P3 „Trzy piętra drzewa” | pojęcie (kadry) | dr | przyjąć / odrzucić |
| 2 | P4A „Jutro egzamin o ósmej” | scena | sc | P4A (budzik) czy P4B (Bananpol) |
| 2 | P4B „Ta sama para urządzeń, dwie instalacje” | scena | sc | jak wyżej |
| 2 | P5 „Utrata kontroli nad zapłonem” | piaskownica | sc | zastępuje konstruktor z listą wyboru |
| 2 | P6A „Zapal liście, sprawdź szczyt” | piaskownica | sc | P6A, P6B albo oba; P6A zastępuje panel pól wyboru |
| 2 | P6B „Osiem kombinacji, trzy zapalają szczyt” | galeria | dr | jak wyżej |
| 2 | P7 „Ten sam system w dwóch językach” | pojęcie | dr | przyjąć / odrzucić |
| 3 | P8 „Liczby wchodzą od dołu” | pojęcie (kadry) | dr | przyjąć / odrzucić |
| 3 | P9 „Parametry małego drzewa” | piaskownica | sc | zastępuje widget ggplot „Obliczenia” |
| 3 | P10 „Suma liczy narożnik dwa razy” | przypadek brzegowy | wy | przyjąć / odrzucić |
| 4 | P11A „Najkrótsze drogi do szczytu” | galeria | dr | P11A (przełącznik) czy P11B (obok siebie); zastępuje „Wybierz przekrój” |
| 4 | P11B „Dwa minimalne przekroje” | galeria | dr | jak wyżej |
| 4 | P12 „Dwa wystąpienia, jedno źródło” | przypadek brzegowy | wy | zastępuje panel z samymi odczytami |
| 4 | P13 „Dwa kanały, jedno zasilanie” | pojęcie (kadry) | dr | przyjąć / odrzucić |
| 4 | P14 „Wspólna przyczyna jako most” | piaskownica | sc | zastępuje „Trzy minimalne przekroje”; wymaga zmiany dwóch zdań tekstu (niżej) |
| 5 | P15 „Dwa światy jednego liścia” | pojęcie | dr | przyjąć / odrzucić |
| 5 | P16A „Ta sama redukcja każdego liścia” | piaskownica | wy | P16A (słupki) czy P16B (pole); zastępuje widget ggplot |
| 5 | P16B „Ryzyko jako pole prostokąta” | piaskownica | wy | jak wyżej |
| 6 | P17 „Zapomniany zawór” | przypadek brzegowy (kadry) | dr | przyjąć / odrzucić |
| 6 | P18 „Przedział zamiast punktu” | pojęcie | wy | przyjąć / odrzucić |
| 7 | P19A „Jedno drzewo, pięć pytań” (przełącznik) | domknięcie | dr | P19A, P19B albo oba |
| 7 | P19B „Jedno drzewo, pięć pytań” (karta) | domknięcie | dr | jak wyżej |

Pliki: `modules/stop_proto_<plik>.R` i `modules/proto_<plik>.js` (grupa `dr`
nie ma własnego JS: jej sceny rysuje `modules/sceny.js`); wspólne narzędzia
w `modules/stop_proto_common.R` i `modules/sceny.js`.

## Poprawki istniejących obrazów (już w `block.R`)

- „Parametry małego drzewa”: liczby z suwaków stoją przy węzłach, liście D i S
  są pod bramką OR (wcześniej gałęzie krzyżowały się pod inicjacją), bez
  siatki i osi.
- „Ta sama redukcja względna”: stała oś Y do 0.00063 z linią wyjściowego
  P(TOP), wartości nad słupkami, oś bez notacji 1e-04.
- Nie zmienione: panel „Trzy minimalne przekroje” nadal czyta suwaki
  z rozdziału 3, bo tekst wykładu opisuje tę zależność wprost.

## Znane słabości

- P1: historia jest fikcyjna i nie należy do Bananpolu; kartki to zwykłe
  prostokąty, bez symboli bramek (celowo, pojęcie pada później).
- P6B: w miniaturach zdarzenie pośrednie ma napis „D ∪ S”, ciasno w ramce.
- P8, P9: przy stanie bazowym 6 kratek z 10 000 to mały znak w rogu siatki;
  taka jest skala zjawiska. Liczba kratek jest zaokrąglona (6 przy 6.3).
- P9: suwaki mają te same zakresy co stary widget; przy maksimum P(TOP)
  rośnie 24-krotnie i blok kratek ma 10 × 30.
- P12: przy q = 0.01 długi odczyt „100 razy za mało” spycha lupę do nowego
  wiersza.
- P13, kadr 5: drzewo naiwne (cztery liście) jest wyraźnie mniejsze od
  zredukowanego.
- P14: panel jest wysoki (drzewo i wykres); na niskim ekranie nie mieści się
  w jednym widoku. Liść C ma pod sobą literę „q”, nie liczbę.
- P16A: oś Y kończy się na 100% bez podpisu ostatniej kreski.
- P16B: osie mają różne skale, więc proporcje boków prostokąta nic nie znaczą;
  znaczenie ma tylko pole.
- P18: oś Y w jednostkach „na 10 000 magazyno-lat”, a napisy przy punktach
  w prawdopodobieństwach.
- P19A, widok „Co najpierw?”: procenty stoją w miejscu prawdopodobieństw liści.
- Żaden panel nie był sprawdzany na wąskim ekranie ani w trybie ciemnym.

## Po decyzjach

- Przyjęte: `proto = FALSE` w `f9p_panel()` (zwykła plakietka rodzaju),
  usunąć notki `f9p_variant()` i zastąpiony widget wraz z jego kodem serwera
  w `block.R`; dopasować tekst wokół (polecenia `risk_try()` odnoszą się dziś
  do starych widgetów).
- P14 po przyjęciu: zmienić zdanie „Panel korzysta z suwaków detekcji
  i tłumienia z rozdziału o rachunku…” oraz koniec polecenia „…wróć do
  rozdziału o rachunku i zmniejsz tam P(braku detekcji) do zera”.
- P9 po przyjęciu: usunąć `f9_init`, `f9_detect`, `f9_suppress` dopiero razem
  ze starym panelem wspólnej przyczyny, który z nich korzysta.
- Odrzucone: usunąć obiekt i jego scenę albo rycinę z plików grupy oraz
  wiersz z testu `tests/testthat/test-f9-browser.R`.
- Pliki `dr`, `sc`, `wy` nazwać według rozdziałów, gdy lista się ustali.

## Decyzje: wszystkie rozdziały, 14 grudnia 2026

Przyjęte, bez złotej plakietki (`f9p_accepted` w `modules/stop_proto_common.R`).
Rozdziałów jest osiem: dawny rozdział 4 podzielono na „Minimalny przekrój”
i „Powtórzone zdarzenie i wspólna przyczyna”.

| Punkt | Stan |
|---|---|
| P1 „Protokół po pożarze” | przyjęty; kierownik Bananpolu czyta dwa protokoły z branży; pierwszy kadr jako statyczny panel otwiera rozdział 1 (`f9p_1_open_ui`), scena stoi przed głosowaniem |
| P2 „Od »awarii chłodni« do zdarzenia szczytowego” | przyjęty; próg 14.5 °C jak w wykładzie 08 (także w przykładzie 9.1) |
| P3 „Trzy poziomy drzewa” | przyjęty; zastąpił listę trzech rodzajów zdarzeń |
| P4B „Te same usterki, dwie instalacje gaśnicze” | przyjęty; stoi po głosowaniu AND/OR, które otwiera rozdział 2 (wynik „TO ZALEŻY”) |
| P4A | usunięty (`f9p_4a_ui`) |
| P5 i stary konstruktor z listą wyboru | odrzucone i usunięte (scena `konstruktor`, sekcja „Bramki AND i OR bez liczb”) |
| P6A „Zapal liście, sprawdź szczyt” + P6B „Osiem kombinacji” | przyjęte oba; P6B odsłania przycisk pod piaskownicą jako odpowiedź; stary panel z polami wyboru usunięty |
| P7 „Ten sam system w dwóch językach” | przyjęty; przepisany na wentylatory A, B (0.92, 0.95) z wykładu 08; stoi przed wzorami 9.1–9.3 |
| P8, P9, P10 | przyjęte; otwierają sekcje rozdziału 3; ramka „Dane Bananpolu” przeniesiona do rozdziału 3; rycina `f9m_tree` zdjęta ze strony |
| P11A „Najkrótsze drogi do szczytu” | przyjęty; otwiera rozdział 4 |
| P11B | usunięty (`f9p_11b_ui`) |
| P12 „Dwa wystąpienia, jedno źródło” | przyjęty; stoi po przykładzie 9.6 |
| P13 „Dwa wentylatory, jedna rozdzielnica” | przyjęty; otwiera rozdział 5; liczby z wykładu 08: naiwnie 0.00531, poprawnie 0.01396 = 1 − 0.98604; przykład 9.6 przepisany na te same dane |
| P14 „Wspólna przyczyna w drzewie” | 2026-12-15: zastąpiony sceną w 5 kadrach na drzewie Bananpolu (jeden liść C, droga {I, C}, 0.000674, podłoga 0.00005); stara piaskownica z architekturami i ryciną `f9_wspolna` usunięta; redundancja tylko w przykładzie 9.7 (b) jako dwie instalacje gaśnicze |
| P15 „Dwa światy jednego liścia” | przyjęty; otwiera rozdział 6 |
| P16A „Ta sama redukcja każdego liścia” | przyjęty |
| P16B | usunięty (`f9p_16b_ui`, rycina `f9_pole`) |
| P17 „Zapomniany zawór” | przyjęty; otwiera rozdział 7; zawór wraca z protokołu nr 2 (P1) |
| P18 „Przedział zamiast punktu” | przyjęty; odczyty w jednostkach „na 10 000” |
| P19A „Jedno drzewo, pięć pytań” | przyjęty; otwiera rozdział 8; etykiety spadku TOP w procentach |
| P19B | usunięty (`f9p_19b_ui`) |

Listy punktowane zamienione na panele kart (`f9p_cards_ui`): „Dwa minimalne
przekroje drzewa Bananpolu”, „Dwie reguły porządkowania”, „Pięć pytań przeglądu
eksperckiego”, „Pięć reguł drzewa błędów”. Pułapki powtarzające to, co pokazuje
scena, usunięte. Dawne ryciny `f9m_*` (`modules/wykresy.R`, `wykresy.js`) nie
stoją już na stronie; pliki zostały, bo ich rachunek sprawdzają testy
`test-f9-wykresy.R` i `test-mission-analysis.R` (tak samo jak w wykładach 07 i 08).

## Decyzja: scena P1, 14 grudnia 2026

Uwaga prowadzącego: rozwidlenie pod „Hala spłonęła” sugerowało dwie rozłączne
drogi, a oznacza dwa warunki konieczne. Z czterech prototypów (dwa tory, dziury
w ochronie, drzewo z klamrą, dwie kartki) wybrany wariant B „Dziury w ochronie”:
ogień po lewej, hala po prawej, między nimi ochrona z dwóch ogniw; kadr „bez
ognia” pokazuje, że sama dziura nie wystarcza. Stoi jako P1; pozostałe warianty
i dotychczasowe drzewo usunięte.

## Decyzja: przegląd ekspercki, 15 grudnia 2026

Panel kart „Pięć pytań przeglądu eksperckiego” zastąpiony sceną P26 „Przegląd
ekspercki szkicu drzewa” (wariant A z czterech propozycji): szkic praktykanta
z pięcioma błędami (zdarzenie szczytowe bez miejsca i horyzontu, brakujący
zawór Z, dwa liście zasilania C₁ i C₂, P(I) miesięczne, D₀ jako jedna liczba),
po kadrze na pytanie, na końcu drzewo po przeglądzie (ok. 13 razy większe
P(TOP)). Pięć pytań stoi też w tekście sekcji.

## Do decyzji: rozdział 00 „Wprowadzenie”, 16 grudnia 2026

Na prośbę prowadzącego wykład otwiera krótki rozdział 00 (numeracja dalszych
rozdziałów bez zmian: pole `first_num = 0L` w `fta_block`, obsługa w
`risk_block_chapters()`). Wzór: rozdziały otwierające wykłady 06 i 07.

| Rozdz. | Prototyp | Rodzaj | Plik | Decyzja do podjęcia |
|---|---|---|---|---|
| 0 | P27 „Pożar Apollo 1 i początki analizy drzewa błędów” | przypadek (4 kadry) | hi | przyjąć / odrzucić; inna historia (np. sam Minuteman) |

Dalej w rozdziale: pytanie zarządu Bananpolu, mapa wykładu (osiem pytań →
rozdziały 01–08 → narzędzia) i „Co już umiemy” (wykłady 01, 02, 08).
Źródła P27: Report of Apollo 204 Review Board (NASA, 1967); C. Ericson,
„Fault Tree Analysis – A History” (1999).

Decyzja 16 grudnia 2026: P27 przyjęty, rozdział 00 zostaje. Przy okazji: stany
elementów na obrazach (P1, P4B) podpisane „sprawny/niesprawny”, a P2 zaczyna się
od kadru „Zdarzenie szczytowe” (kartka z protokołu, bez opisu).
