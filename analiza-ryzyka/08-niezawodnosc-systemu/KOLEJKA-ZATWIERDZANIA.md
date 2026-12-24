# Wykład 08 — kolejka zatwierdzania prototypów

Stan: 9 grudnia 2026 (rozdział 1 rozstrzygnięty, rozdziały 2 i 3 przyjęte, dawny rozdział 4 podzielony na dwa i wdrożony do obejrzenia, pozostałe czekają). Opis i uzasadnienie w
[PUNKTY-STOP-PROPOZYCJA.md](PUNKTY-STOP-PROPOZYCJA.md).

Oglądanie (z katalogu repo, osobny port, bez restartu huba):

```r
system("Rscript scripts/build_static.R analiza-ryzyka/08-niezawodnosc-systemu")   # → dist/analiza-ryzyka/08-niezawodnosc-systemu.html
```

Każdy prototyp ma złotą plakietkę „Prototyp Pn · rodzaj” i stoi w miejscu,
w którym miałby zostać. Tam, gdzie są warianty, nad panelem jest notka
„Wariant: …”. Istniejące widgety zostały obok do porównania.

## Decyzje: rozdział 1, 9 grudnia 2026

Przyjęte, bez złotej plakietki (`s8p_accepted` w `modules/stop_proto_common.R`).

| Punkt | Decyzja |
|---|---|
| P1 „Nocna awaria, trzy raporty” | przyjęty w wariancie A: stoi po głosowaniu, przed przykładem 8.1 (przed głosowaniem kadr 5 zdradzałby odpowiedź) |
| P2A „Sto okresów pracy, trzy logiki” | przyjęty; stoi po przykładzie 8.1; pierwszy widok to „Dziennik”: sto okresów pracy w kolejności zdarzeń, kratki dwukolorowe (E₁ nad przekątną, E₂ pod nią), dopiero potem trzy logiki |
| Panel „Dojrzewalnia, 02:40” | nowy: pierwszy kadr sceny P1 jako statyczny obraz na otwarcie rozdziału (`s8p_1_open_ui`) |
| P2B „Okres po okresie” | odrzucony i usunięty (obiekt `s8p_2b_ui`, scena „misje”, plik `modules/proto_rc.js`) |

Tekst rozdziału 1: tytuł „Logika sukcesu systemu”; wstęp stawia pytanie i nie
zdradza sceny; podpowiedź głosowania bez nazw „szereg” i „redundancja
równoległa” (padają w rozdziale 2); zdanie o wariancie (b) jako elemencie spoza
funkcji; pytanie o ukryte założenia odsyła do rozdziału o wspólnej przyczynie;
zapowiedź wykładu na końcu rozdziału. Ramka „Dane Bananpolu” przeniesiona do
rozdziału 2.

## Decyzje: rozdział 2, 9 grudnia 2026

| Punkt | Stan |
|---|---|
| P3 „Co znaczy »działa«?” | bez złotej plakietki; otwiera sekcję przed definicją 8.1; kolejność kadrów: najpierw szereg trzech bloków (0.857), potem dwóch (0.902); liczby dopisane do akapitu pod sceną |
| P4A „Dwa horyzonty na jednej osi czasu” | bez złotej plakietki; stoi przed przykładem 8.2 (obraz przed rachunkiem) |
| P4B „Wspólny czas pracy” | usunięty (obiekt `s8p_4b_ui`, rycina `s8_horyzont`) |
| P5A „Zepsuj blok, szukaj drogi” | bez złotej plakietki; zastąpił statyczny panel „Trzy architektury tych samych elementów” (usunięty razem z `s8_diagram_svg()`); polecenie „Do zrobienia” przepisane pod klikanie bloków |
| P5B „Trzy schematy obok siebie” | usunięty (obiekt `s8p_5b_ui`) |
| Panel „Cztery pytania przed pierwszym mnożeniem” | nowy: statyczny panel w sekcji „Kontrakt modelu” (`s8p_kontrakt_ui`) zamiast listy punktowanej; pułapka o mnożeniu różnych horyzontów usunięta (ten sam wątek ma P4A) |

Tekst rozdziału 2: wstęp w jednym akapicie, ramka „Dane Bananpolu” przed pierwszą
sekcją, zdanie o minimalnym zbiorze przekrojów skrócone.

## Decyzje: rozdział 3, 9 grudnia 2026

| Punkt | Stan |
|---|---|
| P6 „Osiem stanów, jedna wygrana” | bez złotej plakietki; otwiera sekcję o szeregu przed definicją 8.3; zastąpił pola wyboru „Wszystkie muszą działać” |
| P7 „Długi łańcuch” | bez złotej plakietki; stoi po wzorze 8.2, przed przykładem 8.3 |
| P8 „Cztery stany, jedna przegrana” | bez złotej plakietki; otwiera sekcję o układzie równoległym przed definicją 8.4; zastąpił pola wyboru |
| P9B „Te same R, dwa systemy” | bez złotej plakietki; zastąpił widget „Architektura” z listą wyboru (rycina `s8m_arch` usunięta) |
| P9A „Kwadrat dwóch elementów” | usunięty (obiekt `s8p_9a_ui`, rycina `s8_kwadrat`) |

Tekst rozdziału 3: uwaga o rezerwie oczekującej przeniesiona pod definicję 8.4;
ostatnia sekcja nazywa się „Porównanie układu szeregowego i równoległego”.

## Decyzje: rozdziały 4 i 5, 9 grudnia 2026

Dawny rozdział 4 „Układ mieszany i funkcja struktury” jest podzielony na
„Układ mieszany i systemowa R(t)” (rozdział 4) oraz „Funkcja struktury i system
koherentny” (rozdział 5). Dalsze rozdziały mają numery o jeden wyższe.

| Punkt | Stan |
|---|---|
| P10 „Zwijanie schematu” | bez złotej plakietki; otwiera sekcję o redukcji; zastąpił panel kroków bez obrazu |
| P11A „System pod najsłabszym szeregiem” | bez złotej plakietki; stoi przed wzorami 8.5 i 8.6; zastąpił widget „Czas” (rycina `s8m_time` usunięta) |
| P11B „Ile daje druga gałąź” | usunięty (obiekt `s8p_11b_ui`, rycina `s8_przewaga`); puenta została w akapicie pod P11A |
| Panel „Osiem stanów układu mieszanego” | nowy: kafle P12 bez prawdopodobieństw na otwarcie rozdziału 5 (`s8p_12_open_ui`) |
| P12 „Tabela stanów jako osiem schematów” | bez złotej plakietki; stoi przed przykładem 8.7; nawias stanów to (x_C, x_A, x_B), jak kolejność bloków na schemacie |
| P13 „Między szeregiem a układem równoległym” | bez złotej plakietki; po oszacowaniu 8.9 |
| P14 „Naprawa, która gasi system” | bez złotej plakietki |
| Panel „Dwa warunki koherentności” | nowy: karty zamiast listy punktowanej (`s8p_koh_ui`, wspólny pomocnik `s8p_cards_svg()` z panelem kontraktu) |
| P25 „Piętra napraw: co znaczy »koherentny«” | nowy (na prośbę z 9 grudnia): osiem stanów piętrami, kreska = naprawa jednego elementu; widoki „Naprawa nie szkodzi” i istotność C, A, B; stoi przed definicją 8.6 |
| P20 „k z n” | bez złotej plakietki; sekcja „Układ k z n” przeniesiona z rozdziału o redundancji na koniec rozdziału 5 |

## Rozdział 6: wdrożony 9 grudnia 2026, do obejrzenia

| Punkt | Stan |
|---|---|
| P15 „Jedna rozdzielnica” | bez złotej plakietki; otwiera rozdział; dopisany blok nazywa się „Rozdzielnica” (1 − q = 0.99), żeby nie mylił się z zasilaniem 0.98 z karty danych |
| P16A „Ile zostaje z obietnicy 0.996” | bez złotej plakietki; stoi po wzorze 8.10, przed przykładem 8.8; zastąpił widget „Zależność” (rycina `s8m_common` i `s8_common_config` usunięte) |
| P16B „Z czego składa się ryzyko” | usunięty (obiekt `s8p_16b_ui`, rycina `s8_sklad`) |
| P17 „β: awarie własne i wspólne” | bez złotej plakietki; otwiera sekcję o modelu beta-factor, przed wzorami 8.11 i 8.12 |

Narracja rozdziału (uzgodniona 9 grudnia 2026): cztery sekcje. 1. „Awaria ze wspólnej przyczyny i jej źródła” (P15, definicja 8.7, panel kart „Trzy źródła wspólnej przyczyny”). 2. „Zdarzenie wspólne w rachunku niezawodności” (wzór 8.10, P16A, przykład 8.8, pytanie o trzeci wentylator; puenta: ryzyko nie spadnie poniżej q). 3. „Model beta-factor” (P17 przed wzorami, przykład 8.9). 4. „Obrona przed wspólną przyczyną” (panel kart „Trzy sposoby obrony”, zapowiedź sufitu z rozdziału 7). Wstęp zaczyna od 0.996 z rozdziału 3.

## Rozdział 7: wdrożony 9 grudnia 2026, do obejrzenia

| Punkt | Stan |
|---|---|
| P18 „Czwarty wentylator” | bez złotej plakietki; otwiera rozdział |
| P19B „Ryzyko gałąź po gałęzi” | bez złotej plakietki; stoi po wzorze 8.14; zastąpił widget „Trade-off” (rycina `s8m_redundancy` usunięta) |
| P19A „Krzywa nasycenia z sufitem” | usunięty (obiekt `s8p_19a_ui`, rycina `s8_galezie`) |
| P21 „Trzy kopie, jedna serwerownia” | bez złotej plakietki; sekcja „Kopie zapasowe i reguła 3-2-1” |
| P23 „Ta sama poprawa, trzy miejsca” | bez złotej plakietki; otwiera sekcję o poprawie w szeregu; zastąpił panel „Porównanie” (rycina `s8m_improvement` i `s8_improvement_config` usunięte) |
| P26 „Istotność Birnbauma w trzech układach” | nowy, na prośbę z 9 grudnia; galeria po wzorze 8.15: układ szeregowy, równoległy i mieszany, istotność każdego elementu i warunek, przy którym rozstrzyga |
| P22 „Kiedy element rozstrzyga?” | bez złotej plakietki; otwiera sekcję „Istotność Birnbauma”, przed definicją 8.8 |

Narracja rozdziału: pięć sekcji. 1. „Malejąca korzyść redundancji” (P18, wzór 8.13). 2. „Liczba gałęzi i sufit wspólnej przyczyny” (wzór 8.14, P19B, przykład 8.10). 3. „Kopie zapasowe i reguła 3-2-1” (P21). 4. „Poprawa elementu w układzie szeregowym” (P23: reguła najsłabszego elementu). 5. „Istotność Birnbauma” (P22 jako zwrot: w układzie mieszanym reguła zawodzi; definicja 8.8, wzór 8.15, przykład 8.11; zdanie łączące z panelem „Piętra napraw”).

## Rozdział 8 i całość: zatwierdzone 9 grudnia 2026

| Punkt | Stan |
|---|---|
| P24B „Pięć kroków i ich wyniki” | bez złotej plakietki; zastąpił listę punktowaną w sekcji „Pięć kroków” |
| P24A „Pięć kroków na jednym schemacie” | usunięty (obiekt `s8p_24a_ui`) |

Wykład zatwierdzony w całości; w kodzie nie ma już prototypów do decyzji.

## P27: piaskownica schematów blokowych, do obejrzenia

Pomysł z 9 grudnia 2026: w rozdziale 8 sekcja „Własny schemat blokowy” z panelem
P27 „Zbuduj własny schemat blokowy” (`modules/stop_proto_rh.R`, `modules/budowniczy.js`).
Dowolne zagnieżdżenia szeregowo-równoległe do ośmiu bloków, przeciąganie bloków
(mysz, dotyk), nazwa i R każdego bloku; wyniki: R systemu, ryzyko, istotności
Birnbauma, drogi sukcesu, przekroje minimalne. Testy logiki: `tests/js/s8_budowniczy.test.js`.

Pliki: `modules/stop_proto_<plik>.R` i `modules/proto_<plik>.js` (grupy rb,
rc i rd nie mają własnego JS); wspólne narzędzia w `modules/stop_proto_common.R`
i `modules/sceny.js`.

## Znane słabości

- Kafle stanów wracają sześć razy (P6, P8, P12, P13, P14, P20). To celowe,
  ale przy oglądaniu pod rząd może nużyć; P13 i P14 mogą być przełącznikami
  w P12, a P8 przełącznikiem w P6.
- P20: napis „2 z 3” w skrzynce głosowania jest mały.
- P22: dwa schematy obok siebie są pomniejszone; nazwy bloków czytelne,
  liczby R pod nazwami na granicy czytelności.
- P9B, P16A: wartość 0.004 pokazuje się jako „0.00400”, tak jak
  formatuje `risk_fmt_p()` w całym kursie.
- P16B: pasek ryzyka wentylatorów (0.004) ma kilka pikseli; taka jest puenta,
  ale na projektorze może zniknąć.
- P19B: przy r powyżej 0.9 linia niezależnych gałęzi kończy się na dolnej
  krawędzi osi (10⁻⁶); dalsze punkty nie są rysowane.
- P15: w kadrze z kratkami 14 kratek na 1000 jest małych; liczby stoją
  w odczycie.
- P3: wynik 0.902 i P24: wynik 0.966 nie padają w tekście wykładu.
- Żaden prototyp nie był sprawdzany na wąskim ekranie ani w trybie ciemnym.

## Po decyzjach

- Przyjęte: `proto = FALSE` w `s8p_panel()` (zwykła plakietka rodzaju),
  usunąć notki `s8p_variant()` i zastąpiony widget wraz z jego kodem serwera
  w `block.R`; dopasować tekst wokół (polecenia `risk_try()` i akapity
  „panel pokazuje…” odnoszą się dziś do starych widgetów).
- Odrzucone: usunąć obiekt i jego rycinę albo scenę z plików grupy oraz
  wiersz z testu `tests/testthat/test-s8-browser.R`.
- Pliki `ra`–`rg` nazwać według rozdziałów albo technik, gdy lista się ustali.

## Do decyzji: rozdział 00 „Wprowadzenie”, 24 grudnia 2026

Na wzór wykładu 09 wykład otwiera rozdział 00 (`first_num = 0L` w `system_block`,
numery dalszych rozdziałów bez zmian).

| Rozdz. | Prototyp | Rodzaj | Plik | Decyzja do podjęcia |
|---|---|---|---|---|
| 0 | P28 „Awaria czterech silników w locie British Airways 9 (1982)” | przypadek (4 kadry) | hi | przyjąć / odrzucić; inna historia |

Dalej w rozdziale: pytanie kierownika o 1000 godzin chłodzenia, mapa wykładu
(siedem pytań → rozdziały 01–07 → narzędzia) i „Co już umiemy” (wykłady 02, 04, 07).
Mapa zastąpiła akapit z zapowiedzią kolejnych kroków na końcu rozdziału 01.
Źródła P28: „British Airways Flight 009” (Wikipedia); J. Albright, „Case Study:
British Airways 9” (code7700.com).
