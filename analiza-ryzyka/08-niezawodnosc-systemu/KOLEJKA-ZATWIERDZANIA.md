# Wykład 08 — kolejka zatwierdzania prototypów

Stan: 9 grudnia 2026 (rozdział 1 rozstrzygnięty, rozdział 2 przyjęty, rozdział 3 wdrożony do obejrzenia, rozdziały 4–7 czekają). Opis i uzasadnienie w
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

## Rozdział 3: wdrożony 9 grudnia 2026, do obejrzenia

| Punkt | Stan |
|---|---|
| P6 „Osiem stanów, jedna wygrana” | bez złotej plakietki; otwiera sekcję o szeregu przed definicją 8.3; zastąpił pola wyboru „Wszystkie muszą działać” |
| P7 „Długi łańcuch” | bez złotej plakietki; stoi po wzorze 8.2, przed przykładem 8.3 |
| P8 „Cztery stany, jedna przegrana” | bez złotej plakietki; otwiera sekcję o układzie równoległym przed definicją 8.4; zastąpił pola wyboru |
| P9B „Te same R, dwa systemy” | bez złotej plakietki; zastąpił widget „Architektura” z listą wyboru (rycina `s8m_arch` usunięta) |
| P9A „Kwadrat dwóch elementów” | usunięty (obiekt `s8p_9a_ui`, rycina `s8_kwadrat`) |

Tekst rozdziału 3: uwaga o rezerwie oczekującej przeniesiona pod definicję 8.4;
ostatnia sekcja nazywa się „Porównanie układu szeregowego i równoległego”.

## Inwentarz: rozdziały 4–7, do decyzji

| Rozdz. | Prototyp | Rodzaj | Plik | Decyzja do podjęcia |
|---|---|---|---|---|
| 4 | P10 „Zwijanie schematu” | pojęcie (kadry) | rd | zastępuje kroki redukcji bez obrazu |
| 4 | P11A „System pod najsłabszym szeregiem” | piaskownica | re | P11A czy P11B (jedna puenta); zastępuje widget „Czas” |
| 4 | P11B „Ile daje druga gałąź” | piaskownica | re | jak wyżej |
| 4 | P12 „Tabela stanów jako osiem schematów” | pojęcie | rb | przyjąć / odrzucić |
| 4 | P13 „Między szeregiem a układem równoległym” | galeria | rb | osobno czy jako przełącznik w P12 |
| 4 | P14 „Naprawa, która gasi system” | przypadek brzegowy | rb | przyjąć / odrzucić |
| 5 | P15 „Jedna rozdzielnica” | scena | rd | przyjąć / odrzucić; stoi na otwarciu rozdziału |
| 5 | P16A „Ile zostaje z obietnicy 0.996” | piaskownica | rf | P16A (linia) czy P16B (skład ryzyka); zastępuje widget „Zależność” |
| 5 | P16B „Z czego składa się ryzyko” | piaskownica | rf | jak wyżej |
| 5 | P17 „β: awarie własne i wspólne” | piaskownica | rf | przyjąć / odrzucić |
| 6 | P18 „Czwarty wentylator” | scena | rd | przyjąć / odrzucić; stoi na otwarciu rozdziału |
| 6 | P19A „Krzywa nasycenia z sufitem” | piaskownica | rg | P19A (oś liniowa) czy P19B (logarytmiczna); zastępuje widget „Trade-off” |
| 6 | P19B „Ryzyko gałąź po gałęzi” | piaskownica | rg | jak wyżej |
| 6 | P20 „k z n: od układu równoległego do szeregu” | galeria | rb | przyjąć / odrzucić |
| 6 | P21 „Trzy kopie, jedna serwerownia” | scena | rc | przyjąć / odrzucić |
| 6 | P22 „Kiedy element rozstrzyga?” | galeria | rc | przyjąć / odrzucić |
| 6 | P23 „Ta sama poprawa, trzy miejsca” | piaskownica | rg | zastępuje panel „Porównanie” |
| 7 | P24A „Pięć kroków na jednym schemacie” | domknięcie (kadry) | rd | P24A, P24B albo oba |
| 7 | P24B „Pięć kroków i ich wyniki” | domknięcie | rd | jak wyżej |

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
