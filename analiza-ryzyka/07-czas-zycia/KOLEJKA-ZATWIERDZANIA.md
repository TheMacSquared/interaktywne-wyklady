# Wykład 07 — kolejka zatwierdzania prototypów

Stan: 2 grudnia 2026 — wszystkie decyzje zamknięte; żaden prototyp nie ma już złotej plakietki. Opis i uzasadnienie w
[PUNKTY-STOP-PROPOZYCJA.md](PUNKTY-STOP-PROPOZYCJA.md).

Oglądanie (z katalogu repo, osobny port, bez restartu huba):

```r
system("Rscript scripts/build_static.R analiza-ryzyka/07-czas-zycia")   # → dist/analiza-ryzyka/07-czas-zycia.html
```

Każdy nierozstrzygnięty prototyp ma złotą plakietkę „Prototyp Pn · rodzaj” i stoi w miejscu,
w którym miałby zostać. Tam, gdzie są warianty, nad panelem jest notka
„Wariant: …”. Istniejące widgety zostały obok do porównania (z poprawionymi
osiami i odczytami).

## Decyzje: część A (rozdziały 1–4), 24 listopada 2026

Przyjęte, bez złotej plakietki (`c7p_accepted` w `modules/stop_proto_common.R`):

| Rozdz. | Punkt | Decyzja |
|---|---|---|
| 1 | P1 „Dwie oferty, jedna średnia” | przyjęty; stoi raz, po głosowaniu (wariant A) |
| 1 | P2B „Dwie oferty, jedna średnia: gęstości osobno” | przyjęty; P2A (jedna oś) odrzucony i usunięty |
| 2 | P3 „Badanie kończy się po 1200 h” | przyjęty; od 25.11 zaczyna od rejestru awarii (cztery wpisy, 612.5 h) |
| 2 | P5 „Łączny czas pracy” | przyjęty; od 25.11 pięć kadrów, z dolną granicą 7250/8 ≈ 906 h |
| 2 | P6 „To samo badanie powtórzone wiele razy” | przyjęty 24.11, usunięty 25.11: symulacja nie pasowała do narracji o ośmiu wentylatorach |
| 2 | P4 „Trzy rachunki a koniec badania” | przyjęty; od 25.11 pokazuje rejestr, dolną granicę i szacunek (7.2), stoi po przykładzie 7.2 |
| 3 | P7 „Te same awarie, dwa mianowniki” | przyjęty; okno zostaje 300 h |
| 3 | P8 „Cztery funkcje, jedna chwila” | przyjęty; zastąpił „Wspólny suwak czasu”, polecenie i odczyt przepisane |
| 3 | P9, P10 | przyjęte |
| 4 | P11 „Ocalali wyglądają jak nowi” | przyjęty; czwarty kadr (oferta B) zostaje |
| 4 | P12 „Stały hazard” | przyjęty; zastąpił widget „Stały hazard” |
| 4 | P24 „Wentylator za wentylatorem” | dodany 25.11: scena magazynu z k = 1, rozkład wykładniczy przed definicją 7.7 |
| 4 | P13 „Magazyn” | przyjęty |
| 4 | P14 „Rozkład gamma: kształt α” (dawniej „Czas do k-tej awarii”) | przyjęty; zastąpił widget gamma |

Zostało po części A:

- `modules/wykresy.js` nadal rejestruje ryciny `c7m_timeline`, `c7m_functions`,
  `c7m_exp` i `c7m_gamma`, a `modules/wykresy.R` liczy `c7_timeline_config`.
  Strona ich nie używa; funkcje pomocnicze sprawdza `test-c7-wykresy.R`.
- P2B: przy wąskim ekranie napisy „wymagane 1000 h” i „MTTF” nachodzą na siebie.
- Pliki `ra`–`ri` czekają na nazwy według rozdziałów do decyzji o części B.

## Decyzje: część B, 2 grudnia 2026

| Rozdz. | Punkt | Decyzja |
|---|---|---|
| 5 | P15 „Trzy dzienniki awarii” | przyjęty (otwarcie części B) |
| 5 | P16A „β obraca hazard, η rozciąga oś” | przyjęty; zastąpił widget „R(t) i h(t) reagują razem” (usunięty z block.R razem z ryciną c7m_weibull w wykresy.js); suwak η domyślnie 1693 h z krokiem 1 h; polecenie i odczyt przepisane pod P16A (η = 1693 h, R(1000) ≈ 0.705, h(1000) ≈ 0.000698) |
| 5 | P16B „Rodzina Weibulla: cztery kształty, jedna skala” | odrzucony i usunięty (z ryciną c7_rodzina) |
| 5 | P32 „Styczna coraz bliżej” | przyjęty; stoi po przykładzie 7.7 |
| 5 | P17A i P17B | oba się podobały; połączone w jeden prototyp P17 (niżej, do obejrzenia) |
| 6 | P18 „Trzy zegary jednego wentylatora” | przyjęty |
| 6 | P19 „Wanna: suma trzech mechanizmów” | przyjęty; zastąpił widget „Suma trzech składowych” (usunięty z block.R razem z ryciną c7m_bathtub; funkcje bathtub() i c7_bathtub_config zostają, bo sprawdza je test-c7-wykresy.R) |
| 6 | P20 „Jeden Weibull nie zrobi wanny” | przyjęty |
| 7 | P21A „Termin przeglądu na krzywej R(t)” | przyjęty; zastąpił panel „Decyzja” (widget c7m_plan usunięty); polecenie i odczyt przepisane pod P21A (terminy Weibull i wykładniczy dla R* = 0.95, 0.90, 0.80) |
| 7 | P21B „Ryzyko jako pole przed kreską przeglądu” | odrzucony (wariant P21A) i usunięty z ryciną c7_termin_pole |
| 7 | P22 „Używany czy nowy na kolejne 500 h?” | przyjęty; wciągnięty przykład 7.11: przy punktach wartości (używany 0.647, nowy 0.916; stały hazard 0.717), czerwony odcinek z różnicą „wymiana: +0.269” (napis przy różnicy co najmniej 0.15), znacznik „przykład 7.11” przy s = 1000 h; odczyt „Wymiana: pomaga (+0.269)”; na telefonie podpisy na wykresie ukryte, liczby w odczytach; w odpowiedzi przykładu 7.11 odesłanie do panelu; polecenie „Do zrobienia” przed panelem |
| 6 | wzór (7.15) | dostał podpisy i kolory jak wzory 7.1–7.11; przed nim jedno zdanie: „awarie losowe” to nazwa mechanizmu o stałym hazardzie, losowe są wszystkie trzy |

## Decyzje: ostatnie z części B, 2 grudnia 2026

| Rozdz. | Punkt | Decyzja |
|---|---|---|
| 5 | P17 „Ten sam MTTF, inny ranking” | przyjęty: jeden panel z przełącznikiem „krzywe R(t)” / „linie życia”, wspólny suwak i odczyty; zastąpił widget „Modele skalibrowane do MTTF=1500 h” |
| 8 | P23A „Karty katalogowe, wersja poprawiona” | odrzucony i usunięty; „Podsumowanie” kończy się akapitem „Starzenie i decyzja o wymianie” |
| 8 | P23B „Pięć pytań o wentylator Bananpolu” | odrzucony i usunięty; podrozdział „Pięć pytań” ma znów tylko listę pytań i quiz |

## Decyzje: hazard przez styczną, 2 grudnia 2026

| Rozdz. | Punkt | Decyzja |
|---|---|---|
| 3 | P25A „Styczna do F(t) aż do jedynki” | przyjęty; stoi po odczycie P8, przed pytaniem `c7_chk_gestosc` |
| 3 | P25B „Hazard jako nachylenie H(t)” | odrzucony i usunięty (z ryciną `c7_styczna_h`) |
| 4 | P26 „Styczna zawsze 1500 h dalej” | przyjęty; stoi po odczycie P12, przed pytaniem `c7_chk_pamiec`; kadry przy t = 500, 1000 i 2000 h |

## Decyzje: AIC i przedział dla β, 2 grudnia 2026

Odrzucone i usunięte: podrozdział „Który model pasuje do danych?” (AIC, przedział dla β)
i piaskownica P28 „Czy β różni się od 1?” (grupa rk, rycina c7_beta_ci, dopasowania
survreg przy budowaniu). Uzasadnienie: AIC i przedział dla β prowadzący pokaże narzędziowo
na ćwiczeniach w jRISK (Modele czasu życia, tryb danych; zadania 8.2, 8.4, 8.10).

Zmiana, 2 stycznia 2027: AIC usunięto także z list zadań, quizu 7.5 i kolokwium II. Wybór między
modelem wykładniczym a Weibulla opiera się wszędzie na przedziale ufności β (czy obejmuje 1).

## Decyzje: cztery sprawy na biurku, 2 grudnia 2026

| Rozdz. | Punkt | Decyzja |
|---|---|---|
| 1 | P29A „Cztery sprawy na biurku” | przyjęty; zastąpił listę czterech spraw (zdanie przed panelem mówi o „czterech teczkach”); teczki zawsze 2 × 2, jedna kolumna poniżej 600 px |
| 1 | P29B „Cztery sprawy na biurku: zamknięte teczki” | odrzucony i usunięty |

## Decyzje: trzy rachunki w skrócie, 2 grudnia 2026

| Rozdz. | Punkt | Decyzja |
|---|---|---|
| 2 | P30 „Trzy rachunki w skrócie” | przyjęty; stoi na początku podrozdziału „Błąd: średnia z rejestru awarii” |

Kadry: rejestr (2450/4 = 612.5 h) → dolna granica (7250/8 ≈ 906 h) → 1/λ̂ (7250/4 =
1812.5 h) → trzy liczby na jednej osi z prawdziwą średnią 1368.75 h. W każdym kadrze
osiem linii życia uciętych na 1200 h: wyblakłe linie są poza licznikiem, kropki po lewej
to mianownik. Liczby z przykładu 7.2.

Stosunek do P4 i P5: P30 nie zastępuje P4 (piaskownica z suwakiem końca badania ma inną
puentę: rachunki zależą od długości badania). P30 nakłada się częściowo na przyjęty P5
„Łączny czas pracy”: oba kończą trzema liczbami. P5 tłumaczy mechanizm (taśma godzin
dzielona na 8 albo na 4) i stoi po przykładzie 7.2; P30 jest mapą trzech rachunków na
początku, z licznikiem i mianownikiem na liniach życia. Jeśli P30 zostanie, można skrócić
P5 o kadr „Bez działających” (rejestr), który P30 pokazuje jako pierwszy.

## Decyzje: gotowość i podróż, 2 grudnia 2026

| Rozdz. | Punkt | Decyzja |
|---|---|---|
| 3 | podsekcja „Gotowość: element, który się naprawia” | przyjęta w obecnym miejscu (zamiast notki „Granica modelu…”); notka „Propozycja tekstu” usunięta; wzór bez numeru |
| 3 | P27 „Praca, naprawa, praca” | przyjęty |
| 3 | P31 „Cztery funkcje jako podróż” | przyjęty; zastąpił tabelę „Cztery funkcje jako podróż”, zdania wokół odnoszą się do kadrów |

## Uwagi: P26 i P32 (oba przyjęte 2 grudnia 2026)

P26 (przyjęty) stracił kadr z ofertą B, bo rozdział o rozkładzie wykładniczym jest tylko
o stałym hazardzie; zostały trzy kadry oferty A, ostatni („Brak pamięci”) zamyka scenę
wnioskiem o braku pamięci. Kadr B przeszedł do P32 w rozdziale o rozkładzie Weibulla:
trzy kadry oferty B w chwilach 500, 1000, 2000 h, klamry 2866 → 1433 → 717 h, z podpisem
„przy rozkładzie wykładniczym klamra miała zawsze 1500 h; tu się skraca, bo β > 1”.
Miejsce: zaraz po przykładzie 7.7, który liczy h(500), h(1000) i h(2000) oferty B; klamry
to odwrotności tych hazardów. Obok stoi P16A (suwaki β, η).
W obu scenach napis „t = … h” stoi pod osią, a z punktem łączy go kropkowana linia, więc
nie przecina stycznych.

## Decyzje: kroki i czas, 2 grudnia 2026

| Rozdz. | Punkt | Decyzja |
|---|---|---|
| 4 | P33 „Te same trzy pytania: w krokach i w czasie” | przyjęty i przeniesiony za wprowadzenie gammy: definicja 7.8 → wzór 7.10 → zdanie łączące → P33 → tabela i akapit o procesie Poissona → średnia i wariancja, wzór 7.11; scena magazynu P13 zostaje przed definicją |
| 4 | tabela i akapit o procesie Poissona | przyjęte; notka „Propozycja tekstu” usunięta |

P33: dwa światy na osi 0–4000 h. U góry kontrole co 50 h z p = 0.1 (jak w wykładzie 05),
u dołu stanowisko z wymianą, awarie jak jednorodny proces Poissona z λ = 1/500 h (ta sama
intensywność co w przykładzie 7.6 z magazynem; kontrole to te same awarie zaokrąglone do
kroku, p = λΔ). Kadry: ile w okienku 1000–2000 h (2 i 2; dwumianowy ↔ Poisson, λt = 2),
ile do pierwszego (14 kontroli, 653 h; geometryczny ↔ wykładniczy), ile do trzeciego
(37 kontroli, 1837 h; ujemny dwumianowy ↔ gamma z α = 3, średnio 1500 h), kroki coraz
krótsze (200 → 50 → 10 h, p = 0.4 → 0.1 → 0.02). Akapit: rozkład Poissona ≠ proces
Poissona, „jednorodny” = stałe λ, zastrzeżenie o stałym hazardzie (Weibull z wymianą to
proces odnowy).

## Notacja: kształt gamma α zamiast k (2 grudnia 2026)

Parametr kształtu rozkładu gamma to α, jak w jRISK (Modele czasu życia: „Kształt (α)”,
„Intensywność (λ)”, MTTF = α/λ) i w jdistrACTION (Rozkład gamma: dp1 „Kształt (α)”,
dp2 „Intensywność (λ)”, pgamma z rate). Drugi parametr zostaje intensywnością λ, zgodnie
z rozkładem wykładniczym. Zmienione: tekst rozdziału, definicja 7.8 (z jednym zdaniem
o zapisie z k), wzory 7.10 i 7.11, przykład 7.6, odczyty, pytania, mapa wykładu,
podsumowanie, szuflada pojęć, P14 (tytuł „Rozkład gamma: kształt α”, suwak „Kształt α”),
P13 (odczyt modelu), P33.
Uwaga: w wykładach 05 i 06 α oznacza rząd kwantyla / poziom planistyczny; listy zadań
tygodnia 8 nie używają k (mówią „gamma o kształcie 3 i intensywności 2/rok”).

## Słownictwo: „hala” zamiast „park” (2 grudnia 2026)

Z widocznych treści wykładu zniknęło słowo „park” (47 zmian w tekście, podpisach,
tytułach prototypów i napisach SVG/JS; identyfikatory w kodzie zostały). Grupa
wentylatorów uruchomionych razem, bez wymiany, to „hala” albo po prostu „wentylatory”;
założenie stoi raz, w kadrze 2 sceny P1. Przykład z magazynem (rozdział gamma), pytanie
sprawdzające i podpisy P13/P14 mówią teraz o jednym stanowisku z natychmiastową
wymianą, żeby nie kolidowały z „halą” bez wymiany. `PUNKTY-STOP-PROPOZYCJA.md` (dokument
planistyczny) nadal używa słowa „park”.

## Nowe liczby (nie ma ich w tekście wykładu)

- P7: ułamki liczone na 200 liniach życia (0.184 zamiast 0.181 z modelu;
  odczyt „z modelu” stoi obok).
- P15: awarie na działających w oknach po 500 h (0.42 → 0.22, 0.28 → 0.29,
  0.04 → 0.79) dla modeli z przykładu 7.8.
- P18: hazardy względne z przykładu 7.9 podzielone przez 1000 na godzinę;
  na obrazie nie ma liczb hazardu.
- P19: hazard w dnie wanny 0.184.
- P22: wczesne defekty β = 0.7, η = 1185 h — używany 0.747, nowy 0.579.
- P21A: terminy dla R* = 0.95 i 0.80 (383 i 800 h; wykładniczy 77 i 335 h).
- Gotowość i P27: MTTR = 24 h przyjęte (A = 1500/1524 ≈ 0.984; MTTR 12 h → 0.992);
  jeden wentylator z naprawami Exp(24 h), ziarno 58: 21 cykli, udział pracy po 30 000 h
  0.9845, po 6000 h 0.989.
- P31: tempa w przeliczeniu na 100 h (3.4 na 100 nowych; 6.7% działających); oferta B
  po 3000 h: R ≈ 0.043, f ≈ 0.00009, h ≈ 0.0021 na godzinę, 1/h ≈ 478 h.
- P25A, P26: czas do jedynki 1/h(t). Oferta A zawsze 1500 h (= MTTF, jest
  w tekście); oferta B 2866, 1433 i 717 h przy t = 500, 1000 i 2000 h.

## Znane słabości

- P29A: pytanie z teczki magazynu i przeglądu („jeśli się nie starzeje”, „jeśli się
  zużywa”) zdradza odpowiedź z rozdziałów 5–6; tak samo brzmi mapa wykładu.
- P29A: rysunki teczek to małe ikony SVG (64 × 52), bez skalowania na projektorze.
- P27: naprawy (średnio 24 h) na osi 30 000 h są poszerzone do 3 px, żeby były widoczne;
  w kadrze 1 jedna naprawa trwa ponad 100 h (losowanie wykładnicze).
- Gotowość: wzór bez numeru.
- P1, P9, P11, P17: linie życia to kwantyle modelu, nie losowanie; kadr 2
  sceny P1 („w kolejności montażu”) pokazuje te same linie przetasowane.
  Linie oferty A dłuższe niż 4500 h są ucięte na krawędzi osi.
- P13: pierwszy widok to jeden okres, więc słupek
  wychodzi ponad stałą oś, a licznik startuje od 100%.
- P8: przy t = 0 napis „t = 0 h” zachodzi na początek krzywej R(t).
- P12, P16A: gdy suwaki stoją na modelu odniesienia (MTTF 1500 h, β = 1),
  przerywany kontur pokrywa się z krzywą.
- P15: kreski dziennika są równo rozłożone (kwantyle), więc dziennik wygląda
  na gładszy niż prawdziwy; okno szóste dziennika 3 opiera się na 14 egzemplarzach.
- P20: przy β = 1 napis „punkt obrotu” leży na krzywej wannowej.
- P21A: przy R* = 0.95 napis terminu stoi ciasno pod linią wymagania.
- P25A: dla oferty B przy małym t styczna wychodzi poza oś
  4500 h (dla t poniżej ok. 350 h); klamra i napis kończą się strzałką „→” na krawędzi osi.
- P26: styczne oferty A po 500 i 1000 h są w kadrze 3 wyblakłe; zostają pełne klamry.
- Sceny z kadrami (P1, P3, P5, P9, P11, P15, P18, P26, P27, P30–P33): na telefonie napisy SVG są bardzo małe.
- Tryb ciemny i powiększenie wykresu (lupa) nie były sprawdzane.

## Po decyzjach

- Przyjęte: `proto = FALSE` w `c7p_panel()` (zwykła plakietka rodzaju),
  usunąć notki `c7p_variant()` i zastąpiony widget ggplot wraz z jego
  kodem serwera w `block.R`; dopasować tekst wokół (polecenia `zycie_try()`
  i odczyty `zycie_reading()` odnoszą się dziś do starych widgetów).
- Odrzucone: usunąć obiekt i jego rycinę albo scenę z plików grupy oraz
  wpis z testu `tests/testthat/test-c7-browser.R`.
- Pliki `ra`–`ri` nazwać według rozdziałów, gdy lista się ustali.
