# Punkty stop — przystanki opowieści

**Punkt stop** to miejsce w wykładzie, w którym prowadzący zatrzymuje się przy
obrazie i opowiada. Obraz jest wspólną tablicą prowadzącego i sali: pokazuje to,
o czym jest mowa, ale nie zastępuje opowieści. Tekst wokół punktu stop jest dla
studenta, który wraca do wykładu sam.

Każdy punkt stop ma **jedną puentę**, którą prowadzący umie wypowiedzieć jednym
zdaniem. Każdy ma też **rodzaj** (co robi obraz) i **moment** (gdzie stoi
w opowieści). Rodzaj wynika z puenty i miejsca w opowieści, nie z materiału:
ta sama historia może być sceną na otwarcie i przypadkiem na końcu.

Słownik służy do planowania („tu potrzebuję piaskownicy, tam galerii”), a nie
do narzucania stałej struktury. Kolejność i proporcje zależą od tematu.

Rodzaje i momenty są tylko do planowania. Na plakietce panelu stoi jedna z pięciu
nazw z numerem, według tabeli:

| Rodzaj przy planowaniu | Plakietka w wykładzie |
|---|---|
| Scena | Scena |
| Przypadek | Scena |
| Symulacja | Piaskownica |
| Piaskownica | Piaskownica |
| Pojęcie | Rycina |
| Galeria | Rycina |
| Przykłady | Ćwiczenie |

Moment (wprowadzenie, przypadek brzegowy, domknięcie) nie zmienia plakietki.
Ćwiczeniem są też głosowania, pytania i zadania. Gdy w obrazie z rodzaju
„pojęcie” albo „galeria” student zmienia warunek lub losuje dane, plakietka brzmi
„Piaskownica”. Poradniki programu mają plakietkę „LOS-stat”, a materiały szarą
plakietkę z nazwą, bez numeru. Zasady, kolory i odsyłacze:
[kontrakt designu](shared/DESIGN_CONTRACT.md#plakietki-i-numeracja-paneli).

Dobór ilustracji, zwijanie list i prezentację wariantów opisuje
[wspólny kontrakt designu](shared/DESIGN_CONTRACT.md#ilustracje-i-prototypy-punktów-stop).

## Rodzaje

**Scena.** Sytuacja, wymyślona albo prawdziwa, w której ktoś albo coś działa,
zanim padnie pojęcie. Puentą jest intuicja, którą pojęcie potem nazwie.
Prowadzący opowiada historię. Scena może powtarzać zdarzenie (grupka za
grupką), jeśli puentę niesie perspektywa kogoś z historii i stoi przed
pojęciem. Nie jest sceną abstrakcyjny eksperyment przebrany za postacie.
Szczegóły w `SCENY.md`.

**Piaskownica.** Obraz, w którym prowadzący zmienia warunek, płynnie (suwak)
albo skokowo (dodaj punkt, dołącz predyktor), a odpowiedź na „a gdyby…?”
przychodzi z obserwacji. Puentą jest to, od czego zależy zjawisko. Prowadzący
pyta i zmienia. Nie jest piaskownicą przełączanie kilku gotowych wariantów: to
galeria.

**Galeria.** Kilka znaczących wariantów pokazanych obok siebie albo po kolei
w przełączniku. Puentą jest różnica między nimi albo kształt całej rodziny.
Prowadzący oprowadza po wariantach. Nie jest galerią zbiór przypadkowych
ustawień parametru ani lista zmiennych do wyboru: każdy wariant ma swój powód.

**Symulacja.** Powtarzanie losowego eksperymentu, w którym wynik wyłania się
dopiero przy wielu powtórzeniach. Puentą jest regularność, której nie widać
w pojedynczym wyniku. Prowadzący uruchamia eksperyment i buduje oczekiwanie.
Symulacja musi zbierać powtórzenia (licznik, stos, odsetek); obraz jednego
losowania z częstością podaną w tekście nie jest symulacją. Ta sama mechanika
z historią przed pojęciem to scena, a po wzorze to symulacja, i oba miejsca są
poprawne.

**Przypadek.** Droga od pytania do wniosku z danymi i metodą, już po pojęciu.
Puentą jest to, jak metoda wygląda w praktyce. Prowadzący prowadzi śledztwo
razem z salą. Przypadek zwykle trwa kilka punktów stop: obrazy w środku są
jego krokami (każdy z jednym odczytanym faktem) i nie potrzebują osobnego
rodzaju. Nie jest przypadkiem pojedyncza przykładowa liczba ani prawdziwa
historia opowiedziana przed pojęciem: to scena. Pietrow i fałszywy alarm
z 1983 roku otwiera wykład jako scena („dlaczego nie uwierzył?”), a może
wrócić jako przypadek, gdy sala policzy, co wyczuł.

**Pojęcie.** Nazwa i wzór razem z obrazem, który pokazuje definicję. Puentą jest
forma dla tego, co sala już widziała. Prowadzący nazywa. Obraz pojęcia może być
ruchomy albo krokowy, ale niczego nie odkrywa ani nie opowiada.

**Przykłady.** Seria gotowych realizacji wzoru albo pojęcia, po jednej na
slajd: sytuacja, liczby, wynik i decyzja. Puentą jest przekład: jak z opisu
sytuacji dojść do liczb we wzorze i co z wyniku wynika. Prowadzący przeprowadza
salę przez kolejne realizacje. Stoją po pojęciu. Nie są przykładami ćwiczenia
do samodzielnego rozwiązania (to materiały) ani warianty, których puentą jest
porównanie (to galeria). Przykład: firmy z różnymi kosztami reakcji c i stratą
L, każda z progiem q* = c/L i werdyktem „reaguj” albo „nie reaguj”; ostatni
slajd może zestawić progi na jednej osi jako domknięcie.

## Momenty

**Wprowadzenie.** Pojęcie pojawia się po raz pierwszy, zwykle przez scenę,
symulację lub piaskownicę.

**Przypadek brzegowy.** Po głównym wątku punkt, w którym pojęcie albo metoda
przestaje działać lub wprowadza w błąd (outlier w korelacji). Może być osobnym
obrazem albo przełącznikiem w istniejącym obrazie, byle w opowieści był osobnym
przystankiem.

**Domknięcie.** Zebranie rozdziału w jeden obraz: mapa, zestawienie, galeria
całości. Mapa postawiona na otwarciu (spis kroków, schemat etapów) to
nawigacja, nie punkt stop; jeśli ma być przystankiem, wraca na końcu jako
domknięcie, np. z wynikiem każdego kroku.
Inaczej jest z kadrem otwierającym (niżej): to obraz sytuacji z pytaniem,
nie spis treści, więc jest przystankiem już na otwarciu.

## Gęstość i panele narracyjne

Rodzaje opisują obrazy, przy których sala coś odkrywa. Wykłady statystyka 05
(testowanie hipotez, listopad 2026) i analiza ryzyka 08 (niezawodność
systemu, grudzień 2026) pokazały, że przystanków potrzeba więcej: także
tam, gdzie nic się nie odkrywa, ale prowadzący opowiada. Bez obrazu rzutnik
pokazuje wtedy ścianę tekstu.

### Dwa sposoby użycia wykładu

Ten sam wykład służy prowadzącemu na zajęciach (rzutnik, prowadzący
dopowiada) i studentowi, który czyta sam w domu (komputer, telefon).
Panel jest zbudowany pod pierwszy sposób: pokazuje hasła, a resztę mówi
prowadzący. Dla czytającego samodzielnie jest wsparciem, nie narracją.

Dlatego panel **uzupełnia tekst, a nie go zastępuje**. Tekst wokół panelu
musi czytać się jako pełna narracja także bez prowadzącego. Wykład złożony
z samych paneli byłby nieczytelny w domu, a panel, który miałby nieść całą
narrację, zamieniłby się w tekst w ramce. Znika tylko dosłowne powtórzenie:
lista albo tabela, którą panel pokazuje tymi samymi słowami, pod warunkiem
że akapit obok nadal mówi, na co patrzeć i co z tego wynika (zasada
z 19.11.2026: powtórzenie panelu znika, rozwinięcie zostaje).

### Gęstość

- Przystanek przydaje się w każdym miejscu, w którym prowadzący mówi dłużej
  przy samym tekście: wprowadzenie w problem, lista warunków albo kroków,
  analogia, procedura, przejście od wyniku do wniosku, porównanie dwóch–trzech
  rzeczy.
- Reguła orientacyjna: każda sekcja ma obraz, przy którym można stanąć,
  a rozdział nie otwiera się samym tekstem.
- Przykład: rozdział 02 wykładu statystyka 05 („Od pytania do hipotezy”)
  miał jedną rycinę na siedem sekcji; po zmianach ma sześć paneli, a tekst
  sekcji został jako rozwinięcie.

### Panel narracyjny

**Panel narracyjny** to obraz bez liczenia i bez odkrywania, który pokazuje
na rzutniku to, o czym prowadzący właśnie opowiada. Jest punktem stop: ma
jedną puentę wypowiadaną jednym zdaniem. Rodzaj wynika z puenty jak zawsze:
karty i przepisy to zwykle pojęcie, kadr otwierający to fragment sceny,
mapa wyników to domknięcie. Na plakietce stoi zwykła nazwa z tabeli powyżej,
najczęściej „Rycina” albo „Scena”.

Formy, które się sprawdziły:

| Forma | Kiedy | Przykłady |
|---|---|---|
| Kadr otwierający | otwarcie rozdziału, wprowadzenie w problem | „Dojrzewalnia, 02:40” (analiza ryzyka 08, rozdz. 1): pierwszy kadr sceny P1 jako statyczny obraz z pytaniem w podpisie, scena wraca później; „Osiem stanów układu mieszanego” (rozdz. 5): kafle P12 bez prawdopodobieństw |
| Karty zamiast listy | lista warunków, źródeł, sposobów | „Cztery pytania przed pierwszym mnożeniem”, „Dwa warunki koherentności”, „Trzy źródła wspólnej przyczyny” i „Trzy sposoby obrony” (karta k odpowiada karcie k) w analizie ryzyka 08; pomocnik `s8p_cards_svg()` |
| Kadry z odsłanianiem | analogia, procedura, droga od wyniku do wniosku | statystyka 05: eksperyment z telefonem, sąd i test zamiast tabeli analogii, rozbiór pytania, od p-wartości do zdania w raporcie |
| Zestawienie albo schemat | porównanie dwóch–trzech rzeczy, słownik na jednym obrazie | przepis na parę hipotez (statystyka 05); „Słownik estymacji na jednym obrazie”, „Trzy poziomy ufności, trzy ceny” (statystyka 04); „Pięć kroków i ich wyniki” jako domknięcie (analiza ryzyka 08) |

Zasady wykonania:

- **Hasła, nie zdania.** Na panelu stoją hasła, liczby i krótkie pytania.
  Pełne zdanie najwyżej w podpisie albo w tekście kroku (1–2 krótkie
  zdania). Karta ma hasło, pytanie albo opis i przykład z wykładu.
- **Czytelność z rzutnika.** Najwyżej około 4 kart albo 6 kadrów, duże
  napisy. Panel w `figure_panel()` ma przycisk trybu focus.
- **Pytanie przed odpowiedzią.** Panel otwierający stawia pytanie i nie
  zdradza odpowiedzi. Scena P1 w analizie ryzyka 08 stoi po głosowaniu,
  bo przed nim jej ostatni kadr zdradzałby wynik; wstęp rozdziału nie
  opowiada sceny.
- **Ten sam świat.** Panel używa obiektów, kolorów i liczb ze scen i tekstu
  wykładu (kadr otwierający to pierwszy kadr sceny, kolory grup jak na
  rycinach z danymi).
- **Prosta technika.** Statyczny SVG składany w R, `lc_step_widget()`
  z odsłanianiem przez CSS, `lc_variants()`; własny JS tylko wtedy, gdy
  panel naprawdę coś liczy.
- **Bez nadmiaru.** Dwa panele z tą samą puentą: zostaje jeden (statystyka 05:
  z 5M, 5N i 5R zostały dwa). Panel, który dokłada niuans albo niczego nie
  porządkuje, odpada (5Z „za dużo niuansu naraz”, 5U i 5V „niepotrzebne”).
  Uzasadnienia i wyprowadzenia, które student czyta sam, zostają tekstem.

Przy planowaniu propozycja punktów stop dla wykładu wypisuje także miejsca
bez obrazu (jak diagnoza w `analiza-ryzyka/08-niezawodnosc-systemu/PUNKTY-STOP-PROPOZYCJA.md`)
i panele narracyjne do nich.

## Poza punktami stop

**Materiały** służą pracy własnej i sprawdzaniu, nie są częścią opowieści.
Słownik ich nie klasyfikuje. Należą do nich: kalkulatory, quizy, ćwiczenia,
filmy, ściągi, eksploratory z listą zmiennych do wyboru, podglądy tabel
danych, karty i schematy struktury zbioru oraz wzory dokumentów (konspekt,
tablica tropów). Każdy z nich może stać się punktem stop, jeśli w opowieści
prowadzący zatrzymuje się przy nim z jedną puentą (np. podgląd tabeli, w której
widać, że wiersz to wizyta, a nie pacjent).

## Przykład: statystyka 03 (2026-10-21)

Pierwsza klasyfikacja, na której powstał ten słownik. Numery rycin są dawne,
sprzed numeracji według rodzaju.

| Rodzaj | Ryciny |
|---|---|
| Scena | zdrapka (ch2), 3.2 kostki, 3.5 sklep, 3.7 do szóstki, 4.5 deszcz, 5.1 ważenie, grupka (ch6) |
| Symulacja | 1.1, 1.3, 2.1, 2.3, 3.1, 6.1, 6.2 |
| Piaskownica | 1.4, 2.2, 5.2, 5.3 |
| Galeria | 3.4, 3.6, 3.8, 4.4, 4.6, 4.8, 4.9, 4.10 |
| Pojęcie | 1.2, 3.3, 4.1, 4.2, 4.3, 4.7, 6.4 |
| Domknięcie | 3.9, 3.10, 4.11 |

Przypadki brzegowe są w przełącznikach: obciążona kostka (1.3), rozkład
dwumodalny (2.2), rozkład wykładniczy i U-kształtny przy CTG (6.3). Przypadku
na prawdziwych danych w tym wykładzie nie ma. Klasyfikacja pokazała też
powtórzenia puenty: prawo wielkich liczb w 1.1, 1.3 i 3.1, pięć obrazów CTG
pod rząd, zdrapka i 2.1 o tym samym.
