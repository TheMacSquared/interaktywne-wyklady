# Kontrakt Designu

Ten dokument opisuje docelowy system dla interaktywnych wykładów. Nie jest instrukcją migracji i nie opisuje starego layoutu. Nowy kod ma trzymać się tych reguł bez warstw kompatybilności.

## Zakres

Kontrakt dotyczy wszystkich aplikacji w `statystyka/` i `analiza-ryzyka/` opartych o `lecture_page()`. Listy aplikacji znajdują się w [README statystyki](../statystyka/README.md) i [README analizy ryzyka](../analiza-ryzyka/README.md). Reguły własne analizy ryzyka (komponenty `risk_*`, nagłówki rozdziałów) uzupełnia `analiza-ryzyka/R/DESIGN_CONTRACT.md`.

## Interfejs punktów stop w obu kursach

Wspólne style definiuje `shared/shared_styles.css`. Wybór ilustracji w prototypie
nie zmienia wyglądu kroków, przycisków, tabel ani nawigacji wzoru.

- **A+B jest standardem.** Nad treścią widać numer i nazwę kroku przy prostej
  linii o grubości 2,5 px. Bieżący krok wyróżnia bordo i pogrubienie.
  W stopce po lewej stoi objaśnienie, po prawej reset, Wstecz i Dalej.
  W ćwiczeniu bez sekwencji pomijamy kroki.
- **Tabela B** ma spokojne tło nagłówka, cienkie poziome linie i cyfry
  tabelaryczne. Tekst wyrównujemy do lewej, liczby do prawej. Zaznaczenie
  dotyczy całej wybranej kolumny lub wiersza. Zachowujemy kolory danych.
- **F stosujemy przy bezpośrednim powiązaniu.** Krótka tabela i wykres lub
  diagram przedstawiają te same obiekty na tym samym etapie. Wybór w jednym
  widoku wyróżnia odpowiedniki w drugim. Ponowny wybór usuwa wyróżnienie.
  Dla słupków użyj `lc_linked_views(table, chart, x)` z wartościami osi X
  w kolejności wierszy. Na wąskim ekranie widoki ustawiamy jeden pod drugim.
  Gdy tabela zawiera inne miary lub zdradza kolejny krok, zachowujemy A+B.
- **Klawisze** stosujemy do akcji tekstowych, segmentów i wyboru opcji.
  Jasne tło, obrys 1 px, narożniki o promieniu 4 px i dolna krawędź 2 px
  sygnalizują możliwość naciśnięcia. Główna akcja ma bordowy napis i dolną
  krawędź. Wybrana opcja ma lekko zabarwione tło i krawędź od wewnątrz.
  Przy naciśnięciu klawisz osiada o 2 px. Pole kliknięcia ma co najmniej
  44 px wysokości. Niedostępny klawisz blednie.
  Reset ma formę ikony z opisem dla czytników ekranu.
- **Pola wielokrotnego wyboru** w obu kursach mają formę małego klawisza.
  Natywne pole wyboru ma 24 × 24 px, promień 4 px i dolną krawędź 2 px.
  Po zaznaczeniu pojawia się bordowy haczyk, jasne tło i wklęsła krawędź.
  Cała etykieta jest klikalna i ma co najmniej 44 px wysokości. Zachowujemy
  widoczny fokus, obsługę spacją i przygaszenie opcji niedostępnych.
  Zaznaczenie oznacza wybór. Zieleń rezerwujemy dla oceny poprawności.
  Odpowiedzi zdaniowe zachowują karty, scenariusze pionową listę.
- **Grupy predyktorów** tworzymy przez `checkboxGroupInput(..., inline = TRUE)`.
  Na wąskim ekranie stosujemy płynny układ B. Etykiety przechodzą w całości
  do kolejnego wiersza, a dłuższe mogą się zawijać. Przy zmiennej liczbie
  wykresów od 712 px szerokości ryciny stosujemy układ D jak w statystyce
  07, ryc. 3.1. Po lewej są dwie kolumny predyktorów, po prawej wybór Y,
  jeśli występuje, i miary dopasowania. Wykresy korzystają z pełnej szerokości.
  Panel boczny C sprawdza się, gdy sąsiedni widok zachowuje czytelność
  przy każdej kombinacji wyborów. Dla tabeli współczynników stosujemy
  opisany niżej edytor modelu.
- **Wzory** mają własne strzałki i poziome kreski. Kreska ma 2 px, bieżąca
  ma 4 px i kolor akcentu. Dotyk, klawiatura i zmiana objaśnienia działają
  niezależnie od kroków opowieści. Wydruk pokazuje kartę zbiorczą.

### Separatory i układ ryciny

- Tytuł, sterowanie, odczyty i wykres oddzielamy odstępem około 1 em.
  Nie obrysowujemy pola wykresu ani nie dokładamy linii pod tytułem.
  Na granicy dwóch części może być najwyżej jedna cienka linia, zwykle
  nad stopką z objaśnieniem. Linie kroków, osi i wierszy mają własne zadania.
- W prostym eksperymencie akcja i odczyty dzielą jeden zawijany pasek.
  Wykres zajmuje pełną szerokość poniżej. Akcent odczytu jest pionowy.
- W układzie F decyduje dostępna szerokość ryciny. Dla krótkiej serii
  modeli od 42 em tabela stoi po lewej, a wykres po prawej. Numery modeli
  na osi odpowiadają numerom w tabeli. Gdy brakuje
  miejsca, widoki ustawiamy jeden pod drugim.
- W edytorze modelu stosujemy `lc_sf_figure(..., model_layout = TRUE)`.
  Od 42 em lewa kolumna mieści wybór zmiennych i odczyty, prawa tabelę
  współczynników w `data-role="coefs"`. Wykres pod nimi zajmuje oba pola.
  W jednej kolumnie zachowujemy kolejność sterowanie, tabela, wykres.
- Arkusz prototypów odpowiada za ilustracje i lokalną kompozycję.
  Typografia tabel, obramowania i odstępy wspólnych kontrolek są w
  `shared/shared_styles.css`. Nie powielamy ich w stylach wariantów.

## Plakietki i numeracja paneli

Obowiązuje w statystyce i analizie ryzyka (decyzja z 2 stycznia 2027). Każdy
`figure_panel()` ma na plakietce jedną z pięciu nazw. Nazwa mówi studentowi, co
robi z panelem, a nie jak panel powstał.

| Plakietka | Co robi student | Kolor (jasny / ciemny motyw) |
|---|---|---|
| Scena | śledzi historię: wymyśloną albo prawdziwą | terakota `#a84e2f` / `#d27a59` |
| Piaskownica | zmienia warunek albo losuje i patrzy, co się dzieje | niebieski `#3a5a8a` / `#8aa8dc` |
| Rycina | ogląda wykres, schemat albo zestawienie; może przechodzić kroki i przełączać gotowe warianty | grafit `#2d3b3d` / `#b8c7c4` |
| Ćwiczenie | śledzi rozwiązany przykład, odpowiada na pytanie albo rozwiązuje zadanie | śliwkowy `#7d5672` / `#c89ab9` |
| LOS-stat | wykonuje analizę w programie | ciemne złoto `#8a6414` / `#d6b15b` |

- Piaskownicę od ryciny odróżnia jedno: czy student zmienia warunek lub losuje
  dane. Same kroki i przełączanie gotowych wariantów to rycina.
- Kolor wynika z nazwy (tokeny `--lc-panel-*` w `shared_styles.css`), więc nie
  podajemy `color`. Bordo zostaje dla definicji, zieleń dla poprawnej odpowiedzi.
- **Numer** to numer wykładu i kolejny panel tego rodzaju w wykładzie, np.
  „Piaskownica 5.3”. Nadaje go `lc_number_panels()` przy budowaniu strony; nie
  wpisujemy go w kodzie. W wykładzie 00 numery zaczynają się od 0.1.
- **Odsyłacz w tekście:** panel dostaje `ref = "id"`, a tekst znacznik
  `{@id}`, który przy budowaniu zmienia się w numer z odnośnikiem. Rodzaj
  piszemy sami, w odpowiednim przypadku: „na rycinie {@reszty}”. Do panelu
  z innego wykładu odsyłamy treścią („badanie IQ z wykładu 04”), nie numerem.
  Znacznik działa w treści wykładu (`ui`), nie w osobnych plikach JS.
- **Materiały** mają szarą plakietkę z nazwą, bez numeru. Dozwolone nazwy:
  Dane, Film, Hipoteza, Kalkulator, Karta projektu, Lista kontrolna, Narzędzie,
  Słownik, Ściąga (`lc_panel_materials` w `lecture_layout.R`).
- Budowanie zatrzymuje się na innej nazwie plakietki i na odsyłaczu do panelu,
  którego nie ma.
- **Tytuł** nie powtarza rodzaju ani numeru: „Moneta i kostka”, nie „Symulacja:
  moneta i kostka”.
- Panel, którego formę jeszcze sprawdzamy, ma zwykłą plakietkę i znacznik
  „prototyp” przy tytule (`proto = TRUE`).
- Ilustrację panelu wybiera tytuł albo `art = "nazwa"`, nigdy numer.
- Rodzaje z [PUNKTY-STOP.md](../PUNKTY-STOP.md) służą do planowania; przekład na
  plakietki jest tam w tabeli.

Kursy matematyczne (algebra, analiza) mają na razie własne plakietki.

## Ilustracje i prototypy punktów stop

Duże powierzchnie widgetu (pasek kroków, nagłówek tabeli, tło opisu)
wyprowadzaj z tła i powierzchni bieżącego motywu. Bieżący krok wyróżnij
kolorem akcentu strony i podkreśleniem. Dekoracyjną zieleń ogranicz do detali.
Gdy kolor niesie informację, zachowaj go także na dużej powierzchni. Dotyczy
to m.in. par „działa / awaria”, „poprawne / błędne” i „trafienie / chybienie”
oraz kodowania kategorii na wykresach.

Przy zmianie wyglądu istniejącego widgetu zachowaj treść, liczby, kontrolki,
liczbę i kolejność kadrów oraz moment ujawnienia informacji. Sprawdź, co
prowadzący ma pokazać w każdym kroku. Jeśli obraz zdradza rozwiązanie
wcześniej niż opowieść, przenieś go do kadru z odkryciem.

| Sytuacja | Forma |
|---|---|
| Historia lub wprowadzenie do przypadku | Autorska ilustracja SVG z tłem pokazującym miejsce akcji. Wzorcami są pingwiny ze statystyki 08 oraz Apollo i pożar magazynu z analizy ryzyka 09. |
| Diagram lub element techniczny | Małe ikony SVG przy odpowiednich elementach. Zostaw czytelne etykiety, symbole, połączenia i liczby. W ciasnych miniaturach można pominąć ikony. |
| Przejście od historii do modelu | Pokaż scenę w kadrze, w którym jest potrzebna. Potem zostaw diagram z rozpoznawalnymi ikonami tych samych obiektów. |
| Zmiana stanu | Zachowaj kompozycję i położenie urządzeń. Zmień widoczne skutki zdarzenia. Oprócz koloru użyj kształtu lub znaku, np. krzyżyka przy niesprawnej czujce. |
| Długa lista lub karta etapowa | Rozwiń pozycje istotne w bieżącym kroku. Pozostałe można zwinąć, zachowując nazwy, status i możliwość ręcznego rozwinięcia. Zmiana rozwinięcia nie przesuwa narracji. |

**Trzy role ilustracji w punkcie stop**

1. **Scena otwierająca**. Jeśli można wskazać bohatera, miejsce i pytanie, pokaż je w pierwszym kadrze. Dymek może wyrażać przypuszczenie bohatera. Wynik należy do późniejszego kroku. Jeśli tekst od razu mówi o obserwacjach, zmieść scenę i dane w jednym widoku (statystyka 00, „Kto zdał egzamin ze statystyki?” oraz 02, „Kto dostaje mandat?”).
2. **Scena zintegrowana**. Gdy działanie studenta zmienia sytuację, powiąż rekwizyty ze stanem symulacji. Przykładowo zegar i autobus w scenie „Czekanie na autobus” (statystyka 01) korzystają z tego samego czasu. Przy przejściu od osoby do punktu zachowaj jej wartości i położenie początkowe animacji (statystyka 02, „Czy pensja rośnie ze stażem?”).
3. **Ilustracja pomocnicza**. Gdy najważniejsze jest porównanie liczb, wystarczy mały portret lub przedmiot. Jeśli znak reprezentuje obserwację, zachowaj jego liczebność, pozycję i znaczenie w legendzie. Nie dodawaj rekwizytów, które można pomylić z obserwacjami. W doświadczeniu z dziesięcioma filiżankami ma być widocznych dokładnie dziesięć filiżanek.

Najpierw wykorzystaj istniejący krok. Nowy panel wymagający dodatkowego kliknięcia, zmiana momentu odsłonięcia albo wybór między dwiema interpretacjami wymaga wspólnego przeglądu. Przy wykresie bez historii można zupełnie pominąć ilustrację. Sprawdź widok początkowy, stan po akcji, skrajne liczebności i powrót. Wspólne elementy scen statystyki znajdują się w [story_art.js](../statystyka/R/story_art.js).

Ilustracje i ikony rysuj jako edytowalne elementy SVG, bez generowanych
obrazów rastrowych osadzonych w pliku. Zachowuj wygląd powracających
obiektów między kadrami i punktami stop. Tło ma pomagać rozpoznać sytuację.
Sprawdź kierunek spojrzenia, ułożenie rąk, chwyt przedmiotów i to, czy
gest wskazuje właściwy obiekt. Dymek z wypowiedzią lub symbolem powinien
jednoznacznie wskazywać mówiącego.

### Porównywanie wariantów

Przy przeglądzie wariantów zostaw oryginał na miejscu. Pod nim umieść
porównywalne wersje w żółtej obwódce, z „Prototyp A”, „Prototyp B” itd.
w tytule. Każda wersja ma własny stan kontrolek. Po zatwierdzeniu
pokaż wybraną wersję w miejscu oryginału, bez obwódki, etykiety prototypu
i dodatkowych kopii. Jeśli wybór jest niejasny, zachowaj warianty do
wspólnego przeglądu i zapytaj o konkretny punkt.

W przeglądarce przejdź przez kadry w obu kierunkach. Sprawdź czytelność
na rzutniku i w wąskim oknie, działanie kontrolek oraz to, czy ikony nie
przesłaniają treści. Przykłady przejścia od sceny do diagramu opisuje
[kontrakt analizy ryzyka](../analiza-ryzyka/R/DESIGN_CONTRACT.md#ilustracje-w-wykładzie-09).

## Shell Aplikacji

Każdy wykład używa `lecture_page()` z `shared/lecture_layout.R`. Rozdziały są listami tworzonymi przez `lecture_chapter()` albo jawne listy z polami `id`, `num`, `title`, `content`.

Kanoniczny `app.R`:

```r
source(file.path(project_root, "R", "palette.R"),        local = TRUE)
source(file.path(project_root, "R", "theme_upwr.R"),     local = TRUE)
source(file.path(project_root, "R", "shared.R"),         local = TRUE)
source(file.path(project_root, "R", "lecture_layout.R"), local = TRUE)

lc_apply_ggplot_defaults()

.chapters <- list(ch1_ui, ch2_ui, ch3_ui)

ui <- lecture_page(
  lecture_id    = "nazwa-folderu",
  lecture_num   = "01",
  lecture_title = "Tytuł wykładu",
  module_label  = "Moduł I",
  chapters      = .chapters
)
```

Nie używamy `bslib` do budowy strony. Jeżeli aplikacja potrzebuje zasobów w `<head>`, przekazuje je przez `header_extras`.

### Quizy i listy zadań

Reguła obowiązuje w obu kursach, w statystyce i w analizie ryzyka.

- Wykład nie ma rozdziałów z quizem ani z ćwiczeniami, także jako części rozdziału podsumowującego.
- Pojedyncze pytania i zadania w tekście wykładu zostają: głosowanie „Najpierw zdecyduj”, pytanie kontrolne, ćwiczenie przy widgecie.
- Listy zadań i quizy do list są stronami kursu poza wykładami. Powstają w folderze przedmiotu (`przedmioty/<kurs>/listy/`), a do repozytorium trafiają gotowe pliki w niezmienionej postaci: `<kurs>/cwiczenia/listy-zadan.html` i `<kurs>/cwiczenia/quizy.html` (`scripts/sync_cwiczenia.sh`). Wersja dla prowadzącego zostaje poza repozytorium.
- Prowadzą do nich zakładki „Listy zadań” i „Quizy do list” przypięte z prawej strony górnego paska (moduły z `kind = "practice"` w `<kurs>/R/course.R`) oraz blok „Ćwiczenia” w spisie wykładów (`scripts/build_index.R`). Wykład nie dodaje własnych odsyłaczy do list ani quizów.

## Wprowadzenie do wykładu

Rozdział 00 „Wprowadzenie” (`modules/ch0_wprowadzenie.R`) otwiera wykłady
z teorią w obu kursach. Kolejność: historia, pytanie, „Plan wykładu”
i „Co już umiemy”. W statystyce mają go wykłady 00–07 i 09; w 07 i 09 rozdział 00
zachowuje swój tytuł. Wykłady projektowe i Case studies otwierają własne sytuacje.

- **Historia:** prawdziwe zdarzenie w czterech kadrach, `lc_story()`
  z `lc_story.R`; rysunki i źródła faktów w `modules/historia.R`. Kadr ma jedną
  myśl, a pojęcia wykładu nie padają przed historią.
- **Rysunki:** kadr zdarzenia to pełna scena (`rs_scene()`): płaskie plamy bez
  konturów, kilka planów, podpis miejsca, najwyżej jedna karta z faktem. Kadr
  z danymi to czysty schemat (`rs_diagram()`). Przedmiot wygląda tak samo we
  wszystkich kadrach. Liczby zmyślone mają podpis „liczby przykładowe”.
- **Pytanie:** jeden akapit z rozwidleniem „jeśli…, to…”.
- **Plan wykładu:** `lc_map_table()`: pytanie, rozdział, narzędzie. Nazwy
  rozdziałów są takie same jak `title`; po zmianie tytułu popraw plan.
- **Co już umiemy:** co wraca z wcześniejszych wykładów i co jest nowe. Odsyłaj
  tytułem wykładu, nie numerem.

Historii nie powtarza się w dalszych rozdziałach; można się do niej odwołać.
Reguły własne analizy ryzyka uzupełnia `analiza-ryzyka/R/DESIGN_CONTRACT.md`.

## Komponenty Treści

Kanoniczne komponenty:

| Potrzeba | Komponent |
|---|---|
| Okładka rozdziału | `lc_chapter_hero()` |
| Sekcja w TOC | `lc_h2()` |
| Podsekcja | `lc_h3()` |
| Akapit narracyjny | `lc_p()` |
| Siatka tekst + margines | `lc_grid()` |
| Wykres, tabela, widget | `figure_panel()`; zob. „Plakietki i numeracja paneli” |
| Wzór | `lc_formula_box()` |
| Wzór z opisem elementów (karty kroków, na telefonie przesuwane palcem) | `lc_formula_steps()` |
| Metryki i statystyki | `lc_readouts()` + `lc_readout()` |
| Dynamiczny feedback | `lc_status()` / `lc_caption()` wybrane przez `lc_variants()` albo wpisane przez rycinę lcSF |
| Notka marginalna | `margin_callout()` albo `margin_note()` |
| Notka z kodem | `margin_code_note()` |
| Przejście do następnego rozdziału | `lc_chapter_next()` |
| Termin słownikowy z definicją | `gloss()` |

TOC wykrywa tylko sekcje tworzone przez `lc_h2()` albo zgodne z atrybutem `data-lc-section`.

### Wzór z objaśnieniami krokowymi

Objaśnienia części wzoru pokazuje `lc_formula_steps()`: pod wzorem pasek kart, krok po kroku. Kroki: cały wzór, potem kolejne części (część zakreślona: barwne tło, mocniejszy odcień i grubsza kreska, reszta wzoru lekko blednie; ten sam znacznik ma symbol w objaśnieniu), na końcu „Wszystkie części razem”. Na telefonie karty przesuwa się palcem (widać brzeg następnej karty i kreski), na rzutniku klika się ‹ ›, kreski albo strzałki klawiatury; w druku zostaje karta zbiorcza. Decyzja z 2026-12-15: zastępuje strzałki od części do opisów (`lc_formula_annotated()`), które na wąskim ekranie rozjeżdżały się i nachodziły na siebie. Obowiązuje w obu kursach.

- Części oznaczamy w `tex` znacznikami ⟦k|…⟧; ta sama część może stać w kilku miejscach wzoru, także wewnątrz innej części (`⟦2|(1-⟦3|r⟧)^{n}⟧`). Krok bez znacznika we wzorze tylko opisuje symbol (wtedy podaj `sym`).
- Opis części: krótka nazwa albo jedno, dwa zdania; nagłówek karty to sama część wzoru w jej kolorze, więc opis nie powtarza symbolu.
- Kolory części trzymają role kursu (statystyka: n i df szałwia, Σ bursztyn, obserwacje niebo, estymator accent, rozrzut i SE wrzos, wartość krytyczna terakota, statystyka testowa i wynik miary indygo, parametr populacji `"param"`).
- Wzór jednowierszowy łamie się sam przy „=” i `\qquad`; wzory wielowierszowe (`\begin`, `\\`) nie dzielą się na kawałki, więc sprawdzamy je na wąskim ekranie.
- Wzór numerowany albo trafiający do szuflady pojęć dostaje `num` i `attrs` (`data-lc-anchor`, `data-lc-formula`, `data-lc-tex`); wzorzec: `risk_formula()` w `analiza-ryzyka/R/risk_block.R`.
- `lc_formula_annotated()` zostaje w rdzeniu dla zgodności, ale nie używamy go w nowych wzorach.

### Tryb focus (rzutnik)

Na desktopie (mysz, ekran od 1024 px) wybrane elementy można powiększyć na cały
ekran: kliknięcie definicji numerowanej (`.lc-note` z `data-lc-anchor="def-…"`),
„Zasady” (`lc_note(rule = TRUE)`) albo wzoru numerowanego (`data-lc-formula`)
oraz przycisk w prawym górnym rogu panelu (`figure_panel()`, także sceny
i punkty stop) albo widgetu krokowego poza panelem. Esc, kliknięcie tła albo
przycisk „Zamknij” wraca do tekstu. Na telefonie i tablecie nie ma przycisków
ani wskazówek. Element zostaje w dokumencie i działa dalej (kroki, suwaki,
wykresy); powiększa go `zoom`, więc układ jest ten sam co w tekście. Gdy kolejny
kadr jest wyższy, skala maleje tak, żeby zmieścił się na ekranie, i nie wraca do
większej do zamknięcia powiększenia (litery nie skaczą między kadrami). Inny
element można dołączyć atrybutem `data-lc-focus`. Kod: `shared/lc_focus.js`,
style: sekcja „Tryb focus” w `shared_styles.css`. Wykład niczego nie musi
deklarować.

### Rysunki na telefonie

Rysunek SVG o stałym układzie zmniejsza się z ekranem. Gdy na ekranie do 768 px
najmniejszy napis ma poniżej 9 px, panel dostaje przycisk „Powiększ”
(`shared/lc_zoom.js`): kopia rysunku w bieżącym stanie otwiera się na cały ekran
i można ją przesuwać. Wykład niczego nie deklaruje, ale rysunek stoi
w `figure_panel()` albo w kontenerze z atrybutem `data-lc-zoom`. Kopia służy do czytania; kontrolki zostają w panelu. Nowe
ryciny projektujemy tak, żeby przycisk nie był potrzebny.

`gloss("hasło", "forma w tekście")` owija pierwsze wprowadzenie kluczowego terminu w każdym rozdziale, nie każde wystąpienie. Hasło musi istnieć w `.GLOSSARY` (`R/glossary.R`), drugi argument to forma odmieniona. Statyczne ramki `lc_feedback()` w UI (np. Problem / Zasada / Werdykt, ściągi) traktujemy jak narrację. Nie owijaj terminów w nagłówkach, przyciskach, quizach, etykietach wykresów ani w tekstach generowanych po stronie serwera (dynamiczny feedback, `renderUI()`).

## Zakazane Wzorce

W nowym kodzie nie dodajemy:

- `fluidPage()`, `navbarPage()`, `sidebarLayout()`, `tabPanel()` jako struktury rozdziałów
- `bslib::page_*()`, `bs_theme()`, lokalnych motywów Bootswatch
- klas strukturalnych `section-title`, `chapter-title`, `widget-block`, `narrative`
- klas calloutów `callout-info`, `callout-warning`, `callout-success`, `callout-danger`
- klas przycisków Bootstrap typu `btn-primary`, `btn-outline-*`, `btn-sm`, `btn-lg`; używaj `lc_action()`
- klas tabel Bootstrap typu `table`, `table-bordered`, `table-striped`, `table-sm`; używaj `lc_table()`
- dawnych aliasów kolorów typu `col_primary`, `col_secondary`, `col_success`, `col_warning`, `col_dark`
- dawnych hexów UI typu `#7f8c8d`, `#f8f9fa`, `#2c3e50`, `#3498db`; używaj `upwr_*` albo `var(--upwr-*)`
- `theme_educational()` i `theme_minimal()` jako lokalnego standardu wizualizacji
- lokalnego `includeCSS()` dla wspólnego layoutu

Jeżeli treść wybierana kontrolką potrzebuje komunikatu statusu, najpierw dodaj mały komponent w `shared/lecture_layout.R`, zamiast przywracać klasę z poprzedniego systemu.

Migracja dawnych fragmentów powinna iść wprost:

| Dawny wzorzec | Docelowy komponent |
|---|---|
| Nagłówek sekcji | `lc_h2()` |
| Blok narracji | `lc_p()` albo `lc_grid()` |
| Panel z widgetem | `figure_panel()` |
| Blok wzoru | `lc_formula_box()` |
| Kafelki metryk | `lc_readouts()` + `lc_readout()` |
| Feedback po interakcji | `lc_status()` + `lc_verdict()`; jedno zdanie: `lc_caption()` |
| Notka boczna | `margin_callout()` albo `margin_note()` |
| Przycisk | `lc_action()` lub `button.lc-action` z wariantem `is-solid`, `is-outline` lub `is-ghost` |
| Tabela HTML | `lc_table()` + `lc_col()` |
| Pionowa grupa kontrolek | `lc_stack()` |
| Krótki rząd kontrolek | `lc_toolbar()`, a dla kroków `lc_step_widget()` |
| Wyśrodkowany blok statusu | `lc_center()` |
| Świadomy odstęp końcowy | `lc_spacer()` |

## Kroje

Dwa kroje z rodziny IBM Plex (licencja OFL), te same na stronie i na wykresach:

- IBM Plex Sans (`--upwr-sans`): cały tekst; ma grekę, indeksy dolne i znaki
  łączące, więc x̄, p̂, μ₁, σ², β₀ piszemy wprost w Unicode, także w etykietach
  wykresów (bez plotmath).
- IBM Plex Mono (`--upwr-mono`): liczby w odczytach, trackerze i tabelach,
  etykiety kickerów, kod. Nie ma greki ani indeksów dolnych, więc symbole
  zostają w Plex Sans.

Strona ładuje kroje z Google Fonts (`lecture_page()` i `shared_styles.css`).
Wykresy rysuje ragg z plików w `shared/fonts/`, rejestrowanych w
`lc_apply_ggplot_defaults()`; cyfry w etykietach wykresu:
`geom_text(family = lc_mono_family)`. `--upwr-serif` to alias `--upwr-sans`;
nie dodajemy innych krojów.

## Kolory i Wykresy

Źródłem prawdy dla kolorów jest `shared/palette.R`.

Stosuj:

- `upwr_accent` dla głównego akcentu
- `upwr_secondary` dla kontekstu i ciemnego tekstu w wykresach
- `upwr_reference` dla linii referencyjnych
- `upwr_cat` i `upwr_cat_n(n)` dla kategorii
- `scale_fill_upwr_seq()` i `scale_color_upwr_seq()` dla skal ciągłych
- `theme_upwr()` dla wykresów ggplot2

Semantyczne kolory domenowe są dopuszczalne, jeśli realnie poprawiają czytelność kodu w obrębie jednego wykładu, ale ich wartości muszą pochodzić z palety UPWr.

Wykres ggplot na stałych danych przenosi na stronę `lc_sf_ggplot()` (`shared/lc_sf_ggplot.R`): funkcja zwracająca obiekt ggplot, nie rysunek przez efekt uboczny.

### Interaktywne wykresy Chart.js

Kiedy przenosić wykres do Chart.js (kryterium z 5 listopada 2026): wykres
liczony w przeglądarce działa w wersji offline dla studentów (statyczny HTML
bez serwera R, build w `przedmioty/statystyka/skrypt/`) zamiast zamrożonych
stanów albo osobnej ryciny przepisanej w `build/widgets/`. Zwiększa też
responsywność na zajęciach. Dlatego wierne odtworzenie istniejącego wykresu R
też jest zyskiem; nie wymaga nowej interakcji ani lepszego obrazu. O porcie
decyduje wykonalność obliczeń:

- obliczenia wykonywane w JS mają test zgodności z R (`test-chart-numerics.R`);
- kwantyli t, beta i podobnych nie przybliżamy w JS — R liczy je przy
  budowie UI i przekazuje tablicę w konfiguracji widgetu (`data-config`);
- losowe próby można wygenerować w R z ustalonym ziarnem i przekazać tak samo
  albo losować w JS (wtedy porównujemy momenty, nie sekwencje).

Dane początkowe widgetu zapisz w `data-config`. Po zmianie ustawień przez studenta wynik aktualizuje JavaScript.

Migracja na ECharts (decyzja 2026-11-05): statystyka przechodzi z Chart.js
na ECharts 6.1.0 (`https://cdnjs.cloudflare.com/ajax/libs/echarts/6.1.0/echarts.min.js`,
pełna biblioteka). Do zakończenia migracji obie biblioteki działają obok
siebie w tym samym `lcCharts`; nowe i przepisywane widgety używają ECharts.
Stan: wykłady 01, 02, 03 i 05 bez Chart.js; zostaje 04 (warianty B, ECharts
ma już „Zero braków”).
Analiza ryzyka przechodzi na ECharts wykład po wykładzie (decyzja 2026-11-13,
pilot: 04 — sceny i wszystkie wykresy, ryciny `lcSF`); wykresy Chart.js w 05
działają obok. Wykresy R, których na razie nie przenosimy, są w wersji offline
zamrożone.

- Wykres to `<div class="lc-ec" data-role="…" role="img" aria-label="…">`
  zamiast `<canvas>`; rozmiar nadaje kontener w CSS (`position: absolute;
  inset: 0` w kontenerze z `aspect-ratio`).
- `chart(element, option, {renderer, onResize})` tworzy wykres należący do
  widgetu. Renderer domyślnie `"svg"` (ostry w trybie focus i na rzutniku);
  `"canvas"` tylko dla wykresów z tysiącami punktów. Obserwator rozmiaru
  wywołuje `resize()` i `onResize(chart)`, np. do ustawienia uchwytów.
- `ecAxis(palette, fontSize, extra)` zwraca styl osi z tokenów motywu; widget scala go przez `setOption()` w funkcji
  wywoływanej z `onTheme()`.
- Serie mają `id`, a zmiany danych idą przez `setOption({series: [{id, data}]})`.
  Pozycje uchwytów i przeliczenie kursora: `convertToPixel` /
  `convertFromPixel` z `{gridIndex: 0}`.
- `ecPointer(chart, element, event, xRange, yRange)` zamienia kursor na
  wartości osi (z ograniczeniem do zakresu rysunku); `ecName(text, width,
  fontSize)` zawija długą nazwę osi jak `axisTitle()`.
- Etykiety rysowane dawniej wtyczką canvas (np. duże p i x w kwantylu) to
  elementy `graphic` typu `text`, przeliczane w `onResize`.
- Wykresy porównywane ze sobą (kalkulator z, dwie skale) mają stałe marginesy
  siatki (`outerBoundsMode: "none"`), żeby osie pozostały wyrównane.
- Wiele serii tła (lejek): jedna seria `lines` z `polyline: true` zamiast
  serii na każdą próbę; renderer `"canvas"`.
- Wzorce: statystyka 03 — pole pod krzywą (`area_chart.js`, uchwyty), dystrybuanta
  (`cdf_chart.js`, dwa wykresy i kursor), kwantyl (`quantile_chart.js`, `graphic`),
  lejek (`lejek_chart.js`, canvas i komunikaty z serwera).
- Build offline wbudowuje `echarts.min.js` w plik (`build_offline.R`);
  widget z `data-ready` jest odtwarzany z czystej kopii, więc działa bez serwera.

### Wykresy ggplot w ECharts — most usunięty

Most `shared/lc_ggplot_echarts.*` (R liczył `ggplot_build()`, JS rysował w ECharts)
usunięto 13 listopada 2026, gdy przestał go używać ostatni wykład (04). Wymagał
serwera R, więc ryciny zostawały w wersji offline zamrożone. Nowe ryciny piszemy
na silniku lcSF (sekcja wyżej); kod mostu jest w historii git (przed commitem
usuwającym, np. `git show 623aff3:shared/lc_ggplot_echarts.R`).

### Ryciny liczone w przeglądarce (`shared/lc_stat_figures.R` / `.js`)

Wykres zależny od ruchu studenta piszemy
jako rycinę wspólnego silnika `window.lcSF`. W R stawiamy kontener
`lc_sf_figure("nazwa", control, toolbar, config, notes, legend, charts, …)`;
w JS wykład rejestruje rycinę `lcSF.register({ nazwa: figura })`. Figura
zwraca opis rysunku (zakresy, nazwy osi, warstwy: słupki, linie z polem,
pasy, punkty, odcinki, pudełka, tekst), a silnik rysuje go w ECharts SVG.

- Kontrolki zostają zwykłymi wejściami w klasie `lc-sf-ctl`: natywny
  `<select>`, `lc_segmented`, `checkboxInput` (`"on"`/`"off"`),
  `checkboxGroupInput` (lista zaznaczonych wartości) i `lc_sf_slider`
  (natywny suwak; `lc_slider` z Shiny nie działa bez serwera).
- Przyciski `lc_sf_action(akcja, …)` i grupy `lc_sf_action_group(etykieta, akcja = "napis", …)` obsługuje `figure.act(state, akcja, root)`;
  odczyty `lc_sf_value(klucz)` wypełnia JS (`lcSF.setValue`). Tabele:
  `lcSF.table(cols, rows)`, kolumny jak `lc_col()` (także `short` i `desc`).
- Warstwy rysują się w kolejności opisu (późniejsza na wierzchu), etykiety
  `yLabels` są widoczne także przy krańcach osi. Wykres szerszy niż 3/1
  (`lc_sf_chart(ratio = "5/1")`) dostaje mniejszą minimalną wysokość.
- Dane i definicje (np. scenariusze) przechodzą przez `config` (JSON
  w `data-config`); stałe opisy dla każdej opcji liczymy w R z góry
  (`notes`, `data-when`).
- Rozkłady prawdopodobieństwa: `shared/lc_dist.js` (`window.lcDist`: d*, p*, q*
  zgodne z R; test w `tests/testthat/test-chart-numerics.R`). Symulacje losują
  w przeglądarce: `lcDist.r` (albo `lcDist.rng(ziarno)` dla stałych danych),
  gęstość jądrowa `lcDist.kde` (z odbiciem przy granicach), histogram jak
  `geom_histogram(bins = k)`: `lcSF.binsGgplot`, jak `binwidth = w`:
  `lcSF.binsWidth(x, w, boundary)`. Próbę losujemy od nowa, gdy
  zmienia się rozkład lub liczebność, i przyciskiem `lc_sf_action`.
- Wykład ładuje `lc_stat_figures.R` przez `source()`, a w `header_extras` po
  `lc_charts.js`: `lc_dist.js` (gdy potrzebny), `lc_stat_figures.js`, własne
  ryciny i `lc_sf_styles()`.
- Wzorce: statystyka 01 — `stat_charts.js` (ankieta, ryciny krokowe);
  03 — `dist_charts.js` (rozkłady teoretyczne, presety suwaków), `sim_charts.js`
  (symulacje: próba a model, krokowy histogram, CTG).

Wykłady używające wykresów JS ładują `shared/lc_charts.js` w `header_extras`, po
bibliotece wykresów i przed skryptami poszczególnych widgetów. Wspólne API
jest dostępne jako `window.lcCharts`:

- `onReady(selector, init)` inicjuje kontener po wstawieniu rozdziału przez
  `renderUI()`. `init(root)` zwraca `false`, jeśli brakuje wymaganych elementów;
  inicjalizacja będzie ponowiona po zmianie DOM.
- `create(canvas, config)` tworzy wykres należący do kontenera; `destroy(chart)`
  usuwa go wcześniej, gdy widget wymienia wykres w tym samym kontenerze.
- `listen(element, event, callback)` rejestruje zdarzenie usuwane z kontenerem;
  `onTheme(root, callback)` obsługuje zmianę motywu przez jeden wspólny obserwator.
- `onDispose(root, callback)` sprząta pozostałe zasoby, np. timery.
  Biblioteka niszczy wykresy i anuluje animacje po usunięciu kontenera.
- `tween(root, from, to, step, done)` animuje zmianę wartości; nowa animacja
  zastępuje poprzednią. `cancelTween(root)` przerywa ją np. po złapaniu uchwytu.
- `token`, `alpha`, `palette`, `ecAxis`, `fmt`, `fmtSigned`, `round` i
  `normalCdf` zawierają wspólne kolory, style osi, formatowanie liczb oraz
  dotychczasowe przybliżenie dystrybuanty normalnej. Specyficzne opcje osi
  pozostają w skrypcie widgetu.
- `linearFit(x, y)` zwraca współczynniki prostej (`a`, `b`), korelację (`r`)
  i SD reszt (`sd`). `normalQuantile(p, mu, sd, lo, hi)` odwraca dystrybuantę
  w zadanym zakresie rysunku; wynik jest ograniczony do `[lo, hi]`.
- `axisFontSize(root)` dobiera rozmiar napisów do tekstu; przekazujemy go do
  `ecAxis(null, fontSize)`. Wspólny obserwator odświeża style po zmianie
  motywu i S/M/L.
- `handleLayer(root)` tworzy warstwę uchwytów oraz komunikat dla czytnika
  ekranu. `layer.add(canvas, {label, hint, onKey, onPointerDown, role, orientation})`
  ustawia `orientation` na `horizontal` domyślnie, a `vertical` dla pionowego
  parametru. Zwraca uchwyt z metodami `position()`, `value()` i `remove()`.
  `onKey` zwraca `true` dla obsłużonych klawiszy; warstwa blokuje wtedy
  ich domyślne działanie i propagację do nawigacji krokowej. Usunięcie
  punktu zwalnia również jego kontrolkę i zdarzenia.
  `keyValue(event, value, min, max, step, largeStep)` obsługuje wspólne
  klawisze jednowymiarowe; krok i ograniczenia określa widget.

Wykres pola pod krzywą (03, „Ile osób ma około 170 cm?”) ma uchwyty granic dostępne klawiszem
Tab. Strzałki przesuwają granicę o 0.5 cm, Shift ze strzałką o 5 cm, Home/End
do krańca dostępnego zakresu. Granice zachowują kolejność a ≤ b. Obwódka
uchwytu pojawia się przy obsłudze klawiaturą; nie dodajemy pól liczbowych do
tej demonstracji pojęcia. Krótkie podsumowanie dla czytnika ekranu aktualizuje
się po operacji klawiaturowej i po zakończeniu przeciągania, nie przy każdym ruchu.

Pierwsza kolejka rozszerzeń obejmuje percentyle oraz wskazywanie średniej
i mediany (01), wartość odstającą (02), dystrybuantę i kwantyl (03). Percentyl steruje rzędem p (1 lub 10 punktów
procentowych). Typy średniej i mediany są niezależne, mogą się przecinać
i nie ujawniają wyniku przed odsłonięciem. Punkt odstający ma kontrolkę 2D:
lewo/prawo zmienia X, góra/dół Y; tylko dopisane punkty trafiają do kolejności
Tab. Dystrybuanta zachowuje wybór klawiaturowy do świadomego kliknięcia
wykresu. W kwantylu uchwyt jest ukryty w trybie „znam p”, a zmiana x ponownie
chowa odpowiedź. Motyw i S/M/L nie zmieniają danych ani stanu odsłonięcia.

Druga kolejka obejmuje zarobki w firmie i kurtozę (01), siłę korelacji
i nachylenie (02) oraz dwie krzywe normalne, porównanie wyjątkowości i zaznaczanie
przedziału (03). Pensja prezesa ma uchwyt dopiero po dodaniu.
Kurtoza, rozrzut i nachylenie mają pionowe slidery; klawiatura przerywa
animację presetów. Każda krzywa normalna ma uchwyt 2D: ←/→ zmieniają μ,
↑ zmniejsza σ (podnosi szczyt), ↓ zwiększa σ. W porównaniu wyjątkowości
uchwyty działają tylko w widoku oryginalnych skal; ukryty widok nie trafia
do kolejności Tab. Kroki obserwacji i progu galerii pochodzą z konfiguracji,
z zachowaniem jednostek i pytania o jeden lub oba ogony. Zmiana wyglądu
zachowuje widok i parametry. `axisTitle(text, width, fontSize)` zawija długie tytuły osi
w `beforeLayout`, zamiast zmniejszać napisy. Marginesy osi muszą pomieścić
cały uchwyt również przy Home/End i dużej czcionce.

Trzecia kolejka (wykres kołowy a słupkowy i odporność miar w 01, paradoks Simpsona
w 02, lejek i kalkulator z-score w 03)
korzysta z istniejących kontrolek, bez nowych uchwytów. Motyw i S/M/L nie
wymieniają instancji, nie losują danych ani nie odsłaniają odpowiedzi.
Lejek zachowuje skalę logarytmiczną i trwającą animację, Simpson wybrany
widok, a kalkulator z-score wartości pól i wynik. Pola kalkulatora mają
widoczne etykiety `label` powiązane przez `for` z identyfikatorami wejść.

Kontener i jego wykresy żyją tylko do zmiany rozdziału. Nie przechowujemy
starego płótna jako singletonu ani nie tworzymy osobnych obserwatorów DOM
i motywu w każdym widgecie. Lokalna logika dydaktyczna, generowanie danych
i specjalne wtyczki rysujące pozostają w plikach wykładu.

Regresje cyklu życia sprawdza `node --test statystyka/tests/js/*.test.js` (atrapa DOM: `tests/js/harness.js`).
Testy są też uruchamiane przez testthat, jeśli Node.js jest dostępny;
Node.js nie jest zależnością uruchomieniową wykładów.

Zgodność obliczeń z R sprawdza `tests/testthat/test-chart-numerics.R`, uruchamiając
produkcyjne funkcje JS przez `tests/js/chart_numerics.js`. Referencje powstają
na bieżąco z `mean()`, `median()`, `quantile(type = 7)`, `lm()`, `cor()` oraz
funkcji gęstości, dystrybuant i kwantyli R. Obowiązują jawne tolerancje:

- dystrybuanta normalna: błąd bezwzględny ≤ 8·10⁻⁸; pole między granicami:
  ≤ 1.6·10⁻⁷;
- kwantyle normalne w dostępnym zakresie rysunku, dla przycisków p od 0.03
  do 0.97: ≤ 2·10⁻⁶·σ; wartości p = 0 i p = 1 wskazują krańce rysunku;
- gęstości widgetu kurtozy: 2·10⁻¹⁰ + 2·10⁻⁸·|wartość R|; całki ogonowe:
  10⁻⁹ + 10⁻⁷·|wartość R|. Referencją są zdefiniowane w widgecie rodziny
  beta i t z ich ograniczeniami parametrów, a nie dowolny rozkład o tej kurtozie.

SD reszt porównujemy z `sd(residuals(lm(...)))` (mianownik n − 1), nie z błędem
standardowym regresji z `summary(lm(...))` (n − 2). Testy obejmują też prawie
idealną prostą, pojedynczą i pustą próbę, powtarzające się dane oraz wartości
odstające. Dla generatorów porównujemy momenty i kwantyle rozkładu przy stałym
strumieniu liczb losowych; nie wymagamy zgodności sekwencji z `set.seed()` w R.

## CSS

`shared/shared_styles.css` jest CSS-em nowego systemu. Nie dodajemy do niego fallbacków dla starych klas.

Style specyficzne dla jednego wykładu mogą trafić do `header_extras`, ale powinny:

- używać tokenów `--upwr-*`
- dotyczyć unikalnych klas danego wykładu
- nie redefiniować komponentów `lc-*`

## Kontrola

Z katalogu głównego uruchom kontrolę obu kursów. Pierwszy skrypt szuka
pozostałości starego formatowania w plikach R, CSS i JS, także w rdzeniu
i kodzie prototypów. Pozostałe skrypty sprawdzają konwencje wykładów.

```sh
Rscript scripts/check_widget_styles.R
Rscript statystyka/scripts/check_design_contract.R --strict
Rscript analiza-ryzyka/scripts/check_design_contract.R --strict
```

Przed usunięciem klasy sprawdź też stany generowane przez JS, warianty
odsłaniane po kliknięciu oraz widok wąski i pełnoekranowy.

## Szerokość paneli i układ widgetów

W `figure_panel(width_mode = ...)` tryb `compact` dopasowuje szerokość
do treści w granicach kolumny. Używamy go do krótkich tabel i prostych
treści. Tryby `text` i `wide` zajmują dostępną szerokość kolumny.
O podziale na kolumny wewnątrz ryciny decyduje jej rzeczywista szerokość.

Istniejące wywołania bez `width_mode` zachowują dotychczasowe zachowanie.
Nie łącz `width_mode` z `full_width` w jednym wywołaniu. Nie stosuj trybu
`compact` do wykresu o szerokości 100% — wykres potrzebuje szerokości kontenera.

Tabele osadzaj w `lc_table_region(..., label = "Opis tabeli")`. Region przewija
się poziomo, jeśli zawartość nie mieści się w panelu, i jest dostępny z klawiatury.
Opcjonalne `min_width` (liczba pikseli) chroni tabelę opisową przed zbyt ciasnym
zawijaniem. Dynamiczna tabela zachowuje szerokość panelu po zmianie kolumn.

`lc_widget_layout(controls, content, layout = "above")` umieszcza sterowanie
nad wykresem. Wariant `"beside"` przechodzi do dwóch kolumn dopiero wtedy,
gdy sam widget ma co najmniej 720 px. `lc_controls_row()` rozmieszcza grupy
sterowania w kolumnach, które automatycznie przechodzą do jednego rzędu pionowego.

## Widgety v2 i tabele v2

Nowe i przebudowywane widgety oraz tabele korzystają z komponentów v2
(sekcja „WIDGETY V2 I TABELE V2” w `shared/lecture_layout.R`, style w
`shared/shared_styles.css`, logika klienta w `shared/lc_widgets.js`). Sekcja jest
identyczna we wszystkich kursach; zmiany wprowadzamy równolegle.

Style v2 obejmują każdy `figure_panel()`; nie ma osobnej flagi. Elementy
sprzed v2 (`fluidRow`, `sliderInput()`, `lc_stat_box()`, stare tabele,
wykresy o stałej wysokości) nadal działają i są migrowane widget po widgecie.
Suwaki obu kursów korzystają z `shared/lc_sliders.js` i wspólnego arkusza stylów. W analizie ryzyka `risk_widget_panel()` składa pasek
z odczytami, wykres i podpis.

### Widgety

| Potrzeba | Komponent |
|---|---|
| Pasek sterowania nad treścią | `lc_toolbar()` |
| Grupa z etykietą | `lc_group()` |
| Radio z ≤ 4 krótkimi opcjami | `lc_segmented()` |
| Wybór jednego z 2–4 (najwyżej 5) krótkich stanów, które mieszczą się w szerokości panelu: zmienna, przykład, rozkład, model | `lc_segmented(toggle = TRUE)`, obok suwaka i odczytów `toggle = "vertical"` |
| Wybór z wielu opcji, o długich nazwach albo zmienianych w trakcie pracy | lista: `lc_select()` / `selectInput(selectize = FALSE)` |
| Odpowiedzi-zdania (quiz, „Najpierw zdecyduj”) | `radioButtons()` / `checkboxGroupInput()` w `tags$div(class = "lc-choices", …)` |
| Seria akcji (np. +1 · +10 · +100) | `lc_action_group()` |
| Pojedyncza akcja | `lc_action(variant = "outline" / "solid" / "ghost")` |
| Suwak z edycją liczby nad torem | `lc_sf_slider()` lub `lc_slider()` |
| Liczba w pasku zamiast pudełka | `lc_readouts()` + `lc_readout()` |
| Jedno zdanie pod wykresem | `lc_caption(tone = "ok" / "info")` |
| Wykres z wysokością z proporcji | `lc_sf_chart(k, ratio, max_height)` w rycinie lcSF, dwa obok siebie: `lc_plots()` |
| Pusty stan | `lc_empty()` |
| Porównanie bez wykresu | `lc_compare_rows()` |
| Demonstracja krokowa | `lc_step_nav()` + `lc_step_text()` |

Zasady:

1. Sterowanie stoi nad wykresem w jednym pasku, który zawija się sam. Bez
   `fluidRow(column(4), column(8))`.
2. Serie akcji to jeden segment; reset to ikona (`lc_action(icon = "reset",
   variant = "ghost")`).
3. Radio z ≤ 4 krótkimi opcjami to segment. Segmenty wykluczające się (np.
   zmienna w wierszach i kolumnach) łączy `exclusive_with`.
   Odpowiedzi będące zdaniami (quiz, głosowanie przed widgetem, wybór
   wniosku) zostają radiem albo polami wyboru opakowanymi w `div.lc-choices`:
   każda opcja to karta, zaznaczona ma obwódkę i tło akcentu. Gdy odpowiedź
   jest oceniana od razu, `data-correct = "<wartość>"` na tym `div` zmienia
   kolor zaznaczonej poprawnej karty na zielony (`--upwr-sage`). Gdy ocenę
   uruchamia przycisk („Sprawdź…”), dochodzi `data-reveal = "<id przycisku>"`:
   kolor pojawia się po kliknięciu, a zmiana wyboru go kasuje.
4. Odczyty (`lc_readout()`) zastępują `lc_stat_box()` w widgetach. Gdy
   kolor odczytu jest kolorem serii (`swatch = TRUE`), odczyt zastępuje
   legendę ggplot.
   Etykiety odczytów są pisane bez wersalików, żeby notacja zachowała
   znaczenie (p ≠ P, β, μ, σ); krótka etykieta, parametry w `lc_caption()`.
5. Żaden wykres nie ma tytułu ani podtytułu (`labs(title / subtitle)`,
   `ggtitle()`, tytuły `plot_annotation()`). Opis idzie do tytułu panelu,
   a wyniki liczbowe do `lc_readout()` albo `lc_caption()`.
   Symbole (x̄, p̂, μ₁, σ, β₀) w etykietach piszemy wprost w Unicode (zob. „Kroje”).
6. Suwak ma widoczny uchwyt i edytowalną wartość nad prawym końcem toru. Obowiązuje sekcja „Suwaki G i H” w `shared/DESIGN_CONTRACT.md`.
7. Feedback pod wykresem to jedno zdanie `lc_caption()`, dłuższy wynik lub
   odpowiedź quizu `lc_status()`. `lc_feedback()` jest przestarzały.
8. Wykres ma wysokość z proporcji (`lc_sf_chart()`), nie `height = "250px"`.
9. Rozmiary w `em`, progi z szerokości panelu (container queries), więc tryb
   rzutnika skaluje cały widget.
10. Przyciski v2 mają klasy `lc-action`, nie `lc-btn-*` ani Bootstrapa.

### Tabele

Wszystkie nowe tabele powstają przez `lc_table()` i deklaracje kolumn
`lc_col()`. Ręczne `tags$table(class = "lc-table …")`, `renderTable()`
i `DT::datatable()` wycofujemy: `renderTable()` zastępuje
`lc_table(...)` złożone przy budowaniu (albo `lcSF.table()` w rycinie). Inline `font-size` usuwamy.

| Potrzeba | Komponent |
|---|---|
| Tabela z deklaracją kolumn | `lc_table(df, cols)` + `lc_col()` |
| Jedna tabela szeroko, dwie wąsko | `lc_table_split()` |
| Podgląd surowych danych | `lc_table_preview()` |
| Stronicowanie | `lc_table(page_size = )` (strony przełącza przeglądarka) |
| Tabela krzyżowa z sumami | `lc_crosstab()` |
| Pusta tabela | `lc_table_empty()` |
| Liczba w komórce / tekście | `lc_num()` / `lc_fmt()` |
| Wartość p | `lc_pval()` |

Zasady:

1. Liczby: kropka dziesiętna i zwykły minus `-` (jak w R i jamovi), bez
   końcowych zer, mono z cyframi tabelarycznymi.
2. Kolumny z liczbami wyrównujemy do prawej. `lc_num()` dopełnia brakujące cyfry
   niewidocznymi zerami (z lewej do najdłuższej części całkowitej w kolumnie,
   z prawej do liczby miejsc po kropce), więc kropki i jedności stoją w jednej
   linii. Tekst i nagłówki wierszy są wyrównane do lewej.
3. Tabela liczbowa nie rozciąga się na pełną szerokość (`fit`); tabele
   tekstowe zajmują 100%.
4. Skróty nagłówków (`short`, `desc` w `lc_col()`) zawsze mają widoczną
   legendę nad tabelą.
5. Sumy: wiersz w `foot` (gruba linia nad nim), kolumna sum w tabeli
   krzyżowej z cienką linią pionową.
6. W tabeli krzyżowej zdanie nad tabelą mówi, względem czego liczono
   procenty; podstawa i komórka opisywana w tekście są wyróżnione.
7. Wąski kontener, w tej kolejności: krótsze etykiety z legendą, podział na
   dwie tabele (`lc_table_split()`), karty lub ostatnia kolumna pod wierszem
   dla tabel tekstowych (`narrow = "cards" / "stack-last"`), przewijanie tylko
   dla danych surowych (`scroll = TRUE`). Tekstu nie zmniejszamy.
8. Stronicowanie: `lc_table(page_size = 10)` przełącza strony w przeglądarce
   (w HTML są wszystkie wiersze).
9. Stany komórek i kolumn: `is-new` (dodane w bieżącym kroku), `is-best`,
   `is-dim` (bez interpretacji), `is-target`, `is-base`.
10. Do 3 liczb o jednym obiekcie: `lc_readout()` w pasku. Co najmniej
   2 obiekty × 2 miary: tabela.
11. Tabela interaktywna stoi w `figure_panel()`. Tabela referencyjna
    stoi w toku tekstu (`lc_table(..., prose = TRUE, caption = ...)`).

`lc_table_region()` zostaje dla tabel jeszcze niezmigrowanych; nowe tabele
korzystają z `lc_table(..., scroll = TRUE)`.

Tekst pomocniczy (`--upwr-ink-subtle`) ma w każdym motywie kontrast co najmniej
4,5:1 na tłach strony, paska i panelu (jasny `#6e665c`, ciemny `#9a8f82`).
`--upwr-reference` to kolor linii odniesienia i obrysów; nie używamy go do tekstu.
Etykiety wersalikami (nadtytuły, plakietki, „Definicja”, „Dalej”) mają co najmniej
11 px i rozstrzelenie najwyżej 0,1 em. Stan „nieaktywny” kroku pokazuje kreska
i kolor tekstu, nie `opacity` na napisie.

## Bloki treści v2

Wykład ma formę skryptu: ciągły tekst w jednej kolumnie, bez marginesu bocznego.
Hierarchię niesie typografia: etykiety, numeracja, odstępy, kreski. Ramkę albo
tło dostają tylko elementy, które warto znaleźć wzrokiem: widgety
(`figure_panel()`), definicje (`kind = "def"`), pułapki (`lc_warn()`) i listy (`lc_list()`, `lc_columns()`).
Akapitów, przykładów i zwykłych notek nie zamieniamy w kafelki. Plakietki paneli
i definicji oraz przycisk powiększania mają narożniki 6 px, ramki 8 px.

| Blok | Komponent |
|---|---|
| Akapit | `lc_p()` |
| Notka z etykietą (Uwaga, Przykład, Jak czytać, Zasada…) | `lc_note(label, ...)`; „Zasada”: `rule = TRUE` |
| Definicja | `lc_note(..., kind = "def")` (w analizie ryzyka `risk_definition()`): ramka, plakietka i tytuł jak w scenie |
| Zadanie przed widgetem („Do zrobienia”) | `lc_note(..., kind = "try")` (w analizie ryzyka `risk_try()`): układ notki z zieloną kreską i etykietą, bez tła |
| Lista w tekście | `lc_list()` albo `lc_columns()`; zob. „Listy w tekście” |
| Wzór | `lc_formula_box()` (bez tła) |
| Zapis w zdaniu | zwykły tekst, składany przy budowaniu; zob. „Zapis matematyczny w zdaniach” |
| Pułapka | `lc_warn(label, ...)` |
| Podsumowanie sekcji | `lc_recap(...)` |
| Widget | `figure_panel()` |
| Treść zwinięta: rozwiązanie, odpowiedź, rozwinięcie opcjonalne | `lc_more(label, ...)` |
| Poradnik obsługi LOS-stat ze zrzutami | `los_stat_guide(id)` (`shared/los_stat.R`, treść w `<kurs>/los-stat/`); zob. `statystyka/los-stat/README.md` |
| Podsekcja z numerem | `lc_h3(title, num = "1")` |
| Śledzona zmienna | `lc_tracker(label, stats)` |
| Spis przykładów | `lc_index(items)` |
| Status widgetu (opis kroku, wynik testu) | `lc_status()` + `lc_verdict()` wewnątrz panelu (z R przy budowaniu albo z ryciny lcSF) |
| Przełączniki drugorzędne (np. hipotezy) | `lc_chips()` |
| Pogrubienie / kursywa przed interpunkcją | `b_()` / `em_()` |

Zasady:

1. Notki się nie zwijają. Zwijamy tylko rozwiązania, odpowiedzi i opcjonalne
   rozwinięcia (`lc_more()`). Rozwiązanie ćwiczenia to
   `lc_more("Rozwiązanie", …)` z treścią złożoną przy budowaniu, bez przycisku „Pokaż rozwiązanie”;
   przycisk zostaje tylko wtedy, gdy odsłania coś w samym widgecie (np.
   odpowiedzi w tabeli).
2. Etykieta i tytuł notki stoją nad treścią, pod cienką kreską. Notki, przykłady
   i rozwiązania zajmują całą szerokość tekstu: bez wciętej kolumny i bez
   etykiety z boku. W definicji etykieta jest plakietką na ramce. Pogrubione wstępy typu
   `tags$strong("Przykład:")` na początku akapitu zamieniamy na
   `lc_note("Przykład", ...)`.
3. Najwyżej jedna `lc_note(rule = TRUE)` i jedna `lc_warn()` na sekcję `lc_h2()`.
   Pułapka jest na błędy, które student realnie popełnia.
4. `lc_caption()` to jedno zdanie z kropką statusu pod wykresem; `lc_status()`
   to dłuższy opis kroku lub wynik testu. Oba stoją wewnątrz panelu, bez
   osobnej ramki pod widgetem. Kolor niesie tylko werdykt
   (`lc_verdict(type = "ok" | "warning" | "danger")`), nie tło.
5. Kroki demonstracji: `lc_step_widget()` (pasek z nazwami) albo
   `lc_step_nav()` (kreski); zob. „Widgety krokowe”. Opcje dodatkowe obok
   kroków: `lc_chips()`.
6. Bez emoji w tytułach, listach, trackerze i statusach. Kod przykładu (A1, B2)
   trafia do `lc_index()`; plakietka panelu ma tylko rodzaj i numer.
7. Podsekcje bez kursywy i ręcznej numeracji: `lc_h3("…", num = "1")`.
8. Liczby w trackerze i statusach w mono, z kropką dziesiętną (`lc_fmt()`).

Dawne `margin_callout()`, `inline_callout()`, `margin_note()`
i `margin_code_note()` działają dalej, ale renderują się jako `lc_note()`.
W nowym kodzie ich nie używamy.

Zakazane wzorce (uzupełnienie):

- `inline_callout()` i zwijane `tags$details` dla notek krótszych niż trzy
  zdania;
- emoji w tytułach, listach i statusach;
- `lc_feedback()` w nowym kodzie: komunikat widgetu to `lc_status()` /
  `lc_caption()`, blok w toku tekstu to `lc_note()` / `lc_warn()`;
- więcej niż jedna `lc_warn()` i jedna `lc_note(rule = TRUE)` na sekcję.

## Kiedy ramka definicji

Ramkę i numer definicji dostają tylko pojęcia, które student znajdzie
w podręczniku, normie albo literaturze (decyzja z 1 stycznia 2027). Przed
dodaniem definicji sprawdź, czy termin istnieje i jak brzmi jego przyjęta nazwa.

- Nazwy własne kursu, metafory („teczka”, „kontrakt”) i opisy dokumentów nie są
  definicjami. Opisujemy je w akapicie albo w liście, a zamiast metafory używamy
  nazwy fachowej.
- Definicja zawężona do przykładu podaje najpierw znaczenie ogólne, a potem to,
  co mierzymy w wykładzie (np. ryzyko rezydualne i P(TOP) po działaniu).
- Pojęcie opisane w tekście może trafić do szuflady pojęć: miejsce wskazuje
  `lc_anchor("…")` przed akapitem.

## Listy w tekście

Przy każdej liście rozpatrz osobno dwa warianty (decyzja z 1 stycznia 2027):

| Wariant | Kiedy | Komponent |
|---|---|---|
| Lista na jasnym tle | punkty to zdania albo hasła czytane po kolei: podsumowanie, ściąga, lista kontrolna, kroki; także gdy punktów jest więcej niż cztery | `lc_list("…", "…")` |
| Kolumny na wspólnym tle | od dwóch do czterech równorzędnych pojęć o tej samej budowie (symbol, nazwa, znaczenie, zapis), które czytelnik porównuje ze sobą | `lc_columns(list(symbol=, name=, text=, formula=, note=), …)` |

- Pytanie rozstrzygające: czy punkty porównuje się ze sobą, czy czyta po kolei?
  Zdarzenia I, D, S z wykładu 10 to kolumny, podsumowanie tego wykładu to lista.
- Kolumny mają jedno tło i kreski między pojęciami. Nie robimy z nich osobnych
  kafelków.
- Gdy jeden punkt nie pasuje do budowy pozostałych (np. założenie obok
  definicji zdarzeń), wychodzi z listy do zwykłego zdania.
- Przy nowej liście w kodzie lub w propozycji zmian podaj, który wariant
  wybrano i dlaczego. Gdy oba pasują, pokaż je do wyboru.

## Zapis matematyczny w zdaniach

Krótki zapis w akapicie, liście albo notce („P(D | I) = 0.05”, „I ∩ (D ∪ S)”)
ma krój wzorów i jasne tło; pojedyncze litery mają sam krój. Piszemy go zwykłym
tekstem Unicode, a składa go przy budowaniu `lc_inline_math_tags()`
(`shared/lc_inline_math.R`). W analizie ryzyka włącza to pole
`inline_math = TRUE` w bloku wykładu (`risk_block_chapters()`); na razie ma je
wykład 10. Przed włączeniem w kolejnym wykładzie obejrzyj wszystkie wykryte
miejsca. Ręcznie, np. w tabeli, wstawia go `lc_im("R_sys(t)")`; fragment
wyłącza klasa `lc-no-math`. Widgety, pytania i nagłówki zostają bez zmian.

## Kolumna treści

Treść rozdziału stoi w jednej kolumnie o szerokości `--lc-col` (51.25em, ok.
820 px przy zwykłym rozmiarze tekstu; skaluje się z trybem rzutnika). Tekst,
notki, tabele i panele mają tę samą szerokość; prawego marginesu nie ma.
`width_mode = "text"` i `"wide"` dają ten sam panel na całą szerokość kolumny,
`"compact"` dopasowuje panel do treści. Akapity i notki są wyrównane
do lewej na każdym ekranie, bez justowania i dzielenia wyrazów (decyzja 2026-12-26).
`lc_chapter_next()` to blok w treści, wyrównany do prawej.

## Widgety krokowe

Dwa wzorce, wybierane per widget:

- `lc_step_widget()` — pasek kroków z numerami i nazwami (≤ 3 słowa),
  wykres o stałej proporcji, opis kroku i nawigacja „‹ Wstecz” / „Dalej ›”,
  strzałki ← →. Gdy nazwy kroków niosą narrację (np. budowa histogramu).
  Rysunek i opis kroku: rycina lcSF (`fig.text`, pole `<id>_text`) albo `texts = `;
  napis nad opisem inny niż „Krok 2 z 5 · nazwa”: `kickers = `;
  kontrolka aktywna od kroku k w
  `lc_step_from(k, ...)` (wcześniej wyszarzona).
- `lc_step_nav()` + `lc_step_text()` — kreski i „Dalej”, gdy liczy się
  miejsce (np. krótka sekwencja tabeli).

Zasady wspólne: kroki od 1 (bez pustego kroku startowego, chyba że widget
celowo zaczyna od pustego stanu), zmiana kontrolki nie zmienia kroku, reset
wraca do kroku 1, bez osobnego licznika „Krok X z N” na szerokim ekranie.

Gramatyka wykresu krokowego (`shared/theme_upwr.R`): każdy element ma w danym
kroku jedną rolę — `data` (niebo), `group` (bursztyn, druga kategoria),
`new` (burgund, tylko w kroku wprowadzenia), `known` (grafit, z wcześniejszych
kroków), `background` (niebo, mocno przezroczyste). Kontury słupków i pudełek
czarne (`step_result()`), linie pomocnicze przerywane (`step_line()`), stała
rama osi we wszystkich krokach (`step_frame()`), etykiety przy elementach
(`step_label()`), bez tytułów i legend.


## Suwaki G i H

W obu kursach stosujemy jedną kontrolkę. Natywny `input[type=range]` wyznacza zakres, krok i bieżącą wartość. Etykieta zawiera nazwę i ewentualną jednostkę. W grupie suwaki mają wspólne wyrównanie. Cienki tor ma okrągły uchwyt z jasnym środkiem i zaznaczony odcinek od zera lub najbliższego końca skali. Kolor domyślny to bordo.

Liczba leży nad prawym końcem toru, bez osobnego podkreślenia, ramki ani dymka. Kliknięcie zaznacza wartość i pokazuje fokus. Działają przecinek, kropka i klawisze strzałek. Po zakończeniu edycji widoczna jest wartość zgodna z krokiem i granicami suwaka. Zmiana przez wykres, klawiaturę, ustawienie gotowe lub reset aktualizuje wszystkie widoki.

- **H** jest wariantem podstawowym. Stosujemy go dla liczebności, prostych słupków, czasu i pojedynczych progów.
- **G** dodaje małą ilustrację SVG, jeśli pozwala odróżnić wpływ składowych modelu. Przykłady to przesunięcie prostej, obrót, rozrzut, położenie i szerokość rozkładu. Miniatura izoluje pojedynczy parametr przy stałych pozostałych. Kolor łączy ją z odpowiednim uchwytem.
- **Manipulacja na wykresie** jest niezależna od miniaturek. Dodajemy ją, kiedy punkt, granica lub odcinek ma jednoznaczne przełożenie na parametr. Ruch zachowuje krok i ograniczenia suwaka. Wynik obliczeń, losowanie czy kilka możliwych interpretacji ruchu pozostawiamy bez uchwytu. Zawsze dostępne są suwak i wpisanie liczby.

W rycinie lcSF pole `handles` specyfikacji wykresu opisuje uchwyty przez `id` suwaka, współrzędne `x` i `y`, oś ruchu `axis` (domyślnie x) i opcjonalnie mnożnik `factor`, symbol i kolor. Dla kontrolek tworzonych dynamicznie wywołujemy `lcSliders.init(kontener)`. Po programowym ustawieniu wartości poza lcSF wywołujemy `lcSliders.sync(input)`. Makiety porównawcze są w `makiety/beta.html#G`.
