# Kontrakt Designu

Dla punktów stop obowiązuje [wspólny standard A+B, F, klawiszy i kresek we wzorach](../../shared/DESIGN_CONTRACT.md#interfejs-punktów-stop-w-obu-kursach).

Ten dokument opisuje docelowy system dla interaktywnych wykładów z analizy
ryzyka. Jest adaptacją wspólnego kontraktu `shared/DESIGN_CONTRACT.md` sprzed
scalenia rdzenia (listopad 2026) i nie został jeszcze z nim uzgodniony punkt po
punkcie: reguły wspólnych komponentów `lc_*` obowiązują w brzmieniu z
`shared/DESIGN_CONTRACT.md`, a ten plik jest źródłem dla reguł własnych kursu
(komponenty `risk_*`, nagłówki rozdziałów). Nowy kod ma trzymać się tych reguł
bez warstw kompatybilności.

## Ilustracje w wykładzie 09

W wykładzie 09 „Analiza drzewa błędów” wybrano wariant B dla wszystkich
34 paneli. Dla pozostałych wykładów stosuj [wspólne zasady doboru formy](../../shared/DESIGN_CONTRACT.md#ilustracje-i-prototypy-punktów-stop).

- **Wspólna rozdzielnica (P13).** W pierwszym kadrze przewody prowadzą
  od jednej rozdzielnicy Z do wentylatorów A i B w dojrzewalni. W drzewie
  obie kopie Z mają tę samą ikonę. Po redukcji pozostaje jedna.
- **Wspólna przyczyna (P14).** W dwóch pierwszych kadrach widać ten sam
  magazyn. Gdy zanika zasilanie C, przewody gasną i przy obu urządzeniach
  pojawiają się krzyżyki. Od trzeciego kadru wystarcza diagram.
- **Pominięty zawór (P17).** Pierwszy kadr pokazuje niepełne drzewo.
  Dopiero w drugim ekspert wskazuje zamknięty zawór, a przekreślona kropla
  w dymku wyjaśnia skutek. Czerwone pokrętło wraca jako ikona liścia V.

Kod scen znajduje się w [illustrations.js](../09-drzewo-bledow/modules/illustrations.js),
a ikony węzłów i reguły wyświetlania kadrów w [sceny.js](../09-drzewo-bledow/modules/sceny.js).

## Zakres

Kontrakt dotyczy wszystkich aplikacji w `analiza-ryzyka/` opartych o
`lecture_page()`. Wszystkie wykłady 01–10 zapisują treść w `modules/block.R`
jako listę konfiguracyjną renderowaną przez `risk_block_chapters()` z `R/risk_block.R`.

## Shell Aplikacji

Każdy wykład używa `lecture_page()` z `shared/lecture_layout.R`. Rozdziały są listami tworzonymi przez `lecture_chapter()` albo jawne listy z polami `id`, `num`, `title`, `content`.

Kanoniczny `app.R`:

```r
source(file.path(project_root, "R", "palette.R"),        local = TRUE)
source(file.path(project_root, "R", "theme_upwr.R"),     local = TRUE)
source(file.path(project_root, "R", "shared.R"),         local = TRUE)
source(file.path(project_root, "R", "lecture_layout.R"), local = TRUE)
source(file.path(project_root, "R", "risk_block.R"),     local = TRUE)
source(file.path(app_dir, "modules", "block.R"),         local = TRUE)

lc_apply_ggplot_defaults()

.chapters <- nazwa_chapters   # risk_block_chapters(nazwa_block)

ui <- lecture_page(
  lecture_id    = "nazwa-folderu",
  lecture_num   = "01",
  lecture_title = "Tytuł wykładu",
  module_label  = "Moduł I",
  chapters      = .chapters
)
```

Nie używamy `bslib` do budowy strony. Jeżeli aplikacja potrzebuje zasobów w `<head>`, przekazuje je przez `header_extras`.

## Komponenty Treści

Kanoniczne komponenty:

| Potrzeba | Komponent |
|---|---|
| Okładka rozdziału | `lc_chapter_hero()` |
| Sekcja w TOC | `lc_h2()` |
| Podsekcja | `lc_h3()` |
| Akapit narracyjny | `lc_p()` |
| Siatka tekst + margines | `lc_grid()` |
| Wykres, tabela, widget | `figure_panel()`; plakietki i numery: [wspólny kontrakt](../../shared/DESIGN_CONTRACT.md#plakietki-i-numeracja-paneli) |
| Wzór | `lc_formula_box()` |
| Wzór z objaśnieniem części lub symboli | `risk_formula(notes = …, legend = …)` → `lc_formula_steps()` |
| Wzór z adnotacjami | `risk_annotated_formula()` |
| Metryki i statystyki | `lc_readouts()` + `lc_readout()` |
| Dynamiczny feedback | `lc_status()` / `lc_caption()` wybrane przez `lc_variants()` albo wpisane przez rycinę lcSF |
| Notka marginalna | `margin_callout()` albo `margin_note()` |
| Notka z kodem | `margin_code_note()` |
| Przejście do następnego rozdziału | `lc_chapter_next()` |

### Wzór z objaśnieniami krokowymi

Litery i zapisy bierzemy ze wspólnego słownika [OZNACZENIA.md](OZNACZENIA.md).

Ogólna reguła jest w `shared/DESIGN_CONTRACT.md` (sekcja „Wzór z objaśnieniami krokowymi”). W analizie ryzyka objaśnienia wzoru (części ⟦k|…⟧ z `notes` i symbole z `legend`) pokazuje `risk_formula()` przez `lc_formula_steps()`; prototypy oglądane 2026-12-15 pod wzorami 1.7, 4.5 i 4.7. Karty zastępują też akapit „gdzie: …”.

- Symbol z `legend` podświetla się we wzorze tylko tam, gdzie stoi w nim dosłownie (`risk_mark_symbols()`); inaczej karta go tylko opisuje. Gdy podświetlenie ma działać, oznacz część w `tex` znacznikiem ⟦k|…⟧ i opisz ją w `notes` albo zostaw w `legend` (numery symboli z legendy idą po numerach z `notes`).

### Wzór znany z wcześniejszego wykładu

Wzór wprowadzony w innym wykładzie nie dostaje nowego numeru ani objaśnień krokowych, bo nowy numer sugeruje nową treść. Stawia go `risk_formula_known(tex, num, lecture)`: sam zapis, a po prawej numer źródłowy z odsyłaczem, np. „(3.4) wykład 03”. Odsyłacz otwiera wykład na kotwicy `#wzor-3.4`.

- W tekście, przykładach i quizach odsyłamy do numeru źródłowego („wzór (3.4)”), także wtedy, gdy podstawiono już dane.
- Oznaczenia bierzemy z wykładu źródłowego. Zdanie przed wzorem mówi, skąd go znamy i co się zmienia w rolach symboli.
- Własny numer mają tylko wzory nowe w danym wykładzie; numeracja pozostaje ciągła.

### Wzór z adnotacjami

`risk_annotated_formula(items, ops)` pokazuje wzór policzony na konkretnych liczbach: w pierwszym rzędzie symbole, w drugim te same wyrazy jako liczby, a pod nimi opisy połączone strzałkami. Zamiast rzędu kafelków ze statystykami i osobnego pola z komentarzem.

- `items` to lista `list(symbol, value, note, color)`, jeden element na wyraz; `ops` to znaki między wyrazami (o jeden mniej), np. `c("=", "×")`.
- `note`: jedno–dwa krótkie zdania, np. „12 na 100 zmian z przegrzaniem”; wyjaśnienie mianownika mieści się w notce, nie w osobnym callout.
- `color` łączy wyraz z jego notą; te same kolory, co w reszcie przykładu.
- Używamy, gdy chcemy pokazać, skąd każda liczba wzoru się bierze. Nie używamy do wzorów ogólnych (wtedy `risk_formula()`).

TOC wykrywa tylko sekcje tworzone przez `lc_h2()` albo zgodne z atrybutem `data-lc-section`. Spis sekcji rozdziału jest dostępny w sidebarze; nie powielamy go pod nagłówkiem rozdziału.

## Wprowadzenie do wykładu

Każdy wykład otwierają kolejno: historia, pytanie z Bananpolu, mapa wykładu
i „Co już umiemy”. We wszystkich wykładach jest to osobny rozdział 00
„Wprowadzenie” (`first_num = 0L` w bloku); pierwszy rozdział z treścią ma numer 01.

- **Historia:** prawdziwe zdarzenie w czterech kadrach, `lc_story()`
  z `shared/lc_story.R`; rysunki i źródła faktów w `modules/historia.R`. Wyjątki:
  02 (gra Monty Halla), 03 (scena Serpuchów), 08 (P28) i 09 (P27) mają własne
  panele. Kadr ma jedną myśl, a pojęcia wykładu nie padają przed historią.
- **Poziom rysunków:** wzorem jest pożar Apollo 1 (P27) i pożar magazynu (P1)
  z wykładu 09. Kadry zdarzeń to pełne sceny (`rs_scene()`): płaskie plamy bez
  konturów, kilka planów, strona oświetlona i zacieniona, podpis miejsca, jedna
  karta z faktem, a gdy trzeba pokazać szczegół, zbliżenie w kole (`rs_lens()`).
  Kadr z danymi to czysty schemat (`rs_diagram()`) z ikonami i liczbami.
  Przedmiot wygląda tak samo we wszystkich kadrach.
- **Pytanie z Bananpolu:** jeden akapit z rozwidleniem „jeśli…, to…”.
- **Mapa wykładu:** `lc_map_table()` z `case_questions`: numer rozdziału,
  pytanie ogólne (dobre w każdej firmie), to samo pytanie w Bananpolu,
  narzędzie. Pytań jest tyle, ile rozdziałów bez ściągi, w tej samej
  kolejności; po zmianie układu rozdziałów popraw mapę.
- **Co już umiemy:** co wraca z wcześniejszych wykładów i co jest nowe.

Po dodaniu rozdziału popraw `chapter_count` w `R/course_catalog.R`
i `expected_apps` w `tests/testthat/helper-project.R`.

## Nagłówki Rozdziałów

Rozdział ma jeden tytuł w stylu podręcznikowym. Ten sam tytuł stoi w sidebarze, na karcie „następny rozdział” i jako duży nagłówek obok numeru; tezę albo zaciekawienie niesie akapit wprowadzający pod nagłówkiem.

| Miejsce | Rola | Źródło w kodzie |
|---|---|---|
| Duży tytuł obok numeru, sidebar, karta „następny rozdział” | Tytuł — nazwy kluczowych pojęć rozdziału | `lc_chapter_hero(title = )`, `lecture_chapter(title = )`, `lc_chapter_next(title = )`; w blokach konfiguracyjnych pole `title` |
| Akapit pod nagłówkiem | Teza — po co jest rozdział | `lc_chapter_hero(lead = )`; pole `lead` |

Tytuł:

- nazywa wprost pojęcia, które rozdział definiuje, w brzmieniu z `risk_definition()` i szuflady pojęć; gdy rozdział wprowadza dwa pojęcia, wymienia oba („Układ mieszany i funkcja struktury”);
- forma rzeczownikowa, bez pytań, bez kropki i bez dopisków po dwukropku;
- bez haseł i metafor („Te same części, trzy różne systemy”) oraz bez ogólnych etykiet, z których nie wynika treść („Struktura systemu”, „Założenia modelu”);
- rozdziały podsumowujące mają tytuł funkcjonalny „Podsumowanie i ściąga”; quiz i ćwiczenia nie są ich częścią (`shared/DESIGN_CONTRACT.md`, „Quizy i listy zadań”);
- test: student szukający pojęcia przed kolokwium trafia do rozdziału po samym tytule.

Akapit wprowadzający (`lead`):

- może zaczynać się krótkim zdaniem-tezą w codziennym języku („Szansę można znać, zanim coś się stanie.”), o ile kolejne zdanie go nie powtarza;
- nazywa pojęcie z tytułu i wiąże je z sytuacją z Bananpolu.

Przykład:

```text
tytuł:    Przestrzeń zdarzeń i klasyczna definicja prawdopodobieństwa
lead:     Szansę można znać, zanim coś się stanie. Nie zawsze potrzebujemy
          rejestru wypadków. Gdy losujemy paletę do kontroli, […] wystarczy
          wypisać przestrzeń zdarzeń […]
```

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

Tekst pomocniczy (`--upwr-ink-subtle`) ma w jasnym motywie kolor `#6e665c`
(kontrast 4,5:1 na białym tle).

## Bloki treści v2

Wykład ma formę skryptu: ciągły tekst w jednej kolumnie, bez marginesu bocznego.
Hierarchię niesie typografia: etykiety, numeracja, odstępy, kreski. Ramkę albo
tło dostają tylko elementy, które warto znaleźć wzrokiem: widgety
(`figure_panel()`), definicje (`kind = "def"`), pułapki (`lc_warn()`) i listy (`lc_list()`, `lc_columns()`).
Akapitów, przykładów i zwykłych notek nie zamieniamy w kafelki.

| Blok | Komponent |
|---|---|
| Akapit | `lc_p()` |
| Notka z etykietą (Uwaga, Przykład, Jak czytać, Zasada…) | `lc_note(label, ...)`; „Zasada”: `rule = TRUE` |
| Definicja | `lc_note(..., kind = "def")` (w analizie ryzyka `risk_definition()`): ramka, plakietka i tytuł jak w scenie |
| Zadanie przed widgetem („Do zrobienia”) | `lc_note(..., kind = "try")` (w analizie ryzyka `risk_try()`): układ notki z zieloną kreską i etykietą, bez tła |
| Lista w tekście | `lc_list()` albo `lc_columns()`; zob. „Listy w tekście” w `shared/DESIGN_CONTRACT.md` |
| Wzór | `lc_formula_box()` (bez tła) |
| Zapis w zdaniu | zwykły tekst, składany przy budowaniu; zob. „Zapis matematyczny w zdaniach” w `shared/DESIGN_CONTRACT.md` |
| Pułapka | `lc_warn(label, ...)` |
| Podsumowanie sekcji | `lc_recap(...)` |
| Widget | `figure_panel()` |
| Treść zwinięta: rozwiązanie, odpowiedź, rozwinięcie opcjonalne | `lc_more(label, ...)` |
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
