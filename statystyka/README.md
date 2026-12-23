# Statystyka

Podstawowy kurs statystyki: od opisu danych do samodzielnego wniosku z analizy. Interaktywne wykłady (strony statyczne, bez serwera R) wspierają wykład dla początkujących.

## Cel i zakres

Student potrafi opisać dane, odczytać niepewność wyniku, wybrać podstawową metodę i wyjaśnić wniosek w kontekście pytania. Przykłady budują intuicję; szczegóły metodologiczne pojawiają się tylko tam, gdzie są potrzebne do zrozumienia wyniku.

## Wykłady

| Nr | Aplikacja | Zadanie dydaktyczne |
|---|---|---|
| 00 | [Dane i populacja](00-dane-i-populacja/) | Odróżnić obserwację od zmiennej, populację od próby i parametr od statystyki. |
| 01 | [Typy danych](01-typy-danych/) | Rozpoznać zmienne, dobrać opis i wykres. |
| 02 | [Związki dwóch zmiennych](02-zwiazki-zmiennych/) | Opisać związek dwóch zmiennych według ich typów: tabela krzyżowa, porównanie grup, korelacja i jej pułapki. |
| 03 | [Rozkłady prawdopodobieństwa](03-rozklady-prawdopodobienstwa/) | Zrozumieć losowość, wartość oczekiwaną i rozkład średniej. |
| 04 | [Przedziały ufności](04-przedzialy-ufnosci/) | Odczytać oszacowanie i jego niepewność. |
| 05 | [Wnioskowanie statystyczne](05-wnioskowanie-statystyczne/) | Przejść od pytania i hipotezy do testu, siły efektu i wniosku. |
| 06 | [Założenia testów](06-zalozenia-testow/) | Rozpoznać sytuacje wymagające zmiany metody. |
| 07 | [Regresja](07-regresja/) | Opisać związek i zobaczyć, jak uwzględnienie kontekstu zmienia interpretację. |
| 08 | [Projekt grupowy I. Temat, dane i hipotezy](08-projekt-grupowy-1/) | Przygotować kartę projektu grupowego: temat, zbiór danych, pytania i hipotezy, wstępny plan analizy. |
| 09 | [Dobre dane](09-dobre-dane/) | Ocenić jakość gotowego zbioru: siedem typowych problemów, lista kontrolna, osiem zbiorów do oceny. |
| 10 | [Projekt grupowy II. Analiza i wnioski](10-projekt-grupowy-2/) | Przejść od gotowej karty projektu do wniosku na jednym zbiorze: pomiar, testy, zmienne zakłócające, model kontrolny, ograniczenia. |
| 11 | [Case studies](11-case-studies/) | Prześledzić pełne analizy od pytania do wniosku: szkoły w Kalifornii (regresja), pingwiny (porównanie grup), Titanic (wynik 0/1). |

Numeracja porządkuje materiały, nie narzuca dwunastu osobnych spotkań. Wykłady 08 i 09 służą startowi projektu grupowego (karta projektu, ocena zbioru), a 10 i 11 wracają przy analizie. Przy ograniczonej liczbie godzin fragmenty „Dobrych danych” i „Projektu badawczego” można wplatać we wcześniejsze przykłady. Rozbudowane aplikacje są także materiałem do pracy własnej.

### Wzorce wizualne z wykładu 08

Stosujemy [wspólne zasady ilustracji i prototypów](../shared/DESIGN_CONTRACT.md#ilustracje-i-prototypy-punktów-stop).
W wykładzie „Projekt grupowy I” wybór zależy od roli ryciny.

- **Sceny z tłem (2.3, 5.1, 5.4).** Wariant A pokazuje pingwiny na lodzie,
  psy w parku oraz dwa stanowiska do pisania testu. Przy porównaniu
  stanowisk zachowujemy tę samą kompozycję i zmieniamy położenie telefonu.
- **Karta projektu (1.3, 2.10, 3.3, 4.4).** Wariant B zachowuje osiem pól
  w stałej kolejności. Najpierw można przeglądać opis pól. Po wyborze danych
  otwierają się pola 2–4, po zapisaniu hipotez 1, 5 i 6, a przy planowaniu
  analizy 7 i 8. „Bieżący etap” przywraca ten widok po rozwinięciu całej karty.
- **Ryciny techniczne.** Mały symbol przy tytule wskazuje rodzaj zadania.
  W tabeli gatunków i wysp (4.3) wszystkie paski mają tę samą skalę,
  a liczebności pozostają widoczne.

Wybór wersji dla każdej ryciny zapisuje `pg_design` w [visuals.R](08-projekt-grupowy-1/modules/visuals.R).
Brak wpisu zachowuje oryginał oraz prototypy A i B do przeglądu.
[prototypes.R](08-projekt-grupowy-1/modules/prototypes.R) zawiera pozostałe
ilustracje i wykresy SVG, a [folds.js](08-projekt-grupowy-1/modules/folds.js)
obsługuje przyciski kart.

## Jak używać na zajęciach

Najpierw postaw zrozumiałe pytanie, potem poproś o przewidywanie, zmień parametr lub pokaż dane i wróć do odpowiedzi. W CASchools punktem zaczepienia jest pytanie: „Czy dopłaty do obiadów pogarszają oceny?”. Ujemny związek pozwala odkryć, że pomoc częściej trafia do uczniów w trudniejszej sytuacji. Celem jest intuicja dotycząca korelacji i kontekstu.

## Wymagania

- R ≥ 4.1.
- Pakiety zależne od aplikacji; kompletność sprawdza `scripts/check_dependencies.R`.

```r
install.packages(c(
  "shiny", "ggplot2", "dplyr", "e1071", "gridExtra", "rstatix", "broom",
  "tidyr", "knitr", "lmtest", "sandwich", "visNetwork", "bslib",
  "AER", "palmerpenguins", "ISLR", "fivethirtyeight", "jsonlite"
))
```

Pakiety BayesFactor, rstanarm i pakiety szeregów czasowych nie należą do wymagań tej części kursu.

## Uruchamianie

Z katalogu głównego repozytorium budujemy stronę wykładu i otwieramy ją w przeglądarce:

```sh
Rscript scripts/build_static.R statystyka/01-typy-danych   # → dist/statystyka/01-typy-danych.html
```

## Kontrola

Testy wymagają `testthat` i `callr`.

```sh
Rscript statystyka/scripts/run_tests.R
Rscript statystyka/scripts/run_tests.R --quick
```

Pełna kontrola obejmuje zależności, design, testy i wczytanie jedenastu aplikacji. Tryb `--quick` pomija wczytywanie aplikacji.

## Organizacja kodu

Każdy katalog wykładu zawiera `app.R` i moduły rozdziałów. Wspólne komponenty (layout, paleta, style, biblioteki JS) są w `../shared/`, pliki własne kursu w `R/`, narzędzia w `scripts/`, testy w `tests/`. Reguły wyglądu określa [kontrakt designu](../shared/DESIGN_CONTRACT.md).

Po podziale kursu dawne wykłady 09, 10 i 12 dostały numery 07, 08 i 09; po dodaniu wykładu o związkach dwóch zmiennych (02) są to 08, 09 i 10. Pozostałe cztery bloki przeniesiono do `statystyka-2/`; treść ćwiczeń kierunkowych wewnątrz podstawowych wykładów pozostaje częścią kursu podstawowego.
