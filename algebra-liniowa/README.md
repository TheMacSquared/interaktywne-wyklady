# Interaktywne wykłady z algebry liniowej

Kurs łączy intuicję i narrację z formalizmem: każdy rozdział zaczyna się od sytuacji albo pytania,
pokazuje je na obrazie i dopiero potem nazywa definicją lub twierdzeniem. Treść galerii pochodzi
z repozytorium `interaktywne-wyklady-math`. Kurs nie jest jeszcze publikowany: nie ma go
w `scripts/publish_pages.sh` ani w spisie `scripts/build_index.R`.

## Wykłady

| Nr | Tytuł |
|----|-------|
| 01 | [Logika i zbiory](01-logika-i-zbiory/) |
| 02 | [Dowodzenie i równania](02-dowodzenie-i-rownania/) |
| 03 | [Funkcje](03-funkcje/) |
| 04 | [Liczby zespolone](04-liczby-zespolone/) |
| 05 | [Układy równań liniowych](05-uklady-rownan/) |
| 06 | [Macierz jako przekształcenie](06-macierz-jako-przeksztalcenie/) |
| 07 | [Wyznacznik i macierz odwrotna](07-wyznacznik/) |
| 08 | [Geometria w przestrzeni](08-geometria-w-przestrzeni/) |
| 09 | [Wartości własne](09-wartosci-wlasne/) |

Wszystkie wykłady są rozplanowane w `modules/szkic.R`: krótka narracja, między nią widgety,
na końcu formalizm (`flow` w `shared/lc_draft.R`). Szkice widgetów
są narysowane w `modules/szkice.R` (`sk()` w `shared/lc_sketch.R`), a w przeglądarce zastępują je prototypy z `modules/prototypy.js` (`shared/lc_proto.js`). Działa 7 widgetów w wykładach 06 i 07,
pozostałe są opisane: rodzaj, co widać, co robi student i puenta.

## Uruchamianie

```bash
Rscript scripts/build_static.R algebra-liniowa/06-macierz-jako-przeksztalcenie
node --test algebra-liniowa/tests/*.test.js
```

## Co jest własne dla kursu

- `R/plane.R`: macierz do wpisania (`al_matrix_input()`: wiele wpisów, dokładne wartości), suwaki
  wpisów (`al_matrix_sliders()`: gdy liczy się płynna zmiana jednej macierzy) i miejsce na wzór liczony na żywo;
- `R/plane.js`: obliczenia na macierzach 2×2 oraz opis rysunku płaszczyzny (jednakowa skala osi,
  siatka przekształcona macierzą) dla silnika `lcSF`; macierz składana w HTML;
- `R/course_styles.css`: nawiasy macierzy i układ suwaków.

Kurs nie używa KaTeX-a, mathjs ani Observable.
