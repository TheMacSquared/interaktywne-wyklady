# Interaktywne wykłady z algebry liniowej

Próba przeniesienia galerii z repozytorium `interaktywne-wyklady-math` (Observable Framework)
na wspólny rdzeń wykładów. Kurs nie jest jeszcze publikowany: nie ma go w `scripts/publish_pages.sh`
ani w spisie `scripts/build_index.R`.

## Wykłady

| Nr | Tytuł |
|----|-------|
| 02 | [Macierz jako przekształcenie](02-macierze/) |

## Uruchamianie

```bash
Rscript scripts/build_static.R algebra-liniowa/02-macierze
node --test algebra-liniowa/tests/*.test.js
```

## Co jest własne dla kursu

- `R/plane.R`: macierz do wpisania (`al_matrix_input()`: wiele wpisów, dokładne wartości), suwaki
  wpisów (`al_matrix_sliders()`: gdy liczy się płynna zmiana jednej macierzy) i miejsce na wzór liczony na żywo;
- `R/plane.js`: obliczenia na macierzach 2×2 oraz opis rysunku płaszczyzny (jednakowa skala osi,
  siatka przekształcona macierzą) dla silnika `lcSF`; macierz składana w HTML;
- `R/course_styles.css`: nawiasy macierzy i układ suwaków.

Rdzeń w `shared/` jest bez zmian. Kurs nie używa KaTeX-a, mathjs ani Observable.
