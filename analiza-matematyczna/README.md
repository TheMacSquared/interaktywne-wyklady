# Interaktywne wykłady z analizy matematycznej

Kurs łączy intuicję i narrację z formalizmem: każdy rozdział zaczyna się od sytuacji albo pytania,
pokazuje je na obrazie i dopiero potem nazywa definicją lub twierdzeniem. Wszystkie
wykłady są rozplanowane w `modules/szkic.R` (`flow` w `shared/lc_draft.R`), a szkice widgetów narysowane w `modules/szkice.R` (`sk()` w `shared/lc_sketch.R`). W przeglądarce szkice zastępują prototypy z `modules/prototypy.js` (`shared/lc_proto.js`); docelowe widgety są do zbudowania. Kurs nie jest jeszcze publikowany: nie ma go
w `scripts/publish_pages.sh` ani w spisie `scripts/build_index.R`.

## Wykłady

| Nr | Tytuł |
|----|-------|
| 01 | [Ciągi i granica](01-ciagi-i-granica/) |
| 02 | [Granica funkcji i ciągłość](02-granica-funkcji/) |
| 03 | [Pochodna](03-pochodna/) |
| 04 | [Twierdzenie Lagrange’a i reguła de L’Hospitala](04-lagrange-i-de-lhospital/) |
| 05 | [Przebieg zmienności funkcji](05-przebieg-zmiennosci/) |
| 06 | [Wzory Taylora i Maclaurina](06-taylor-i-maclaurin/) |
| 07 | [Szeregi liczbowe](07-szeregi-liczbowe/) |
| 08 | [Ciągi i szeregi funkcyjne, szeregi potęgowe](08-szeregi-funkcyjne/) |
| 09 | [Całka oznaczona](09-calka-oznaczona/) |
| 10 | [Całka nieoznaczona](10-calka-nieoznaczona/) |
| 11 | [Całki niewłaściwe](11-calki-niewlasciwe/) |

## Uruchamianie

```bash
scripts/build_iw.sh --analiza-matematyczna       # cały kurs
scripts/build_iw.sh --analiza-matematyczna 3     # jeden wykład
```
