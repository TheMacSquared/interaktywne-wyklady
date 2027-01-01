# Poradniki LOS-stat

Zwijane bloki „Jak to zrobić w LOS-stat” ze zrzutami ekranu, wstawiane do wykładów ze statystyki.

- `poradniki.R`: treść poradników i funkcja `los_stat_guide(id)`. W `app.R` plik ładuje się po `lecture_layout.R`, a przed modułami.
- `img/`: czyste zrzuty (bez numerów). Znaczniki kliknięć są w `poradniki.R`, we współrzędnych pliku, a ich numer to numer kroku.
- `../R/los_stat.css`: wygląd.

## Zasady

- Poradnik stoi po wprowadzeniu pojęcia, a przed ćwiczeniami, i jest zwinięty.
- Dane pochodzą z Biblioteki programu. Przykład nie może zdradzać odpowiedzi do ćwiczeń, list zadań ani quizów.
- Kroków jest od 2 do 5, a po nich odczyt wyniku.
- Na zrzutach nie może być listy ostatnio używanych plików, nazw dokumentów ani innych danych prywatnych.
- Pole `version` zapisuje wersję programu, z której pochodzą zrzuty. Po zmianie wyglądu programu trzeba je sprawdzić.

## Dodanie poradnika

1. Zrób zrzuty przy oknie programu około 1030 × 640 punktów i zapisz je w `img/` jako WebP.
2. Dodaj wpis w `.los_stat_guides` z wymiarami plików i pozycjami znaczników.
3. Wstaw `los_stat_guide("id")` w module i zbuduj wykład.
