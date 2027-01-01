# Poradniki LOS-stat

Widgety krokowe „Jak to zrobić w LOS-stat” ze zrzutami ekranu, wstawiane do wykładów ze statystyki.

- `poradniki.R`: treść poradników i funkcja `los_stat_guide(id)`. W `app.R` plik ładuje się po `lecture_layout.R`, a przed modułami.
- `img/`: czyste zrzuty (bez numerów). Znaczniki kliknięć są w `poradniki.R`, we współrzędnych pliku, a ich numer to numer kroku.
- `../R/los_stat.css`: wygląd.

## Zasady

- Poradnik stoi po wprowadzeniu pojęcia, a przed ćwiczeniami, i jest od razu widoczny (bez zwijania).
- Dane pochodzą z Biblioteki programu. Przykład nie może zdradzać odpowiedzi do ćwiczeń, list zadań ani quizów.
- Jeden krok to jedna czynność i jeden kadr. Nazwa kroku ma najwyżej 3 słowa, a ostatni krok to odczyt wyniku.
- Każdy kadr ma proporcje 7:4 i wypełnia całą szerokość panelu. Pokazuje klikane miejsce razem z otoczeniem okna (wąski pasek albo samo menu zostawia puste miejsce na stronie), a stan okna jest taki jak tuż przed kliknięciem.
- Na zrzutach nie może być listy ostatnio używanych plików, nazw dokumentów ani innych danych prywatnych.
- Pole `version` zapisuje wersję programu, z której pochodzą zrzuty. Po zmianie wyglądu programu trzeba je sprawdzić.

## Dodanie poradnika

1. Zrób zrzuty przy oknie programu około 1030 × 640 punktów, przytnij do 7:4 (szerokość 1100–1500 px) i zapisz je w `img/` jako WebP.
2. Dodaj wpis w `.los_stat_guides` z wymiarami plików i pozycjami znaczników.
3. Wstaw `los_stat_guide("id")` w module i zbuduj wykład.
