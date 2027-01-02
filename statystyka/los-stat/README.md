# Poradniki LOS-stat

Widgety krokowe „Jak to zrobić w LOS-stat” ze zrzutami ekranu, wstawiane do wykładów ze statystyki. Wspólny mechanizm jest w `shared/los_stat.R`; analiza ryzyka ma własną treść i zrzuty w `analiza-ryzyka/los-stat/`, według tych samych zasad.

- `poradniki.R`: treść poradników; `los_stat_guide(id)` pochodzi z `shared/los_stat.R`. W `app.R` plik ładuje się po `lecture_layout.R`, a przed modułami.
- `img/`: czyste zrzuty (bez numerów). Kliknięcia (`.los_click(at, hit)`: środek numeru i klikany element programu) są w `poradniki.R`, we współrzędnych pliku.
- `shared/shared_styles.css` (`.lc-los`): wygląd.

## Zasady

- Poradnik stoi po wprowadzeniu pojęcia, a przed ćwiczeniami, i jest od razu widoczny (bez zwijania).
- Dane pochodzą z Biblioteki programu. Przykład nie może zdradzać odpowiedzi do ćwiczeń, list zadań ani quizów.
- Każdy numer to jedno kliknięcie. Gdy kilka kliknięć mieści się w jednym oknie, wszystkie są na jednym kadrze, a do następnego prowadzi odhaczenie ostatniego. Wyjątkiem są zmienne: każde pole ma osobny kadr, na którym poprzednia zmienna jest już w swoim polu. Nie ma listy kroków; „Wstecz” i „Dalej” zostają pomocniczo.
- Wykresy powstają na karcie „Wykresy”. Opcji wykresu w analizach nie pokazujemy, bo takich wykresów nie da się potem edytować.
- Nazwa kadru ma najwyżej 3 słowa, a ostatni kadr to odczyt wyniku.
- Każdy kadr ma proporcje 7:4 i wypełnia całą szerokość panelu. Pokazuje klikane miejsce razem z otoczeniem okna (wąski pasek albo samo menu zostawia puste miejsce na stronie), a stan okna jest taki jak tuż przed kliknięciem (pola wyboru: tuż po zaznaczeniu).
- LOS-stat nie odświeża okna zasłoniętego przez inne programy, więc przy robieniu zrzutów okno musi być widoczne.
- Na zrzutach nie może być listy ostatnio używanych plików, nazw dokumentów ani innych danych prywatnych.
- Pole `version` zapisuje wersję programu, z której pochodzą zrzuty. Po zmianie wyglądu programu trzeba je sprawdzić.

## Dodanie poradnika

1. Zrób zrzuty przy oknie programu około 1030 × 640 punktów, przytnij do 7:4 (szerokość 1100–1500 px) i zapisz je w `img/` jako WebP.
2. Dodaj wpis w `.los_stat_guides` z wymiarami plików i kliknięciami `.los_click()`.
3. Wstaw `los_stat_guide("id")` w module i zbuduj wykład.

## Wskazówki przy ćwiczeniach

`los_stat_exercise_hint()` dodaje do notki „Dane” akapit „W LOS-stat”: nazwę zbioru
w Bibliotece i to, co trzeba w nim przygotować. `los_stat_str_hint()` mówi, jak obliczyć
`student_teacher_ratio`, bo zbiór z Biblioteki nie ma tej kolumny (plik
`dane/caschools.csv` ją ma). `los_stat_link("<id>")` odsyła do poradnika w tym samym rozdziale.
