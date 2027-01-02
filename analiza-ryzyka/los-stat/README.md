# Poradniki LOS-stat

Widgety krokowe „Jak to zrobić w LOS-stat” w wykładach z analizy ryzyka.

- `poradniki.R`: treść poradników. W `app.R` plik ładuje się po `lecture_layout.R`, a przed modułami.
- `img/`: zrzuty ekranu. `rozklady-menu.webp` jest kopią pliku ze statystyki.
- `shared/los_stat.R`: mechanizm wspólny ze statystyką.

Zasady i sposób dodawania poradników opisuje `statystyka/los-stat/README.md`. Przykłady nie powtarzają zadań z list, quizów ani kolokwiów.

## Poradniki w wykładach

| Wykład | Poradniki |
|---|---|
| 01 | `suma-iloczyn-zdarzen` |
| 02 | `porownanie-ryzyk` |
| 03 | `czulosc-swoistosc` |
| 04 | `rozklad-dwumianowy`, `granica-czestosci` |
| 05 | `rozklad-geometryczny`, `rozklad-ujemny-dwumianowy`, `limit-planistyczny` |
| 06 | `rozklad-normalny` |
| 07 | `czas-zycia-parametry`, `czas-zycia-dane` |
| 08 | `uklad-mieszany` |
| 09 | `drzewo-galezie`, `drzewo-wezly` |

Poradniki 01 i 02 biorą dane z Biblioteki (Titanic); pozostałe analizy na danych zaczynają się od kadru z krótką tabelą do wpisania. W `poradniki.R` powtarzalne kadry składają `.los_dist_menu()`, `.los_risk_menu()`, `.los_panel()` (zrzut 1204 × 688) i `.los_move()` (zmienna i strzałka). Na telefonie środki numerów muszą dzielić co najmniej 26 px, czyli około 100 px na zrzucie.
