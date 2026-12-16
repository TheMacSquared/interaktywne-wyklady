#!/usr/bin/env bash
# Kopiuje listy zadań i quizy z folderów przedmiotów do repozytorium.
#
# Listy zadań i quizy powstają poza repozytorium, w folderze przedmiotu
# (przedmioty/<kurs>/listy/: cwiczenia-listy-zadan.md → buduj-listy-html.py,
# quizy/ → buduj-quizy.py). Tu trafiają gotowe strony w niezmienionej postaci:
#   lista-zadan-studenci.html → <kurs>/cwiczenia/listy-zadan.html
#   quizy/quizy.html          → <kurs>/cwiczenia/quizy.html
# Wersja dla prowadzącego (lista-zadan-prowadzacy.html) celowo zostaje poza repozytorium.
# scripts/build_index.R kopiuje te pliki do dist/<kurs>/ obok wykładów.
#
# Użycie (z katalogu repozytorium; najpierw przebuduj listy i quizy w przedmiotach):
#   scripts/sync_cwiczenia.sh                       # przedmioty w ../../przedmioty
#   scripts/sync_cwiczenia.sh /sciezka/do/przedmioty
set -euo pipefail
cd "$(dirname "$0")/.."

SRC="${1:-../../przedmioty}"
[ -d "$SRC" ] || { echo "Brak folderu przedmiotów: $SRC" >&2; exit 1; }

for c in statystyka analiza-ryzyka; do
  mkdir -p "$c/cwiczenia"
  for pair in "listy-html/lista-zadan-studenci.html:listy-zadan.html" "quizy/quizy.html:quizy.html"; do
    from="$SRC/$c/listy/${pair%%:*}"; to="$c/cwiczenia/${pair##*:}"
    [ -f "$from" ] || { echo "Brak pliku: $from" >&2; exit 1; }
    cp "$from" "$to"
    echo "$from -> $to"
  done
done
