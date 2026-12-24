#!/usr/bin/env bash
# Buduje lokalnie wybrane wykłady (dist/) i odświeża spis. Niczego nie publikuje.
#
# Użycie:
#   scripts/build_iw.sh                          # wszystkie wykłady
#   scripts/build_iw.sh --stat                   # cała statystyka
#   scripts/build_iw.sh --stat 1-5               # statystyka 01–05
#   scripts/build_iw.sh --stat 0,3,7-9 --ar 2    # wybrane z obu kursów
#   scripts/build_iw.sh --ar 9 --check           # zbuduj i sprawdź w przeglądarce
#
# Kursy: --stat (statystyka), --ar (analiza-ryzyka), --algebra (algebra-liniowa),
# --analiza (analiza-matematyczna). Każdy kurs, także przyszły, można też podać
# nazwą katalogu, np. --analiza-ryzyka 1-3.
# Zakres: numery wykładów po przecinku i przedziały (1-5); bez zakresu cały kurs.
#
# Opcje:
#   --check     po budowaniu sprawdza zbudowane strony (check_static_page.R)
#   --clean     usuwa z dist/ strony wykładów, które nie mają już źródeł
#   --dry-run   tylko pokazuje, co zostałoby zrobione
#   -h, --help  ta pomoc
set -euo pipefail
cd "$(dirname "$0")/.."

die() { echo "$*" >&2; exit 2; }
usage() { sed -n '2,/^set -/p' "$0" | sed '$d; s/^# \{0,1\}//'; }

# Skróty nazw kursów; nowy kurs działa od razu pod nazwą katalogu.
course_dir() {
  case "$1" in
    stat)    echo statystyka ;;
    ar)      echo analiza-ryzyka ;;
    algebra) echo algebra-liniowa ;;
    analiza) echo analiza-matematyczna ;;
    *)       echo "$1" ;;
  esac
}

lectures=()

# Dopisuje do listy wykłady kursu $1 o numerach z zakresu $2 (pusty = wszystkie).
add_lectures() {
  local course=$1 range=$2 part from to app dir num found
  local parts=()
  if [ -z "$range" ]; then
    parts=(0-99)
  else
    [[ "$range" =~ ^[0-9]+(-[0-9]+)?(,[0-9]+(-[0-9]+)?)*$ ]] ||
      die "Niepoprawny zakres: $range (przykłady: 3, 1-5, 0,3,7-9)."
    IFS=, read -r -a parts <<< "$range"
  fi
  for part in "${parts[@]}"; do
    # 10# — numery 08 i 09 to liczby dziesiętne, nie ósemkowe.
    from=$((10#${part%-*})); to=$((10#${part#*-})); found=0
    [ "$from" -le "$to" ] || die "Odwrócony zakres: $part."
    for app in "$course"/[0-9][0-9]-*/app.R; do
      [ -f "$app" ] || continue
      dir=${app%/app.R}; num=${dir#*/}; num=$((10#${num%%-*}))
      if [ "$num" -ge "$from" ] && [ "$num" -le "$to" ]; then
        found=1
        case " ${lectures[*]-} " in *" $dir "*) ;; *) lectures+=("$dir") ;; esac
      fi
    done
    [ "$found" = 1 ] || die "Brak wykładów $part w kursie $course."
  done
}

CHECK=0; CLEAN=0; DRY=0; picked=0
while [ $# -gt 0 ]; do
  arg=$1; shift
  case "$arg" in
    -h|--help) usage; exit 0 ;;
    --check)   CHECK=1 ;;
    --clean)   CLEAN=1 ;;
    --dry-run) DRY=1 ;;
    --*)
      name=${arg#--}; range=""
      case "$name" in
        *=*) range=${name#*=}; name=${name%%=*}
             [ -n "$range" ] || die "Pusty zakres: $arg" ;;
        *)   if [ $# -gt 0 ] && [ "${1#-}" = "$1" ]; then range=$1; shift; fi ;;
      esac
      course=$(course_dir "$name")
      [ -f "$course/R/course.R" ] || die "Nieznana opcja lub kurs: --$name (pomoc: --help)."
      add_lectures "$course" "$range"; picked=1 ;;
    *) die "Nieznany argument: $arg (pomoc: --help)." ;;
  esac
done

if [ "$picked" = 0 ]; then
  for f in */R/course.R; do add_lectures "${f%%/*}" ""; done
fi

# Strony w dist/ bez źródeł (np. po zmianie numeracji): publikacja by je wypchnęła.
orphans=()
for f in dist/*/[0-9][0-9]-*.html; do
  [ -f "$f" ] || continue
  src=${f#dist/}; src=${src%.html}
  [ -f "$src/app.R" ] || orphans+=("$f")
done

echo "Do zbudowania (${#lectures[@]}):"
printf '  %s\n' "${lectures[@]}"
if [ "${#orphans[@]}" -gt 0 ]; then
  if [ "$CLEAN" = 1 ]; then echo "Do usunięcia (brak źródeł):"
  else echo "Strony bez źródeł (usuwa je --clean):"; fi
  printf '  %s\n' "${orphans[@]}"
fi
[ "$DRY" = 0 ] || exit 0

status=0
Rscript scripts/build_static.R "${lectures[@]}" || status=1
if [ "$status" = 0 ] && [ "$CLEAN" = 1 ] && [ "${#orphans[@]}" -gt 0 ]; then
  rm -- "${orphans[@]}"
fi
Rscript scripts/build_index.R || status=1

if [ "$status" != 0 ]; then
  echo "Budowanie zakończone z błędami (szczegóły wyżej)." >&2
  exit 1
fi
if [ "$CHECK" = 1 ]; then
  pages=()
  for l in "${lectures[@]}"; do pages+=("dist/$l.html"); done
  Rscript scripts/check_static_page.R "${pages[@]}"
fi
echo "Gotowe: dist/index.html"
