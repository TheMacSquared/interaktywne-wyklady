# Layout wykładów (`lecture_page`)

Pliki współdzielone: `shared/lecture_layout.R`, `shared/palette.R`, `shared/theme_upwr.R`, `shared/shared.R`, `shared/shared_styles.css`, `shared/shared_toc.js`.

Konfiguracja kursu (nazwa, logo, moduły górnego paska, tryb rozdziałów): `<kurs>/R/course.R`.

Wzorce do naśladowania: `typy-danych/`, `wnioskowanie-statystyczne/`, `rozklady-prawdopodobienstwa/`, `przedzialy-ufnosci/`, `zalozenia-testow/`, `regresja/`, `symulacje-statystyczne/`, `metody-bayesowskie/`, `dobre-dane/`, `case-studies/`.

To jest specyfikacja docelowego systemu. Aplikacje wykładowe używają `lecture_page()` i komponentów `lc_*`.

---

## 1. `app.R` — 5 zmian

### a) Nie ładuj `bslib` i nie definiuj kolorów inline

Kolory pochodzą z `shared/palette.R`, a shell strony z `lecture_page()`. Nie definiuj lokalnych palet hex w `app.R`.

### b) Dodaj sourcing palety i layoutu (po `.find_app_dir()`)

```r
shared_root <- file.path(dirname(project_root), "shared")

source(file.path(project_root, "R", "course.R"), local = TRUE)

source(file.path(shared_root, "palette.R"),        local = TRUE)
source(file.path(shared_root, "theme_upwr.R"),     local = TRUE)
source(file.path(shared_root, "shared.R"),         local = TRUE)
source(file.path(shared_root, "lecture_layout.R"), local = TRUE)

lc_apply_ggplot_defaults()   # motyw upwr + IBM Plex Sans dla wszystkich geom-ów
```

### c) Zdefiniuj listę rozdziałów i użyj `lecture_page`

```r
.chapters <- list(ch1_ui, ch2_ui, ...)

ui <- lecture_page(
  lecture_id    = "nazwa-wykladu",   # slug wykładu, np. "rozklady-prawdopodobienstwa"
  lecture_num   = "03",
  lecture_title = "Tytuł wykładu",
  module_label  = "Moduł II",
  chapters      = .chapters
)
```

Mapowanie `lecture_id → moduł` jest w polu `lecture_module` w `<kurs>/R/course.R` — dopisz nową apkę jeśli potrzeba.

### d) Bez serwera

Wykład statystyki i analizy ryzyka jest stroną statyczną: `app.R` kończy się na `ui <- lecture_page(...)`, bez `server` i `shinyApp()`. Nawigację między rozdziałami prowadzi przeglądarka (`lc_chapter_next()` w modułach, `shared/shared_toc.js`).

### e) Zasoby w `<head>`

`lecture_page()` samodzielnie wstrzykuje CSS, JS i fonty. Jeśli apka potrzebuje dodatkowych zasobów (Chart.js, custom CSS), przekaż je przez parametr `header_extras`.

---

## 2. Moduły `ch*.R`

```r
ch1_ui <- list(
  id      = "ch-slug",
  num     = "01",
  title   = "Tytuł",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 01 · Nazwa wykładu",
      num    = "01",
      title  = "Tytuł rozdziału.",
      lead   = "Jedno lub dwa zdania wprowadzenia."
    ),

    ...treść...

    lc_chapter_next(
      num       = "02",
      title     = "Tytuł następnego",
      lead      = "krótki lead co będzie dalej",
      target_id = "ch-nastepny"
    )
  )
)
```

**Docelowe komponenty treści:**

| Potrzeba | Komponent |
|---|---|
| Okładka rozdziału | `lc_chapter_hero()` |
| Sekcja widoczna w TOC | `lc_h2(id, num, title)` |
| Podsekcja | `lc_h3(title)` |
| Akapit narracyjny | `lc_p(...)` |
| Widget/wykres/tabela | `figure_panel(label, title, ..., full_width = TRUE/FALSE)` |
| Wykres z pełnym ekranem | `lc_plot_fullscreen(outputId, height = "300px")` |
| Notka na marginesie | `margin_callout()` albo `margin_note()` |
| Następny rozdział | `lc_chapter_next()` |

---

## 3. Nagłówki sekcji — TOC w sidebarze

JS wykrywa sekcje przez `h2[id]`.

```r
lc_h2(id = "ch1-slug", num = "§ 1", title = "Tytuł sekcji")
```

Format ID: `ch{N}-slug`, np. `ch3-mediana`, `ch4-boxplot`. Konwertuj tylko główne sekcje (5–8 na rozdział).

---

## 4. Kolory

Korzystaj bezpośrednio z palety UPWr:

| Rola | Wartość |
|---|---|
| Akcent | `upwr_accent` |
| Tekst/kontekst | `upwr_secondary` |
| Linia referencyjna | `upwr_reference` |
| Kategorie | `upwr_cat` albo `upwr_cat_n(n)` |
| Skale ciągłe | `scale_fill_upwr_seq()`, `scale_color_upwr_seq()` |

**Semantyczne stałe domenowe** (np. `col_normal`, `col_discrete`) mogą zostać w `helpers.R` jeśli są używane w wielu miejscach — ale jako `unname(upwr_cat["nazwa"])`, nie jako hardcoded hex:

```r
# helpers.R — OK jeśli używane w wielu funkcjach tego wykładu
col_normal   <- unname(upwr_cat["wrzos"])
col_binomial <- unname(upwr_cat["bursztyn"])
col_poisson  <- unname(upwr_cat["szalwia"])
```

Pełna paleta w `shared/palette.R`: `upwr_cat` (8 kolorów: grafit, bursztyn, niebo, szalwia, kurkuma, indygo, terakota, wrzos), `upwr_accent` (burgund), `upwr_secondary` (grafit ciemny), `upwr_reference` (szarobeżowy).

---

## 5. Motyw ggplot

```r
theme_upwr()
theme_upwr(base_size = 12)
```

`lc_apply_ggplot_defaults()` ustawia `theme_upwr` jako globalny domyślny motyw — callów `+ theme_upwr()` można unikać, ale można je zostawić tam, gdzie lokalnie doprecyzowują wykres.

---

## 6. Reactive zamiast observe + reactiveVal

`lecture_page` renderuje tylko aktywny rozdział — przy starcie inputy nieaktywnych rozdziałów są `NULL`. `observe({})` strzela natychmiast i crashuje przy `switch(NULL,...)`.

**Właściwy wzorzec: `reactive()` zamiast `reactiveVal + observe`.**

```r
# ŹLE — observe strzela przy starcie z NULL inputem
data <- reactiveVal(NULL)
observe({
  n    <- input$n        # NULL → crash
  data(rnorm(n))
})

# DOBRZE — reactive() propaguje NULL naturalnie i jest keszowany
data <- reactive({
  req(input$n)
  rnorm(input$n)
})
```

**Przycisk "Symuluj ponownie"** — dodaj trigger:

```r
sim_trigger <- reactiveVal(0)
observeEvent(input$simulate, sim_trigger(sim_trigger() + 1))

data <- reactive({
  sim_trigger()          # zależy od przycisku
  req(input$n, input$dist)
  switch(input$dist, "normal" = rnorm(input$n), ...)
})
```

**Aktualizacja slidera przy zmianie inputu** (side effect) — użyj `observeEvent`, nie `observe`:

```r
# ŹLE
observe({ req(input$dist); if (input$dist == "norm") updateSliderInput(...) })

# DOBRZE — observeEvent ma ignoreNULL=TRUE domyślnie
observeEvent(input$dist, {
  if (input$dist == "norm") updateSliderInput(session, ...)
})
```

**Reset stanu przy zmianie danych** — osobny `observeEvent`:

```r
step <- reactiveVal(0)
data <- reactive({ req(input$n, input$dist); switch(input$dist, ...) })
observeEvent(list(input$dist, input$n), step(0), ignoreInit = TRUE)
```

Nie używaj `ignoreNULL = FALSE` w `observeEvent` — powoduje strzał przy NULL na starcie.

---

## 7. Callouty — pozycja po migracji

Statyczne notki marginalne twórz przez `margin_callout()` lub `margin_note()`. Dynamiczne komunikaty wewnątrz `renderUI()` mogą nadal używać lekkich klas informacyjnych, ale nie powinny sterować strukturą layoutu.

Callout floatuje do prawej i **tekst po nim owijał się dookoła**. Zatem:
- Callout który był *po* widgecie jako podsumowanie → przenieś **przed następną sekcję** (h2 + narracja), żeby owijanie miało sens
- `figure_panel(full_width=TRUE)` czyści floaty (`clear: both`) — elementy po nim zaczynają poniżej calloutów

```r
# Typowy pattern: callout floatuje, narracja się owija
margin_callout(label = "Zapamiętaj", "treść", color = "uwaga"),
lc_h2(id = "ch1-nastepna", num = "§ 2", title = "Następna sekcja"),
lc_p("Ten tekst owija się obok callout..."),
figure_panel(label = "Ryc. 1.2", title = "...", full_width = TRUE,  # clears float
  plotOutput("plot")
),
```

---

## 8. Składnia R — typograficzne cudzysłowy

R akceptuje wyłącznie ASCII `"` (0x22) jako ogranicznik stringa. Nie używaj typograficznych `"…"` (U+201C/U+201D) — wyglądają identycznie ale powodują `unexpected input`.

Szczególnie ryzykowne: wklejanie tekstu z edytorów które automatycznie zamieniają cudzysłowy. Sprawdź nowe stringi przez `parse(file)` przed uruchomieniem.

Polskie cudzysłowy typograficzne `„..."` (U+201E/U+201D) mogą być **wewnątrz** stringów jako treść, ale tylko jeśli nie kolidują z ogranicznikiem — np. w stringu ograniczonym przez `'...'` albo jeśli używasz `„`.

---

## Dostępne komponenty (`lecture_layout.R`)

| Funkcja | Opis |
|---|---|
| `lc_chapter_hero(kicker, num, title, lead)` | okładka rozdziału — duża cyfra, tytuł, lead |
| `lc_h2(id, num, title)` | nagłówek sekcji z numerem §N |
| `lc_h3(title)` | podsekcja |
| `lc_p(..., drop)` | akapit narracyjny (z opcjonalną drop-cap) |
| `lc_grid(...)` | jawna siatka tekst + prawy margines |
| `margin_callout(label, ..., color)` | callout na marginesie; color: `"uwaga"` / `"ok"` / `"wskazowka"` |
| `margin_note(...)` | lżejsza notka marginalna (kursywa, bez etykiety) |
| `margin_code_note(code, description, label)` | callout kodu (gold, `⌘`) |
| `figure_panel(label, ..., title, full_width)` | ramka z plakietką; `full_width=TRUE` czyści floaty |
| `lc_formula_box(...)` | blok wzoru lub krótkiego zapisu matematycznego |
| `lc_formula_steps(tex, notes, colors, num, footer, attrs)` | wzór z objaśnieniami krokowymi: części `⟦k\|...⟧` w kolorach, pod wzorem karty kroków (cały wzór, kolejne części, wszystkie razem); na telefonie przesuwane palcem (`shared/lc_formula_steps.js`); reguła w `DESIGN_CONTRACT.md` |
| `lc_formula_annotated(tex, notes, colors, side, above)` | (nie używać w nowych wzorach, zastępuje go `lc_formula_steps()`) wzór ze znacznikami: części `⟦k\|...⟧` w kolorach, krótkie opisy symboli („n: liczba obserwacji”) połączone strzałkami (`shared/lc_formula.js`); `above` stawia wybrane opisy nad wzorem, `side = "right"` daje kolumnę opisów obok wzorów wielowierszowych |
| `lc_drop_match(input_id, items, zones, colors, item_colors, hint, reset_label)` | ćwiczenie „przypisz karty do pól" — przeciąganie myszą i obsługa klawiatury |
| `lc_stat_grid(..., columns)` | siatka metryk/statystyk |
| `lc_stat_box(label, value, ..., caption, color)` | pojedyncza metryka z lewym akcentem |
| `lc_feedback(..., type)` | przestarzały; komunikat widgetu: `lc_status()` + `lc_verdict(type = "ok" / "warning" / "danger" / "info")` albo jedno zdanie `lc_caption()` |
| `lc_chapter_next(num, title, lead, target_id)` | link „→ Dalej" na marginesie |

---

### `lc_drop_match()` — przypisywanie kart do pól

Karty ze zdaniami leżą w puli i trafiają do pól kategorii przez przeciąganie
albo z klawiatury (Enter podnosi, strzałki wybierają pole, Enter upuszcza,
Escape anuluje, Delete odsyła kartę do puli). Do serwera trafia lista
`kod_pola = id_karty` z wypełnionymi polami; nieprzypisane karty są pomijane.
Logika klienta jest w `shared/lc_dragdrop.js` (ładowany przez `lecture_page()`),
style w sekcji `.lc-dm*` w `shared/shared_styles.css`.

```r
lc_drop_match(
  input_id = "ch1_assign",
  items    = data.frame(id = c("peel", "slip"), text = c("Skórka…", "Upadek…")),
  zones    = c(hazard = "Zagrożenie", event = "Zdarzenie"),
  colors   = c(upwr_cat[["terakota"]], upwr_accent)
)
```

Kolejność `items` jest kolejnością kart w puli — podawaj ją celowo pomieszaną,
żeby pozycja nie podpowiadała odpowiedzi.

---

## Status migracji

| Wykład | Folder | Status |
|--------|--------|--------|
| Statystyka opisowa | `typy-danych/` | ✅ |
| Rozkłady prawdopodobieństwa | `rozklady-prawdopodobienstwa/` | ✅ |
| Wnioskowanie statystyczne | `wnioskowanie-statystyczne/` | ✅ |
| Przedziały ufności | `przedzialy-ufnosci/` | ✅ |
| Założenia testów | `zalozenia-testow/` | ✅ |
| Regresja | `regresja/` | ✅ |
| Metody bayesowskie | `metody-bayesowskie/` | ✅ |
| Symulacje | `symulacje-statystyczne/` | ✅ |
| Dobre dane | `dobre-dane/` | ✅ |
| Case studies | `case-studies/` | ✅ |
