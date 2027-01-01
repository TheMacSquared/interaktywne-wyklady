# ==========================================================================
# KOMPONENTY PEŁNYCH BLOKÓW KURSU ANALIZY RYZYKA
# Treść pozostaje w katalogu wykładu; ten plik dostarcza tylko wspólny język UI.
# ==========================================================================

`%||%` <- function(x, fallback) if (is.null(x)) fallback else x

risk_format_probability <- function(x, digits = 3L) {
  if (length(x) != 1L || is.na(x) || !is.finite(x)) {
    return("—")
  }
  if (x > 0 && x < .01) digits <- max(digits, min(12L, ceiling(-log10(x)) + 2L))
  percent_digits <- max(1L, digits - 2L)
  paste0(
    sprintf(paste0("%.", digits, "f"), x),
    " (", sprintf(paste0("%.", percent_digits, "f"), 100 * x), "%)"
  )
}

# Prawdopodobieństwo do odczytu (lc_readout): kropka, bez procentu; dla małych
# wartości tyle miejsc, żeby były widoczne dwie cyfry znaczące.
risk_fmt_p <- function(x, digits = 3L) {
  if (length(x) != 1L || is.na(x) || !is.finite(x)) return("—")
  if (x > 0 && x < .01) digits <- max(digits, min(12L, ceiling(-log10(x)) + 2L))
  sprintf(paste0("%.", digits, "f"), x)
}

risk_natural_frequency <- function(p, population = 1000L) {
  if (is.na(p) || !is.finite(p)) {
    return("—")
  }
  sprintf(
    "około %d na %s", round(p * population),
    format(population, big.mark = " ", scientific = FALSE)
  )
}

# Panel z ryciną liczoną w przeglądarce (silnik lcSF)
# dla wykresów, które dawniej rysował serwer.
#   fig       nazwa ryciny zarejestrowanej w JS (lcSF.register)
#   controls  kontrolka albo lista kontrolek: lc_sf_slider(), lc_segmented(),
#             selectInput(selectize = FALSE), checkboxInput()
#   reads     odczyty wypełniane przez JS: lista risk_sf_read()
#   config    dane dla ryciny (JSON w data-config)
risk_sf_panel <- function(label = "Eksperyment", title, fig, controls = NULL, reads = NULL,
                          note = NULL, width_mode = "wide", ratio = "2.2/1", max_height = "440px",
                          config = NULL, legend = FALSE, full_width = NULL, ...) {
  # ...: pozostałe argumenty lc_sf_figure() (np. body dla kilku wykresów w jednej rycinie).
  content <- list(
    lc_sf_figure(fig, control = controls, toolbar = if (!is.null(reads)) lc_readouts(reads),
                 ratio = ratio, max_height = max_height, config = config, legend = legend, ...),
    if (!is.null(note)) lc_caption(note)
  )
  # figure_panel() przyjmuje width_mode albo full_width, nie oba naraz.
  size <- if (is.null(full_width)) list(width_mode = width_mode) else list(full_width = full_width)
  do.call(figure_panel, c(list(label = label, title = title), size, content))
}

# Odczyt wypełniany przez rycinę (lcSF.setValue(root, key, tekst)).
risk_sf_read <- function(key, label, color = NULL) {
  lc_readout(label, lc_sf_value(key), color = color)
}

# correct: wartość poprawnej odpowiedzi (karta zielenieje po „Sprawdź intuicję”);
# NULL, gdy żadna odpowiedź nie jest jedyną poprawną.
# feedback: komentarze do odpowiedzi jako nazwana lista tagów (nazwa = wartość
# odpowiedzi; ".other" = komentarz do pozostałych). Pokazuje je przeglądarka
# (shared/lc_widgets.js, sekcja „Głosowanie”). Bez feedback komentarz renderuje
# serwer bloku w output[[output_id]] (wykłady jeszcze nieprzeniesione).
risk_vote_panel <- function(input_id, output_id, question, choices, full_width = TRUE,
                            correct = NULL, feedback = NULL) {
  figure_panel(
    label = "Najpierw zdecyduj",
    title = question,
    tags$div(class = "lc-choices", `data-correct` = correct,
      `data-reveal` = if (!is.null(correct)) paste0(input_id, "_check"),
      radioButtons(input_id, NULL, choices = choices, selected = character(0))
    ),
    if (is.null(feedback)) {
      tagList(lc_action(paste0(input_id, "_check"), "Sprawdź intuicję", variant = "solid"),
              uiOutput(output_id))
    } else {
      stopifnot(all(names(feedback) %in% c(unname(choices), ".other")))
      tagList(
        lc_check_button(paste0(input_id, "_check"), "Sprawdź intuicję", input_id),
        lc_choice_feedback(input_id, output_id, feedback)
      )
    },
    full_width = full_width
  )
}

risk_quiz_questions <- function(quiz) {
  if (is.null(quiz$questions) || !length(quiz$questions)) {
    stop("Quiz musi zawierać jawny zestaw pytań tematycznych.")
  }
  quiz$questions
}

# Dane quizu dla przeglądarki: nazwa grupy radio, pytanie, klucz, etykieta
# poprawnej odpowiedzi i omówienie. Teksty są zwykłym tekstem (bez HTML).
risk_quiz_data <- function(prefix, questions) {
  items <- lapply(seq_along(questions), function(index) {
    question <- questions[[index]]
    list(
      name = paste0(prefix, "_quiz_", index),
      # Teksty idą do omówienia quizu przez innerHTML (shared/lc_widgets.js): indeksy
      # dolne jako HTML.
      question = as.character(risk_sub_text(question$question)),
      correct = question$correct,
      correct_label = as.character(risk_sub_text(names(question$choices)[match(question$correct, unname(question$choices))])),
      explanation = as.character(risk_sub_text(question$explanation))
    )
  })
  json <- jsonlite::toJSON(items, auto_unbox = TRUE)
  tags$script(type = "application/json", `data-lc-quiz-data` = prefix,
              HTML(gsub("</", "<\\/", json, fixed = TRUE)))
}

# `quiz$intro` i `quiz$outro` (opcjonalne) to akapity przed panelem quizu i po nim;
# `exercises_intro` (opcjonalne) — akapity pod nagłówkiem „Ćwiczenia”.
risk_assessment_ui <- function(prefix, quiz, exercises, exercises_intro = NULL) {
  questions <- risk_quiz_questions(quiz)
  tagList(
    lc_h2(paste0(prefix, "-quiz"), "Krótki quiz"),
    if (!is.null(quiz$intro)) risk_prose(quiz$intro),
    figure_panel(
      label = "Sprawdź rozumienie",
      title = paste(length(questions), "pytań: mechanizm i audyt modelu"),
      tags$ol(lapply(seq_along(questions), function(index) {
        question <- questions[[index]]
        tags$li(
          tags$p(question$question),
          tags$div(class = "lc-choices", `data-correct` = question$correct,
            `data-reveal` = paste0(prefix, "_quiz_check"),
            radioButtons(paste0(prefix, "_quiz_", index), NULL,
              choices = question$choices, selected = character(0)
            )
          )
        )
      })),
      # Ocenę i omówienie pisze przeglądarka (shared/lc_widgets.js, sekcja „Quiz
      # z kluczem”): przycisk wskazuje quiz, dane pytań są w skrypcie JSON obok.
      htmltools::tagAppendAttributes(
        lc_action(paste0(prefix, "_quiz_check"), "Sprawdź wszystkie", variant = "solid"),
        `data-lc-quiz-check` = prefix
      ),
      risk_quiz_data(prefix, questions),
      tags$div(id = paste0(prefix, "_quiz_feedback"), class = "lc-quiz-feedback"),
      full_width = TRUE
    ),
    if (!is.null(quiz$outro)) risk_prose(quiz$outro),
    lc_h2(paste0(prefix, "-cwiczenia"), "Ćwiczenia"),
    if (!is.null(exercises_intro)) risk_prose(exercises_intro),
    figure_panel(
      label = "Praca własna",
      title = "Zadania do samodzielnego rozwiązania",
      tags$ol(lapply(exercises, function(exercise) {
        # Ćwiczenie to tekst albo lista z polami task i answer (odpowiedź zwinięta).
        # `task` może zawierać kontrolki; ich ocena należy wtedy do serwera bloku.
        if (is.character(exercise)) {
          return(tags$li(exercise))
        }
        tags$li(
          exercise$task,
          if (!is.null(exercise$answer)) {
            tags$details(
              class = "lc-exercise-answer",
              tags$summary("Odpowiedź"),
              lapply(exercise$answer, function(x) if (inherits(x, "shiny.tag")) x else tags$p(x))
            )
          }
        )
      })),
      full_width = TRUE
    )
  )
}

# --------------------------------------------------------------------------
# ELEMENTY SKRYPTU
# Sekcja może mieć pole `body`: listę elementów renderowanych dokładnie w podanej
# kolejności. Wektor znakowy to akapity prozy; pozostałe elementy to gotowe tagi
# (definicja, wzór, przykład, pytanie kontrolne, widget). Dzięki temu tekst
# prowadzi rozumowanie, a widget ilustruje jego wybrany krok.
# --------------------------------------------------------------------------

risk_script_dependency <- function() {
  htmltools::htmlDependency(
    name = "risk-script", version = "1.0.0",
    src = c(file = file.path(.LC_PROJ_ROOT, "R", "assets")),
    script = "risk_script.js"
  )
}

# Tablica wyników detektora 2×2: wiersze to stan rzeczywisty, kolumny wynik
# detektora; trafienia (TP, TN) zielone, pomyłki (FN, FP) czerwone.
# alarm, no_alarm: nagłówki kolumn wyniku detektora.
risk_confusion_matrix <- function(alarm = "Alarm (+)", no_alarm = "Brak alarmu (-)") {
  cell <- function(kind, name, abbr, desc) {
    tags$div(
      class = paste("lc-cm-cell", paste0("lc-cm-", kind)),
      tags$div(class = "lc-cm-abbr", abbr),
      tags$div(class = "lc-cm-name", name),
      tags$div(class = "lc-cm-desc", desc)
    )
  }
  tags$div(
    class = "lc-cm",
    role = "table",
    `aria-label` = "Tablica wyników detektora: cztery wyniki",
    tags$div(class = "lc-cm-corner"),
    tags$div(class = "lc-cm-head", alarm),
    tags$div(class = "lc-cm-head", no_alarm),
    tags$div(class = "lc-cm-side", "Awaria (A)"),
    cell("ok", "prawdziwie dodatni", "TP", "awaria i alarm"),
    cell("bad", "fałszywie ujemny", "FN", "awaria bez alarmu"),
    tags$div(class = "lc-cm-side", "Brak awarii (Aᶜ)"),
    cell("bad", "fałszywie dodatni", "FP", "brak awarii, ale alarm"),
    cell("ok", "prawdziwie ujemny", "TN", "brak awarii i brak alarmu")
  )
}

# Wzór z liczbami i opisami: symbole w pierwszym rzędzie, te same wyrazy z liczbami
# w drugim, a pod nimi opisy połączone z wyrazami kreską. `items` to lista
# list(symbol, value, note, color); `ops` to znaki między wyrazami (o jeden mniej).
risk_annotated_formula <- function(items, ops) {
  n <- length(items)
  stopifnot(length(ops) == n - 1L)
  cols <- paste(rep(c("minmax(0, 1fr)", "auto"), length.out = 2L * n - 1L), collapse = " ")
  op_cell <- function(k, class) tags$div(class = paste("lc-annot-op", class), ops[[k]])
  row_cells <- function(field, class) {
    unlist(lapply(seq_len(n), function(i) {
      cell <- tags$div(
        class = paste("lc-annot-cell", class),
        style = paste0("--annot-color:", items[[i]]$color %||% "#6b1a2a"),
        items[[i]][[field]]
      )
      if (i < n) list(cell, op_cell(i, class)) else list(cell)
    }), recursive = FALSE)
  }
  note_cells <- unlist(lapply(seq_len(n), function(i) {
    cell <- tags$div(
      class = "lc-annot-cell lc-annot-note",
      style = paste0("--annot-color:", items[[i]]$color %||% "#6b1a2a"),
      items[[i]]$note
    )
    if (i < n) list(cell, tags$div()) else list(cell)
  }), recursive = FALSE)
  lc_formula_box(
    class = "lc-annot",
    style = paste0("grid-template-columns:", cols),
    row_cells("symbol", "lc-annot-symbol"),
    row_cells("value", "lc-annot-value"),
    note_cells
  )
}

# Indeksy dolne w tekście: zapis „σ_D”, „μ_S”, „n_A” (jedna litera, podkreślnik,
# indeks z liter i cyfr) zamienia na σ<sub>D</sub>. Zwraca HTML (tekst jest
# najpierw escapowany) albo napis bez zmian, gdy nie ma czego zamieniać.
risk_sub_text <- function(s) {
  if (!is.character(s) || length(s) != 1L || inherits(s, "html")) return(s)
  e <- htmltools::htmlEscape(s)
  # Podstawa: jedna litera („σ_D”, „x_A”) albo skrót z wielkich liter („MTTF_p”).
  # Przed nią nie może stać litera łacińska, cyfra ani „\” (identyfikatory, TeX);
  # grecka litera może („ρσ_S”). Indeks: litery łacińskie (także polskie), cyfry
  # i znaki łączone („x_Z̄”, „p_górne”), bez liter greckich, więc „σ_Sσ_L” to dwa
  # indeksy. Dwa przebiegi: drugi indeks stoi zaraz po pierwszym.
  idx <- "((?:[A-Za-z0-9ąćęłńóśźżĄĆĘŁŃÓŚŹŻ]\\p{M}*)+)"
  pat <- paste0("(*UCP)(?<![A-Za-z0-9_\\\\])([^\\W\\d_]|[A-Z]{2,})_", idx)
  out <- gsub(pat, "\\1<sub>\\2</sub>", gsub(pat, "\\1<sub>\\2</sub>", e, perl = TRUE), perl = TRUE)
  if (identical(out, e)) s else HTML(out)
}

# To samo dla całego drzewa tagów: zmienia tylko zwykłe napisy w treści (nie
# atrybuty, nie gotowy HTML). Pomija napisy z TeX-em („\\(…\\)”, „$$…$$”), bo te
# składa silnik wzorów. Stosować do treści rozdziału, np. w block.R wykładu.
risk_subscripts <- function(x) {
  if (inherits(x, "shiny.tag")) {
    if (x$name %in% c("script", "style", "code")) return(x)
    x$children <- lapply(x$children, risk_subscripts)
    return(x)
  }
  if (inherits(x, "html")) return(x)
  if (is.character(x)) {
    if (length(x) != 1L) return(do.call(tagList, lapply(x, risk_subscripts)))
    if (grepl("\\\\|\\$\\$", x)) return(x)
    return(risk_sub_text(x))
  }
  if (is.list(x)) {
    x[] <- lapply(x, risk_subscripts)
    return(x)
  }
  x
}

risk_body <- function(items) {
  if (is.null(items)) {
    return(NULL)
  }
  if (is.character(items)) {
    return(risk_prose(items))
  }
  tagList(lapply(items, function(item) {
    if (is.character(item)) risk_prose(item) else item
  }))
}

# Język praktyki przy wzorze albo definicji: jak pojęcie nazywa inżynier i na
# jakie jego pytanie odpowiada. practice = c(term = "…", question = "…").
risk_practice <- function(practice) {
  if (is.null(practice)) return(NULL)
  stopifnot(all(c("term", "question") %in% names(practice)))
  tags$div(class = "risk-practice",
    tags$span(class = "risk-practice-l", "W praktyce"),
    tags$span(class = "risk-practice-t", practice[["term"]]),
    tags$span(class = "risk-practice-q", paste0("„", practice[["question"]], "”")))
}

risk_definition <- function(num, term, text, practice = NULL) {
  # Elementy będące już tagami (np. lista pojęć) wchodzą bez opakowania w <p>.
  # data-lc-anchor: miejsce wprowadzenia pojęcia dla szuflady (lc_drawer()).
  tagAppendAttributes(
    lc_note(paste0("Definicja ", num), title = term, kind = "def",
      lapply(text, function(x) if (inherits(x, "shiny.tag")) x else tags$p(x)),
      risk_practice(practice)),
    `data-lc-anchor` = paste0("def-", num))
}

# Wzór z numerem i objaśnieniem symboli. `legend` to nazwany wektor:
# nazwa = symbol w TeX-u, wartość = znaczenie.
# colors: nazwany wektor litera -> kolor, np. c(A = upwr_accent, B = "#c08540");
# litery zdarzeń dostają we wzorze i w legendzie ten sam kolor co w widgetach.
risk_tex_colors <- function(tex, colors) {
  for (letter in names(colors)) {
    tex <- gsub(paste0("(?<![A-Za-z\\\\])", letter, "(?![A-Za-z])"),
      paste0("\\\\color{", colors[[letter]], "}{", letter, "}"), tex, perl = TRUE)
  }
  tex
}

# Oznacza we wzorze wystąpienia symboli z legendy jako części ⟦k|…⟧ (k od
# k0 + 1), żeby krok objaśnienia mógł je podświetlić. Ostrożnie: symbol musi
# stać we wzorze dosłownie, nie w środku innego znacznika, nazwy polecenia
# ani \text{…}; pojedyncza litera lub polecenie nie może mieć za sobą litery
# ani indeksu dolnego (n w n_A to inny symbol). Dłuższe symbole mają
# pierwszeństwo. Symbol, którego nie da się bezpiecznie znaleźć, zostaje bez
# znacznika: jego karta tylko go opisuje.
risk_mark_symbols <- function(tex, syms, k0 = 0L) {
  spans <- function(pattern) {
    m <- gregexpr(pattern, tex, perl = TRUE)[[1]]
    if (m[1] < 0) return(matrix(0L, 0, 2))
    cbind(as.integer(m), as.integer(m) + attr(m, "match.length") - 1L)
  }
  marks <- spans("⟦((?:[^⟦⟧]|⟦(?1)⟧)*)⟧")
  texts <- spans("\\\\(text|mathrm|operatorname|mathit)\\{[^{}]*\\}")
  cmds <- spans("\\\\[A-Za-z]+")
  chars <- strsplit(tex, "")[[1]]
  taken <- matrix(0L, 0, 3)
  ord <- order(-nchar(syms))
  for (i in ord) {
    s <- syms[[i]]
    if (!nzchar(s)) next
    m <- gregexpr(s, tex, fixed = TRUE)[[1]]
    if (m[1] < 0) next
    single <- grepl("^([A-Za-z]|\\\\[A-Za-z]+)$", s)
    first <- substr(s, 1, 1); last <- substr(s, nchar(s), nchar(s))
    # Pozycje w znakach (gregexpr z fixed = TRUE liczy znaki w UTF-8).
    for (a in as.integer(m)) {
      b <- a + nchar(s) - 1L
      before <- if (a > 1) chars[[a - 1]] else ""
      after <- if (b < length(chars)) chars[[b + 1]] else ""
      if (grepl("[A-Za-z\\\\]", before) && grepl("[A-Za-z]", first)) next
      if (before == "\\" && first == "\\") next
      if (grepl("[0-9]", first) && grepl("[0-9.]", before)) next
      if (grepl("[A-Za-z]", last) && grepl("[A-Za-z]", after) && (single || grepl("\\\\[A-Za-z]+$", s))) next
      if (grepl("[0-9]", last) && grepl("[0-9]", after)) next
      if (single && after == "_") next
      inside <- function(r, cover_ok) any(apply(r, 1, function(x) {
        overlap <- a <= x[2] && b >= x[1]
        covers <- a <= x[1] && b >= x[2]
        overlap && !(cover_ok && covers)
      }))
      if (nrow(marks) && inside(marks, FALSE)) next
      if (nrow(texts) && inside(texts, TRUE)) next
      if (nrow(cmds) && inside(cmds, TRUE)) next
      if (nrow(taken) && any(a <= taken[, 2] & b >= taken[, 1])) next
      taken <- rbind(taken, c(a, b, k0 + i))
    }
  }
  if (!nrow(taken)) return(tex)
  taken <- taken[order(-taken[, 1]), , drop = FALSE]
  for (r in seq_len(nrow(taken))) {
    a <- taken[r, 1]; b <- taken[r, 2]
    chars <- c(chars[seq_len(a - 1)], paste0("{⟦", taken[r, 3], "|", paste(chars[a:b], collapse = ""), "⟧}"),
      if (b < length(chars)) chars[(b + 1):length(chars)])
  }
  paste(chars, collapse = "")
}

# Wzór z numerem. Objaśnienia (notes: części oznaczone ⟦k|…⟧ w tex; legend:
# nazwany wektor symbol w TeX-u = znaczenie) pokazuje lc_formula_steps():
# karty pod wzorem, krok po kroku, na telefonie przesuwane palcem. Najpierw
# kroki z notes, potem symbole z legendy (risk_mark_symbols() oznacza je we
# wzorze, gdzie się da). colors: nazwany wektor litera -> kolor; litery
# zdarzeń mają we wzorze ten sam kolor co w widgetach. note_colors: kolory
# kroków z notes (jak w lc_formula_annotated()); symbole z legendy dostają
# kolejne wolne kolory palety. above: nieużywane (zostaje dla zgodności).
# practice: linijka „W praktyce” pod wzorem (risk_practice()).
risk_formula <- function(tex, num = NULL, legend = NULL, colors = NULL,
                         notes = NULL, note_colors = NULL, above = NULL,
                         practice = NULL) {
  # Wzór numerowany trafia do szuflady pojęć (lc_drawer()): numer, kotwica
  # i TeX bez znaczników ⟦k|…⟧.
  drawer_attrs <- if (!is.null(num)) list(
    `data-lc-anchor` = paste0("wzor-", num), `data-lc-formula` = num,
    `data-lc-tex` = .lc_tex_replace_marks(tex, "\\2"))
  steps <- list(); step_colors <- character()
  if (!is.null(notes)) {
    steps <- notes
    step_colors <- if (!is.null(note_colors)) note_colors else rep_len(lc_fs_palette, length(notes))
  }
  if (!is.null(legend)) {
    syms <- names(legend)
    tex <- risk_mark_symbols(tex, syms, length(steps))
    if (!is.null(colors)) syms <- risk_tex_colors(syms, colors)
    free <- setdiff(lc_fs_palette, step_colors)
    if (!length(free)) free <- lc_fs_palette
    step_colors <- c(step_colors, rep_len(free, length(legend)))
    steps <- c(steps, lapply(seq_along(legend), function(i) list(sym = syms[[i]], text = legend[[i]])))
  }
  if (!is.null(colors)) tex <- risk_tex_colors(tex, colors)
  if (length(steps)) {
    return(tagList(
      lc_formula_steps(tex, steps, colors = step_colors, num = num, attrs = if (is.null(drawer_attrs)) list() else drawer_attrs),
      risk_practice(practice)))
  }
  do.call(lc_formula_box, c(drawer_attrs, list(
    class = "lc-formula-numbered",
    tags$div(
      class = "lc-formula-row",
      tags$div(class = "lc-formula-tex", withMathJax(paste0("$$", tex, "$$"))),
      if (!is.null(num)) tags$div(class = "lc-formula-num", paste0("(", num, ")"))
    ),
    risk_practice(practice)
  )))
}

# Wzór znany z wcześniejszego wykładu: numer z wykładu źródłowego jest odsyłaczem do
# tamtego miejsca, bez objaśniania części i bez nowego numeru. `lecture` to katalog
# wykładu, np. "03-alarm-i-prawda". Trafia do szuflady pojęć pod numerem źródłowym.
risk_formula_known <- function(tex, num, lecture) {
  stopifnot(grepl("^[0-9]{2}-", lecture), dir.exists(file.path(project_root, lecture)))
  nn <- sub("-.*", "", lecture)
  lc_formula_box(class = "lc-formula-numbered lc-formula-known",
    `data-lc-anchor` = paste0("wzor-", num), `data-lc-formula` = num, `data-lc-tex` = tex,
    tags$div(class = "lc-formula-row",
      tags$div(class = "lc-formula-tex", withMathJax(paste0("$$", tex, "$$"))),
      tags$a(class = "lc-formula-num lc-formula-src", href = paste0(lecture, ".html#wzor-", num),
        target = "_blank", rel = "noopener", title = paste0("Otwórz wzór (", num, ") w wykładzie ", nn),
        tags$span(paste0("(", num, ")")), tags$span(class = "lc-formula-src-l", paste("wykład", nn)))))
}

# Przykład z rozwiązaniem krok po kroku. Rozwiązanie jest zwinięte, żeby czytelnik
# mógł najpierw spróbować sam. W krokach używaj zapisu Unicode, nie MathJax:
# treść zwiniętego elementu nie zawsze jest poprawnie składana.
# Podpunkty a), b), … jako lista. Każdy argument to jeden podpunkt (tekst albo
# tagi); znaczniki rysuje CSS (`lc-example-list`), więc treść nie zawiera „(a)”.
# Wynik wstawiamy do `problem`, `steps` lub `answer` jako element `list(...)`,
# nigdy `c(...)` — c() rozbija tag na części i wypisuje nazwy atrybutów jako tekst.
risk_parts <- function(...) {
  tags$ol(
    class = "lc-example-list", type = "a",
    lapply(list(...), tags$li)
  )
}

# open = TRUE: przykład omawiany, nie zadanie do sprawdzenia. Rozwiązanie jest od
# razu widoczne i zajmuje pełną szerokość tekstu, bez wcięcia notatki; odpowiedź
# podpisana jako „Wniosek”.
risk_example <- function(num, title, problem, steps, answer = NULL, steps_type = NULL,
                         open = FALSE) {
  if (isTRUE(open)) {
    return(tags$div(class = "risk-case",
      tags$div(class = "risk-case-l", paste0("Przykład ", num)),
      tags$div(class = "risk-case-t", title),
      lapply(problem, function(x) if (inherits(x, "shiny.tag")) x else tags$p(x)),
      tags$ol(type = steps_type, class = if (!is.null(steps_type)) "lc-example-list",
        lapply(steps, tags$li)),
      if (!is.null(answer)) tags$p(tags$strong("Wniosek:"), paste0(" ", answer))
    ))
  }
  lc_note(paste0("Przykład ", num), title = title,
    lapply(problem, function(x) if (inherits(x, "shiny.tag")) x else tags$p(x)),
    lc_more("Rozwiązanie",
      tags$ol(
        type = steps_type,
        class = if (!is.null(steps_type)) "lc-example-list",
        lapply(steps, tags$li)
      ),
      if (!is.null(answer)) tags$p(tags$strong("Odpowiedź:"), paste0(" ", answer))
    )
  )
}

# Zwinięte wyprowadzenie lub uzasadnienie — dla czytelnika, który chce zobaczyć,
# skąd bierze się wzór; na zajęciach można je pominąć.
# figure: opcjonalny rysunek między tekstem a linijkami rachunku.
risk_derivation <- function(title, text, lines = NULL, figure = NULL) {
  lc_more(
    paste0("Skąd to się bierze: ", title),
    lapply(text, tags$p),
    figure,
    if (!is.null(lines)) tags$pre(class = "lc-derivation-lines", paste(lines, collapse = "\n"))
  )
}

# Pytanie kontrolne w toku tekstu. Działa w przeglądarce (bez serwera): po wyborze
# błędnej odpowiedzi pokazuje wskazówkę, po poprawnej — wyjaśnienie.
# extension = TRUE: pytanie dotyczy rozszerzenia (etykieta „Sprawdź się · rozszerzenie”).
risk_check <- function(id, question, choices, correct, explanation, hints = NULL,
                       extension = FALSE) {
  stopifnot(correct %in% unname(choices))
  tags$div(
    class = "lc-check", `data-correct` = correct,
    tags$div(class = "lc-check-label",
             if (isTRUE(extension)) "Sprawdź się · rozszerzenie" else "Sprawdź się"),
    tags$p(class = "lc-check-question", question),
    tags$div(
      class = "lc-check-options lc-choices",
      lapply(seq_along(choices), function(i) {
        value <- unname(choices[[i]])
        tags$label(
          class = "lc-check-option",
          tags$input(
            type = "radio", name = paste0("lc_check_", id), value = value,
            # HTML dla innerHTML w risk_script.js: tekst escapowany, indeksy jako <sub>.
            `data-hint` = if (!is.null(hints) && value %in% names(hints)) {
              h <- risk_sub_text(hints[[value]])
              if (inherits(h, "html")) as.character(h) else htmltools::htmlEscape(hints[[value]])
            }
          ),
          # span: etykieta jest kontenerem flex i rozsuwałaby indeksy („R_P”).
          tags$span(names(choices)[i])
        )
      })
    ),
    tags$div(class = "lc-check-feedback", role = "status", `aria-live` = "polite"),
    tags$div(class = "lc-check-explanation", hidden = NA, explanation),
    risk_script_dependency()
  )
}

# Instrukcja przed widgetem: co zmienić i na co patrzeć.
# Teksty pisane dawniej po „Etykieta: …” zaczynają się małą literą.
risk_capitalize <- function(text) {
  paste0(toupper(substr(text, 1, 1)), substring(text, 2))
}

risk_try <- function(text) {
  lc_note("Do zrobienia", tags$p(risk_capitalize(text)), kind = "try")
}

risk_prose <- function(text) {
  # Akapit lub kilka akapitów: wektor znakowy renderuje się jako kolejne lc_p.
  tagList(lapply(text, lc_p))
}

risk_callout <- function(callout) {
  if (is.null(callout)) {
    return(NULL)
  }
  # callout$color zostaje w konfiguracjach, ale notki nie mają koloru.
  lc_note(callout$label, callout$text, rule = identical(callout$label, "Zasada"))
}

# Wspólne dodatki rozdziału albo sekcji: wzór → widget → takeaway → decyzja → pułapka
# → nota o rozszerzeniu. Każde pole jest opcjonalne, więc stare konfiguracje renderują
# się bez zmian, a scalony rozdział może mieć te elementy w każdej sekcji z osobna.
risk_config_extras <- function(x) {
  tagList(
    if (!is.null(x$formula)) {
      lc_formula_box(withMathJax(paste0("$$", x$formula, "$$")))
    },
    x$widget,
    if (!is.null(x$takeaway)) risk_prose(x$takeaway),
    if (!is.null(x$decision)) lc_note("Decyzja", tags$p(risk_capitalize(x$decision))),
    if (!is.null(x$pitfall)) lc_warn("Pułapka", tags$p(risk_capitalize(x$pitfall))),
    if (isTRUE(x$extension)) {
      lc_note("Rozszerzenie", tags$p("Tę część można pominąć podczas krótszego wariantu zajęć."))
    }
  )
}

# Sekcja rozdziału: nagłówek wykrywany przez TOC, tekst, callout, lista punktów
# oraz te same dodatki, które ma rozdział. Dawny mały rozdział przenosi się do sekcji
# przez zmianę `intro` na `text`, bez przepisywania treści.
risk_section <- function(block, chapter, section) {
  tagList(
    lc_h2(paste0(block$id, "-", chapter$id, "-", section$id), section$title),
    if (!is.null(section$text)) risk_prose(section$text),
    risk_callout(section$callout),
    if (!is.null(section$bullets)) tags$ul(lapply(section$bullets, tags$li)),
    risk_body(section$body),
    risk_config_extras(section)
  )
}

risk_chapter_from_config <- function(block, chapter, index, next_chapter = NULL) {
  sections <- chapter$sections %||% list()
  section_ids <- vapply(sections, function(section) section$id %||% "", character(1))
  if (anyDuplicated(section_ids)) {
    stop(sprintf(
      "Rozdział „%s” w bloku „%s” ma powtórzone id sekcji: %s",
      chapter$id, block$id, paste(unique(section_ids[duplicated(section_ids)]), collapse = ", ")
    ))
  }

  content <- tagList(
    lc_chapter_hero(
      kicker = paste0("Rozdział ", sprintf("%02d", index), " · ", block$title),
      num = sprintf("%02d", index),
      title = chapter$title,
      lead = chapter$lead
    ),
    if (!is.null(chapter$intro)) risk_prose(chapter$intro),
    risk_callout(chapter$callout),
    risk_body(chapter$body),
    lapply(sections, function(section) risk_section(block, chapter, section)),
    risk_config_extras(chapter)
  )
  if (!is.null(next_chapter)) {
    content <- tagAppendChildren(
      content,
      lc_chapter_next(
        num = sprintf("%02d", index + 1L),
        title = next_chapter$title,
        # `teaser` to krótsza zapowiedź na karcie „Dalej”; domyślnie lead rozdziału.
        lead = next_chapter$teaser %||% next_chapter$lead,
        target_id = paste0("ch-", next_chapter$id)
      )
    )
  }

  lecture_chapter(
    id = paste0("ch-", chapter$id),
    num = sprintf("%02d", index),
    title = chapter$title,
    duration = chapter$duration,
    content = content
  )
}

# `first_num` w bloku: numer pierwszego rozdziału (domyślnie 1; 0 dla wykładu, który
# otwiera rozdział 00 „Wprowadzenie”, żeby numery dalszych rozdziałów się nie zmieniły).
risk_block_chapters <- function(block) {
  offset <- as.integer(block$first_num %||% 1L) - 1L
  lapply(seq_along(block$chapters), function(index) {
    next_chapter <- if (index < length(block$chapters)) block$chapters[[index + 1L]] else NULL
    ch <- risk_chapter_from_config(block, block$chapters[[index]], index + offset, next_chapter)
    # Indeksy dolne w tekście („R_sys” → R<sub>sys</sub>), poza wzorami TeX.
    ch$content <- risk_subscripts(ch$content)
    # `inline_math = TRUE` w bloku: zapis w zdaniach krojem wzorów (shared/lc_inline_math.R).
    if (isTRUE(block$inline_math)) ch$content <- lc_inline_math_tags(ch$content)
    ch
  })
}
