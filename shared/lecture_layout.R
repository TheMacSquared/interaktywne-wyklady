# lecture_layout.R
# Wspólny layout interaktywnych wykładów (rdzeń w shared/).
# Używanie w app.R:
#   source(file.path(project_root, "R", "course.R"), local = TRUE)
#   source(file.path(shared_root, "lecture_layout.R"), local = TRUE)

# Zmienne skryptu wywołującego w momencie source(): plik jest wykonywany
# w środowisku, w którym app.R zdefiniował project_root, shared_root i .LC_COURSE.
.lc_caller_var <- function(name, default) {
  env <- environment(.lc_caller_var)
  if (exists(name, envir = env, inherits = TRUE)) get(name, envir = env, inherits = TRUE)
  else default
}

# Katalog przedmiotu (pliki kursu w <przedmiot>/R/).
.LC_PROJ_ROOT <- .lc_caller_var("project_root", getwd())

# Katalog wspólnego rdzenia: shared/ obok katalogów przedmiotów.
.LC_SHARED_ROOT <- .lc_caller_var(
  "shared_root", file.path(dirname(.LC_PROJ_ROOT), "shared")
)

# Zapis matematyczny w zdaniach: lc_im(), lc_inline_math_tags().
# Testy komponentów wczytują ten plik bez shared_root; wtedy te funkcje są zbędne.
if (file.exists(file.path(.LC_SHARED_ROOT, "lc_inline_math.R"))) {
  source(file.path(.LC_SHARED_ROOT, "lc_inline_math.R"), local = TRUE)
}

# ============================================================================
# KONFIGURACJA KURSU (moduły i wykłady — top nav): <przedmiot>/R/course.R
# ============================================================================

# Wartości domyślne dla pól, których kurs nie ustawił (np. w testach komponentów).
.LC_COURSE <- local({
  cfg <- list(title = "Wykłady", logo_mark = "W", modules = list(),
              lecture_module = list(), chapter_mode = "single",
              plot_scaling = FALSE, styles = character(0))
  user <- .lc_caller_var(".LC_COURSE", list())
  cfg[names(user)] <- user
  cfg
})

.LC_MODULES <- .LC_COURSE$modules

# Strona statyczna (bez serwera Shiny): wszystkie rozdziały w dokumencie, nawigacja w JS.
# Zakładki innych wykładów prowadzą do plików zbudowanych przez scripts/build_static.R.
.lc_static <- function() TRUE

# Plik strony statycznej wykładu o danym lecture_id (np. "02-warunki.html");
# NULL, gdy wykład nie jest zbudowany (lista w options(lc.static.lectures)).
.lc_static_href <- function(lecture_id) {
  built <- getOption("lc.static.lectures", character(0))
  folder <- names(built)[match(lecture_id, built)]
  if (length(folder) != 1L || is.na(folder)) NULL else paste0(folder, ".html")
}

# Mapowanie lecture_id → slug modułu
.LC_LECTURE_MODULE <- .LC_COURSE$lecture_module

# ============================================================================
# Przełączanie wykładów z górnego paska
# ============================================================================

# Zakładka innego wykładu prowadzi do jego pliku zbudowanego przez
# scripts/build_static.R (lista w options(lc.static.lectures)); wykład jeszcze
# niezbudowany zostaje placeholderem z course.R.
.lc_module_link <- function(m, is_active) {
  # Listy zadań i quizy (kind = "practice") to gotowe pliki obok wykładów.
  if (identical(m$kind, "practice")) return(m$href)
  hits <- vapply(.LC_LECTURE_MODULE, identical, logical(1), m$slug)
  href <- if (any(hits) && !is_active) .lc_static_href(names(.LC_LECTURE_MODULE)[hits][[1]])
  if (is.null(href)) m$href else href
}

# ============================================================================
# module_tabs() — górny pasek zakładek modułów
# ============================================================================

module_tabs <- function(current_slug = NULL, chapters_toggle = NULL) {
  current_module <- NULL
  if (!is.null(current_slug)) {
    idx <- which(vapply(.LC_MODULES, function(m) identical(m$slug, current_slug), logical(1)))
    if (length(idx) > 0) current_module <- .LC_MODULES[[idx[[1]]]]
  }

  # Logo prowadzi do spisu wykładów kursu (index.html obok plików wykładów,
  # scripts/build_index.R).
  logo <- tags$a(
    class  = "lc-tabs-logo",
    href   = "index.html",
    title  = "Spis wykładów",
    tags$div(class = "lc-tabs-logo-mark", .LC_COURSE$logo_mark),
    tags$div(
      class = "lc-tabs-logo-text",
      tags$div(class = "lc-tabs-logo-title", .LC_COURSE$title),
      tags$div(class = "lc-tabs-logo-sub",   "Skrypt wykładowy")
    )
  )

  # Listy zadań i quizy (kind = "practice") stoją poza przewijanym paskiem
  # wykładów, przypięte z prawej, więc są zawsze widoczne.
  is_practice <- vapply(.LC_MODULES, function(m) identical(m$kind, "practice"), logical(1))
  practice_links <- lapply(.LC_MODULES[is_practice], function(m) {
    tags$a(class = "lc-tab lc-tab-practice", href = m$href, title = m$title,
           tags$span(class = "lc-tab-num", m$num),
           tags$span(class = "lc-tab-title-full", m$title),
           tags$span(class = "lc-tab-title-short", m$short))
  })

  tabs <- lapply(.LC_MODULES[!is_practice], function(m) {
    is_active <- !is.null(current_slug) && identical(m$slug, current_slug)
    href <- .lc_module_link(m, is_active)
    tags$a(
      class = paste("lc-tab", if (is_active) "lc-tab-active"),
      href  = href,
      title = m$title,
      tags$span(class = "lc-tab-num", m$num),
      tags$span(class = "lc-tab-title-full", m$title),
      tags$span(class = "lc-tab-title-short", m$short)
    )
  })

  # W menu (wąskie ekrany) listy i quizy są na górze, przed wykładami.
  menu_items <- lapply(c(.LC_MODULES[is_practice], .LC_MODULES[!is_practice]), function(m) {
    is_active <- !is.null(current_slug) && identical(m$slug, current_slug)
    href <- .lc_module_link(m, is_active)
    tags$a(
      class = paste("lc-tabs-menu-item", if (is_active) "lc-tabs-menu-item-active",
                    if (identical(m$kind, "practice")) "lc-tabs-menu-item-practice"),
      href  = href,
      title = m$title,
      tags$span(class = "lc-tab-num", m$num),
      tags$span(class = "lc-tabs-menu-item-title", m$title)
    )
  })

  current_num <- if (!is.null(current_module)) current_module$num else "—"
  current_title <- if (!is.null(current_module)) current_module$title else "Moduły"

  menu <- tags$details(
    class = "lc-tabs-menu",
    tags$summary(
      class = "lc-tabs-menu-summary",
      tags$span(class = "lc-tab-num", current_num),
      tags$span(class = "lc-tabs-menu-current", current_title),
      tags$span(class = "lc-tabs-menu-caret", "▾")
    ),
    tags$div(class = "lc-tabs-menu-panel", menu_items)
  )

  scroll_controls <- tagList(
    tags$button(
      class = "lc-tabs-scroll lc-tabs-scroll-prev",
      type = "button",
      title = "Poprzedni moduł",
      `aria-label` = "Poprzedni moduł",
      `data-lc-tabs-scroll` = "prev",
      "‹"
    ),
    tags$button(
      class = "lc-tabs-scroll lc-tabs-scroll-next",
      type = "button",
      title = "Następny moduł",
      `aria-label` = "Następny moduł",
      `data-lc-tabs-scroll` = "next",
      "›"
    )
  )

  tags$nav(
    class = "lc-tabs",
    chapters_toggle,
    logo,
    tags$div(
      class = "lc-tabs-strip",
      scroll_controls[[1]],
      tags$div(class = "lc-tabs-list", tabs),
      scroll_controls[[2]]
    ),
    if (length(practice_links)) tags$div(class = "lc-tabs-practice", practice_links),
    menu
  )
}

# ============================================================================
# lecture_chapter() — definicja jednego rozdziału
# Zwraca list(id, num, title, duration, content)
# ============================================================================

lecture_chapter <- function(id, num, title, content, duration = NULL) {
  list(id = id, num = num, title = title, duration = duration,
       content = content)
}

# ============================================================================
# lecture_page() — główna funkcja layoutu
#
# Argumenty:
#   lecture_id     — slug apki, np. "typy-danych" (do wyboru aktywnej zakładki)
#   lecture_num    — numer wykładu do wyświetlenia, np. "01"
#   lecture_title  — tytuł wyświetlany w sidebarze
#   module_label   — etykieta modułu w sidebarze, np. "Moduł I"
#   chapters       — lista list() z lecture_chapter()
#   header_extras  — tagList z app-specyficznym JS/CSS (Chart.js itp.)
# ============================================================================

lecture_page <- function(lecture_id      = NULL,
                         lecture_num     = "",
                         lecture_title   = "",
                         module_label    = "",
                         chapters        = list(),
                         header_extras   = NULL,
                         drawer          = NULL) {

  # Ustal aktywny moduł na podstawie lecture_id
  current_module <- if (!is.null(lecture_id))
    .LC_LECTURE_MODULE[[lecture_id]] else NULL

  proj_root   <- .LC_PROJ_ROOT
  shared_root <- .LC_SHARED_ROOT

  art_enabled <- basename(proj_root) %in% c("statystyka", "analiza-ryzyka")
  if (art_enabled) {
    art_root <- file.path(shared_root, "illustrations")
    art_files <- file.path(art_root, c("posters.js", "arcade.js", "isometric.js", "jrpg.js", "assets.js", "frames.js", "textures.js", "styles.js"))
    art_code <- vapply(art_files, function(path) paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n"), "")
  }

  # Buduj sidebar: lista rozdziałów (przyciski jako Shiny action-button)
  nav_chapters <- lapply(seq_along(chapters), function(i) {
    ch <- chapters[[i]]

    tags$div(
      class = "lc-nav-chapter",
      `data-lc-chapter` = ch$id,
      # Klasa action-button pozwala Shiny obserwować kliknięcia na własnym znaczniku.
      tags$button(
        id    = paste0("lc__nav_", i),
        class = "lc-nav-chapter-btn action-button",
        type  = "button",
        title = ch$title,  # natywny tooltip kiedy tytuł jest schowany (minimalist sidebar)
        tags$div(
          class = "lc-nav-chapter-inner",
          tags$span(class = "lc-nav-chapter-num",   ch$num),
          tags$span(class = "lc-nav-chapter-title",  ch$title)
        ),
        if (!is.null(ch$duration))
          tags$div(class = "lc-nav-chapter-dur", ch$duration)
      ),
      # TOC — wypełniany przez JS po wczytaniu rozdziału
      tags$ul(class = "lc-nav-toc", `data-lc-toc-for` = ch$id)
    )
  })

  # Progress bar: "X/N" pod listą rozdziałów (aktualizowany przez JS)
  n_chapters <- length(chapters)
  progress_block <- tags$div(
    class = "lc-nav-progress",
    tags$div(
      class = "lc-nav-progress-bar",
      tags$div(
        class = "lc-nav-progress-fill",
        id    = "lc-nav-progress-fill",
        style = paste0("width:", round(100 / n_chapters, 2), "%;")
      )
    ),
    tags$div(
      class = "lc-nav-progress-text",
      tags$span(id = "lc-nav-progress-current", "1"),
      " / ",
      tags$span(as.character(n_chapters))
    )
  )

  font_size_control <- tags$div(
    class = "lc-font-size-control",
    `aria-label` = "Rozmiar tekstu",
    tags$div(class = "lc-font-size-label", "Tekst"),
    tags$div(
      class = "lc-font-size-options",
      tags$button(
        class = "lc-font-size-option",
        type = "button",
        `data-lc-font-size` = "small",
        title = "Mały tekst",
        `aria-label` = "Mały tekst",
        "S"
      ),
      tags$button(
        class = "lc-font-size-option",
        type = "button",
        `data-lc-font-size` = "medium",
        title = "Średni tekst",
        `aria-label` = "Średni tekst",
        "M"
      ),
      tags$button(
        class = "lc-font-size-option",
        type = "button",
        `data-lc-font-size` = "large",
        title = "Duży tekst",
        `aria-label` = "Duży tekst",
        "L"
      )
    )
  )

  theme_control <- tags$div(
    class = "lc-theme-control",
    `aria-label` = "Tryb kolorów",
    tags$div(class = "lc-theme-label", "Tryb"),
    tags$div(
      class = "lc-theme-options",
      tags$button(
        class = "lc-theme-option",
        type = "button",
        `data-lc-theme` = "light",
        title = "Jasny tryb",
        `aria-label` = "Jasny tryb",
        tags$i(class = "bi bi-sun", `aria-hidden` = "true")
      ),
      tags$button(
        class = "lc-theme-option",
        type = "button",
        `data-lc-theme` = "dark",
        title = "Ciemny tryb",
        `aria-label` = "Ciemny tryb",
        tags$i(class = "bi bi-moon-stars", `aria-hidden` = "true")
      ),
      # Tryb sezonowy: przycisk zostaje tylko w sezonie (daty w season.js),
      # poza nim usuwa go shared_toc.js.
      tags$button(
        class = "lc-theme-option",
        type = "button",
        `data-lc-theme` = "winter",
        `data-lc-season` = "winter",
        title = "Zimowy tryb",
        `aria-label` = "Zimowy tryb",
        tags$i(class = "bi bi-snow", `aria-hidden` = "true")
      )
    )
  )

  bootstrapPage(
    # ---- HEAD ----
    tags$head(
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$link(
        rel  = "stylesheet",
        href = paste0(
          "https://fonts.googleapis.com/css2?",
          "family=IBM+Plex+Sans:ital,wght@0,400;0,500;0,600;0,700;1,400;1,700&",
          "family=IBM+Plex+Mono:wght@400;500;600;700&",
          "display=swap&subset=latin-ext"
        )
      ),
      # Tekst wewnątrz \text{...} dziedziczy krój interfejsu. Domyślny font
      # MathJax nie składa polskich znaków spójnie z resztą wykładu.
      # Font TeX zamiast lokalnego STIX (macOS): STIX przesuwa akcenty \hat i \bar w prawo.
      tags$script(
        type = "text/x-mathjax-config",
        HTML("MathJax.Hub.Config({
          'HTML-CSS': { mtextFontInherit: true, availableFonts: ['TeX'],
                        preferredFont: 'TeX', webFont: 'TeX' },
          CommonHTML: { mtextFontInherit: true }
        });")
      ),
      withMathJax(),
      includeCSS(file.path(shared_root, "shared_styles.css")),
      # Arkusze kursu: elementy własne przedmiotu i świadome odstępstwa od rdzenia.
      lapply(.LC_COURSE$styles, function(f) includeCSS(file.path(proj_root, "R", f))),
      # Paleta UPWr jako CSS custom properties — źródło wartości: shared/palette.R.
      # Wstrzyknięte po shared_styles.css, żeby wartości z palette.R miały
      # pierwszeństwo nad wartościami fallbackowymi w CSS.
      .lc_palette_css(),
      # Tryby sezonowe: kalendarz w season.js, wygląd w winter.* i halloween.*.
      # Tryb halloweenowy jest wyłączony (bez przycisku H i bez wpisu w kalendarzu).
      includeCSS(file.path(shared_root, "winter.css")),
      .lc_winter_peek_css(),
      includeCSS(file.path(shared_root, "halloween.css")),
      # data-lc-early: te dwa skrypty ustawiają tryb i rozmiar tekstu przed pierwszym
      # rysowaniem strony, więc build statyczny zostawia je w nagłówku (pozostałe
      # przenosi na koniec dokumentu).
      includeScript(file.path(shared_root, "season.js"), `data-lc-early` = "true"),
      tags$script(`data-lc-early` = "true", HTML("
(function() {
  try {
    var size = window.localStorage.getItem('lc-font-size');
    if (size === 'small' || size === 'medium' || size === 'large') {
      document.documentElement.setAttribute('data-lc-font-size', size);
    }
    var theme = window.localStorage.getItem('lc-theme') || window.lcDomyslnyTryb();
    if (theme === 'light' || theme === 'dark' || theme === window.lcSeason()) {
      document.documentElement.setAttribute('data-lc-theme', theme);
    }
  } catch (e) {}
})();
      ")),
      if (art_enabled) tagList(
        includeCSS(file.path(art_root, "styles.css")),
        tags$script(HTML(paste(c("(function(){", art_code, "})();"), collapse = "\n")))
      ),
      includeScript(file.path(shared_root, "shared_toc.js")),
      includeScript(file.path(shared_root, "winter.js")),
      includeScript(file.path(shared_root, "halloween.js")),
      includeScript(file.path(shared_root, "lc_sliders.js")),
      includeScript(file.path(shared_root, "lc_widgets.js")),
      includeScript(file.path(shared_root, "lc_dragdrop.js")),
      includeScript(file.path(shared_root, "lc_formula.js")),
      includeScript(file.path(shared_root, "lc_formula_steps.js")),
      includeScript(file.path(shared_root, "lc_quiz.js")),
      # Szuflada pojęć: działa tylko, gdy wykład podał `drawer = lc_drawer(...)`.
      includeScript(file.path(shared_root, "lc_drawer.js")),
      # Tryb focus (rzutnik): powiększenie definicji, zasad, wzorów i paneli.
      includeScript(file.path(shared_root, "lc_focus.js")),
      # Telefon: rysunki z drobnymi napisami otwierane w oknie do przesuwania.
      includeScript(file.path(shared_root, "lc_zoom.js")),
      tags$script(HTML("
function lcUpdateTabsScrollState(list) {
  if (!list) return;
  var strip = list.closest('.lc-tabs-strip');
  if (!strip) return;
  var prev = strip.querySelector('[data-lc-tabs-scroll=\"prev\"]');
  var next = strip.querySelector('[data-lc-tabs-scroll=\"next\"]');
  var maxScroll = Math.max(0, list.scrollWidth - list.clientWidth);
  var atStart = list.scrollLeft <= 1;
  var atEnd = list.scrollLeft >= maxScroll - 1;
  if (prev) prev.disabled = atStart;
  if (next) next.disabled = atEnd;
  strip.classList.toggle('lc-tabs-strip-scrollable', maxScroll > 1);
}

function lcInitTabsScroll() {
  document.querySelectorAll('.lc-tabs-list').forEach(function(list) {
    var active = list.querySelector('.lc-tab-active');
    if (active) {
      active.scrollIntoView({ block: 'nearest', inline: 'center' });
    }
    lcUpdateTabsScrollState(list);
    list.addEventListener('scroll', function() {
      lcUpdateTabsScrollState(list);
    }, { passive: true });
  });
}

document.addEventListener('click', function(event) {
  var button = event.target.closest('[data-lc-tabs-scroll]');
  if (!button || button.disabled) return;

  var strip = button.closest('.lc-tabs-strip');
  if (!strip) return;

  var list = strip.querySelector('.lc-tabs-list');
  var active = list ? list.querySelector('.lc-tab-active') : null;
  var firstTab = list ? list.querySelector('.lc-tab') : null;
  if (!list || !firstTab) return;

  var tabWidth = active ? active.getBoundingClientRect().width : firstTab.getBoundingClientRect().width;
  var gap = 8;
  var direction = button.getAttribute('data-lc-tabs-scroll') === 'prev' ? -1 : 1;
  list.scrollBy({ left: direction * (tabWidth + gap), behavior: 'smooth' });
});

window.addEventListener('resize', function() {
  document.querySelectorAll('.lc-tabs-list').forEach(lcUpdateTabsScrollState);
});

document.addEventListener('DOMContentLoaded', lcInitTabsScroll);
      ")),
      header_extras
    ),

    # ---- SHELL ----
    tags$div(
      class = "lc-shell",

      # --- Górny pasek ---
      # Przycisk „Rozdziały” widać tylko na wąskich ekranach (≤ 768 px), gdzie
      # lewy pasek jest wysuwanym panelem (shared_toc.js, sekcja „Menu rozdziałów”).
      module_tabs(current_module, chapters_toggle = if (n_chapters > 0) tags$button(
        class = "lc-chapters-toggle",
        type  = "button",
        title = "Rozdziały wykładu",
        `aria-label`    = "Rozdziały wykładu",
        `aria-controls` = "lc-sidebar",
        `aria-expanded` = "false",
        tags$span(class = "lc-chapters-toggle-icon", `aria-hidden` = "true",
                  tags$span(), tags$span(), tags$span()),
        tags$span(class = "lc-chapters-toggle-label", "Rozdziały")
      )),

      # --- Body: sidebar + main ---
      tags$div(
        class = "lc-body",

        # Lewy sidebar
        tags$aside(
          class = "lc-nav",
          id    = "lc-sidebar",
          `aria-label` = "Rozdziały wykładu",
          # Zamknięcie wysuwanego panelu (tylko wąskie ekrany).
          tags$button(class = "lc-nav-close", type = "button",
                      `data-lc-nav-close` = "true",
                      title = "Zamknij menu", `aria-label` = "Zamknij menu", "×"),
          if (nchar(module_label) > 0)
            tags$div(class = "lc-nav-module-label", module_label),
          if (nchar(lecture_title) > 0)
            tags$div(class = "lc-nav-module-title", lecture_title),
          nav_chapters,
          progress_block,
          font_size_control,
          theme_control
        ),
        tags$div(class = "lc-nav-backdrop", `data-lc-nav-close` = "true",
                 `aria-hidden` = "true"),

        # Główna treść: wszystkie rozdziały w dokumencie, widoczny pierwszy;
        # przełącza je shared/shared_toc.js.
        tags$main(
          id    = "lc-main",
          class = "lc-main",
          lapply(seq_along(chapters), function(i) {
            ch <- chapters[[i]]
            tags$section(
              id = ch$id, class = "lc-chapter lc-content-wrap",
              `data-lc-static-chapter` = "true",
              `data-lc-chapter-content` = if (i == 1L) "true",
              hidden = if (i > 1L) NA,
              ch$content
            )
          })
        )
      ),
      drawer
    )
  )
}

# ============================================================================
# Komponenty treści — nowe, do używania w rozdziałach
# ============================================================================

# Nagłówek sekcji wykrywany przez TOC. `num` jest opcjonalne: nowe moduły mogą
# używać samego `lc_h2(id, title)`, a starsze wywołania zachowują numerację.
lc_h2 <- function(id, num = NULL, title = NULL) {
  if (is.null(title)) {
    title <- num
    num <- NULL
  }

  num_label <- NULL
  if (!is.null(num) && nchar(as.character(num)) > 0) {
    num_label <- as.character(num)
    if (!grepl("^§\\s*", num_label)) {
      num_label <- paste0("§ ", num_label)
    }
  }

  tags$h2(
    id    = id,
    class = "lc-h2",
    `data-lc-section` = id,
    `data-lc-section-num`   = if (is.null(num)) "" else as.character(num),
    `data-lc-section-title` = title,
    if (!is.null(num_label)) tags$span(class = "lc-h2-kicker", num_label),
    title
  )
}

# Podsekcja z opcjonalnym numerem w mono (zamiast „(1) …” w kursywie).
lc_h3 <- function(title, num = NULL) {
  tags$h3(class = "lc-h3",
    if (!is.null(num)) tags$span(class = "lc-h3-n", num),
    title
  )
}

# Akapit narracyjny (pełna typografia)
lc_p <- function(..., drop = NULL) {
  content <- list(...)
  if (!is.null(drop)) {
    content <- c(list(tags$span(class = "lc-drop", drop)), content)
  }
  tags$p(class = "lc-p", content)
}

# Dawny callout na marginesie. Marginesu nie ma: renderuje się jako lc_note().
# W nowym kodzie używaj lc_note(); `color` jest ignorowany.
margin_callout <- function(label = "Zapamiętaj", ..., color = NULL) {
  lc_note(label, ..., rule = identical(label, "Zasada"))
}

# Dawny zwijany callout. Notki się nie zwijają: renderuje się jako lc_note().
# Rozwinięcia opcjonalne i rozwiązania: lc_more(). `color` i `open` są ignorowane.
inline_callout <- function(label = "Zapamiętaj", ..., color = NULL, open = NULL) {
  lc_note(label, ..., rule = identical(label, "Zasada"))
}

# Dawna notka na marginesie (bez etykiety); renderuje się jako lc_note().
margin_note <- function(...) {
  lc_note("Notka", ...)
}

# Barwa z palety R → token motywu z zapasowym hexem, np.
# upwr_accent → "var(--upwr-accent, #6b1a2a)". Dzięki temu kolor wpisany inline
# (plakietka, odczyt, strefa) idzie za trybem: ciemnym i sezonowym. Wartości
# spoza palety (inny hex, gotowe "var(...)") przechodzą bez zmian.
.lc_css_color <- function(color) {
  if (is.null(color)) return(NULL)
  pal <- c(accent = upwr_accent, `single-alt` = upwr_single_alt,
           secondary = upwr_secondary, reference = upwr_reference,
           ink = upwr_ink, `ink-soft` = upwr_ink_soft, rule = upwr_rule,
           stats::setNames(upwr_cat, paste0("cat-", names(upwr_cat))))
  color <- unname(as.character(color))
  hit <- match(tolower(color), tolower(pal))
  ifelse(is.na(hit), color, sprintf("var(--upwr-%s, %s)", names(pal)[hit], color))
}

# Plakietki paneli (DESIGN_CONTRACT.md, „Plakietki i numeracja paneli”).
# Pięć rodzajów ma stały kolor i numer „wykład.kolejny panel tego rodzaju”,
# nadawany przy budowaniu strony. Materiały mają nazwę na szarej plakietce.
lc_panel_kinds <- c(
  Scena = "scena", Piaskownica = "piaskownica", Rycina = "rycina",
  "Ćwiczenie" = "cwiczenie", "LOS-stat" = "los-stat"
)
lc_panel_materials <- c(
  "Dane", "Film", "Hipoteza", "Kalkulator", "Karta projektu",
  "Lista kontrolna", "Narzędzie", "Słownik", "Ściąga"
)

# Tytuł ze znacznikiem „prototyp” (także dla tytułu w lc_step_widget()).
lc_proto_title <- function(title) {
  tagList(title, tags$span(class = "lc-proto-tag", "prototyp"))
}

# Ramka z plakietką (wykresy, ćwiczenia, ściągi)
# label: rodzaj (lc_panel_kinds) albo nazwa materiału (lc_panel_materials).
# ref: identyfikator do odsyłaczy; "{@id}" w tekście wykładu zmienia się przy
#   budowaniu w numer panelu z odnośnikiem, np. "na rycinie {@dopasowanie}".
# proto: znacznik „prototyp” przy tytule (forma do sprawdzenia na zajęciach).
# art: nazwa ilustracji z shared/prototypy, gdy nie wynika ona z tytułu.
# color: tylko dla plakietek spoza obu list (kursy matematyczne).
# Domyślnie: szerokość kolumny tekstu (lepszy kontrast z narracją).
# full_width = TRUE tylko gdy wykres naprawdę potrzebuje pełnej szerokości.
figure_panel <- function(label, ..., title = NULL, color = NULL,
                          full_width = FALSE, width_mode = NULL,
                          ref = NULL, proto = FALSE, art = NULL) {
  if (!is.null(width_mode) && !missing(full_width)) {
    stop("Wybierz width_mode albo full_width, nie oba argumenty.")
  }
  outer_class <- if (full_width) "lc-figure-panel lc-full" else "lc-figure-panel"
  if (!is.null(width_mode)) {
    width_mode <- match.arg(width_mode, c("compact", "text", "wide"))
    outer_class <- paste("lc-figure-panel", paste0("lc-panel-", width_mode))
  }
  kind <- if (label %in% names(lc_panel_kinds)) lc_panel_kinds[[label]] else
    if (label %in% lc_panel_materials) "material"
  if (!is.null(kind)) color <- NULL
  if (!is.null(ref) && !label %in% names(lc_panel_kinds)) {
    stop("Odsyłacz (ref) wymaga panelu z numerem, a plakietka to: ", label, call. = FALSE)
  }
  if (!is.null(ref) && !grepl("^[a-z0-9-]+$", ref)) {
    stop("ref składa się z małych liter bez ogonków, cyfr i łączników: ", ref, call. = FALSE)
  }
  tags$div(
    class = outer_class,
    id = if (!is.null(ref)) paste0("panel-", ref),
    `data-lc-art` = art,
    tags$div(
      class = "lc-figure-panel-badge",
      `data-lc-panel` = kind,
      `data-lc-panel-ref` = ref,
      style = if (!is.null(color)) paste0("background:", .lc_css_color(color), ";"),
      label
    ),
    if (!is.null(title))
      tags$div(class = "lc-figure-panel-title", if (proto) lc_proto_title(title) else title),
    ...
  )
}

# Numeruje panele w gotowym HTML wykładu i rozwiązuje odsyłacze "{@id}".
# Wywołuje ją scripts/build_static.R. strict = TRUE zatrzymuje budowanie, gdy
# plakietka nie jest ani rodzajem, ani materiałem.
lc_number_panels <- function(html, lecture_num, strict = TRUE) {
  html <- enc2utf8(paste(html, collapse = "\n"))
  lecture <- as.integer(lecture_num)
  pattern <- "<div class=\"lc-figure-panel-badge\"([^>]*)>([^<]*)</div>"
  at <- gregexpr(pattern, html, perl = TRUE)[[1]]
  refs <- character()
  if (at[[1]] > 0) {
    badges <- regmatches(html, list(at))[[1]]
    attrs <- sub(pattern, "\\1", badges, perl = TRUE)
    labels <- trimws(sub(pattern, "\\2", badges, perl = TRUE))
    attr_value <- function(name) {
      hit <- grepl(paste0(" ", name, "=\""), attrs, fixed = TRUE)
      ifelse(hit, sub(paste0(".* ", name, "=\"([^\"]*)\".*"), "\\1", attrs), NA_character_)
    }
    kind <- attr_value("data-lc-panel")
    ref <- attr_value("data-lc-panel-ref")
    if (strict && anyNA(kind)) {
      stop("Nieznana plakietka panelu: ", paste(unique(labels[is.na(kind)]), collapse = ", "),
           ". Dozwolone: ", paste(c(names(lc_panel_kinds), lc_panel_materials), collapse = ", "), ".",
           call. = FALSE)
    }
    numbered <- which(kind %in% lc_panel_kinds)
    if (length(numbered) && is.na(lecture)) {
      stop("Numeracja paneli wymaga liczbowego lecture_num, a jest: ", lecture_num, call. = FALSE)
    }
    count <- stats::ave(seq_along(numbered), kind[numbered], FUN = seq_along)
    number <- rep(NA_character_, length(kind))
    number[numbered] <- paste0(lecture, ".", count)
    badges[numbered] <- paste0("<div class=\"lc-figure-panel-badge\"", attrs[numbered], ">",
                               labels[numbered], " ", number[numbered], "</div>")
    regmatches(html, list(at)) <- list(badges)
    has_ref <- !is.na(ref)
    if (anyDuplicated(ref[has_ref])) {
      stop("Powtórzony identyfikator panelu: ", ref[has_ref][duplicated(ref[has_ref])][[1]], call. = FALSE)
    }
    refs <- stats::setNames(number[has_ref], ref[has_ref])
  }
  at <- gregexpr("\\{@[a-z0-9-]+\\}", html, perl = TRUE)[[1]]
  if (at[[1]] < 0) return(html)
  tokens <- regmatches(html, list(at))[[1]]
  ids <- substr(tokens, 3, nchar(tokens) - 1)
  if (length(missing_ref <- setdiff(ids, names(refs)))) {
    stop("Odsyłacz do nieistniejącego panelu: ", paste(missing_ref, collapse = ", "), call. = FALSE)
  }
  # W atrybucie i w skrypcie nie ma miejsca na odnośnik, więc zostaje sam numer.
  last <- function(re, text) max(gregexpr(re, text, perl = TRUE)[[1]])
  linkable <- vapply(at, function(pos) {
    before <- substr(html, 1, pos - 1)
    last("<", before) <= last(">", before) &&
      last("<(script|style)\\b", before) <= last("</(script|style)>", before)
  }, logical(1))
  regmatches(html, list(at)) <- list(ifelse(linkable,
    sprintf("<a class=\"lc-panel-ref\" href=\"#panel-%s\">%s</a>", ids, refs[ids]), refs[ids]))
  html
}

# Szerokość panelu i układ widgetu to dwie niezależne decyzje.
lc_table_region <- function(..., label = "Tabela", min_width = NULL) {
  if (!is.null(min_width)) {
    stopifnot(is.numeric(min_width), length(min_width) == 1L,
      is.finite(min_width), min_width >= 0)
  }
  tags$div(class = "lc-table-region", tabindex = "0", role = "region",
    `aria-label` = label,
    style = if (!is.null(min_width)) paste0("--lc-table-min-width:", min_width, "px;"),
    ...
  )
}

lc_controls_row <- function(...) {
  tags$div(class = "lc-controls-row", ...)
}

lc_widget_layout <- function(controls, content, layout = c("above", "beside")) {
  layout <- match.arg(layout)
  tags$div(class = paste("lc-widget-layout", paste0("lc-widget-", layout)),
    tags$div(class = "lc-widget-layout-grid",
      tags$div(class = "lc-widget-controls", controls),
      tags$div(class = "lc-widget-content", content)
    )
  )
}


# Blok wzoru lub krótkiego zapisu matematycznego.
lc_formula_box <- function(...) {
  tags$div(class = "lc-formula-box", ...)
}

# Wzór ze znacznikami: części wzoru w kolorach, pod wzorem opisy połączone
# z nimi strzałkami (rysuje shared/lc_formula.js). Część wzoru oznaczamy w TeX-u
# jako ⟦k|...⟧, gdzie k to numer opisu w `notes`; części się nie zagnieżdżają.
# Numeruj od lewej do prawej, żeby strzałki się nie krzyżowały.
# notes: lista; element to tekst albo list(sym = "TeX", text = "opis").
# colors: nazwy z upwr_cat, "accent" albo "param" (parametr populacji:
# przyciemniona kurkuma); domyślnie kolejne kolory palety. Role kolorów
# w całym kursie: n i df szałwia, Σ bursztyn, obserwacje niebo, estymator
# accent, rozrzut i SE wrzos, wartość krytyczna terakota, statystyka testowa
# i wynik miary indygo, parametr populacji "param".
# side: "below" (opisy pod wzorem) albo "right" (kolumna opisów na prawo,
# dla wzorów wielowierszowych; części numeruj wtedy od góry do dołu).
# above: numery opisów stawianych nad wzorem (tylko side = "below"); przy
# długich wzorach na przemian góra/dół daje opisom więcej miejsca.
# break_eq: wzór jednowierszowy składany w kawałkach dzielonych przy „=”
# (i przy \\qquad); na wąskim ekranie kolejne kawałki przechodzą do nowej linii
# zamiast wymuszać przewijanie w poziomie. Opisy tracą wtedy strzałki (jak przy
# zawiniętym rzędzie opisów).

# Dzieli TeX na kawałki przy „=” i \\qquad z najwyższego poziomu: poza {…}, (…),
# […], \\{…\\}, \\left…\\right i znacznikami ⟦…⟧. „:=” i „x_=” zostają w całości.
# Zwraca listę list(tex, gap); gap = kawałek po \\qquad (początek nowej grupy).
.lc_tex_chunks <- function(tex) {
  whole <- list(list(tex = tex, gap = FALSE))
  if (grepl("\\\\begin|\\\\\\\\|&", tex)) return(whole)
  ch <- strsplit(tex, "")[[1]]
  n <- length(ch)
  is_letter <- function(x) grepl("^[A-Za-z]$", x)
  cuts <- integer(); gaps <- integer()
  depth <- 0L; mark <- 0L
  prev <- ""                                  # ostatni znak poza spacją
  i <- 1L
  while (i <= n) {
    c <- ch[[i]]
    if (c == "\\") {
      j <- i + 1L
      if (j <= n && is_letter(ch[[j]])) { while (j <= n && is_letter(ch[[j]])) j <- j + 1L }
      else j <- j + 1L
      cmd <- paste(ch[(i + 1L):min(n, j - 1L)], collapse = "")
      if (cmd == "qquad" && depth == 0L && mark == 0L) gaps <- c(gaps, i)
      else if (cmd %in% c("left", "{")) depth <- depth + 1L
      else if (cmd %in% c("right", "}")) depth <- max(0L, depth - 1L)
      if (cmd %in% c("left", "right") && j <= n) {
        # ogranicznik po \\left / \\right: jeden znak albo polecenie (\\{, \\langle)
        if (ch[[j]] == "\\") {
          j <- j + 1L
          if (j <= n && is_letter(ch[[j]])) { while (j <= n && is_letter(ch[[j]])) j <- j + 1L }
          else j <- j + 1L
        } else j <- j + 1L
      }
      prev <- "\\"; i <- j; next
    }
    if (c %in% c("{", "(", "[")) depth <- depth + 1L
    else if (c %in% c("}", ")", "]")) depth <- max(0L, depth - 1L)
    else if (c == "⟦") mark <- mark + 1L
    else if (c == "⟧") mark <- max(0L, mark - 1L)
    else if (c == "=" && depth == 0L && mark == 0L && i > 1L && !prev %in% c(":", "<", ">", "!", "=", "_", "^"))
      cuts <- c(cuts, i)
    if (!grepl("^\\s$", c)) prev <- c
    i <- i + 1L
  }
  if (!length(cuts) && !length(gaps)) return(whole)
  starts <- sort(c(1L, cuts, gaps))
  ends <- c(starts[-1] - 1L, n)
  out <- list()
  gap_next <- FALSE
  for (k in seq_along(starts)) {
    piece <- substr(tex, starts[[k]], ends[[k]])
    if (starts[[k]] %in% gaps) { piece <- sub("^\\\\qquad", "", piece); gap_next <- TRUE }
    if (!nzchar(trimws(piece))) next
    if (grepl("^\\s*=", piece)) piece <- paste0("{}", trimws(piece, "left"))
    out[[length(out) + 1L]] <- list(tex = piece, gap = gap_next && length(out) > 0L)
    gap_next <- FALSE
  }
  if (length(out) < 2L) return(whole)
  out
}

# Zamienia znaczniki ⟦k|…⟧ od najbardziej wewnętrznych (mogą być zagnieżdżone).
# replacement: wzorzec gsub(), gdzie \\1 to numer części, a \\2 jej treść.
.lc_tex_replace_marks <- function(tex, replacement) {
  repeat {
    out <- gsub("⟦([0-9]+)\\|([^⟦⟧]*)⟧", replacement, tex, perl = TRUE)
    if (identical(out, tex)) return(out)
    tex <- out
  }
}

lc_formula_annotated <- function(tex, notes, colors = NULL,
                                 side = c("below", "right"), above = NULL,
                                 break_eq = FALSE) {
  side <- match.arg(side)
  n <- length(notes)
  stopifnot(all(above %in% seq_len(n)), side == "below" || is.null(above))
  if (is.null(colors)) {
    colors <- c("accent", "niebo", "bursztyn", "szalwia", "wrzos",
                "terakota", "indygo", "kurkuma")[seq_len(n)]
  }
  stopifnot(length(colors) == n, n <= 8)
  color_var <- ifelse(colors == "accent", "var(--upwr-accent)",
                ifelse(colors == "param", "var(--fa-param)",
                       paste0("var(--upwr-cat-", colors, ")")))
  stopifnot(all(colors %in% c("accent", "param") | colors %in% names(upwr_cat)))

  chunks <- if (break_eq && side == "below") .lc_tex_chunks(tex) else list(list(tex = tex, gap = FALSE))
  mark_parts <- function(x) {
    x <- gsub("⟦([0-9]+)\\|(.*?)⟧", "\\\\class{lc-fa-p\\1}{\\2}", x, perl = TRUE)
    stopifnot(!grepl("⟦|⟧", x))
    x
  }
  tex_tag <- if (length(chunks) > 1) {
    # Kawałki stoją bez odstępu między sobą (.noWS): przeglądarka i tak może złamać
    # wiersz między blokami, a odstęp wokół „=” daje sam TeX ({}=). Kawałki od
    # \\qquad do \\qquad tworzą grupę: wiersz łamie się najpierw między grupami,
    # a dopiero gdy grupa się nie mieści, przy „=” w jej środku.
    group_id <- cumsum(vapply(chunks, function(ch) ch$gap, logical(1))) + 1L
    tags$div(class = "lc-fa-tex lc-fa-breakable", lapply(unique(group_id), function(g) {
      tags$span(class = "lc-fa-group", .noWS = c("outside", "inside"),
        lapply(chunks[group_id == g], function(ch) tags$span(class = "lc-fa-chunk", .noWS = "outside",
          paste0("\\(\\displaystyle ", mark_parts(ch$tex), "\\)"))))
    }))
  } else {
    tags$div(class = "lc-fa-tex", paste0("$$", mark_parts(tex), "$$"))
  }

  note_tags <- lapply(seq_len(n), function(k) {
    note <- notes[[k]]
    if (!is.list(note) || inherits(note, "shiny.tag")) note <- list(text = note)
    tags$div(
      class = "lc-fa-note", `data-k` = k,
      style = paste0("--fa-c:", color_var[k]),
      if (!is.null(note$sym)) tags$div(class = "lc-fa-sym", paste0("\\(", note$sym, "\\)")),
      tags$div(class = "lc-fa-text", note$text)
    )
  })

  # withMathJax(): rozdziały trafiają do strony dopiero przy przełączeniu,
  # a jego skrypt zleca złożenie wzorów po wstawieniu.
  withMathJax(tags$div(
    class = paste("lc-formula-box lc-fa", if (side == "right") "lc-fa-right"),
    style = paste0("--fa-", seq_len(n), ":", color_var, collapse = ";"),
    if (length(above)) tags$div(class = "lc-fa-notes lc-fa-above", note_tags[above]),
    tex_tag,
    tags$div(class = "lc-fa-notes", note_tags[setdiff(seq_len(n), above)]),
    tags$svg(class = "lc-fa-links", `aria-hidden` = "true")
  ))
}

# Wzór z objaśnieniami krokowymi: pod wzorem pasek kart, po jednej na krok.
# Kroki: cały wzór → kolejne części (część zakreślona kolorem, reszta wzoru bledsza) →
# „Wszystkie części razem” (wszystkie części w kolorach i lista opisów).
# Na wąskim ekranie karty przesuwa się palcem (przewijanie z przyciąganiem,
# widać brzeg następnej karty); przyciski ‹ ›, kropki i strzałki klawiatury
# działają wszędzie. W druku zostaje tylko karta zbiorcza. Obsługa:
# shared/lc_formula_steps.js, style: .lc-fs w shared_styles.css.
#
# tex: wzór; część k oznaczamy ⟦k|…⟧ (może wystąpić w kilku miejscach
# i stać wewnątrz innej części: ⟦2|(1-⟦3|r⟧)^{n}⟧).
# notes: lista kroków; element to tekst albo list(sym = "TeX", text = "opis").
#   Nagłówek karty to sym albo pierwsze wystąpienie części k we wzorze; krok
#   bez znacznika we wzorze tylko opisuje symbol (wzór się wtedy nie barwi).
# colors: jak w lc_formula_annotated(); domyślnie kolejne kolory palety.
# num: numer wzoru; footer: element pod kartami (np. „W praktyce”); attrs:
# atrybuty pudełka wzoru (np. kotwica szuflady pojęć).
lc_fs_palette <- c("accent", "niebo", "bursztyn", "szalwia", "wrzos", "terakota", "indygo", "kurkuma")

lc_formula_steps <- function(tex, notes, colors = NULL, num = NULL, footer = NULL, attrs = list()) {
  n <- length(notes)
  stopifnot(n >= 1)
  if (is.null(colors)) colors <- rep_len(lc_fs_palette, n)
  stopifnot(length(colors) == n, all(colors %in% c("accent", "param") | colors %in% names(upwr_cat)))
  color_var <- ifelse(colors == "accent", "var(--upwr-accent)",
                ifelse(colors == "param", "var(--fa-param)", paste0("var(--upwr-cat-", colors, ")")))
  notes <- lapply(notes, function(x) if (!is.list(x) || inherits(x, "shiny.tag")) list(text = x) else x)
  fragment <- function(k) {
    m <- regmatches(tex, regexpr(paste0("⟦", k, "\\|((?:[^⟦⟧]|⟦(?1)⟧)*)⟧"), tex, perl = TRUE))
    if (length(m)) .lc_tex_replace_marks(m, "\\2") else NULL
  }
  head_tex <- lapply(seq_len(n), function(k) if (!is.null(notes[[k]]$sym)) notes[[k]]$sym else fragment(k))
  mark <- function(x) {
    x <- .lc_tex_replace_marks(x, "\\\\class{lc-fs-p\\1}{\\2}")
    stopifnot(!grepl("⟦|⟧", x))
    x
  }
  c_style <- function(k) paste0("--fs-c:", color_var[k])
  head_tag <- function(k) if (!is.null(head_tex[[k]]))
    tags$span(class = "lc-fs-sym", paste0("\\(", head_tex[[k]], "\\)"))
  card <- function(k, ...) tags$div(class = "lc-fs-card", `data-k` = k, ...)

  box <- tags$div(
    class = "lc-formula-box lc-formula-numbered lc-fs", `data-n` = n,
    style = paste0("--fs-", seq_len(n), ":", color_var, collapse = ";"),
    tags$div(class = "lc-formula-row",
      tags$div(class = "lc-formula-tex lc-fs-tex", lapply(.lc_tex_chunks(tex), function(ch)
        tags$span(class = paste(c("lc-fs-chunk", if (ch$gap) "is-gap"), collapse = " "),
          paste0("\\(\\displaystyle ", mark(ch$tex), "\\)")))),
      if (!is.null(num)) tags$div(class = "lc-formula-num", paste0("(", num, ")"))),
    tags$div(class = "lc-fs-track", role = "region", tabindex = "0",
      `aria-label` = "Objaśnienie wzoru krok po kroku",
      card(0, tags$div(class = "lc-fs-h", "Cały wzór"), tags$div("Dalej: jego części po kolei.")),
      lapply(seq_len(n), function(k) card(k, style = c_style(k),
        tags$div(class = "lc-fs-h", paste0(k, ". "), head_tag(k)),
        tags$div(notes[[k]]$text))),
      tags$div(class = "lc-fs-card lc-fs-card-all", `data-k` = n + 1,
        tags$div(class = "lc-fs-h", "Wszystkie części razem"),
        tags$ul(lapply(seq_len(n), function(k) tags$li(style = c_style(k),
          head_tag(k), if (!is.null(head_tex[[k]])) " — ", notes[[k]]$text))))),
    tags$div(class = "lc-fs-nav",
      tags$button(type = "button", class = "lc-fs-go", `data-lc-fs-go` = "-1", `aria-label` = "Poprzedni krok",
        "‹"),
      tags$span(class = "lc-fs-dots", lapply(0:(n + 1), function(i)
        tags$button(type = "button", class = "lc-fs-dot", `data-lc-fs-dot` = i,
          `aria-label` = paste0("Krok ", i + 1, " z ", n + 2)))),
      tags$button(type = "button", class = "lc-fs-go", `data-lc-fs-go` = "1", `aria-label` = "Następny krok",
        "›")),
    footer
  )
  if (length(attrs)) box <- do.call(htmltools::tagAppendAttributes, c(list(box), attrs))
  withMathJax(box)
}

# Pojedyncza metryka/statystyka. `color` steruje lewym akcentem.
lc_stat_box <- function(label, value = NULL, ..., caption = NULL,
                        color = upwr_accent) {
  value_parts <- c(if (!is.null(value)) list(value), list(...))
  tags$div(
    class = "lc-stat-box",
    style = paste0("--lc-stat-color:", .lc_css_color(color), ";"),
    tags$div(class = "lc-stat-label", label),
    if (length(value_parts) > 0) tags$div(class = "lc-stat-value", value_parts),
    if (!is.null(caption)) tags$div(class = "lc-stat-caption", caption)
  )
}

# Siatka metryk/statystyk.
lc_stat_grid <- function(..., columns = NULL) {
  style <- if (!is.null(columns)) {
    paste0("--lc-stat-cols:", as.integer(columns), ";")
  } else {
    NULL
  }
  tags$div(class = "lc-stat-grid", style = style, ...)
}

# Dynamiczny feedback/status w renderUI(), np. po kliknięciu quizu.
lc_feedback <- function(..., type = c("info", "ok", "warning", "danger"),
                        style = NULL,
                        live = !is.null(shiny::getDefaultReactiveDomain())) {
  type <- match.arg(type)
  tags$div(
    class = paste("lc-feedback", paste0("lc-feedback-", type)),
    role = if (isTRUE(live)) {
      if (identical(type, "danger")) "alert" else "status"
    },
    `aria-live` = if (isTRUE(live)) {
      if (identical(type, "danger")) "assertive" else "polite"
    },
    style = style,
    ...
  )
}

# Wrapper dla całej siatki treści rozdziału (tekst + prawy margines)
lc_grid <- function(...) {
  tags$div(class = "lc-grid", ...)
}

# Małe utility layoutu dla powtarzalnych układów kontrolek i statusów.
lc_stack <- function(..., gap = c("md", "sm")) {
  gap <- match.arg(gap)
  tags$div(class = paste("lc-stack", paste0("lc-stack-", gap)), ...)
}

lc_inline_row <- function(..., gap = c("md", "sm"), align = c("start", "center")) {
  gap <- match.arg(gap)
  align <- match.arg(align)
  tags$div(
    class = paste("lc-inline-row", paste0("lc-inline-row-", gap), paste0("lc-align-", align)),
    ...
  )
}

lc_center <- function(...) {
  tags$div(class = "lc-center", ...)
}

lc_spacer <- function(size = c("md", "lg")) {
  size <- match.arg(size)
  tags$div(class = paste("lc-spacer", paste0("lc-spacer-", size)))
}

# ============================================================================
# lc_chapter_hero() — okładka rozdziału: kicker + duża cyfra + tytuł + squiggle + lead
# Wypełnia istniejący CSS: .lc-chapter-header / .lc-chapter-hero / .lc-chapter-num
#   / .lc-chapter-title / .lc-chapter-kicker / .lc-chapter-lead
# ============================================================================

lc_chapter_hero <- function(kicker = NULL, num, title, lead = NULL) {
  tags$header(
    class = "lc-chapter-header",
    if (!is.null(kicker) && nchar(kicker) > 0)
      tags$div(class = "lc-chapter-kicker", kicker),
    tags$div(
      class = "lc-chapter-hero",
      tags$div(class = "lc-chapter-num", num),
      tags$h1(class = "lc-chapter-title", title)
    ),
    if (!is.null(lead) && (is.list(lead) || nchar(as.character(lead)) > 0))
      tags$p(class = "lc-chapter-lead", lead)
  )
}

# ============================================================================
# margin_code_note() — callout "W kodzie" z blokiem monospace
# ============================================================================

# Kod z krótkim opisem jako notka z etykietą (dawniej na marginesie).
margin_code_note <- function(code, description = NULL, label = "W kodzie") {
  lc_note(label,
    tags$pre(tags$code(code)),
    if (!is.null(description)) tags$p(description)
  )
}

# ============================================================================
# lc_chapter_next() — przejście „Dalej — 02 · Tytuł” jako blok w treści.
# Klika → session$sendCustomMessage("switchToChapter", target_id) przez JS.
# ============================================================================

lc_chapter_next <- function(num, title, lead = NULL, target_id) {
  tags$a(
    class = "lc-next",
    href  = "#",
    `data-lc-next-target` = target_id,
    # lcGoToChapter() (shared/shared_toc.js) przełącza rozdział przez Shiny
    # albo, na stronie statycznej, bezpośrednio w dokumencie.
    onclick = paste0("event.preventDefault();lcGoToChapter('", target_id, "');"),
    tags$span(class = "lc-next-l", "Dalej"),
    tags$span(class = "lc-next-t",
      tags$span(class = "lc-next-num", num), title
    ),
    if (!is.null(lead) && nchar(lead) > 0)
      tags$span(class = "lc-next-lead", lead)
  )
}

# ============================================================================
# .lc_palette_css() — generuje blok <style> z tokenami --upwr-* pobieranymi
# z shared/palette.R. Wstrzykiwane w tags$head przez lecture_page() po includeCSS.
# Jedno źródło prawdy dla wszystkich kolorów projektu (ggplot + CSS + inline).
#
# Tokeny pochodne (tints/hovers) są wyliczane z palet sekwencyjnych, żeby nie
# duplikować hex-ów w palette.R — paleta ma zostać czysto semantyczna (role),
# a zmienne UI pomocnicze są wariantami tych ról.
# ============================================================================

# Obrazek do żartu trybu zimowego (postać wychylająca się zza krawędzi, winter.js)
# jako zmienna CSS z data-URI. Bez pliku shared/winter_peek.png żartu nie ma.
.lc_winter_peek_css <- function() {
  path <- file.path(shared_root, "winter_peek.png")
  if (!file.exists(path)) return(NULL)
  b64 <- gsub("\\s", "", jsonlite::base64_enc(readBin(path, "raw", file.size(path))))
  tags$style(HTML(sprintf(":root { --lc-winter-peek: url(data:image/png;base64,%s); }", b64)))
}

.lc_palette_css <- function() {
  # Tokeny pochodne — wyliczone z palety sekwencyjnej i kat.
  panel_sunken     <- "#ece6d8"   # ciemniejsza wersja upwr_panel (dla tła wciśniętych elementów UI)
  ink_subtle       <- "#6e665c"   # tekst pomocniczy; kontrast 4,5:1 na jasnym tle
  rule_soft        <- "#e8e1d2"   # jaśniejsza niż upwr_rule (dla miękkich dividerów)
  accent_hover     <- upwr_seq_burgundy[6]   # ciemniejszy burgund na hover
  accent_tint      <- upwr_seq_burgundy[2]   # jasne tło dla callout-uwaga
  alt_tint         <- upwr_seq_gold[2]       # jasne tło dla callout-kod
  sage             <- unname(upwr_cat["szalwia"])
  sage_tint        <- "#dee8de"              # jasne tło dla callout-ok

  css <- sprintf(
    ":root {
  color-scheme: light;
  --upwr-bg:                %s;
  --upwr-panel:             %s;
  --upwr-surface:           #ffffff;
  --upwr-surface-sunken:    %s;
  --upwr-ink:               %s;
  --upwr-ink-soft:          %s;
  --upwr-ink-subtle:        %s;
  --upwr-reference:         %s;
  --upwr-rule:              %s;
  --upwr-rule-soft:         %s;
  --upwr-accent:            %s;
  --upwr-accent-hover:      %s;
  --upwr-accent-tint:       %s;
  --upwr-single-alt:        %s;
  --upwr-single-alt-tint:   %s;
  --upwr-sage:              %s;
  --upwr-sage-tint:         %s;
  --upwr-warning:           #8f5b17;
  --upwr-secondary:         %s;
  --upwr-cat-grafit:        %s;
  --upwr-cat-bursztyn:      %s;
  --upwr-cat-niebo:         %s;
  --upwr-cat-szalwia:       %s;
  --upwr-cat-kurkuma:       %s;
  --upwr-cat-indygo:        %s;
  --upwr-cat-terakota:      %s;
  --upwr-cat-wrzos:         %s;
}

html[data-lc-theme=\"dark\"] {
  color-scheme: dark;
  --upwr-bg:                #161412;
  --upwr-panel:             #201d19;
  --upwr-surface:           #26221d;
  --upwr-surface-sunken:    #1b1815;
  --upwr-ink:               #f7efe4;
  --upwr-ink-soft:          #ded1c2;
  --upwr-ink-subtle:        #9a8f82;
  --upwr-reference:         #aa9d90;
  --upwr-rule:              #4a4238;
  --upwr-rule-soft:         #342f29;
  --upwr-accent:            #d98a99;
  --upwr-accent-hover:      #e3a8b2;
  --upwr-accent-tint:       #3f2028;
  --upwr-single-alt:        #d6b15b;
  --upwr-single-alt-tint:   #3a301d;
  --upwr-sage:              #82bf9c;
  --upwr-sage-tint:         #1f3528;
  --upwr-warning:           #e0b072;
  --upwr-secondary:         #b8c7c4;
  --upwr-cat-grafit:        #b8c7c4;
  --upwr-cat-bursztyn:      #d8a35d;
  --upwr-cat-niebo:         #89b9df;
  --upwr-cat-szalwia:       #82bf9c;
  --upwr-cat-kurkuma:       #d9ca6a;
  --upwr-cat-indygo:        #8aa8dc;
  --upwr-cat-terakota:      #d27a59;
  --upwr-cat-wrzos:         #c89ab9;
}",
    upwr_bg, upwr_panel, panel_sunken,
    upwr_ink, upwr_ink_soft, ink_subtle, upwr_reference,
    upwr_rule, rule_soft,
    upwr_accent, accent_hover, accent_tint,
    upwr_single_alt, alt_tint,
    sage, sage_tint,
    upwr_secondary,
    unname(upwr_cat["grafit"]),   unname(upwr_cat["bursztyn"]),
    unname(upwr_cat["niebo"]),    unname(upwr_cat["szalwia"]),
    unname(upwr_cat["kurkuma"]),  unname(upwr_cat["indygo"]),
    unname(upwr_cat["terakota"]), unname(upwr_cat["wrzos"])
  )
  tags$style(HTML(css))
}

# ============================================================================
# WIDGETY V2 I TABELE V2
# Źródło: handoffy „Widgety v2” i „Tabele v2”. Style obejmują każdy
# figure_panel(); tabele lc_table() działają też w toku tekstu.
# Logika klienta (kroki, wartość suwaka, klikalne komórki) jest w
# shared/lc_widgets.js. Kod tej sekcji jest identyczny we wszystkich kursach.
# ============================================================================

.lc_icon_paths <- list(
  reset   = '<path d="M3 12a9 9 0 1 0 3-6.7"></path><path d="M3 4v5h5"></path>',
  shuffle = '<path d="M21 12a9 9 0 1 1-3-6.7"></path><path d="M21 4v5h-5"></path>',
  prev    = '<path d="M15 6l-6 6 6 6"></path>',
  `next`  = '<path d="M9 6l6 6-6 6"></path>',
  # Oko z przekreśleniem (.lc-icon-slash): przycisk przełączający ukrywa kreskę,
  # gdy jest wciśnięty (aria-pressed="true"), np. „pokaż model”.
  eye     = paste0('<path d="M2 12s3.6-7 10-7 10 7 10 7-3.6 7-10 7S2 12 2 12z"></path>',
                   '<circle cx="12" cy="12" r="3"></circle>',
                   '<path class="lc-icon-slash" d="M4 4l16 16"></path>')
)

lc_icon <- function(name = c("reset", "shuffle", "prev", "next", "eye")) {
  name <- match.arg(name)
  HTML(paste0(
    '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" ',
    'stroke-linecap="round" aria-hidden="true" focusable="false">',
    .lc_icon_paths[[name]], "</svg>"
  ))
}

# Klawisz akcji obsługiwany przez skrypt widgetu.
lc_action <- function(input_id, label = NULL, icon = NULL,
                      variant = c("outline", "solid", "ghost"),
                      aria_label = NULL) {
  variant <- match.arg(variant)
  icon_only <- is.null(label)
  if (icon_only && is.null(aria_label)) {
    stop("Przycisk bez etykiety wymaga aria_label.")
  }
  tags$button(
    id = input_id, type = "button",
    class = paste("action-button lc-action", paste0("is-", variant),
                  if (icon_only) "is-icon"),
    `aria-label` = aria_label, title = if (icon_only) aria_label,
    if (!is.null(icon)) lc_icon(icon),
    if (!is.null(label)) tags$span(label)
  )
}

# Pasek sterowania nad treścią widgetu: elementy zawijają się same.
lc_toolbar <- function(...) {
  tags$div(class = "lc-toolbar", ...)
}

# Grupa w pasku: krótka etykieta nad kontrolką.
lc_group <- function(label = NULL, ..., grow = FALSE) {
  tags$div(class = paste("lc-grp", if (grow) "lc-grow"),
    if (!is.null(label)) tags$span(class = "lc-grp-l", label),
    ...
  )
}

.lc_choices <- function(choices) {
  values <- unname(as.character(choices))
  labels <- names(choices)
  if (is.null(labels)) labels <- values
  labels[!nzchar(labels)] <- values[!nzchar(labels)]
  list(values = values, labels = labels)
}

# Radio z ≤ 4 krótkimi opcjami jako segment. Wartość w input$<id>.
# exclusive_with: id drugiego segmentu, w którym nie można wybrać tej samej
# wartości (np. zmienna w wierszach i kolumnach tabeli krzyżowej).
# toggle = TRUE: wszystkie opcje we wspólnej ramce, wybrana na pełnym tle
# (wybór jednego z 2–4 stanów zamiast listy rozwijanej). toggle = "vertical": opcje
# jedna pod drugą; w lc_toolbar() przełącznik stoi wtedy po lewej, na wysokość
# suwaka i odczytów.
lc_segmented <- function(input_id, label = NULL, choices, selected = NULL,
                         exclusive_with = NULL, toggle = FALSE) {
  ch <- .lc_choices(choices)
  selected <- if (is.null(selected)) ch$values[[1]] else as.character(selected)
  label_id <- paste0(input_id, "-label")
  tags$div(
    id = input_id, class = "lc-grp shiny-input-radiogroup lc-seg-input",
    `data-lc-exclusive` = exclusive_with,
    if (!is.null(label)) tags$span(class = "lc-grp-l", id = label_id, label),
    tags$div(class = paste(c("lc-seg", if (!isFALSE(toggle)) "lc-seg-toggle", if (identical(toggle, "vertical")) "lc-seg-vertical"), collapse = " "), role = "radiogroup",
      `aria-labelledby` = if (!is.null(label)) label_id,
      lapply(seq_along(ch$values), function(i) {
        tags$label(
          tags$input(type = "radio", name = input_id, value = ch$values[[i]],
                     checked = if (identical(ch$values[[i]], selected)) NA),
          ch$labels[[i]]
        )
      })
    )
  )
}

# Lista rozwijana (natywny <select>) w stylu v2. choices jak w selectInput().
lc_select <- function(input_id, choices, selected = NULL, aria_label = NULL) {
  sel <- shiny::selectInput(input_id, label = NULL, choices = choices,
                            selected = selected, selectize = FALSE, width = "100%")
  if (!is.null(aria_label)) {
    sel <- htmltools::tagQuery(sel)$find("select")$addAttrs(`aria-label` = aria_label)$allTags()
  }
  tags$div(class = "lc-select", sel)
}

# Legenda kolorów w HTML: tytuł + próbki. Używana nad wykresem zamiast legendy ggplot.
lc_legend <- function(title, labels, colours) {
  tags$div(class = "lc-legend", role = "list",
    tags$span(class = "lc-legend-t", title),
    lapply(seq_along(labels), function(i) {
      tags$span(class = "lc-legend-i", role = "listitem",
        tags$i(class = "lc-th-swatch", `aria-hidden` = "true",
               style = paste0("--lc-sw:", colours[[i]], ";")),
        labels[[i]])
    })
  )
}

# Grupa akcji jako jeden segment, np. +1 · +10 · +100 · +1000.
# Argumenty: nazwane id = etykieta, np. lc_action_group(ch1_roll_1 = "+1").
lc_action_group <- function(..., label = NULL) {
  actions <- list(...)
  if (is.null(names(actions)) || any(!nzchar(names(actions)))) {
    stop("lc_action_group() wymaga par id = etykieta.")
  }
  lc_group(label,
    tags$div(class = "lc-seg", role = "group", `aria-label` = label,
      lapply(names(actions), function(id) {
        tags$button(id = id, type = "button", class = "action-button",
                    actions[[id]])
      })
    )
  )
}

.lc_decimals <- function(x) {
  s <- format(x, scientific = FALSE, drop0trailing = TRUE)
  if (!grepl("\\.", s)) 0L else nchar(sub("^[^.]*\\.", "", s))
}

# Liczba jako tekst: kropka dziesiętna i zwykły minus (jak w R i jamovi), bez
# końcowych zer. Do podpisów, odczytów i etykiet (bez wypełnienia).
lc_fmt <- function(x, digits = 0, big_mark = "") {
  vapply(x, function(v) {
    if (is.na(v)) return("–")
    s <- formatC(abs(v), format = "f", digits = digits, big.mark = big_mark)
    if (digits > 0) s <- sub("\\.?0+$", "", s)
    neg <- v < 0 && as.numeric(gsub("[^0-9.]", "", s)) != 0
    paste0(if (neg) "-", s)
  }, character(1), USE.NAMES = FALSE)
}

# Natywny suwak także dla scen bez lcSF.
lc_slider <- function(input_id, label, min, max, value, step = 1,
                      digits = NULL, suffix = "") {
  tags$div(class = "lc-grp lc-grow lc-slider",
    tags$label(class = "lc-grp-l", `for` = input_id, label, suffix),
    tags$input(id = input_id, type = "range", min = min, max = max,
               value = value, step = step, `data-digits` = digits))
}

# Odczyt liczby w pasku zamiast lc_stat_box(). Z swatch = TRUE pełni rolę
# legendy serii (wtedy legend.position = "none" w ggplot).
lc_readout <- function(label, value, color = NULL, swatch = FALSE) {
  tags$div(class = "lc-read",
    style = if (!is.null(color)) paste0("--lc-read-color:", .lc_css_color(color), ";"),
    tags$span(class = "lc-read-label",
      if (isTRUE(swatch)) tags$i(class = "lc-read-swatch", `aria-hidden` = "true"),
      label
    ),
    tags$span(class = "lc-read-value", value)
  )
}

# Kontener odczytów, dosunięty do prawej krawędzi paska.
lc_readouts <- function(...) {
  tags$div(class = "lc-reads lc-push", ...)
}

# Jedno zdanie pod wykresem lub tabelą, z kropką statusu.
lc_caption <- function(..., tone = NULL) {
  if (!is.null(tone)) tone <- match.arg(tone, c("ok", "info"))
  tags$div(class = "lc-caption", `data-tone` = tone, tags$div(...))
}

# Dwa wykresy obok siebie od 760 px kontenera, pod sobą na węższym.
# pair = TRUE: obok siebie już od 560 px (para do bezpośredniego porównania).
lc_plots <- function(..., pair = FALSE, triple = FALSE) {
  tags$div(class = paste(c("lc-plots", if (isTRUE(pair)) "is-pair", if (isTRUE(triple)) "is-triple"), collapse = " "), ...)
}

# Ćwiczenie „przypisz karty do pól" — przeciąganie myszą i obsługa klawiatury.
# Logika po stronie klienta jest w lc_dragdrop.js, style w shared_styles.css.
# Do serwera trafia `input[[input_id]]` — lista `kod_pola = id_karty`
# zawierająca wyłącznie pola już wypełnione.
#
#   items  data.frame z kolumnami `id` i `text` (kolejność = kolejność w puli)
#   zones  nazwany wektor `kod = "Etykieta"`
#   colors wektor kolorów równoległy do `zones` (opcjonalny)
#   item_colors wektor kolorów równoległy do wierszy `items` (opcjonalny);
#          karta dostaje kolorowy pasek i lekkie tło, także po upuszczeniu
lc_drop_match <- function(input_id, items, zones, colors = NULL,
                          item_colors = NULL,
                          hint = paste(
                            "Przeciągnij kartę do właściwego pola.",
                            "Bez myszy: Enter podnosi kartę, strzałki wybierają pole,",
                            "Enter upuszcza, Escape anuluje, Delete odsyła kartę do puli."
                          ),
                          reset_label = "Zacznij od nowa",
                          actions = NULL, class = NULL) {
  stopifnot(all(c("id", "text") %in% names(items)), length(zones) > 0)
  if (is.null(colors)) colors <- rep(upwr_accent, length(zones))
  stopifnot(length(colors) == length(zones))
  stopifnot(is.null(item_colors) || length(item_colors) == nrow(items))

  cards <- lapply(seq_len(nrow(items)), function(i) {
    tags$div(
      class = "lc-dm-card",
      draggable = "true",
      tabindex = "0",
      role = "button",
      `aria-pressed` = "false",
      `data-lc-dm-item` = items$id[[i]],
      `data-lc-dm-order` = i,
      style = if (!is.null(item_colors))
        paste0("--lc-dm-item-color:", .lc_css_color(item_colors[[i]]), ";"),
      items$text[[i]]
    )
  })

  fields <- lapply(seq_along(zones), function(i) {
    tags$div(
      class = "lc-dm-zone",
      style = paste0("--lc-dm-color:", .lc_css_color(colors[[i]]), ";"),
      `data-lc-dm-zone` = names(zones)[[i]],
      tags$div(class = "lc-dm-zone-label", unname(zones)[[i]]),
      tags$div(class = "lc-dm-slot")
    )
  })

  tags$div(
    class = paste(c("lc-dm", class), collapse = " "),
    `data-lc-dm-input` = input_id,
    tags$p(class = "lc-dm-hint", hint),
    tags$div(class = "lc-dm-pool", cards),
    tags$div(class = "lc-dm-zones", fields),
    tags$div(class = "lc-dm-status", role = "status", `aria-live` = "polite"),
    tags$div(class = "lc-dm-actions",
      tags$button(
        type = "button",
        class = "lc-action is-outline lc-dm-reset",
        `data-lc-dm-reset` = "true",
        reset_label
      ),
      actions
    )
  )
}

# Pusty stan wykresu lub tabeli: tekst w przerywanej ramce.
lc_empty <- function(text) {
  tags$div(class = "lc-tbl-empty", text)
}

lc_table_empty <- lc_empty

# Widget bez wykresu: etykieta, pasek długości, wartość.
# rows: lista list(label, kicker = NULL, value, share = 0..1, ok = NA, color = NULL).
lc_compare_rows <- function(rows) {
  tags$div(class = "lc-cmp",
    lapply(rows, function(r) {
      state <- if (isTRUE(r$ok)) "is-ok" else if (isFALSE(r$ok)) "is-bad"
      share <- max(0, min(1, as.numeric(r$share)))
      tags$div(class = paste("lc-cmp-row", state),
        style = if (!is.null(r$color)) paste0("--lc-cmp-color:", .lc_css_color(r$color), ";"),
        tags$div(class = "lc-cmp-label",
          if (!is.null(r$kicker)) tags$em(r$kicker), r$label),
        tags$div(class = "lc-cmp-bar", `aria-hidden` = "true",
          tags$i(style = sprintf("width:%.1f%%;", 100 * share))),
        tags$div(class = "lc-cmp-value", r$value)
      )
    })
  )
}

# Nawigacja kroków demonstracji. Wartość input$<id>: numer kroku (0 = start).
# Nie da się cofnąć poniżej kroku `start` (start = 1: bez pustego stanu).
# Stan trzyma klient (shared/lc_widgets.js).
lc_step_nav <- function(input_id, steps, start = 0L,
                        start_label = "Zacznij", next_label = "Dalej") {
  tags$div(
    id = input_id, class = "lc-step-nav lc-push",
    `data-lc-steps` = length(steps), `data-step` = as.integer(start),
    `data-lc-min` = as.integer(start),
    `data-start-label` = start_label, `data-next-label` = next_label,
    tags$button(type = "button", class = "lc-action is-ghost is-icon",
      `data-lc-step` = "prev", `aria-label` = "Poprzedni krok",
      title = "Poprzedni krok", lc_icon("prev")),
    tags$div(class = "lc-step-dots",
      lapply(seq_along(steps), function(i) {
        tags$button(type = "button", class = "lc-step-dot",
          `data-lc-step-to` = i,
          `aria-label` = paste0("Krok ", i, ": ", steps[[i]]))
      })
    ),
    tags$button(type = "button", class = "lc-action is-solid",
      `data-lc-step` = "next",
      tags$span(if (start == 0) start_label else next_label), lc_icon("next"))
  )
}

# Opis bieżącego kroku: znacznik, opcjonalny tytuł i treść.
lc_step_text <- function(kicker, ..., title = NULL) {
  tags$div(class = "lc-step-text", `aria-live` = "polite",
    tags$div(class = "lc-step-kicker", kicker),
    if (!is.null(title)) tags$div(class = "lc-step-title", title),
    tags$div(class = "lc-step-body", ...)
  )
}

# --- Tabele v2 --------------------------------------------------------------

# Liczba w komórce tabeli: format lc_fmt() plus niewidoczne wypełnienie
# brakujących cyfr, żeby kropki dziesiętne stały w jednej linii. Zwraca HTML jako tekst.
# int_width: liczba znaków części całkowitej, do której dopełniamy z lewej.
# Dzięki temu cyfry stoją w jednej linii także w kolumnie wyśrodkowanej.
lc_num <- function(x, digits = 0, big_mark = "", int_width = NULL) {
  pad_span <- function(p) paste0('<span class="lc-pad" aria-hidden="true">', p, "</span>")
  vapply(x, function(v) {
    if (is.na(v)) return("–")
    full <- formatC(abs(v), format = "f", digits = digits, big.mark = big_mark)
    shown <- lc_fmt(v, digits, big_mark)
    lead <- ""
    if (!is.null(int_width)) {
      missing_int <- int_width - nchar(sub("\\..*$", "", shown))
      if (missing_int > 0) lead <- pad_span(strrep("0", missing_int))
    }
    if (digits == 0) return(paste0(lead, shown))
    full_frac <- sub("^[^.]*\\.", "", full)
    shown_frac <- if (grepl(".", shown, fixed = TRUE)) sub("^[^.]*\\.", "", shown) else ""
    pad <- paste0(if (!nzchar(shown_frac)) ".",
                  strrep("0", nchar(full_frac) - nchar(shown_frac)))
    paste0(lead, shown, if (nzchar(pad)) pad_span(pad))
  }, character(1), USE.NAMES = FALSE)
}

# Najdłuższa część całkowita w kolumnie liczbowej (dla lc_num(int_width =)).
.lc_int_width <- function(x, digits = 0, big_mark = "") {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (!length(x)) return(NULL)
  max(nchar(sub("\\..*$", "", lc_fmt(x, digits, big_mark))))
}

# Wartość p: „< 0.001” poniżej progu, inaczej 3 miejsca. Zwraca HTML jako tekst.
lc_pval <- function(p) {
  out <- lc_num(p, 3)
  out[!is.na(p) & p < 0.001] <- "&lt; 0.001"
  out
}

# Deklaracja kolumny tabeli.
# type: "row" (nagłówek wiersza), "num" (liczba), "text".
# short + desc trafiają do widocznej legendy skrótów nad tabelą.
# sub: druga linia nagłówka (np. typ zmiennej).
# digits i suffix (jednostka, np. " cm", "%") mogą być wektorami — osobno dla
# każdego wiersza; krótsze sufiksy i ułamki dopełnia niewidoczny lc-pad, więc
# kropki dziesiętne stoją w jednej linii.
lc_col <- function(key, label, type = c("num", "text", "row"), digits = 0,
                   short = NULL, desc = NULL, width = NULL, class = NULL,
                   sub = NULL, suffix = NULL) {
  structure(
    list(key = key, label = label, type = match.arg(type), digits = digits,
         short = short, desc = desc, width = width, class = class, sub = sub,
         suffix = suffix),
    class = "lc_col"
  )
}

.lc_auto_cols <- function(df) {
  lapply(seq_along(df), function(i) {
    key <- names(df)[i]
    type <- if (i == 1) "row" else if (is.numeric(df[[i]])) "num" else "text"
    lc_col(key, key, type)
  })
}

.lc_cell_content <- function(col, value, i = NULL) {
  if (is.list(value)) value <- value[[1]]
  if (inherits(value, c("shiny.tag", "shiny.tag.list", "html"))) return(value)
  if (is.null(value) || (length(value) == 1 && is.na(value))) {
    return(if (identical(col$type, "num")) HTML("–") else "")
  }
  if (is.numeric(value)) {
    pick <- function(x) if (length(x) > 1 && !is.null(i)) x[[i]] else x[[1]]
    pad <- function(p) paste0('<span class="lc-pad" aria-hidden="true">', p, "</span>")
    d <- pick(col$digits)
    out <- lc_num(value, d, int_width = col$int_width)
    max_d <- max(col$digits)
    # Dopełnienie za jednostką: kropki stoją w jednej linii, a jednostka
    # przylega do liczby.
    gap <- strrep("0", max_d - d)
    if (d == 0 && max_d > 0) gap <- paste0(".", gap)
    if (!is.null(col$suffix)) {
      sfx <- pick(col$suffix)
      out <- paste0(out, htmltools::htmlEscape(sfx))
      gap <- paste0(gap, strrep("0", max(nchar(col$suffix)) - nchar(sfx)))
    }
    if (nzchar(gap)) out <- paste0(out, pad(gap))
    return(HTML(out))
  }
  # W kolumnie liczbowej tekst to gotowy wynik lc_num() / lc_pval().
  if (identical(col$type, "num")) return(HTML(as.character(value)))
  as.character(value)
}

.lc_col_header <- function(col) {
  label <- if (!is.null(col$short)) tags$abbr(title = col$label, col$short) else col$label
  list(label, if (!is.null(col$sub)) tags$span(class = "lc-th-sub", col$sub))
}

.lc_classes <- function(...) {
  x <- unlist(list(...), use.names = FALSE)
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x)) paste(x, collapse = " ")
}

.lc_cell_class <- function(cell_class, key, i) {
  if (is.null(cell_class) || is.null(cell_class[[key]])) return(NULL)
  v <- cell_class[[key]]
  if (length(v) == 1) v else v[[i]]
}

# Sam element <table class="lc-tbl">; lc_table() dokłada blok, legendę
# i przewijanie.
.lc_table_tag <- function(df, cols, foot = NULL, caption = NULL, number = NULL,
                          class = NULL, row_class = NULL, cell_class = NULL,
                          colgroup = FALSE, roles = FALSE) {
  role <- function(r) if (roles) r
  n <- nrow(df)
  cols <- lapply(cols, function(col) {
    if (identical(col$type, "num") && is.null(col$int_width)) {
      vals <- c(if (is.numeric(df[[col$key]])) df[[col$key]],
                if (!is.null(foot) && is.numeric(foot[[col$key]])) foot[[col$key]])
      col$int_width <- .lc_int_width(vals, max(col$digits))
    }
    col
  })
  is_num <- function(col) identical(col$type, "num")
  head_cells <- lapply(cols, function(col) {
    tags$th(scope = "col", role = role("columnheader"),
      class = .lc_classes(if (is_num(col)) "n", col$class),
      .lc_col_header(col))
  })
  make_row <- function(values, i = NULL, tr_class = NULL) {
    tags$tr(role = role("row"), class = tr_class,
      lapply(cols, function(col) {
        cls <- .lc_classes(if (is_num(col)) "n", col$class,
                           if (!is.null(i)) .lc_cell_class(cell_class, col$key, i))
        content <- .lc_cell_content(col, values[[col$key]], i)
        if (identical(col$type, "row")) {
          tags$th(scope = "row", role = role("rowheader"), class = cls, content)
        } else {
          # Etykieta może być tagiem (np. indeks dolny); w atrybucie sam tekst.
          tags$td(role = role("cell"), class = cls,
                  `data-label` = if (is.character(col$label)) col$label
                    else gsub("<[^>]+>", "", as.character(col$label)), content)
        }
      })
    )
  }
  body_rows <- lapply(seq_len(n), function(i) {
    make_row(lapply(df, function(column) column[i]), i,
             if (!is.null(row_class)) .lc_classes(row_class[[i]]))
  })
  tags$table(
    class = .lc_classes("lc-tbl", class), role = role("table"),
    if (!is.null(caption) || !is.null(number)) tags$caption(
      if (!is.null(number)) tags$span(class = "lc-tbl-num", number), caption
    ),
    if (isTRUE(colgroup)) tags$colgroup(lapply(cols, function(col) {
      tags$col(style = if (!is.null(col$width)) paste0("width:", col$width, ";"))
    })),
    tags$thead(role = role("rowgroup"), tags$tr(role = role("row"), head_cells)),
    tags$tbody(role = role("rowgroup"), body_rows),
    if (!is.null(foot)) tags$tfoot(role = role("rowgroup"), make_row(as.list(foot)))
  )
}

# Legenda skrótów z kolumn, które mają short i desc.
lc_table_key <- function(cols, class = NULL) {
  keyed <- Filter(function(col) !is.null(col$short) && !is.null(col$desc), cols)
  if (!length(keyed)) return(NULL)
  tags$div(class = .lc_classes("lc-tbl-key", class),
    lapply(keyed, function(col) tags$span(tags$b(col$short), col$desc))
  )
}

.lc_scroll <- function(x, label) {
  tags$div(class = "lc-tbl-scroll", tabindex = "0", role = "region",
           `aria-label` = label, x)
}

# Tabela v2. Komórki liczbowe formatuje lc_num(); kolumny tekstowe mogą
# zawierać tagi (kolumna-lista). foot: nazwana lista lub 1-wierszowy df.
# narrow: zachowanie tabeli tekstowej na wąskim kontenerze.
# fit = TRUE: tabela liczbowa nie rozciąga się na pełną szerokość.
# cell_class: nazwana lista klucz kolumny → wektor klas (is-target, is-best…).
# page_size: stronicowanie w przeglądarce (w HTML są wszystkie wiersze, widoczna
# strona `page`); przyciski obsługuje shared/lc_widgets.js.
lc_table <- function(df, cols = NULL, foot = NULL, caption = NULL, number = NULL,
                     narrow = c("none", "cards", "stack-last"), fit = NULL,
                     row_class = NULL, cell_class = NULL, key = TRUE,
                     scroll = FALSE, sticky_first = FALSE, label = NULL,
                     prose = FALSE, colgroup = FALSE, lead = NULL, note = NULL,
                     page_size = NULL, page = 1) {
  narrow <- match.arg(narrow)
  if (is.null(cols)) cols <- .lc_auto_cols(df)
  pager <- NULL
  total <- nrow(df)
  if (!is.null(page_size) && total > page_size) {
    # Szerokości cyfr z całego zbioru, żeby wyrównanie nie skakało między stronami.
    cols <- lapply(cols, function(col) {
      if (identical(col$type, "num") && is.numeric(df[[col$key]])) {
        col$int_width <- .lc_int_width(c(df[[col$key]],
          if (!is.null(foot) && is.numeric(foot[[col$key]])) foot[[col$key]]), max(col$digits))
      }
      col
    })
    n_pages <- ceiling(total / page_size)
    page <- max(1L, min(n_pages, as.integer(page %||% 1L)))
    rows <- ((page - 1) * page_size + 1):min(total, page * page_size)
    paged_out <- ifelse(seq_len(total) %in% rows, NA_character_, "is-paged-out")
    row_class <- if (is.null(row_class)) paged_out else
      ifelse(is.na(paged_out), row_class, paste(row_class, paged_out))
    pager <- .lc_pager(page, n_pages, min(rows), max(rows), total, page_size)
  }
  types <- vapply(cols, `[[`, character(1), "type")
  if (is.null(fit)) fit <- narrow == "none" && any(types == "num")
  text_table <- narrow != "none" || !any(types == "num")
  table_class <- .lc_classes(
    if (isTRUE(fit)) "is-fit",
    if (text_table) "is-text",
    if (narrow == "cards") "is-cards",
    if (narrow == "stack-last") "is-stack-last",
    if (isTRUE(sticky_first)) c("is-sticky-first", "is-data")
  )
  tbl <- .lc_table_tag(df, cols, foot = foot, caption = caption, number = number,
                       class = table_class, row_class = row_class,
                       cell_class = cell_class, colgroup = colgroup,
                       roles = narrow != "none")
  if (isTRUE(scroll)) tbl <- .lc_scroll(tbl, label %||% caption %||% "Tabela")
  tags$div(class = .lc_classes("lc-tbl-block", if (isTRUE(prose)) "lc-tbl-prose"),
    if (!is.null(lead)) tags$p(class = "lc-tbl-lead", lead),
    if (isTRUE(key)) lc_table_key(cols),
    tbl,
    pager,
    if (!is.null(note)) tags$div(class = "lc-tbl-note", note)
  )
}

# Pasek stronicowania pod tabelą. Logika przycisków: shared/lc_widgets.js.
.lc_pager <- function(page, n_pages, from, to, total, page_size) {
  nav_button <- function(to_page, label, icon, disabled) {
    tags$button(type = "button", class = "lc-action is-ghost is-icon",
      `data-lc-page-to` = to_page, `aria-label` = label, title = label,
      disabled = if (disabled) NA, lc_icon(icon))
  }
  tags$div(class = "lc-pager",
    `data-lc-page-size` = page_size, `data-lc-total` = total,
    tags$span(class = "lc-pager-info", `aria-live` = "polite",
      `data-lc-page-range` = NA, sprintf("Wiersze %d–%d z %d", from, to, total)),
    tags$div(class = "lc-pager-nav",
      nav_button(page - 1, "Poprzednia strona", "prev", page <= 1),
      tags$span(class = "lc-pager-info", `data-lc-page-label` = NA,
                sprintf("%d / %d", page, n_pages)),
      nav_button(page + 1, "Następna strona", "next", page >= n_pages)
    )
  )
}

# Układ F. Wartości osi X odpowiadają kolejnym wierszom tabeli.
lc_linked_views <- function(table, chart, x, hint = "Wybierz wiersz lub słupek, aby zobaczyć powiązanie.") {
  stopifnot(is.numeric(x), length(x) > 0L, all(is.finite(x)))
  tags$div(class = "lc-linked", `data-lc-values` = paste(x, collapse = ","),
    tags$div(class = "lc-linked-table", table),
    tags$div(class = "lc-linked-chart", chart),
    tags$div(class = "lc-linked-hint", hint))
}

# Jedna szeroka tabela, a na wąskim kontenerze (< 34em) kilka węższych
# z powtórzoną kolumną wierszy. groups: lista wektorów kluczy kolumn.
# Kolumna typu "row" jest dokładana do każdej grupy. foot trafia do grup,
# w których ma niepuste wartości.
lc_table_split <- function(df, cols, groups, foot = NULL, label = "Tabela",
                           cell_class = NULL, key = TRUE, lead = NULL) {
  keys <- vapply(cols, `[[`, character(1), "key")
  row_cols <- cols[vapply(cols, function(col) identical(col$type, "row"), logical(1))]
  group_tables <- lapply(groups, function(g) {
    gcols <- c(row_cols, cols[match(g, keys)])
    gfoot <- NULL
    if (!is.null(foot)) {
      vals <- unlist(foot[g], use.names = FALSE)
      if (any(!is.na(vals) & nzchar(as.character(vals)))) gfoot <- foot
    }
    .lc_table_tag(df, gcols, foot = gfoot, class = "is-fit", cell_class = cell_class)
  })
  tags$div(class = "lc-tbl-block",
    if (!is.null(lead)) tags$p(class = "lc-tbl-lead", lead),
    if (isTRUE(key)) lc_table_key(cols),
    tags$div(class = "lc-tbl-v-wide",
      .lc_scroll(.lc_table_tag(df, cols, foot = foot, class = "is-fit",
                               cell_class = cell_class), label)),
    tags$div(class = "lc-tbl-v-narrow", group_tables)
  )
}

# Podgląd pierwszych n obserwacji: kolumna numeru i wybrane kolumny,
# rozłożone na `split` tabel obok siebie (na wąskim jedna pod drugą).
lc_table_preview <- function(df, n = 20, split = 2, cols = NULL, total = nrow(df)) {
  shown <- utils::head(df, n)
  shown <- cbind(data.frame(Nr = seq_len(nrow(shown))), shown)
  if (is.null(cols)) cols <- lapply(names(df), function(k) {
    lc_col(k, k, if (is.numeric(df[[k]])) "num" else "text")
  })
  cols <- c(list(lc_col("Nr", "Nr", "row", class = "n")), cols)
  parts <- split(seq_len(nrow(shown)), ceiling(seq_len(nrow(shown)) /
                 ceiling(nrow(shown) / split)))
  tags$div(class = "lc-tbl-block",
    tags$div(class = "lc-tbl-pair",
      lapply(parts, function(idx) {
        .lc_table_tag(shown[idx, , drop = FALSE], cols, class = "is-fit")
      })
    ),
    tags$div(class = "lc-tbl-note",
             sprintf("Pierwsze %d z %d obserwacji", nrow(shown), total))
  )
}

# Tabela krzyżowa z sumami brzegowymi. measure: "n", "row" (% wierszowe),
# "col" (% kolumnowe). target = c(i, j): komórka opisana w tekście.
# short_labels: krótkie etykiety kolumn na wąskim kontenerze.
# cell_tags: macierz etykiet znaczeniowych komórek (np. „trafienie”).
# col_colours: kolory kategorii kolumn (próbka w nagłówku zamiast legendy wykresu).
# big_mark: separator tysięcy liczebności, np. " " (10 000).
lc_crosstab <- function(tab, measure = c("n", "row", "col"), target = NULL,
                        row_name = "", col_name = "", short_labels = NULL,
                        cell_tags = NULL, digits = 1,
                        lead = TRUE, label = "Tabela krzyżowa", col_colours = NULL,
                        big_mark = "") {
  measure <- match.arg(measure)
  tab <- as.matrix(tab)
  storage.mode(tab) <- "double"
  rows <- rownames(tab)
  cols <- colnames(tab)
  row_tot <- rowSums(tab)
  col_tot <- colSums(tab)
  total <- sum(tab)
  value <- switch(measure,
    n = tab,
    row = sweep(tab, 1, row_tot, "/") * 100,
    col = sweep(tab, 2, col_tot, "/") * 100
  )
  value_digits <- if (measure == "n") 0 else digits
  right <- switch(measure, n = row_tot, row = rep(100, length(rows)),
                  col = row_tot / total * 100)
  bottom <- switch(measure, n = col_tot, col = rep(100, length(cols)),
                   row = col_tot / total * 100)
  grand <- if (measure == "n") total else 100
  col_width <- vapply(seq_along(cols), function(j) {
    .lc_int_width(c(value[, j], bottom[j]), value_digits, big_mark)
  }, numeric(1))
  right_width <- .lc_int_width(c(right, grand), value_digits, big_mark)
  is_target <- function(i, j) !is.null(target) && target[1] == i && target[2] == j
  is_base_row <- function(i) measure == "row" && !is.null(target) && target[1] == i
  is_base_col <- function(j) measure == "col" && !is.null(target) && target[2] == j
  has_short <- !is.null(short_labels) && any(short_labels != cols)
  col_label <- function(j) {
    swatch <- if (!is.null(col_colours)) {
      tags$i(class = "lc-th-swatch", `aria-hidden` = "true",
             style = paste0("--lc-sw:", col_colours[[j]], ";"))
    }
    if (!has_short) return(tagList(swatch, cols[j]))
    tagList(swatch, tags$span(class = "lc-l-full", cols[j]),
            tags$span(class = "lc-l-short", `aria-hidden` = "true", short_labels[j]))
  }
  cell <- function(i, j) {
    shown <- HTML(lc_num(value[i, j], value_digits, big_mark, int_width = col_width[j]))
    content <- tagList(
      if (!is.null(cell_tags)) tags$span(class = "lc-cell-tag", cell_tags[i, j]),
      shown
    )
    tags$td(
      class = .lc_classes("n", if (is_target(i, j)) "is-target"
                          else if (is_base_row(i) || is_base_col(j)) "is-base"),
      `data-label` = cols[j], content)
  }
  row_total <- function(i) {
    v <- lc_num(right[i], value_digits, big_mark, int_width = right_width)
    tags$td(class = .lc_classes("n is-total", if (measure == "row") "is-base-val",
                                if (is_base_row(i)) "is-base"), HTML(v))
  }
  col_total <- function(j) {
    v <- lc_num(bottom[j], value_digits, big_mark, int_width = col_width[j])
    tags$td(class = .lc_classes("n", if (measure == "col") "is-base-val",
                                if (is_base_col(j)) "is-base"), HTML(v))
  }
  tbl <- tags$table(class = "lc-tbl is-fit",
    tags$thead(
      tags$tr(
        tags$th(scope = "col", rowspan = 2, class = "lc-tbl-corner", row_name),
        tags$th(scope = "colgroup", colspan = length(cols), class = "lc-tbl-span", col_name),
        tags$th(scope = "col", rowspan = 2, class = "n is-total", "Razem")
      ),
      tags$tr(lapply(seq_along(cols), function(j) {
        tags$th(scope = "col", class = .lc_classes("n", if (is_base_col(j)) "is-base"),
                col_label(j))
      }))
    ),
    tags$tbody(lapply(seq_along(rows), function(i) {
      tags$tr(
        tags$th(scope = "row", class = if (is_base_row(i)) "is-base", rows[i]),
        lapply(seq_along(cols), function(j) cell(i, j)),
        row_total(i)
      )
    })),
    tags$tfoot(tags$tr(
      tags$th(scope = "row", "Razem"),
      lapply(seq_along(cols), col_total),
      tags$td(class = "n is-total", HTML(lc_num(grand, value_digits, big_mark, int_width = right_width)))
    ))
  )
  lead_tag <- if (isTRUE(lead)) tags$p(class = "lc-tbl-lead", switch(measure,
    n = paste0("Liczebności, N = ", lc_fmt(total), "."),
    row = tagList(tags$b("% wierszowe:"), " każdy wiersz sumuje się do 100."),
    col = tagList(tags$b("% kolumnowe:"), " każda kolumna sumuje się do 100.")
  ))
  short_key <- if (has_short) tags$div(class = "lc-tbl-key is-short-key",
    lapply(seq_along(cols), function(j) tags$span(tags$b(short_labels[j]), cols[j])))
  tags$div(class = "lc-tbl-block", lead_tag, short_key, .lc_scroll(tbl, label))
}

# --- Bloki treści v2 ---------------------------------------------------------
# Źródło: handoff „Bloki v2”. Hierarchię niesie typografia: tło mają tylko
# widgety (figure_panel) i pułapki (lc_warn). Margines boczny nie istnieje;
# dawne margin_callout() / inline_callout() renderują się jako lc_note().

# Notka z etykietą nad treścią (Zasada, Uwaga, Przykład, Jak czytać…).
# rule = TRUE tylko dla „Zasady”: najwyżej jedna na sekcję.
# title: pogrubiony tytuł nad treścią (np. termin definicji, tytuł przykładu).
# kind: "def" — definicja w ramce z plakietką, jak scena; "try" — zadanie przed
# widgetem, pod zieloną kreską; "note" — notka w tekście, pod cienką kreską.
lc_note <- function(label, ..., rule = FALSE, title = NULL, kind = c("note", "def", "try")) {
  kind <- match.arg(kind)
  tags$div(class = .lc_classes("lc-note", if (isTRUE(rule)) "lc-note-rule",
                               if (kind != "note") paste0("lc-note-", kind)),
    tags$div(class = "lc-note-l", label),
    tags$div(class = "lc-note-b",
      if (!is.null(title)) tags$div(class = "lc-note-t", title),
      ...
    )
  )
}

# Lista w tekście ma dwa warianty; wybór przy każdej liście osobno
# (shared/DESIGN_CONTRACT.md, „Listy w tekście”).
# lc_list(): punkty na jasnym tle. Każdy argument to jeden punkt.
# ordered = TRUE: numery, gdy tekst się do nich odwołuje.
lc_list <- function(..., ordered = FALSE) {
  tag <- if (isTRUE(ordered)) tags$ol else tags$ul
  tag(class = "lc-list", lapply(list(...), tags$li))
}

# lc_columns(): od dwóch do czterech równorzędnych pojęć obok siebie, na jednym
# tle, rozdzielone kreską. Każdy argument: list(symbol, name, text, formula, note);
# wymagane jest tylko `name`. symbol i formula to zapis dla lc_im().
lc_columns <- function(...) {
  items <- list(...)
  stopifnot(length(items) >= 2L, length(items) <= 4L,
            all(vapply(items, function(x) !is.null(x$name), TRUE)))
  tags$ul(class = "lc-columns", style = paste0("--n:", length(items)),
    lapply(items, function(x) tags$li(class = "lc-no-math",
      tags$div(class = "lc-columns-h",
        if (!is.null(x$symbol)) tags$div(class = "lc-columns-s", lc_im(x$symbol)),
        tags$div(class = "lc-columns-n", x$name)),
      tags$div(class = "lc-columns-t", x$text),
      tags$div(class = "lc-columns-f",
        if (!is.null(x$formula)) tags$div(lc_im(x$formula)),
        x$note))))
}

# ============================================================================
# Szuflada pojęć (shared/lc_drawer.js)
# ============================================================================
# Panel z krótkimi kartami pojęć i wzorów, które już padły na wykładzie. Karta
# pojawia się, gdy czytelnik dojdzie do miejsca wprowadzenia (kotwicy
# `data-lc-anchor`); widać to, co padło do bieżącego miejsca czytania. Wzory
# numerowane zbiera JS sam (atrybuty `data-lc-formula` i `data-lc-tex`,
# np. z risk_formula()); pojęcia opisuje wykład listą lc_term().
#
# lc_term(): id — klucz dla lc_term_ref(); name — nazwa pojęcia; at — kotwica
# miejsca wprowadzenia ("def-7.2", "wzor-7.4", id sekcji z lc_h2() albo id
# z lc_anchor()); def —
# definicja w jednym, dwóch zdaniach (TeX inline \\( \\) dozwolony); symbol —
# TeX symbolu w nagłówku karty; tex — opcjonalny wzór pokazywany pod definicją.
lc_term <- function(id, name, at, def, symbol = NULL, tex = NULL) {
  stopifnot(is.character(id), length(id) == 1L, nzchar(id),
            is.character(at), length(at) == 1L, nzchar(at))
  list(id = id, name = name, at = at, def = def, symbol = symbol, tex = tex)
}

# Źródło szuflady w treści strony. formulas: nazwany wektor numer -> krótki
# podpis karty wzoru, np. c("7.4" = "Hazard"); wzory bez podpisu też trafiają
# do szuflady, tylko bez nazwy. Treść kart jest zwykłym HTML-em w dokumencie,
# żeby build statyczny złożył jej wzory razem z resztą strony (na stronie nie
# ma MathJaxa); JS przenosi ją potem do szuflady. Karty wzorów JS klonuje
# z już złożonych wzorów w tekście.
lc_drawer <- function(terms, formulas = NULL) {
  ids <- vapply(terms, `[[`, character(1), "id")
  if (anyDuplicated(ids)) {
    stop("Powtórzone id pojęć w szufladzie: ", paste(unique(ids[duplicated(ids)]), collapse = ", "))
  }
  json <- jsonlite::toJSON(as.list(formulas %||% list()), auto_unbox = TRUE)
  tags$div(
    id = "lc-drawer-data", class = "lc-drawer-src", `data-lc-noref` = NA,
    `aria-hidden` = "true",
    tags$script(type = "application/json", class = "lc-drawer-formulas",
                HTML(gsub("</", "<\\/", json, fixed = TRUE))),
    lapply(terms, function(t) {
      tags$div(
        class = "lc-dterm", `data-id` = t$id, `data-at` = t$at, `data-name` = t$name,
        if (!is.null(t$symbol)) tags$span(class = "lc-dcard-sym", paste0("\\(", t$symbol, "\\)")),
        tags$div(class = "lc-dcard-def", t$def),
        if (!is.null(t$tex)) tags$div(class = "lc-dcard-tex", paste0("$$", t$tex, "$$"))
      )
    })
  )
}

# Kotwica wprowadzenia pojęcia w miejscu bez numerowanej definicji ani wzoru.
lc_anchor <- function(id) {
  tags$span(class = "lc-anchor", `data-lc-anchor` = id)
}

# Klikalne odwołanie do karty pojęcia w tekście, np. w treści zadania.
lc_term_ref <- function(id, label) {
  tags$button(type = "button", class = "lc-ref lc-ref-term",
              `data-lc-ref` = paste0("term:", id), label, .noWS = "outside")
}

# Pułapka: błąd, który student realnie popełnia. Najwyżej jedna na sekcję.
lc_warn <- function(label, ...) {
  tags$div(class = "lc-warn", role = "note",
    tags$div(class = "lc-warn-l", label),
    tags$div(class = "lc-warn-b", ...)
  )
}

# Treść zwinięta: tylko rozwiązania, odpowiedzi i opcjonalne rozwinięcia
# (np. „Chcesz więcej matematyki?”, „Skąd to się bierze”). Notki się nie zwijają.
lc_more <- function(label, ..., open = FALSE) {
  tags$details(class = "lc-more", open = if (isTRUE(open)) NA,
    tags$summary(class = "lc-more-l", label),
    tags$div(class = "lc-more-b", ...)
  )
}

# Podsumowanie sekcji: każdy argument w ... to jeden numerowany punkt.
lc_recap <- function(..., label = "Najważniejsze do zapamiętania") {
  tags$div(class = "lc-recap",
    tags$div(class = "lc-recap-l", label),
    tags$ol(lapply(list(...), tags$li))
  )
}

# Śledzona zmienna w jednej linii. stats: nazwany wektor sformatowanych liczb,
# np. c("x̄" = lc_fmt(171.14, 2), Me = lc_fmt(170.65, 2)).
lc_tracker <- function(label, stats, kicker = "Śledzisz") {
  tags$div(class = "lc-tracker", role = "status",
    tags$span(class = "lc-tracker-l", kicker),
    tags$span(class = "lc-tracker-v", label),
    tags$dl(Map(function(k, v) tags$div(tags$dt(k), tags$dd(v)),
                names(stats), unname(stats)))
  )
}

# Spis przykładów. items: list(list(code = "B1", title = "…", target = "id-sekcji")).
lc_index <- function(items) {
  tags$ul(class = "lc-index", lapply(items, function(it) {
    tags$li(tags$a(href = paste0("#", it$target),
      tags$span(class = "lc-index-c", it$code),
      tags$span(it$title),
      tags$span(class = "lc-index-go", `aria-hidden` = "true", "→")
    ))
  }))
}

# Status widgetu w renderUI() wewnątrz figure_panel(), pod wykresem: opis kroku,
# wynik testu, dłuższy komentarz. Jedno zdanie z kropką statusu to lc_caption().
lc_status <- function(..., live = TRUE) {
  tags$div(class = "lc-status",
    role = if (isTRUE(live)) "status", `aria-live` = if (isTRUE(live)) "polite", ...)
}

# Werdykt w lc_status(): kolor tylko na fragmencie tekstu, bez tła.
# ok = zgodne / poprawne, warning = uwaga (np. ekstrapolacja), danger = błąd,
# info = bez koloru (gdy typ liczy się w locie i bywa neutralny).
lc_verdict <- function(..., type = c("ok", "warning", "danger", "info")) {
  type <- match.arg(type)
  tags$span(class = paste0("lc-status-", type), ...)
}

# Komentarz do wybranej odpowiedzi (radio `input_id`), bez serwera. Pojawia się po
# kliknięciu przycisku z atrybutem data-lc-vote-check = input_id (lc_check_button()),
# a potem podąża za zmianą wyboru.
#   feedback  nazwana lista tagów: nazwa = wartość odpowiedzi, ".other" = pozostałe
#   none      komentarz, gdy nic nie zaznaczono
# Logika: shared/lc_widgets.js, sekcja „Głosowanie”.
lc_choice_feedback <- function(input_id, output_id, feedback,
                               none = lc_caption("Najpierw zaznacz jedną z odpowiedzi.", tone = "info")) {
  stopifnot(is.list(feedback), length(feedback) > 0, !is.null(names(feedback)),
            all(nzchar(names(feedback))))
  html <- lapply(feedback, function(x) as.character(htmltools::tagList(x)))
  html[[".none"]] <- as.character(htmltools::tagList(none))
  json <- jsonlite::toJSON(list(output = output_id, feedback = html), auto_unbox = TRUE)
  tagList(
    tags$script(type = "application/json", `data-lc-vote-data` = input_id,
                HTML(gsub("</", "<\\/", json, fixed = TRUE))),
    tags$div(id = output_id, class = "lc-vote-feedback")
  )
}

# Przycisk lc_action(), który pokazuje komentarz lc_choice_feedback() do `input_id`.
lc_check_button <- function(button_id, label, input_id, variant = "solid") {
  htmltools::tagAppendAttributes(lc_action(button_id, label, variant = variant),
                                 `data-lc-vote-check` = input_id)
}

# Quiz kafelkowy bez serwera: losuje `n` pytań z puli, pokazuje je po jednym,
# po odpowiedzi daje omówienie, na końcu wynik. Zwraca elementy do wstawienia
# w figure_panel(). Logika i opis danych: shared/lc_quiz.js.
#   questions  lista pytań: scenario, question, options, correct (numer od 1), explanation
#   summary    nazwany wektor „próg w % = tekst”, od najwyższego progu, np.
#              c("90" = "Świetnie.", "70" = "Dobry wynik.", "0" = "Spróbuj ponownie.")
lc_tile_quiz <- function(id, questions, n = length(questions), summary,
                         start_label = "Rozpocznij quiz", options = NULL,
                         labels = list(), colors = list(), tiles_class = "quiz-cols-2",
                         option_count = NULL, extra = NULL) {
  # option_count: ile odpowiedzi pokazać w pytaniu (poprawna + losowe błędne).
  # extra: funkcja(pytanie) zwracająca treść pokazywaną po odpowiedzi (np. wykres)
  #        albo NULL; liczona raz, przy budowaniu strony.
  extras <- if (is.function(extra)) lapply(questions, function(q) {
    x <- extra(q)
    if (is.null(x)) NULL else as.character(htmltools::tagList(x))
  })
  stopifnot(length(questions) > 0, !is.null(names(summary)))
  # options: te same odpowiedzi w każdym pytaniu, jako lista list(value, label, color);
  # wtedy `correct` pytania jest wartością (value), a kafelek ma kolor odpowiedzi.
  if (!is.null(options)) {
    values <- vapply(options, function(o) o$value, character(1))
    questions <- lapply(questions, function(q) {
      stopifnot(q$correct %in% values)
      q$options <- vapply(options, function(o) o$label, character(1))
      q$correct <- match(q$correct, values)
      q
    })
  }
  for (q in questions) {
    stopifnot(is.character(q$question), length(q$options) >= 2,
              q$correct >= 1, q$correct <= length(q$options), is.character(q$explanation))
  }
  config <- list(
    n = min(n, length(questions)),
    questions = lapply(seq_along(questions), function(i) {
      q <- questions[[i]]
      c(list(scenario = q$scenario %||% "", question = q$question,
             options = as.list(unlist(q$options)), correct = as.integer(q$correct),
             explanation = q$explanation),
        if (!is.null(extras[[i]])) list(extra = extras[[i]]))
    }),
    option_count = option_count,
    # colors: letter (tło litery kafelka), score (odczyt wyniku), question i correct
    # (pozostałe odczyty), score_levels = list(start, ok, mid, low): kolor wyniku
    # w trakcie gry (≥ 70%, ≥ 50%, mniej).
    colors = rapply(utils::modifyList(list(letter = upwr_secondary, score = upwr_accent), colors),
                    .lc_css_color, how = "replace"),
    option_colors = if (!is.null(options) && !is.null(options[[1]]$color)) {
      as.list(unname(vapply(options, function(o) .lc_css_color(o$color), character(1))))
    },
    # labels: question, score (odczyty w trakcie), result, correct (podsumowanie),
    # next, finish, again (przyciski).
    labels = labels,
    tiles_class = tiles_class,
    summary = lapply(seq_along(summary), function(i) {
      list(min = as.numeric(names(summary)[[i]]), text = unname(summary[[i]]))
    })
  )
  json <- jsonlite::toJSON(config, auto_unbox = TRUE, null = "null")
  slot <- function(name) tags$div(id = paste0(id, "_", name), `data-lc-quiz-slot` = name)
  tagList(
    lc_toolbar(
      htmltools::tagAppendAttributes(lc_action(paste0(id, "_start"), start_label, variant = "solid"),
                                     `data-lc-quiz-start` = id),
      lc_readouts(slot("progress"))
    ),
    tags$script(type = "application/json", `data-lc-tile-quiz` = id,
                HTML(gsub("</", "<\\/", json, fixed = TRUE))),
    slot("question"), slot("options"), slot("feedback"), slot("summary")
  )
}

# Treść odsłaniana przyciskiem `button_id` (np. tok rozwiązania), bez serwera.
# Zastępuje uiOutput() + renderUI() z req() po kliknięciu. Logika: shared/lc_widgets.js.
lc_reveal <- function(button_id, ..., id = NULL) {
  tags$div(id = id, class = "lc-reveal", `data-lc-reveal` = button_id, hidden = NA, ...)
}

# Wypełnia w gotowej treści miejsca, które dawniej renderował serwer: element
# o identyfikatorze `<nazwa>` (np. uiOutput("ch7_sol1")) zostaje zastąpiony
# treścią fills[[<nazwa>]]. Identyfikatory, których nie ma w treści, są pomijane.
#   heading_suffix  przyrostek identyfikatorów nagłówków lc_h2() — potrzebny, gdy
#                   w dokumencie jest kilka wariantów tej samej treści naraz
lc_static_fill <- function(content, fills = list(), heading_suffix = NULL) {
  q <- htmltools::tagQuery(tags$div(content))
  if (!is.null(heading_suffix)) {
    q <- q$find("h2.lc-h2")$each(function(h, i) {
      id <- paste0(htmltools::tagGetAttribute(h, "id"), "-", heading_suffix)
      h$attribs$id <- id
      h$attribs[["data-lc-section"]] <- id
      h
    })$resetSelected()
  }
  for (id in names(fills)) {
    hit <- q$find(paste0("#", id))
    q <- if (length(hit$selectedTags()) > 0) {
      hit$replaceWith(tags$div(fills[[id]]))$resetSelected()
    } else {
      hit$resetSelected()
    }
  }
  q$allTags()
}

# Warianty treści przełączane kontrolką, bez serwera: wszystkie warianty są
# w dokumencie, widoczny jest ten, którego nazwa równa się wartości kontrolki
# `input_id` (radio, segment albo lista). Zastępuje uiOutput() + renderUI()
# z treścią wybieraną po input$<input_id>.
#   variants  nazwana lista tagów (nazwa = wartość kontrolki)
#   selected  wariant widoczny na starcie (domyślnie pierwszy)
#   reveal    id przycisku: treść pojawia się dopiero po jego kliknięciu,
#             a zmiana wyboru znów ją chowa
# Logika: shared/lc_widgets.js.
lc_variants <- function(input_id, variants, selected = NULL, reveal = NULL, class = NULL,
                        inline = FALSE, pick = FALSE) {
  stopifnot(is.list(variants), length(variants) > 0, !is.null(names(variants)),
            all(nzchar(names(variants))))
  if (is.null(selected)) selected <- names(variants)[[1]]
  el <- if (isTRUE(inline)) tags$span else tags$div
  # pick = TRUE: wariant wybiera kliknięcie elementu lc_pick() (drugie kliknięcie
  # chowa treść); na starcie nic nie jest widoczne.
  hide_all <- !is.null(reveal) || isTRUE(pick)
  el(
    class = paste(c("lc-variants", class), collapse = " "),
    `data-lc-variants` = input_id, `data-lc-variants-reveal` = reveal,
    `data-lc-variants-pick` = if (isTRUE(pick)) "true",
    lapply(names(variants), function(value) {
      el(`data-lc-variant` = value,
         hidden = if (hide_all || !identical(value, selected)) NA,
         variants[[value]])
    })
  )
}

# Atrybuty elementu, którego kliknięcie wybiera wariant lc_variants(pick = TRUE):
#   tags$div(..., !!!lc_pick("grupa", "wartość"))  albo  do.call(tags$div, c(list(...), lc_pick(...)))
lc_pick <- function(group, value) {
  list(`data-lc-pick` = group, `data-value` = value, role = "button", tabindex = "0",
       `aria-pressed` = "false")
}

# Treść przełączana przyciskiem tam i z powrotem (np. tabela bez odpowiedzi i z odpowiedziami).
# lc_toggle_button() zmienia etykietę, lc_toggle_content() pokazuje `off` albo `on`.
lc_toggle_button <- function(button_id, label_off, label_on, variant = "solid") {
  htmltools::tagAppendAttributes(lc_action(button_id, label_off, variant = variant),
    `data-lc-toggle-button` = "true", `data-label-off` = label_off, `data-label-on` = label_on,
    `aria-pressed` = "false")
}
lc_toggle_content <- function(button_id, off, on) {
  tags$div(class = "lc-variants", `data-lc-toggle` = button_id,
    tags$div(`data-lc-toggle-state` = "off", off),
    tags$div(`data-lc-toggle-state` = "on", hidden = NA, on))
}

# Treść zależna od kroku widgetu krokowego (np. tabela budowana krok po kroku):
# wszystkie widoki są w dokumencie, widoczny jest widok bieżącego kroku.
# Wstawiać w body albo above lc_step_widget().
lc_step_views <- function(views) {
  tags$div(class = "lc-step-texts",
    lapply(seq_along(views), function(i) {
      tags$div(`data-lc-step-text` = i, hidden = if (i > 1L) NA, views[[i]])
    }))
}

# Przełączniki drugorzędne (np. hipotezy): jeden aktywny albo żaden.
# Wartość w input$<input_id> (NULL, gdy nic nie wybrano). Logika: shared/lc_widgets.js.
lc_chips <- function(input_id, choices, label = NULL) {
  ch <- .lc_choices(choices)
  tags$div(class = "lc-chips", `data-lc-chips` = input_id,
    if (!is.null(label)) tags$span(class = "lc-chips-l", label),
    lapply(seq_along(ch$values), function(i) {
      tags$button(type = "button", class = "lc-chip", `aria-pressed` = "false",
                  `data-value` = ch$values[[i]], ch$labels[[i]])
    })
  )
}

# Pogrubienie i kursywa bez spacji przed interpunkcją: htmltools wstawia znak
# nowej linii między dziećmi taga, więc p("jest ", strong("x"), ", gdy")
# renderuje się jako „x , gdy”.
b_ <- function(...) tags$strong(..., .noWS = "outside")
em_ <- function(...) tags$em(..., .noWS = "outside")

# --- Widget krokowy z paskiem kroków -----------------------------------------
# Źródło: handoff „Widget krokowy v2”. Drugi wzorzec obok lc_step_nav()
# (kropki): pasek z numerami i nazwami kroków, gdy nazwy niosą narrację.
# Układ: tytuł + sterowanie, pasek kroków, wykres o stałej proporcji, opis
# kroku i nawigacja. Kroki od 1. Logika: shared/lc_widgets.js.
# body: treść widgetu (np. rycina lcSF: lc_sf_chart()). Opis kroku: `texts` (lista
# opisów, po jednym na krok) albo pole <id>_text, które wypełnia rycina lcSF (fig.text).
# kickers: napisy nad opisem kroku zamiast domyślnych „Krok 2 z 5 · nazwa”.
# above: treść między paskiem kroków a wykresem (np. tabela i odczyty w rzędzie).
lc_step_widget <- function(id, steps, body, toolbar = NULL, title = NULL,
                           extra = NULL, above = NULL, texts = NULL, kickers = NULL) {
  n <- length(steps)
  stopifnot(n >= 2, is.null(texts) || length(texts) == n, is.null(kickers) || length(kickers) == n)
  tags$div(
    class = "lc-stepper", id = id, `data-lc-step` = 1L,
    tags$div(class = "lc-stepper-head",
      if (!is.null(title)) tags$div(class = "lc-stepper-title", title),
      toolbar
    ),
    tags$ol(
      class = "lc-step-track", style = sprintf("--lc-steps:%d;", n),
      `data-dense` = if (n > 8) NA,
      lapply(seq_len(n), function(i) tags$li(
        tags$button(type = "button", class = "lc-step-tab", `data-lc-go` = i,
                    `aria-current` = if (i == 1L) "step",
                    `data-lc-kicker` = if (!is.null(kickers)) kickers[[i]],
                    tags$b(i), tags$span(steps[[i]]))
      ))
    ),
    if (!is.null(above)) tags$div(class = "lc-step-above", above),
    tags$div(class = "lc-step-body", body),
    tags$div(class = "lc-stepper-foot",
      tags$div(class = "lc-stepper-text", `aria-live` = "polite",
        tags$span(class = "lc-stepper-kicker", 
          if (is.null(kickers)) sprintf("Krok 1 z %d · %s", n, steps[[1]]) else kickers[[1]]),
        if (is.null(texts)) {
          tags$span(id = paste0(id, "_text"))
        } else {
          # Opisy wszystkich kroków są w dokumencie; widoczny jest opis bieżącego
          # kroku (shared/lc_widgets.js). Bez serwera.
          tags$span(id = paste0(id, "_text"), class = "lc-step-texts",
            lapply(seq_len(n), function(i) {
              tags$span(`data-lc-step-text` = i, hidden = if (i > 1L) NA, texts[[i]])
            }))
        }
      ),
      tags$div(class = "lc-stepper-actions",
        tags$button(type = "button", class = "lc-action is-ghost is-icon",
          `data-lc-nav` = "reset", title = "Od początku", `aria-label` = "Od początku",
          lc_icon("reset")),
        tags$button(type = "button", class = "lc-action is-outline", `data-lc-nav` = "prev",
          disabled = NA, lc_icon("prev"), tags$span("Wstecz")),
        tags$button(type = "button", class = "lc-action is-solid", `data-lc-nav` = "next",
          tags$span("Dalej"), lc_icon("next"))
      )
    ),
    extra
  )
}

# Kontrolka aktywna od kroku `from`; wcześniej widoczna i wyszarzona.
lc_step_from <- function(from, ...) {
  tags$div(class = "lc-step-ctl", `data-lc-from` = from, ...)
}
