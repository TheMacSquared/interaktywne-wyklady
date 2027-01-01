# ============================================================================
# Zapis matematyczny w zdaniach
# ============================================================================
# Krótki zapis w tekście („P(D | I) = 0.05”, „I ∩ (D ∪ S)”, „R_sys(t)”) jest
# w kodzie wykładu zwykłym napisem. Przy budowaniu strony lc_inline_math_tags()
# znajduje go w akapitach, listach i notkach i składa krojem wzorów (MathJax_Main
# i MathJax_Math z shared/fonts/) na jasnym tle; pojedyncze litery nie mają tła.
# Wzory wydzielone i zapis TeX „\\(…\\)” składa nadal MathJax.
#
# Wyłączenie dla fragmentu: klasa `lc-no-math` na elemencie.
# Style: shared/shared_styles.css, „Zapis matematyczny w zdaniach”.

.lc_im_patterns <- local({
  word <- "A-Za-z0-9_\u0105\u0107\u0119\u0142\u0144\u00f3\u015b\u017a\u017c\u0104\u0106\u0118\u0141\u0143\u00d3\u015a\u0179\u017b"
  sub <- "(?:\u0001[^\u0002]*\u0002)?"
  sp <- "[ \u00a0]*"
  post <- "(?:\\^\\([^()]*\\)|\\^[A-Za-z0-9_]+(?:\\.[0-9]+)?|[ⁿ²³⁶ᶜ′'])?"
  inner <- "[^()]*(?:\\([^()]*\\)[^()]*)*"
  fn <- paste0("(?:P|R|F|f|h|H|E|Γ)", sub, "['′]?\\(", inner, "\\)", post)
  name <- paste0("(?:czułość|MTTF|MTTR|FPR|TOP)(?![", word, "])")
  var <- paste0("(?:[0-9]+(?=[λη]))?(?:R", sub, "|P(?=\u0001)", sub, "|[DSImnptue]", sub, "|s(?!\\.\\s*[0-9])", sub,
                "|λt|[αβγηλμσφΩ]", sub, ")(?![", word, "])", post)
  num <- paste0("[0-9](?:[0-9 ]*[0-9])?(?:\\.[0-9]+)?%?(?![", word, ".]?[0-9])", post)
  grp <- paste0("[(\\[][^()\\[\\]]*(?:\\([^()]*(?:\\([^()]*\\)[^()]*)*\\)[^()\\[\\]]*)*[)\\]]", post)
  # Liczba tuż przed nawiasem to iloczyn: „0.5(2 - m)”.
  prod <- "[0-9]+(?:\\.[0-9]+)?\\([^()]*[A-Za-zα-ω][^()]*\\)"
  op <- "(?:=|≈|<|>|≤|≥|·|±|\\+|−|-|/|∩|∪)"
  term <- paste0("(?:", paste(c(fn, name, var, prod, num, grp), collapse = "|"), ")")
  chain <- paste0("((?:[-−]", ")?", term, "(?:", sp, op, sp, "[-−]?", term, ")*)")
  list(start = paste0("(^|[\\s(„–—])", chain), next_ = paste0("([\\s(„–—])", chain),
       group = paste0("^", grp, "$"))
})

# Czy znaleziony ciąg jest zapisem matematycznym, a nie liczbą, skrótem albo
# nawiasem w zdaniu.
.lc_im_is_math <- function(s) {
  if (grepl("^[(\\[]", s) && grepl(.lc_im_patterns$group, s, perl = TRUE)) return(FALSE)
  if (grepl("^(?:P|R|F|f|h|H|E|Γ)[\u0001(]", s, perl = TRUE)) return(TRUE)
  if (grepl("^[0-9\\s.%()/–-]*$", s, perl = TRUE)) return(FALSE)
  !grepl("^(?:czułość|MTTF|MTTR|FPR|TOP)$", s)
}

# Składa jeden ciąg zapisu do HTML. Indeks dolny: \u0001…\u0002.
.lc_im_render <- function(s) {
  esc <- htmltools::htmlEscape
  hit <- function(pattern, x) {
    m <- regexpr(pattern, x, perl = TRUE)
    if (m[1] == -1L) return(NULL)
    full <- substr(x, 1L, attr(m, "match.length"))
    st <- attr(m, "capture.start"); ln <- attr(m, "capture.length")
    c(full, if (length(st)) substring(x, st, st + ln - 1L))
  }
  out <- ""; rest <- s; prev <- ""
  while (nzchar(rest)) {
    if (!is.null(m <- hit("^\u0001([^\u0002]*)\u0002", rest))) {
      add <- paste0("<sub>", esc(m[2]), "</sub>")
    } else if (!is.null(m <- hit("^\\^(?:\\(([^()]*)\\)|([A-Za-z0-9_]+(?:\\.[0-9]+)?))", rest))) {
      add <- paste0("<sup>", .lc_im_render(paste0(m[2], m[3])), "</sup>")
    } else if (!is.null(m <- hit("^[ᶜⁿ²³⁶]", rest))) {
      add <- c("ᶜ" = "<sup><i>c</i></sup>", "ⁿ" = "<sup><i>n</i></sup>", "²" = "<sup>2</sup>",
               "³" = "<sup>3</sup>", "⁶" = "<sup>6</sup>")[[m[1]]]
    } else if (!is.null(m <- hit("^\\s*(=|≈|<|>|≤|≥|·|±|\\+|−|-|/|∩|∪)\\s*", rest))) {
      op <- if (m[2] == "-") "−" else m[2]
      unary <- op == "−" && (!nzchar(prev) || grepl("[(\\[]$", prev))
      tight <- op == "/" && !grepl("\\s", m[1])
      # Spacja zerowej szerokości po znaku pozwala złamać długi zapis.
      add <- if (unary || tight) op else paste0("<span class=\"lc-im-op\">", esc(op), "</span>\u200b")
    } else if (!is.null(m <- hit("^\\s*\\|\\s*", rest))) {
      add <- "<span class=\"lc-im-bar\">|</span>"
    } else if (!is.null(m <- hit("^λt", rest))) {
      add <- "<i>λ</i><i>t</i>"
    } else if (!is.null(m <- hit("^[A-Za-ząćęłńóśźżĄĆĘŁŃÓŚŹŻ]{2,}", rest))) {
      add <- paste0("<span class=\"lc-im-w\">", m[1], "</span>")
    } else if (!is.null(m <- hit("^ h(?![A-Za-z(])", rest))) {
      add <- "\u2009<span class=\"lc-im-w\">h</span>"
    } else if (!is.null(m <- hit("^[A-Za-zαβγηλμσφ]", rest))) {
      add <- paste0("<i>", m[1], "</i>")
    } else {
      m <- substr(rest, 1L, 1L)
      add <- if (m == " ") "\u2009" else esc(m)
    }
    out <- paste0(out, add); prev <- m[1]
    rest <- substring(rest, nchar(m[1]) + 1L)
  }
  out
}

# Gotowy zapis do wstawienia ręcznie, np. w tabeli albo w lc_columns():
# lc_im("P(D | I) = 1 - czułość"), lc_im("R_sys(t)").
# followed: TRUE, gdy tuż za zapisem stoi znak interpunkcyjny.
lc_im <- function(s, followed = FALSE) {
  s <- gsub("_([A-Za-z0-9ąćęłńóśźżĄĆĘŁŃÓŚŹŻ]+)", "\u0001\\1\u0002", enc2utf8(s), perl = TRUE)
  n <- nchar(gsub("[\u0001\u0002]", "", s))
  HTML(paste0("<span class=\"lc-im", if (n < 4L) " lc-im-one", if (n > 34L) " lc-im-long",
              if (followed) " lc-im-p", "\">", .lc_im_render(s), "</span>"))
}

# Znajduje zapis w jednym kawałku tekstu (bez znaczników HTML).
.lc_im_mark_text <- function(s) {
  out <- character(); from <- 1L; last <- 1L; n <- nchar(s)
  while (from <= n) {
    m <- regexpr(if (from == 1L) .lc_im_patterns$start else .lc_im_patterns$next_,
                 substring(s, from), perl = TRUE)
    if (m[1] == -1L) break
    a <- from - 1L + attr(m, "capture.start")[2]
    b <- a + attr(m, "capture.length")[2] - 1L
    cand <- substr(s, a, b)
    if (.lc_im_is_math(cand)) {
      out <- c(out, htmltools::htmlEscape(substr(s, last, a - 1L)),
               lc_im(cand, followed = grepl("^[.,;:?]", substring(s, b + 1L))))
      last <- b + 1L; from <- b + 1L
    } else {
      # Nawias w zdaniu: szukaj dalej w jego wnętrzu.
      from <- if (grepl("^[(\\[]", cand)) max(a, from + 1L) else b + 1L
    }
  }
  paste(c(out, htmltools::htmlEscape(substring(s, last))), collapse = "")
}

# Tekst zwykły albo HTML z prostymi znacznikami (np. <sub>, <strong>).
lc_inline_math <- function(x) {
  s <- enc2utf8(as.character(x))
  if (grepl("\\\\[(\\[]|\\$\\$|<svg|<script", s) || !nzchar(trimws(s))) return(x)
  is_html <- inherits(x, "html")
  if (!is_html) {
    out <- .lc_im_mark_text(s)
  } else {
    s <- gsub("<sub>([^<]*)</sub>", "\u0001\\1\u0002", s)
    parts <- regmatches(s, gregexpr("<[^>]+>|[^<]+", s))[[1]]
    parts <- vapply(parts, function(p) {
      if (startsWith(p, "<")) return(p)
      p <- gsub("&lt;", "<", gsub("&gt;", ">", gsub("&nbsp;", "\u00a0", gsub("&quot;", "\"", p))))
      .lc_im_mark_text(gsub("&#39;", "'", gsub("&amp;", "&", p)))
    }, "", USE.NAMES = FALSE)
    out <- paste(parts, collapse = "")
  }
  if (!grepl("class=\"lc-im", out, fixed = TRUE)) return(x)
  HTML(gsub("\u0001([^\u0002]*)\u0002", "<sub>\\1</sub>", out))
}

# To samo dla drzewa tagów. Zmienia tylko akapity, punkty list oraz treść notek;
# widgety, pytania, wzory, nagłówki, etykiety i tabele zostają bez zmian.
lc_inline_math_tags <- function(x, active = FALSE) {
  if (inherits(x, "shiny.tag")) {
    cls <- paste(unlist(x$attribs[names(x$attribs) == "class"]), collapse = " ")
    if (x$name %in% c("script", "style", "code", "pre", "svg", "table", "button", "label",
                      "summary", "h1", "h2", "h3", "h4", "h5", "h6") ||
        grepl(paste0("lc-no-math|lc-im|lc-figure-panel|lc-check|lc-quiz|lc-formula|lc-fs|lc-story|",
                     "lc-chapter-|lc-note-[lt]\\b|lc-warn-l|lc-map|risk-practice"), cls)) return(x)
    on <- active || x$name %in% c("p", "li") || grepl("lc-(note|warn|more)-b", cls)
    x$children <- lapply(x$children, lc_inline_math_tags, active = on)
    return(x)
  }
  if (is.character(x)) {
    if (!active) return(x)
    if (length(x) == 1L) return(lc_inline_math(x))
    return(do.call(tagList, lapply(x, lc_inline_math)))
  }
  if (is.list(x)) x[] <- lapply(x, lc_inline_math_tags, active = active)
  x
}
