# Szkice poglądowe widgetów w planie wykładu (statyczny SVG, bez JS).
# Szkic pokazuje pomysł na obraz; zastępuje go gotowa rycina (`figure`).
#
#   .szkice <- list("Tytuł widgetu" = sk(ax(c(-3, 3, -1, 5), fn(\(x) x^2), pt(1, 1))), …)
#
# sk() rysuje na polu 640 × h (domyślnie 260), w pikselach, y w dół. ax() to
# wykres: elementy wewnątrz mają współrzędne matematyczne, y w górę.
# Kolory: a akcent, n niebo, s szałwia, g bursztyn, v wrzos, i tusz, m szary, r linia, w tło.
#
#   fn ln ar pt tx poly circ rc bars area par   kreski, strzałki, punkty, teksty, pola
#   grid(M) sq(M)                               siatka i kwadrat po przekształceniu macierzą
#   ax(lim, …, at)  pn(i, n)                    wykres i jego miejsce: i-ty z n obok siebie
#   pl3 ln3 ar3 tx3 (punkty c(x, y, z))         rzut aksonometryczny: z w górę, o = początek, s = jednostka
#   mx tb card cards flow sl btn who             macierz, tabela, karty, kroki, suwak, przycisk, postać
sk <- function(..., h = 260) {
  parts <- eval(substitute(list(...)), .sk_verbs, parent.frame())
  id <- function(v) v
  frame <- list(x = id, y = id, k = 1, box = c(0, 0, 640, h))
  htmltools::HTML(sprintf(
    '<svg class="lc-sketch" viewBox="0 0 640 %s" aria-hidden="true" style="display:block;width:100%%;height:auto;font-family:\'IBM Plex Sans\',sans-serif">%s</svg>',
    h, .sk_draw(parts, frame)))
}

.sk_draw <- function(parts, t) {
  paste(vapply(parts, function(p) {
    if (is.null(p)) "" else if (is.list(p)) .sk_draw(p, t) else p(t)
  }, ""), collapse = "")
}

.sk_col <- function(col) {
  token <- c(a = "accent", n = "cat-niebo", s = "cat-szalwia", g = "cat-bursztyn", v = "cat-wrzos",
             i = "ink", m = "ink-subtle", r = "rule", w = "surface")
  ifelse(is.na(col), "none", sprintf("var(--upwr-%s)", token[col]))
}
.sk_n <- function(v) format(round(v, 1), trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
.sk_esc <- function(s) htmltools::htmlEscape(as.character(s))

.sk_verbs <- local({
  stroke <- function(col, w, dash) {
    sprintf('stroke="%s" stroke-width="%s"%s', .sk_col(col), w, if (dash) ' stroke-dasharray="6 5"' else "")
  }
  path <- function(xs, ys, attrs, close = FALSE) {
    ok <- is.finite(xs) & is.finite(ys)
    start <- ok & !c(FALSE, head(ok, -1))
    d <- paste0(ifelse(start, "M", "L"), .sk_n(xs), " ", .sk_n(ys))[ok]
    sprintf('<path d="%s%s" %s/>', paste(d, collapse = ""), if (close) "Z" else "", attrs)
  }

  ln <- function(x1, y1, x2, y2, col = "i", w = 2, dash = FALSE) function(t) {
    paste(sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" %s/>', .sk_n(t$x(x1)), .sk_n(t$y(y1)),
                  .sk_n(t$x(x2)), .sk_n(t$y(y2)), stroke(col, w, dash)), collapse = "")
  }
  ar <- function(x1, y1, x2, y2, col = "a", w = 3, dash = FALSE) function(t) {
    X1 <- t$x(x1); Y1 <- t$y(y1); X2 <- t$x(x2); Y2 <- t$y(y2)
    paste(mapply(function(a, b, c, d) {
      len <- sqrt((c - a)^2 + (d - b)^2)
      if (len < 1) return("")
      u <- c(c - a, d - b) / len; s <- min(12, len / 2)
      base <- c(c, d) - u * s; side <- c(-u[2], u[1]) * s * 0.45
      paste0(sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" %s/>', .sk_n(a), .sk_n(b),
                     .sk_n(base[1]), .sk_n(base[2]), stroke(col, w, dash)),
             path(c(c, base[1] + side[1], base[1] - side[1]), c(d, base[2] + side[2], base[2] - side[2]),
                  sprintf('fill="%s"', .sk_col(col)), TRUE))
    }, X1, Y1, X2, Y2), collapse = "")
  }
  pt <- function(x, y, col = "a", r = 5, open = FALSE) function(t) {
    paste(sprintf('<circle cx="%s" cy="%s" r="%s" fill="%s" stroke="%s" stroke-width="2"/>', .sk_n(t$x(x)),
                  .sk_n(t$y(y)), r, .sk_col(if (open) "w" else col), .sk_col(col)), collapse = "")
  }
  tx <- function(x, y, s, col = "i", size = 15, an = "middle", b = FALSE, dx = 0, dy = 0) function(t) {
    paste(sprintf('<text x="%s" y="%s" fill="%s" font-size="%s" text-anchor="%s" font-weight="%s">%s</text>',
                  .sk_n(t$x(x) + dx), .sk_n(t$y(y) + dy), vapply(rep_len(col, length(s)), .sk_col, ""), size, an,
                  if (b) 600 else 400, .sk_esc(s)), collapse = "")
  }
  shape <- function(fill, col, op, w) {
    sprintf('fill="%s" fill-opacity="%s" stroke="%s" stroke-width="%s"', .sk_col(fill), op, .sk_col(col), w)
  }
  poly <- function(x, y, fill = "a", col = fill, op = 0.2, w = 2) function(t) {
    path(t$x(x), t$y(y), shape(fill, col, op, w), TRUE)
  }
  circ <- function(x, y, r, col = "i", fill = NA, op = 0.2, w = 2, dash = FALSE) function(t) {
    paste(sprintf('<circle cx="%s" cy="%s" r="%s" fill="%s" fill-opacity="%s" %s/>', .sk_n(t$x(x)), .sk_n(t$y(y)),
                  .sk_n(r * t$k), .sk_col(fill), op, stroke(col, w, dash)), collapse = "")
  }
  # Prostokąt: (x, y) to róg o mniejszych współrzędnych.
  rc <- function(x, y, w, h, fill = NA, col = "i", op = 0.2, sw = 2, rx = 0) function(t) {
    X <- t$x(x); X2 <- t$x(x + w); Y <- t$y(y); Y2 <- t$y(y + h)
    paste(sprintf('<rect x="%s" y="%s" width="%s" height="%s" rx="%s" %s/>', .sk_n(pmin(X, X2)), .sk_n(pmin(Y, Y2)),
                  .sk_n(abs(X2 - X)), .sk_n(abs(Y2 - Y)), rx,
                  vapply(rep_len(fill, max(length(X), length(Y2))), shape, "", col = col, op = op, w = sw)), collapse = "")
  }
  fn <- function(f, a = NULL, b = NULL, col = "a", w = 3, dash = FALSE, n = 241) function(t) {
    x <- seq(if (is.null(a)) t$lim[1] else a, if (is.null(b)) t$lim[2] else b, length.out = n)
    y <- suppressWarnings(f(x)) + 0 * x
    d <- diff(t$lim[3:4]); y[y > t$lim[4] + d | y < t$lim[3] - d] <- NA
    path(t$x(x), t$y(y), paste('fill="none" stroke-linejoin="round"', stroke(col, w, dash)))
  }
  par <- function(fx, fy, a = 0, b = 2 * pi, col = "a", w = 3, fill = NA, n = 241, dash = FALSE) function(t) {
    s <- seq(a, b, length.out = n)
    path(t$x(fx(s)), t$y(fy(s)), sprintf('fill="%s" fill-opacity="0.2" stroke-linejoin="round" %s', .sk_col(fill), stroke(col, w, dash)))
  }
  # Pole między f i g (domyślnie osią).
  area <- function(f, a, b, col = "a", g = function(x) 0 * x, op = 0.25) function(t) {
    x <- seq(a, b, length.out = 161)
    path(t$x(c(x, rev(x))), t$y(c(f(x) + 0 * x, rev(g(x) + 0 * x))), shape(col, NA, op, 0), TRUE)
  }
  # Słupki o lewym brzegu x i szerokości w.
  bars <- function(x, y, w = 0.8, col = "a", op = 0.35) function(t) {
    y0 <- rep(0, length(y)); col <- rep_len(col, length(y))
    paste(mapply(function(a, b, cc) rc(a, min(0, b), w, abs(b), cc, cc, op, 1.5)(t), x, y, col), collapse = "")
  }

  pn <- function(i, n, h = 260, top = 0, gap = 16) {
    w <- (640 - gap * (n + 1)) / n
    c(gap + (i - 1) * (w + gap), 12 + top, w, h - 24 - top)
  }
  # eq = TRUE: ta sama skala obu osi (zakres x dopasowany do pola).
  ax <- function(lim, ..., at = c(40, 14, 560, 222), axes = TRUE, eq = FALSE, xl = NULL, yl = NULL, ti = NULL) {
    parts <- list(...)
    function(t) {
      if (!is.null(ti)) { at[2] <- at[2] + 20; at[4] <- at[4] - 20 }
      if (eq) {
        k <- min(at[3] / (lim[2] - lim[1]), at[4] / (lim[4] - lim[3]))
        mx <- mean(lim[1:2]); my <- mean(lim[3:4])
        lim <- c(mx - at[3] / k / 2, mx + at[3] / k / 2, my - at[4] / k / 2, my + at[4] / k / 2)
      }
      kx <- at[3] / (lim[2] - lim[1]); ky <- at[4] / (lim[4] - lim[3])
      p <- list(x = function(v) at[1] + (v - lim[1]) * kx, y = function(v) at[2] + at[4] - (v - lim[3]) * ky,
                k = kx, lim = lim, box = at)
      .sk_clip$n <- .sk_clip$n + 1
      id <- paste0("skc", .sk_clip$n)
      x0 <- min(max(0, lim[1]), lim[2]); y0 <- min(max(0, lim[3]), lim[4])
      paste0(
        if (!is.null(ti)) tx(at[1] + at[3] / 2, at[2] - 7, ti, "m", 14)(t),
        sprintf('<clipPath id="%s"><rect x="%s" y="%s" width="%s" height="%s"/></clipPath>', id,
                .sk_n(at[1] - 4), .sk_n(at[2] - 4), .sk_n(at[3] + 8), .sk_n(at[4] + 8)),
        if (axes) paste0(ln(lim[1], y0, lim[2], y0, "m", 1.2)(p), ln(x0, lim[3], x0, lim[4], "m", 1.2)(p)),
        sprintf('<g clip-path="url(#%s)">', id), .sk_draw(parts, p), "</g>",
        if (!is.null(xl)) tx(at[1] + at[3], p$y(y0) + 17, xl, "m", 13, "end")(t),
        if (!is.null(yl)) tx(p$x(x0) + 6, at[2] + 10, yl, "m", 13, "start")(t))
    }
  }
  # Macierz przekształcenia podana wierszami: c(a, b, c, d).
  im <- function(M, x, y) list(x = M[1] * x + M[2] * y, y = M[3] * x + M[4] * y)
  grid <- function(M = c(1, 0, 0, 1), col = "r", n = 8, w = 1.2) {
    k <- -n:n
    a <- im(M, k, -n); b <- im(M, k, n); c <- im(M, -n, k); d <- im(M, n, k)
    list(ln(a$x, a$y, b$x, b$y, col, w), ln(c$x, c$y, d$x, d$y, col, w))
  }
  # Litera F w kwadracie jednostkowym (widać orientację) albo sam kwadrat.
  sq <- function(M = c(1, 0, 0, 1), col = "a", F = TRUE, s = 1) {
    p <- im(M, s * c(0, 1, 1, 0), s * c(0, 0, 1, 1))
    f <- im(M, s * c(.25, .4, .4, .65, .65, .4, .4, .75, .75, .25), s * c(.15, .15, .45, .45, .58, .58, .72, .72, .87, .87))
    list(poly(p$x, p$y, col), if (F) poly(f$x, f$y, col, op = 0.9))
  }

  mx <- function(x, y, rows, col = "i", cw = 34, name = NULL, hl = NULL) function(t) {
    m <- do.call(rbind, rows); m[] <- sub("^-", "−", m); nr <- nrow(m); nc <- ncol(m); H <- nr * 26
    X <- x + if (is.null(name)) 0 else 12 + 9 * nchar(name)
    paste0(
      if (!is.null(name)) tx(x, y + H / 2 + 5, name, col, 17, "start", TRUE)(t),
      if (!is.null(hl)) rc(X + (hl[2] - 1) * cw + 2, y + (hl[1] - 1) * 26 + 1, hl[4] * cw - 4 + 4, hl[3] * 26 - 2, "g", "g", 0.25, 1.5)(t),
      path(X + c(6, 0, 0, 6), y + c(0, 0, H, H), paste('fill="none"', stroke(col, 2, FALSE))),
      path(X + nc * cw + 4 - c(6, 0, 0, 6), y + c(0, 0, H, H), paste('fill="none"', stroke(col, 2, FALSE))),
      tx(X + 2 + (col(m) - 0.5) * cw, y + (row(m) - 0.5) * 26 + 5, m, col, 16)(t))
  }
  # Tabela: rows to lista wierszy, pierwszy jest nagłówkiem; hl to numery wyróżnionych wierszy.
  tb <- function(x, y, rows, cw = 80, rh = 28, hl = NULL, size = 15) function(t) {
    m <- do.call(rbind, rows); cw <- rep_len(cw, ncol(m)); left <- c(0, cumsum(cw))
    paste0(
      paste(vapply(hl, function(r) rc(x, y + (r - 1) * rh, sum(cw), rh, "g", NA, 0.3, 0)(t), ""), collapse = ""),
      ln(x, y + (1:nrow(m)) * rh, x + sum(cw), y + (1:nrow(m)) * rh, "r", 1)(t),
      tx(x + left[col(m)] + cw[col(m)] / 2, y + (row(m) - 0.5) * rh + 5, m, ifelse(row(m) == 1, "m", "i"), size)(t))
  }
  # x biegnie w prawo i do widza, y w lewo i do widza, z w górę.
  p3 <- function(p, o, s) o + s * c(0.87 * (p[1] - p[2]), 0.42 * (p[1] + p[2]) - p[3])
  pl3 <- function(..., col = "n", o = c(320, 170), s = 60, op = 0.25, w = 2) {
    q <- vapply(list(...), p3, c(0, 0), o, s)
    poly(q[1, ], q[2, ], col, col, op, w)
  }
  ln3 <- function(a, b, col = "i", o = c(320, 170), s = 60, w = 2, dash = FALSE) {
    a <- p3(a, o, s); b <- p3(b, o, s)
    ln(a[1], a[2], b[1], b[2], col, w, dash)
  }
  ar3 <- function(a, b, col = "a", o = c(320, 170), s = 60, w = 3, dash = FALSE) {
    a <- p3(a, o, s); b <- p3(b, o, s)
    ar(a[1], a[2], b[1], b[2], col, w, dash)
  }
  tx3 <- function(p, label, col = "i", o = c(320, 170), s = 60, size = 17, dx = 10, dy = 0) {
    p <- p3(p, o, s)
    tx(p[1] + dx, p[2] + dy, label, col, size, b = TRUE)
  }
  card <- function(x, y, w, h, ti = NULL, ..., col = "i", fill = "w", size = 14, on = FALSE) {
    s <- c(...); n <- length(s); y0 <- if (is.null(ti)) y + h / 2 - (n - 1) * 10 + 5 else y + 46
    list(rc(x, y, w, h, if (on) "g" else fill, if (on) "g" else "r", if (on) 0.25 else 1, 1.5, 6),
         if (!is.null(ti)) tx(x + w / 2, y + 23, ti, col, 15, b = TRUE),
         if (n) tx(x + w / 2, y0 + 20 * (seq_len(n) - 1), s, if (is.null(ti)) col else "m", size))
  }
  # Karty w rzędzie: każda to c("tytuł", "wiersz", …).
  cards <- function(..., y = 50, h = 160, x = 12, w = 616, on = 0, size = 14) {
    d <- list(...); n <- length(d); cw <- (w - 12 * (n - 1)) / n
    lapply(seq_len(n), function(i) card(x + (i - 1) * (cw + 12), y, cw, h, d[[i]][1], d[[i]][-1], on = i %in% on, size = size))
  }
  flow <- function(..., y = 100, h = 60, x = 12, w = 616, on = 0, size = 14) {
    d <- list(...); n <- length(d); g <- 30; cw <- (w - g * (n - 1)) / n
    lapply(seq_len(n), function(i) list(
      card(x + (i - 1) * (cw + g), y, cw, h, NULL, d[[i]], on = i %in% on, size = size),
      if (i < n) ar(x + i * cw + (i - 1) * g + 4, y + h / 2, x + i * (cw + g) - 4, y + h / 2, "m", 2)))
  }
  sl <- function(x, y, w, p = 0.5, lab = "", val = "") list(
    tx(x, y - 11, lab, "m", 14, "start"), tx(x + w, y - 11, val, "a", 14, "end", TRUE),
    ln(x, y, x + w, y, "r", 4), ln(x, y, x + p * w, y, "a", 4), pt(x + p * w, y, "a", 7))
  btn <- function(x, y, s, on = FALSE, w = 24 + 8 * nchar(s)) list(
    rc(x, y, w, 28, if (on) "a" else "w", if (on) "a" else "r", 1, 1.5, 5), tx(x + w / 2, y + 19, s, if (on) "w" else "i", 14))
  who <- function(x, y, col = "n", s = 1, lab = NULL) list(
    circ(x, y - 34 * s, 9 * s, col, col, 0.35),
    poly(x + s * c(-13, -10, 10, 13), y + s * c(8, -20, -20, 8), col, op = 0.35),
    if (!is.null(lab)) tx(x, y + 8 * s + 17, lab, "i", 14))
  mapp <- function(xs, f) lapply(xs, f)
  as.list(environment())
})
.sk_clip <- new.env()
.sk_clip$n <- 0
