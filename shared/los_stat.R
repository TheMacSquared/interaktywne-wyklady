# ==============================================================================
# Poradniki „Jak to zrobić w LOS-stat”: wspólny mechanizm
# ==============================================================================
#
# Ładuje go plik z treścią poradników kursu (<kurs>/los-stat/poradniki.R), który
# wcześniej ustawia .los_stat_dir, a potem definiuje listę .los_stat_guides.
# W module wykładu poradnik wstawia los_stat_guide("<id>").
#
# Poradnik to panel z widgetem krokowym: na każdym kadrze klika się numery.
# Zrzuty leżą w <kurs>/los-stat/img/, style (.lc-los) w shared_styles.css,
# zasady i opis pracy w statystyka/los-stat/README.md.
# ==============================================================================

addResourcePath("los-stat", file.path(.los_stat_dir, "img"))

# Zrzut ekranu. w, h: wymiary pliku w pikselach; ...: kliknięcia (.los_click).
# Każdy kadr ma proporcje 7:4 i wypełnia całą szerokość panelu.
.los_shot <- function(file, w, h, alt, ...) {
  if (abs(w / h - 7 / 4) > .02) stop("los_shot: kadr ", file, " nie ma proporcji 7:4", call. = FALSE)
  list(file = file, w = w, h = h, alt = alt, clicks = list(...))
}

# Jedno kliknięcie. at: środek przycisku z numerem c(x, y), hit: klikany element
# programu c(x0, y0, x1, y1), w pikselach pliku. Numery idą kolejno przez cały
# poradnik. Gdy kadr ma kilka kliknięć, do następnego prowadzi odhaczenie wszystkich.
.los_click <- function(at, hit) list(at = at, hit = hit)

# name: nazwa kadru nad opisem (najwyżej 3 słowa); ...: opis czynności.
.los_step <- function(name, shot, ...) list(name = name, shot = shot, text = tagList(...))

# Nazwa polecenia albo pola w programie.
.los_ui <- function(x) tags$span(class = "lc-los-ui", x, .noWS = "outside")
.los_var <- function(x) tags$code(x, .noWS = "outside")

# first: numer pierwszego kliknięcia na kadrze.
.los_shot_ui <- function(shot, step, first) {
  if (!file.exists(file.path(.los_stat_dir, "img", shot$file)))
    stop("los_stat_guide: brak zrzutu ", shot$file, call. = FALSE)
  px <- function(v) 100 * v / shot$w
  py <- function(v) 100 * v / shot$h
  tags$div(class = "lc-los-frame", `data-los-step` = step,
    tags$div(class = "lc-los-shot",
      tags$img(alt = shot$alt, src = paste0("los-stat/", shot$file),
               width = shot$w, height = shot$h),
      lapply(seq_along(shot$clicks), function(i) {
        k <- shot$clicks[[i]]
        nr <- first + i - 1L
        tagList(
          # Obszar elementu programu powtarza działanie przycisku z numerem (dla myszy i dotyku).
          tags$button(type = "button", class = "lc-los-hit",
            `data-lc-go` = step + 1L, `data-lc-tick` = nr, tabindex = "-1", `aria-hidden` = "true",
            style = sprintf("left:%.2f%%;top:%.2f%%;width:%.2f%%;height:%.2f%%",
                            px(k$hit[1]), py(k$hit[2]),
                            px(k$hit[3] - k$hit[1]), py(k$hit[4] - k$hit[2]))),
          tags$button(type = "button", class = "lc-los-mark",
            `data-lc-go` = step + 1L, `data-lc-tick` = nr, `aria-label` = paste("Wykonaj krok", nr),
            style = sprintf("left:%.2f%%;top:%.2f%%", px(k$at[1]), py(k$at[2])), nr)
        )
      })
    )
  )
}

# Odsyłacz do poradnika w tym samym rozdziale; tytuł bierze z definicji poradnika.
los_stat_link <- function(id) {
  g <- .los_stat_guides[[id]]
  if (is.null(g)) stop("los_stat_link: brak poradnika ", id, call. = FALSE)
  tags$a(href = paste0("#los-stat-", id), paste0("„", g$title, "”"), .noWS = "outside")
}

los_stat_guide <- function(id) {
  g <- .los_stat_guides[[id]]
  if (is.null(g)) stop("los_stat_guide: brak poradnika ", id, call. = FALSE)
  clicks <- vapply(g$steps, function(s) length(s$shot$clicks), 0L)
  last <- cumsum(clicks)
  first <- last - clicks + 1L
  name <- vapply(g$steps, `[[`, "", "name")
  kickers <- ifelse(clicks == 0L, name,
    sprintf("Krok %s z %d · %s",
            ifelse(clicks > 1L, paste0(first, "–", last), first), sum(clicks), name))
  tags$div(class = "lc-los", id = paste0("los-stat-", id),
    figure_panel(
      label = "LOS-stat",
      title = g$title,
      tags$p(class = "lc-los-intro", g$intro),
      lc_step_widget(paste0("los_", gsub("-", "_", id)),
        steps = name, kickers = kickers,
        texts = lapply(g$steps, `[[`, "text"),
        body  = tags$div(class = "lc-los-stage",
          lapply(seq_along(g$steps), function(i) .los_shot_ui(g$steps[[i]]$shot, i, first[i]))),
        extra = tags$p(class = "lc-los-v", paste0("Klikaj numery na obrazie. Zrzuty ekranu: LOS-stat ", g$version))
      )
    )
  )
}
