# Rekwizyty i gesty do historii ze statystyki. Współrzędne postaci jak w rs_profile.
st_ink <- "#142842"
st_paper <- "#fff9e6"
st_gold <- "#ffbd55"
st_teal <- "#286b78"
st_rust <- "#b44735"

st_bun <- function(hair = "#472733") paste0(
  rs_dots(-34, -42, 24, hair), rs_oval(-39, -51, 15, 8, "#fff", .13),
  rs_p("M-38-37Q-38-12-19-7L-10-47Z", hair))

# Rękaw i mankiet. Punkt chwytu (90, 34).
st_arm <- function(coat, skin = "#f7b77f") paste0(
  rs_p("M62 43L78 25Q93 13 99 23L95 28Q110 31 98 43L86 50L66 59Z", skin),
  rs_p("M45 45L65 32L82 56L63 70Z", st_paper),
  rs_p("M-50 47Q-31 13-9 44L5 65L52 37L74 66L19 109Q-44 133-50 47Z", coat),
  rs_p("M-49 57Q-30 108 7 101L73 65L19 109Q-38 133-49 57Z", st_ink, opacity = .17))

st_point <- function(coat, skin = "#f7b77f") paste0(
  rs_p("M83 11L98-9L129-24Q138-24 133-17L112-4Q124 2 110 16L90 27Z", skin),
  rs_p("M68 14L86 1L104 24L83 38Z", st_paper),
  rs_p("M-52 44Q-31 12-9 43L5 57L73 6L97 35L22 101Q-43 132-52 44Z", coat),
  rs_p("M-51 49Q-28 107 12 90L95 34L22 101Q-40 132-51 49Z", st_ink, opacity = .17))

st_notes <- function(coat) paste0(
  rs_at(89, 49, rotate = -16,
    rs_box(-34, -53, 78, 101, st_ink, 4), rs_box(-29, -48, 69, 89, st_paper),
    rs_box(-12, -54, 35, 12, "#99b0b6", 3),
    rs_box(-20, seq(-30, 30, 10), c(45, 50, 37, 45, 42, 25, 16), 2, "#b8aa91")),
  rs_l("M51 4L107 49", st_gold, 6), rs_p("M102 49L114 55L108 45Z", st_ink),
  st_arm(coat))

st_window <- function(x, w, ...) rs_at(x, 0,
  rs_box(-11, 0, w + 22, 210, st_ink), rs_box(0, 0, w, 196, "#c8e6e9"),
  rs_p(sprintf("M0 166L%g 0H%gL0 196Z", w * .53, w * .8), "#edf9f7"),
  ..., rs_box(w / 2 - 4, 0, 8, 201, "#365475"), rs_box(0, 63, w, 8, "#365475"),
  rs_box(-20, 200, w + 40, 12, "#be8056"))

st_shelf <- function(x, y, n) rs_at(x, y,
  rs_series(seq_len(n), function(i) {
    h <- 44 + (i * 13) %% 29
    rs_at((i - 1) * 19, 0, rs_box(0, -h, 18, h, c("#376270", "#993e37", "#cc874a", "#345070", "#698f85")[1 + i %% 5], 2),
      rs_box(3, c(6 - h, -10), 12, 3, "#ebc68a"))
  }), rs_box(-6, 0, 19 * n + 12, 10, "#ad6741"))

st_desk <- function(y) rs_at(0, y, rs_box(0, 0, 800, 318, "#854735"),
  rs_box(0, 0, 800, 30, "#c38354"), rs_box(0, 30, 800, 5, "#643437"),
  rs_p("M210 20L260 4H425L400 20Z", st_paper))

st_compare <- function(title, labels, values, units = "", colors = c(st_teal, st_rust)) paste0(
  rs_text(28, 42, title, 21, weight = 700, anchor = "start"),
  rs_series(1:2, function(i) {
    w <- 600 * values[i] / max(values)
    rs_at(28, 100 + (i - 1) * 118,
      rs_text(0, 0, labels[i], 18, anchor = "start"),
      rs_box(0, 14, 600, 42, "#9db4be", 4, .18), rs_box(0, 14, w, 42, colors[i], 4),
      rs_text(w + 18, 45, paste0(values[i], units), 30, weight = 700, anchor = "start"))
  }))
