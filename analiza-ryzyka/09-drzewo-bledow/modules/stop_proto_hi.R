# PROTOTYPY PUNKTÓW STOP (2026-12-16) — grupa „hi”: historia na otwarcie wykładu --
#
#   f9p_27_ui — P27 przypadek (kadry SVG z R): pożar Apollo 1 i historia analizy
#               drzewa błędów (rozdział 00 „Wprowadzenie”)
# Wymaga: stop_proto_common.R (f9p_*). JS: sceny.js (scena „kadry”).
#
# Źródła faktów: Report of Apollo 204 Review Board (NASA, 1967, „Findings”);
# C. Ericson, „Fault Tree Analysis – A History”, 17th International System Safety
# Conference, 1999; IEC 61025.

f9p27_css <- tags$style(HTML("
  .f9p27-top { fill: var(--upwr-accent-tint); stroke: var(--upwr-accent); stroke-width: 2; }
  .f9p27-brace { fill: none; stroke: var(--upwr-accent); stroke-width: 1.6; stroke-dasharray: 6 4; }
  .f9p27-axis { stroke: var(--upwr-ink-soft); stroke-width: 2; }
  .f9p27-dot { fill: var(--upwr-surface); stroke: var(--upwr-ink-soft); stroke-width: 2; }
  .f9p27-dot.is-on { fill: var(--upwr-accent); stroke: var(--upwr-accent); }
"))

f9p27_txt <- function(x, y, label, size = 13, cls = "f9p-ink", weight = 400, anchor = "middle")
  sprintf('<text class="%s" x="%g" y="%g" font-size="%g" font-weight="%g" text-anchor="%s">%s</text>',
    cls, x, y, size, weight, anchor, label)

f9p27_card <- function(x, y, w, h, title, sub, cls = "f9p-paper", sub_cls = "f9p-subtle") paste0(
  sprintf('<rect class="%s" x="%g" y="%g" width="%g" height="%g" rx="6"/>', cls, x, y, w, h),
  f9p27_txt(x + w / 2, y + 27, title, 16, "f9p-ink", 700),
  f9p27_txt(x + w / 2, y + 48, sub, 12.5, sub_cls, 400))

# Cztery warunki z ustaleń komisji: tytuł, opis, opis „znany osobno” (kadr 3).
f9p27_conditions <- list(
  c("Czysty tlen", "pod ciśnieniem wyższym niż na zewnątrz", "tak oddychały załogi wcześniejszych lotów"),
  c("Iskra", "łuk na przewodzie pod podłogą", "zwarcie w instalacji to zwykła usterka"),
  c("Materiały palne", "rzepy i siatki blisko przewodów", "dokładane stopniowo, bez łącznej oceny"),
  c("Właz do wewnątrz", "ciśnienie w kabinie trzymało go zamkniętym", "konstrukcja wybrana świadomie")
)

f9p27_scene <- function(step) {
  top <- f9p27_card(270, 126, 260, 66, "Załoga ginie w pożarze",
    "kabina Apollo 1, 27 stycznia 1967", "f9p27-top")
  if (step == 1) return(f9p_svg(800, 318, "Kabina Apollo 1: pożar, w którym zginęła załoga.", top))
  pos <- list(c(20, 30), c(510, 30), c(20, 222), c(510, 222))
  cards <- vapply(seq_along(f9p27_conditions), function(i) {
    k <- f9p27_conditions[[i]]
    f9p27_card(pos[[i]][1], pos[[i]][2], 270, 66, k[[1]], if (step == 3) k[[3]] else k[[2]])
  }, character(1))
  brace <- if (step == 3) paste0(
    '<rect class="f9p27-brace" x="8" y="18" width="784" height="282" rx="12"/>',
    f9p27_txt(400, 112, "dopiero wszystkie cztery naraz", 13.5, "f9p-bad", 700)) else ""
  aria <- if (step == 2) "Cztery warunki wokół pożaru kabiny: czysty tlen, iskra, materiały palne, właz otwierany do wewnątrz." else
    "Każdy z czterech warunków był znany osobno; katastrofę dała ich kombinacja."
  f9p_svg(800, 318, aria, top, paste(cards, collapse = ""), brace)
}

# Oś czasu: rok, dziedzina, dwa wiersze opisu.
f9p27_timeline <- list(
  c("1962", "Minuteman", "pierwsze", "drzewo błędów"),
  c("1967", "Apollo", "drzewo całego", "programu"),
  c("1970", "lotnictwo", "wymagania", "FAA"),
  c("1975", "energetyka", "jądrowa,", "WASH-1400"),
  c("1992", "chemia", "po Bhopalu", "i Piper Alpha"),
  c("dziś", "Bananpol", "magazyn", "")
)
f9p27_time_svg <- function() {
  n <- length(f9p27_timeline); x0 <- 70; dx <- (800 - 2 * x0) / (n - 1)
  items <- vapply(seq_len(n), function(i) {
    k <- f9p27_timeline[[i]]; x <- x0 + (i - 1) * dx; on <- i %in% c(2, n)
    paste0(
      sprintf('<circle class="f9p27-dot%s" cx="%g" cy="120" r="9"/>', if (on) " is-on" else "", x),
      f9p27_txt(x, 96, k[[1]], 16, if (on) "f9p-bad" else "f9p-ink", 700),
      f9p27_txt(x, 152, k[[2]], 14, "f9p-ink", 700),
      f9p27_txt(x, 172, k[[3]], 12.5, "f9p-subtle", 400),
      f9p27_txt(x, 189, k[[4]], 12.5, "f9p-subtle", 400))
  }, character(1))
  f9p_svg(800, 210, "Oś czasu analizy drzewa błędów od 1962 roku do dziś.",
    sprintf('<line class="f9p27-axis" x1="%g" x2="%g" y1="120" y2="120"/>', x0 - 30, 800 - x0 + 30),
    paste(items, collapse = ""))
}

f9p27_frames <- list(
  list(name = "Test na wyrzutni",
    text = "27 stycznia 1967 roku trzech astronautów (Virgil Grissom, Edward White i Roger Chaffee) siedziało w kabinie statku Apollo 1 na szczycie rakiety bez paliwa. Trwał test systemów, którego nikt nie uważał za niebezpieczny. Wieczorem w kabinie wybuchł pożar. Po kilkunastu sekundach ogień wypełnił kabinę, a załoga zginęła w niecałą minutę."),
  list(name = "Cztery warunki",
    text = "Komisja badająca wypadek nie wskazała jednej przyczyny. Opisała warunki, które zaszły jednocześnie: kabinę wypełniał czysty tlen pod ciśnieniem wyższym niż atmosferyczne, najpewniej zaiskrzył przewód pod podłogą, blisko przewodów było dużo materiałów palnych, a właz otwierany do wewnątrz trzymało zamknięty ciśnienie w kabinie."),
  list(name = "Każdy osobno znany",
    text = "Żaden z tych warunków nie był tajemnicą. Każdy oceniano osobno i każdy osobno wydawał się do przyjęcia. Zabrakło systematycznego pytania, jaka kombinacja warunków prowadzi do katastrofy. Takie pytanie zadaje analiza drzewa błędów.",
    read = "katastrofa ← tlen oraz iskra oraz materiały palne oraz zamknięty właz"),
  list(name = "Od Minutemana do magazynu",
    text = "Metoda była już wtedy znana. W latach 1961–1962 H. A. Watson z Bell Labs opracował ją dla systemu odpalania rakiet Minuteman. Po pożarze Apollo 1 NASA zleciła Boeingowi nowy program bezpieczeństwa i drzewa błędów zbudowano dla całego systemu Apollo. Potem metoda trafiła do lotnictwa, energetyki jądrowej i przemysłu chemicznego; dziś opisuje ją norma IEC 61025.")
)

f9p_27_ui <- tagList(f9p27_css,
  f9p_frames_ui("P27", "przypadek", "Pożar Apollo 1 i początki analizy drzewa błędów", f9p27_frames,
    function(i) if (i <= 3) f9p27_scene(i) else f9p27_time_svg()))
