# Brak wpisu oznacza przegląd oryginału i obu prototypów.
pg_design <- c(
  "1.1" = "original", "1.2" = "B", "1.3" = "B",
  "2.1" = "C", "2.2" = "B", "2.3" = "A", "2.4" = "B", "2.5" = "B", "2.6" = "B",
  "2.7" = "B", "2.8" = "B", "2.9" = "B", "2.10" = "B",
  "3.1" = "B", "3.2" = "B", "3.3" = "B", "3.4" = "B",
  "4.1" = "B", "4.2" = "B", "4.3" = "B", "4.4" = "B",
  "5.1" = "A", "5.2" = "B", "5.3" = "B", "5.4" = "A", "5.5" = "B",
  "5.6" = "A", "5.7" = "B", "6.1" = "B"
)

pg_heading_icon <- function(key) {
  paths <- list(
    card = '<rect x="11" y="9" width="22" height="28" rx="2"/><path fill="var(--upwr-cat-bursztyn)" d="M17 6H27V13H17Z"/><path d="M16 19H28M16 24H28M16 29H23"/>',
    data = '<ellipse cx="22" cy="12" rx="13" ry="5" fill="var(--sea)"/><path d="M9 12V32Q22 41 35 32V12M9 22Q22 31 35 22"/>',
    lens = '<circle cx="19" cy="19" r="11"/><path d="M27 27L36 36" stroke-width="5"/><path stroke="var(--sea)" d="M13 19L18 24L25 15"/>',
    steps = '<path d="M6 34H17V23H27V13H38M8 21L21 8M12 8H21V17"/>',
    chart = '<path d="M7 8V36H38"/><path stroke="var(--sea)" stroke-width="5" d="M14 30V20M23 30V10M32 30V16"/>',
    talk = '<path d="M7 9H37V29H22L12 37V29H7Z"/><path stroke="var(--sea)" d="M13 16H31M13 22H24"/>',
    group = '<circle cx="22" cy="14" r="6" fill="var(--upwr-cat-bursztyn)"/><path d="M12 35Q12 23 22 23T32 35ZM9 13A5 5 0 0 0 9 23M35 13A5 5 0 0 1 35 23M5 33Q5 27 10 27M39 33Q39 27 34 27"/>'
  )
  name <- if (key %in% c("1.3","2.10","3.3","4.4")) "card" else
    if (key %in% c("2.5","2.6","2.9","5.3","5.7")) "data" else
    if (key %in% c("1.2","2.4","3.1")) "steps" else
    if (key %in% c("4.1","4.2","4.3","5.6")) "chart" else
    if (key %in% c("2.1","3.4","6.1")) "talk" else
    if (key == "5.5") "group" else "lens"
  HTML(paste0('<svg aria-hidden="true" viewBox="0 0 44 44" fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round">',
    '<circle cx="22" cy="22" r="21" stroke-width="1"/>', paths[[name]], '</svg>'))
}

pg_compare <- function(key, draw) {
  render <- function(variant, preview = FALSE) {
    label <- if (preview) paste("Prototyp", variant, "·", key) else paste("Ryc.", key)
    panel <- if ("variant" %in% names(formals(draw))) draw(label, variant = if (variant == "original") "" else variant) else draw(label)
    if (variant == "original") return(htmltools::tagAppendAttributes(panel, class = "pg-selected pg-v1-1"))
    if (!nzchar(variant)) return(panel)
    if (!preview && !key %in% c("2.1", "2.3", "5.1", "5.4")) {
      panel <- htmltools::tagQuery(panel)$find(".lc-figure-panel-title")$prepend(pg_heading_icon(key))$allTags()
    }
    classes <- c("pg-print", paste0("pg-print-", variant), paste0("pg-v", sub(".", "-", key, fixed = TRUE)),
                 if (preview) "pg-preview" else "pg-selected")
    htmltools::tagAppendAttributes(panel, class = paste(classes, collapse = " "))
  }
  if (key %in% names(pg_design)) return(render(pg_design[[key]]))
  tagList(render(""), render("A", TRUE), render("B", TRUE))
}

# Sylwetki w profilu na lodzie. Lokalny układ współrzędnych ma początek u stóp.
pg_profile <- function(i, pos, scale) {
  markings <- c(
    '<circle cx="13" cy="-149" r="6" fill="white"/><circle cx="13" cy="-149" r="4"/>',
    '<path fill="white" d="M-19-139 Q-4-156 30-148 L24-112 -6-95Z"/>
     <path d="M-18-138 Q-6-127 26-121" stroke="#142842" stroke-width="3" fill="none"/>
     <circle cx="13" cy="-143" r="3"/>',
    '<path d="M-20-156 Q-5-174 14-164 L6-157 11-156 -7-147 -15-149Z" fill="white"/>
     <circle cx="13" cy="-149" r="3.5" fill="#df8b42"/>'
  )
  paste0('<g transform="translate(',pos,' 285) scale(',scale,' ',abs(scale),')" fill="#142842">
    <ellipse rx="65" ry="8" fill="#7ba8bc" opacity=".34"/>
    <path d="M-27-15L-30-2 2-1Q1-8-10-10L-7-22 M7-16L5-2 39-2Q38-8 23-10L20-25" fill="#ee8941"/>
    <path d="M-56-8L-40-35Q-57-79-27-130C-26-187 31-180 31-144Q23-129 36-104C57-62 42-16 21-10Q-3-4-28-14Z"/>
    <path d="M27-133C17-123-18-108-17-52Q-16-3 22-11C49-22 52-73 34-103Q26-118 27-133" fill="#fffdf3"/>
    <path d="M-24-111Q-48-88-54-35Q-24-50-13-94Z" fill="#365475"/>
    <path d="M-22-108Q-40-80-48-49" fill="none" stroke="#537595" stroke-width="2"/>
    <path d="M27-152Q46-150 56-141L27-138Z" fill="',c("#763b36","#18293b","#f69230")[i],'"/>
    <path d="M27-151L54-142 27-145Z"/>',markings[i],
    '<path d="M29-103Q51-53 23-21" fill="none" stroke="#c4dee2" stroke-width="3" stroke-linecap="round"/>
    </g>')
}

# Druga ilustracja ma osobne rysunki głów, kadrowane jak tablice atlasu.
pg_portrait <- function(i, x) {
  face <- c(
    '<path fill="#fffdf1" d="M39 6Q9 25 1 77L51 84Z"/>
     <circle cx="22" cy="-17" r="10" fill="white"/><circle cx="22" cy="-17" r="7"/>
     <path fill="#a1513e" d="M36-11L74-1 35 6Z"/><path d="M34-17Q59-14 74-1L36-6Z"/>',
    '<path fill="#fffcf4" d="M-45 0Q-16-40 44-21L53 72-20 89Z"/>
     <path d="M-46-3Q-23 20 47 26" stroke="#142842" stroke-width="5" fill="none"/>
     <path d="M37-16Q66-10 77 3L39 0Z"/><circle cx="18" cy="-14" r="5"/>',
    '<path fill="white" d="M-47-29Q-24-62 19-44L5-37 12-36-16-23-12-19-30-15Z"/>
     <path fill="#fffcf4" d="M43 6Q8 31 5 80L55 84Z"/>
     <path fill="#ff9636" d="M31-15Q66-14 79-2L33 5Z"/><path d="M37-14Q68-12 79-2L44-7Z"/>
     <circle cx="16" cy="-17" r="6" fill="#d68541"/><circle cx="16" cy="-17" r="4"/>')
  paste0('<g transform="translate(',x,' 124)">
    <circle r="100" fill="',c("#c1e1ea","#f4d2a9","#b8dccc")[i],'"/>
    <g clip-path="url(#pg08-medallion)" fill="#142842">
      <path d="M-84 104Q-51 56-50-6C-51-73 35-73 43-15L54 53 73 103Z"/>',
    face[i],'<circle cx="',c(24,20,18)[i],'" cy="',c(-19,-16,-19)[i],'" r="1.6" fill="white"/>
    <path d="M-62 87L-43 50M-50 90L-31 55M-37 94L-21 62" stroke="#436283" stroke-width="4" stroke-linecap="round"/>
    </g></g>')
}

pg_bird_art <- function(variant) {
  ice <- variant == "A"
  x <- c(132,390,648)
  scene <- if (ice) paste0(
    '<rect width="780" height="320" rx="18" fill="#d6edf0"/>
    <circle cx="608" cy="82" r="55" fill="#ffce88"/>
    <path fill="#98bfce" d="M0 124L83 67 156 131 293 45 392 142 449 97 552 158 723 69 780 117V213H0Z"/>
    <path fill="#f3fbfd" d="M0 124L83 67 134 112 86 91 63 108 68 95ZM156 131L293 45 362 113 305 87 310 102 271 80ZM585 141L723 69 780 117 730 97 700 119 708 95Z"/>
    <path fill="#609aa9" d="M0 166L138 179 226 139 440 183 494 142 550 171 780 120V236H0Z"/>
    <path fill="#347789" d="M0 193H780V305H0Z"/>
    <path fill="none" stroke="#adcfd6" stroke-width="3" d="M0 206h73m112 14h143m-62-14h68m120 14h125m-70 11h81m142-25h48"/>
    <path fill="#f7fcfc" d="M0 239L188 229 302 253 455 231 530 245 780 218V301Q780 320 762 320H18Q0 320 0 302Z"/>
    <path fill="#d1e6ed" d="M0 264L188 229 87 253 160 251ZM456 285L780 218 691 250 744 244Z"/>
    <path stroke="#37596e" stroke-width="3" fill="none" d="M328 29q12-3 20 6 6-12 22-13m26 45q9-2 16 6 8-11 20-10"/>',
    pg_profile(1,x[1],1.04),pg_profile(2,x[2],1.07),pg_profile(3,x[3],-1.34)
  ) else paste0('<defs><clipPath id="pg08-medallion"><circle r="100"/></clipPath></defs>',
                 paste(vapply(1:3,function(i) pg_portrait(i,x[i]),""),collapse=""))
  tags$div(class = "pg-atlas",
    tags$div(class = "pg-inquiry", "Czy Gentoo są najcięższe?"),
    HTML(paste0('<svg viewBox="0 0 780 ',if(ice) 320 else 246,'" role="img" aria-label="',
      if(ice) "Trzy pingwiny na lodzie. Gentoo jest największy." else "Portrety trzech gatunków pingwinów.",
      '">',scene,'</svg>')),
    tags$div(class = "pg-species",lapply(c("Adelie","Chinstrap","Gentoo"),tags$span)))
}

pg_route_art <- function(route, variant) {
  question <- route == "pomysl"
  labels <- if (question) c("zjawisko i pytanie", "dane, które na nie odpowiedzą") else
    c("zbiór z dziedziny, którą znacie", "pytania i wybór najciekawszych")
  # A: biurko z dokumentami. B: wybór jednej z kilku gałęzi.
  sheet <- function(x,y,angle = 0) paste0('<g transform="translate(',x,' ',y,') rotate(',angle,')">
    <rect x="-48" y="-55" width="96" height="110" rx="6" fill="var(--upwr-surface)" stroke="currentColor" stroke-width="3"/>
    <path d="M-34-35H34" stroke="var(--upwr-cat-niebo)" stroke-width="12"/>
    <path d="M-34-14H34M-34 2H34M-34 18H34M-34 34H34M-12-22V42M12-22V42" stroke="currentColor" stroke-opacity=".5" stroke-width="3"/></g>')
  bubble <- function(x,y,r) sprintf('<g transform="translate(%g %g)"><circle r="%g" fill="var(--upwr-accent)"/>
    <text text-anchor="middle" y="%g" fill="white" font-size="%g" font-weight="700">?</text></g>',x,y,r,r*.49,r*1.4)
  art <- if (variant=="A") paste0(
    '<path d="M305 105H465M447 87L465 105 447 123" stroke="currentColor" stroke-width="4" fill="none"/>',
    if(question) paste0(bubble(195,98,60),sheet(555,102,-15),sheet(631,102,12),sheet(591,98),
      '<circle cx="605" cy="106" r="36" stroke="var(--upwr-cat-szalwia)" fill="none" stroke-width="8"/>
      <path d="M632 133l43 43" stroke="var(--upwr-cat-szalwia)" stroke-width="12" stroke-linecap="round"/>')
    else paste0(sheet(195,98),bubble(521,72,23),bubble(573,120,49),bubble(665,108,22),bubble(635,48,17))
  ) else paste0(
    '<path d="M195 98C420 98 352 22 510 22M195 98C420 98 352 174 510 174" fill="none" stroke="currentColor" stroke-width="3" stroke-dasharray="7 7" opacity=".5"/>
    <path d="M195 98H510M491 81L510 98 491 115" fill="none" stroke="var(--upwr-cat-szalwia)" stroke-width="6"/>',
    if(question) bubble(195,98,47) else sheet(195,98),
    paste(vapply(c(22,98,174),function(y) paste0('<g transform="translate(585 ',y,') scale(.53)" opacity="',
      if(y==98) 1 else .4,'">',if(question) sheet(0,0) else bubble(0,0,50),'</g>'),""),collapse=""))
  tags$div(class="pg-road",HTML(paste0('<svg viewBox="0 0 780 200" aria-hidden="true">',art,'</svg>')),
           tags$div(lapply(labels,tags$span)))
}

# Wcześniejsze wpisy można ponownie odczytać. Przyszłe pozostają poza HTML karty.
pg_fold_card <- function(values, stage = 1L) {
  id <- paste0("pg_card_", stage)
  tags$div(class = "pg-folds",
    lc_toolbar(
      if (stage > 1) lc_action(paste0(id, "_new"), "Bieżący etap"),
      lc_action(paste0(id, "_close"), "Zwiń wszystkie", variant = "ghost"),
      lc_action(paste0(id, "_all"), "Rozwiń wszystkie", variant = "ghost")
    ),
    lapply(seq_along(pg_karta_fields), function(i) {
      key <- names(pg_karta_fields)[i]
      state <- if (stage == 1) "guide" else if (pgw_karta_when[[key]] > stage) "empty" else
        if (pgw_karta_when[[key]] == stage) "new" else "done"
      header <- tagList(
        tags$span(class = "pg-fold-num", sprintf("%02d", i)),
        tags$span(class = "pg-fold-title", pg_karta_fields[[key]]),
        tags$span(class = "pg-fold-status", switch(state, new = "nowe", done = "wypełnione wcześniej",
                                                   empty = "jeszcze puste", guide = "")))
      if (state == "empty") return(tags$div(class = "pg-fold-empty", header))
      value <- values[[key]]
      if (stage > 1 && key %in% c("pytania", "hipotezy")) {
        lines <- strsplit(value, " (?=(?:H[0-9]+:|[0-9]+[.]) )", perl = TRUE)[[1]]
        value <- tags$ul(lapply(lines, tags$li))
      }
      tags$details(class = paste("pg-fold", paste0("is-", state)),
        open = if (state == "new") NA,
        tags$summary(header), tags$div(class = "pg-fold-content", value))
    }))
}
