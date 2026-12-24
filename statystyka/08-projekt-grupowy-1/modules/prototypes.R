# Ryciny w rozdziałach 3–6. Treść i sterowanie pochodzą z oryginalnych paneli.
pg_art_panel <- function(question, alt, art, labels, height = 300) {
  tags$div(class = "pg-atlas",
    tags$div(class = "pg-inquiry", question),
    HTML(paste0('<svg viewBox="0 0 780 ', height, '" role="img" aria-label="', alt, '">',
                paste(art, collapse = ""), '</svg>')),
    tags$div(class = "pg-art-labels", lapply(labels, tags$span)))
}

# Psy w parku oraz portrety z ogłoszeń.
pg_dog <- function(i, portrait) {
  fur <- c("#fdf5db","#e9ac5d","#293b4b")[i]
  ear <- c("#875033","#ad542d","#162532")[i]
  head <- paste0('<g fill="',fur,'">
    <path d="M-50-6Q-55-62 0-58Q54-60 50-4L47 18Q44 48 0 48T-47 20Z"/>',
    c('<path fill="#925430" d="M-48-28Q-35-56-14-55Q5-5-26 8Q-45 12-48-28Z"/>
       <path fill="#925430" d="M-42-25Q-89-17-63-77L-26-52ZM38-38L57-78Q79-8 43-12Z"/>',
      '<path fill="#ae592e" d="M-33-49Q-68-52-71 2Q-72 41-48 21L-32-37M33-49Q68-52 71 2Q72 41 48 21L32-37"/>',
      '<path fill="#17283c" d="M-42-17L-58-73Q-19-63-17-51ZM43-18Q72-11 60-49L29-52Z"/>
       <path fill="#c98149" d="M-32-17Q-24-31-15-19L-17-14ZM15-19Q25-30 32-17L17-14Z"/>')[i],
    '<g fill="#121d28" stroke="#fff9e8" stroke-width="1.5">
      <circle cx="-24" cy="-4" r="6"/><circle cx="24" cy="-4" r="6"/></g>
    <path fill="',if(i==3) "#ca854f" else "#fff9e8",'" d="M-27 21Q-26 1 0 4Q26 1 27 21Q24 47 0 44Q-24 47-27 21"/>
    <path d="M-10 26V38Q0 57 10 38V26" fill="#ec8672"/>
    <path d="M-12 11Q-9 5 0 7Q9 5 12 11Q0 29-12 11" fill="#152639"/>
    <path d="M0 16V23Q-6 33-15 24M0 23Q6 33 15 24" stroke="#172c3c" stroke-width="3" fill="none" stroke-linecap="round"/></g>')
  x <- c(132,390,648)[i]
  if (portrait) return(paste0('<g transform="translate(',x,' 115)">
    <circle r="102" fill="',c("#b5dce1","#f7dfb0","#bddece")[i],'"/>
    <g transform="rotate(',c(-9,6,-3)[i],') scale(1.22)">',head,'</g>
    <path d="M-42 54Q0 70 42 54" stroke="',ear,'" stroke-width="10" fill="none"/>
    <circle cy="72" r="10" fill="#efb541"/></g>'))
  paste0('<g transform="translate(',x,' 275) scale(',c(.73,.93,1.14)[i],')">
    <ellipse rx="87" ry="9" fill="#517879" opacity=".27"/>
    <path d="M32-27Q100-1 94-67" stroke="',ear,'" stroke-linecap="round" stroke-width="17" fill="none"/>
    <path fill="',fur,'" d="M-37-119Q-86-22-52-5H52Q86-22 37-119Z"/>
    <path fill="#fff5da" d="M-22-97Q-20-54 0-34Q20-54 22-97"/>
    <path stroke="',ear,'" stroke-width="3" d="M-30-56L-35-7M30-56L35-7" fill="none"/>
    <path fill="',fur,'" d="M-55 0Q-48-32-15-19L-11 0ZM55 0Q48-32 15-19L11 0Z"/>
    <path d="M-35-108Q0-95 35-108" stroke="#b74036" stroke-width="12" fill="none"/>
    <circle cy="-92" r="8" fill="#f3bd56"/>
    <g transform="translate(0 -147) rotate(',c(-9,6,-3)[i],')">',head,'</g></g>')
}

pg_sch_art <- function(variant) {
  portraits <- variant == "B"
  park <- '<rect width="780" height="300" rx="18" fill="#d9eeed"/>
    <circle cx="110" cy="68" r="40" fill="#ffdb8d"/>
    <path fill="#a6c8b3" d="M0 130Q180 80 350 150T780 114V278H0Z"/>
    <path stroke="#fff5da" stroke-width="13" d="M0 149H780M0 190H780"/>
    <path stroke="#fff5da" stroke-width="20" stroke-dasharray="14 46" d="M0 169H780" transform="translate(0 169) scale(1 5) translate(0 -169)"/>
    <path fill="#82af98" d="M0 200Q175 167 400 205T780 188V285Q780 300 765 300H15Q0 300 0 285Z"/>
    <path fill="#bbd6a5" d="M0 270Q240 220 450 246T780 251V284Q780 300 765 300H15Q0 300 0 284Z"/>'
  pg_art_panel("Dlaczego jedne czekają dłużej?", "Trzy psy i czas oczekiwania na adopcję",
    c(if (!portraits) park, vapply(1:3,pg_dog,"",portrait = portraits)),
    paste(sch_preview$dni_w_schronisku[3:1],"dni"), if (portraits) 230 else 300)
}

# Ten sam zestaw przedmiotów, zmienia się wyłącznie położenie telefonu.
pg_station <- function(x, desk, above) {
  phone <- '<rect x="-17" y="-30" width="34" height="60" rx="6" fill="#1e3346" stroke="#fffaf0" stroke-width="2"/>
    <rect x="-13" y="-25" width="26" height="47" rx="3" fill="#d35048"/>
    <path d="M-7-17H7M-7-12H3" stroke="#ffe1c1" stroke-width="2"/>
    <circle cy="26" r="2" fill="white"/>'
  bag <- paste0('<path d="M-16-37Q0-74 16-37" fill="none" stroke="#223951" stroke-width="8"/>
    <rect x="-42" y="-42" width="84" height="102" rx="26" fill="#276f76"/>
    <path d="M-34-4Q-34-36 0-34Q34-36 34-4" stroke="#66b4ac" stroke-width="3" fill="none"/>',
    if(!desk) paste0('<g transform="translate(0 -6)">',phone,'</g>'),
    '<rect x="-33" y="6" width="66" height="44" rx="9" fill="#154655"/>
    <path d="M-26 16H26" stroke="#78beb2" stroke-width="3"/><path d="M18 16V26" stroke="#ffcb76" stroke-width="4"/>')
  paper <- '<rect x="-54" y="-68" width="108" height="136" rx="4" fill="#fffdf5"/>
    <path d="M-36-48H14" stroke="#233f54" stroke-width="7"/>
    <path d="M-36-25H36M-36-10H21M-36 5H36M-36 20H15M-36 35H29" stroke="#91adb6" stroke-width="4"/>
    <path d="M55-32L30 59" stroke="#ce6133" stroke-width="7"/><path d="M30 59L28 67" stroke="#263746" stroke-width="4"/>'
  paste0('<g transform="translate(',x,' 0)">
    <rect width="380" height="300" rx="16" fill="#d9e8e8"/>',
    if (above) paste0('<rect x="15" y="18" width="350" height="182" rx="8" fill="#e1b583"/>
      <path d="M21 184H358M21 73H358" stroke="#d2a372" stroke-width="3"/>
      <g transform="translate(169 108) rotate(-8)">',paper,'</g>
      <circle cx="66" cy="71" r="25" fill="#fff8e4"/><circle cx="66" cy="71" r="19" fill="#744638"/>
      <g transform="translate(286 242) scale(.86)">',bag,'</g>',
      if(desk) paste0('<g transform="translate(285 113) rotate(9)">',phone,'</g>'))
    else paste0(
      rs_box(16, 0, 348, 132, "#85b8c2"),
      rs_dots(296, 40, 27, "#ffda8d"),
      rs_p("M16 91Q78 48 135 86T267 83T364 72V132H16Z", "#548781"),
      rs_l("M66 0V132M210 0V132M16 55H364", "#fff5db", 6),
      rs_box(10, 126, 360, 9, "#824832"),
      '<svg width="380" height="168" overflow="hidden">',
      rs_at(115, 109, rs_profile("#405d7b", "#253d56", mood = "reading"), sx = 1.18),
      '</svg>
      <path d="M47 196V295M333 196V295" stroke="#334d63" stroke-width="12"/>
      <path d="M49 154H331L365 204H15Z" fill="#e4b782"/><path d="M15 210H365" stroke="#ad744a" stroke-width="12"/>
      <g transform="translate(169 178) scale(.95 .29)">',paper,'</g>
      <path fill="#f7b77f" d="M143 165Q156 148 173 156L185 169L169 178L144 177Z"/>
      <path fill="#527697" d="M55 150Q63 115 87 130L111 157L144 152L151 177L91 184Q66 182 55 150Z"/>
      <path stroke="#b54832" stroke-width="6" d="M156 136L180 178"/>
      <path fill="#f7b77f" d="M153 160Q164 145 171 157L177 164L166 168Z"/>
      <g transform="translate(284 251) scale(.72)">',bag,'</g>',
      if(desk) paste0('<g transform="translate(284 178) scale(1 .52) rotate(15)">',phone,'</g>')),
    '</g>')
}

pg_tel_art <- function(variant) pg_art_panel("Czy telefon obok przeszkadza?",
  "Dwa stanowiska do pisania testu. Telefon na biurku albo schowany w plecaku.",
  c(pg_station(0,TRUE,variant=="B"),pg_station(400,FALSE,variant=="B")),
  c("na biurku","w plecaku"))

# W obu wersjach 4.3 skala jest wspólna dla wszystkich dziewięciu komórek.
pg_island_ink <- function(data) {
  counts <- as.matrix(data[-1])
  rules <- unlist(lapply(seq_len(nrow(counts)), function(i)
    sprintf(".pg-v4-3 tbody tr:nth-child(%d) td:nth-child(%d){--count:%.3f%%;--tone:%.3f%%}",
            i, seq_len(ncol(counts))+1, 100*counts[i,]/max(counts), 38*counts[i,]/max(counts))))
  tags$style(HTML(paste(rules, collapse = "\n")))
}

# Jedna kreska lub kropka na wiersz. Granice trójek i grup są widoczne w odstępach.
pg_units <- function(n, variant) {
  k <- 0:(n-1)
  group <- k %/% (n/2)
  person <- if (n==240) k %/% 3 else k
  x <- if (n==2) c(165,495) else 25 + group*330 + (person%%10)*31
  y <- if (n==2) 58 else 15 + ((person%%40)%/%10)*28
  if (n==240) x <- x + (k%%3-1)*7
  color <- c("var(--upwr-cat-niebo)","var(--upwr-cat-szalwia)")[group+1]
  art <- if (variant=="A") {
    sprintf('<circle cx="%d" cy="%d" r="%g" fill="%s"/>',x,y,
      if (n==2) 35 else if (n==80) 8 else 3,color)
  } else {
    w <- if (n==2) 290 else if (n==80) 21 else 5
    h <- if (n==2) 54 else 18
    sprintf('<rect x="%g" y="%g" width="%d" height="%d" fill="%s" rx="2"/>',x-w/2,y-h/2,w,h,color)
  }
  HTML(paste0('<svg class="pg-units" viewBox="0 0 660 116" aria-hidden="true">',
    paste(art,collapse=""),'</svg>'))
}

# Ta sama próba, zakres osi i dwa kroki co w .tel_svg().
pg_series_art <- function(means, variant) {
  d <- tel_dots
  if (means) d <- stats::aggregate(wynik ~ id, d, mean)
  horizontal <- variant=="B"
  pos <- if (horizontal) 44 + 26*(d$id-1) else 82 + 48*(d$id-1)
  score <- if (horizontal) 80+(d$wynik-30)*8 else 308-(d$wynik-30)*3.6
  offset <- if (means) 0 else rep(c(-7,0,7),12)
  ticks <- seq(40,100,20)
  text <- function(x,y,value) sprintf('<text x="%g" y="%g" text-anchor="middle">%s</text>',x,y,value)
  grid <- if (horizontal) c(
    sprintf('<path d="M%d 32v315"/>',80+(ticks-30)*8),
    text(80+(ticks-30)*8,368,ticks),text(37,49+26*(0:11),1:12),
    text(37,20,"osoba"),text(358,20,"wynik testu (0–100)")) else c(
    sprintf('<path d="M52 %gv0h600"/>',308-(ticks-30)*3.6),
    text(29,313-(ticks-30)*3.6,ticks),text(82+48*(0:11),337,1:12),
    text(348,365,"osoba"),text(135,25,"wynik testu (0–100)"))
  points <- if (horizontal) {
    c(sprintf('<path class="pg-stem" d="M80 %gH%g"/>',pos+offset,score),
      sprintf('<circle cx="%g" cy="%g" r="%g"/>',score,pos+offset,if(means) 6 else 3.4))
  } else {
    c(sprintf('<rect x="%d" y="46" width="40" height="262" rx="7" fill="var(--tint)"/>',62+48*(0:11)),
      sprintf('<circle cx="%g" cy="%g" r="%g"/>',pos+offset,score,if(means) 8 else 5))
  }
  HTML(paste0('<svg class="pg-series" viewBox="0 0 680 380" role="img" aria-label="',
    if(means) "Średnie wyniki 12 osób" else "Trzy serie każdej z 12 osób", '">',
    paste(grid,collapse=""),'<g fill="',if(means) "var(--upwr-accent)" else "var(--sea)",'">',
    paste(points,collapse=""),'</g></svg>'))
}
