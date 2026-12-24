# PROTOTYPY PUNKTÓW STOP (2026-12-24) — grupa „hi”: historia na otwarcie wykładu --
#
#   s8p_28_ui — P28 przypadek (kadry SVG z R): lot British Airways 9 w chmurze
#               popiołu wulkanicznego (rozdział 00 „Wprowadzenie”)
# Wymaga: stop_proto_common.R (s8p_*). JS: sceny.js (scena „kadry”).
#
# Źródła faktów: „British Airways Flight 009” (Wikipedia); J. Albright,
# „Case Study: British Airways 9” (code7700.com). Źródła podają ponowny rozruch
# na wysokości 12 000–13 500 stóp, stąd w tekście „około 4 km”.

s8p28_text <- function(x, y, label, size = 15, fill = "#fff7df", weight = 600, anchor = "middle")
  sprintf('<text x="%g" y="%g" font-size="%g" font-weight="%g" text-anchor="%s" fill="%s">%s</text>',
    x, y, size, weight, anchor, fill, label)

# Silnik widziany od przodu; znak pod gondolą mówi, czy pracuje.
s8p28_engine <- function(x, y, on) {
  blades <- paste(vapply(seq(0, 315, 45), function(a) sprintf(
    '<path transform="rotate(%g)" fill="%s" d="M0 0C-9-6-7-20 1-22Q9-15 0 0Z"/>', a,
    if (on) "#87c4c6" else "#5d6f7c"), character(1)), collapse = "")
  paste0(sprintf('<g transform="translate(%g %g)" stroke="#1d3042" stroke-width="2.2" stroke-linejoin="round" stroke-linecap="round">', x, y),
    '<path fill="#a9bcc4" d="M-9-44H9V-22H-9Z"/>',
    if (on) '<circle r="35" fill="#ffd98a" stroke="none" opacity=".35"/>' else "",
    '<circle r="28" fill="#dfe8e8"/><circle r="23" fill="#24394b"/>', blades,
    sprintf('<circle r="5" fill="%s"/>', if (on) "#ffb747" else "#8b99a1"),
    sprintf('<circle cy="44" r="13" fill="%s" stroke="#fff7df"/>', if (on) "#24745f" else "#b53530"),
    sprintf('<path fill="none" stroke="#fff" stroke-width="3.6" d="%s"/>',
      if (on) "M-6 44L-2 48L6 40" else "M-5 39L5 49M-5 49L5 39"), "</g>")
}

# Boeing 747 od przodu: skrzydła, kadłub z garbem, statecznik, cztery silniki.
s8p28_plane <- function(on) paste0(
  '<g stroke="#1d3042" stroke-width="2.4" stroke-linejoin="round">',
  '<path fill="#2f5673" d="M394 62L397 8H403L406 62Z"/>',
  '<path fill="#c3d2d6" d="M352 104L262 84V78L356 88ZM448 104L538 84V78L444 88Z"/>',
  '<path fill="#e9efec" d="M366 158L60 112V104L362 128ZM434 158L740 112V104L438 128Z"/>',
  '<path fill="#fdf9ec" d="M400 50Q431 50 434 84Q450 102 450 124Q450 172 400 172Q350 172 350 124Q350 102 366 84Q369 50 400 50Z"/>',
  '<path fill="#24394b" d="M375 76Q377 66 387 65L397 64V77L375 82ZM425 76Q423 66 413 65L403 64V77L425 82Z"/>',
  '<path fill="none" stroke="#c9573f" stroke-width="5" d="M353 118Q400 132 447 118"/>',
  '<circle cx="400" cy="146" r="4" fill="#24394b"/></g>',
  paste(vapply(c(155, 270, 530, 645), function(x)
    s8p28_engine(x, if (x %in% c(155, 645)) 164 else 180, on), character(1)), collapse = ""))

s8p28_sky <- paste0(
  '<rect width="800" height="300" rx="6" fill="#1c3550"/>',
  '<path fill="#254663" d="M0 214Q200 190 400 210T800 200V300H0Z"/>',
  paste(sprintf('<circle cx="%g" cy="%g" r="%g" fill="#fff7df" opacity=".85"/>',
    c(48, 112, 196, 248, 312, 470, 520, 596, 668, 612, 86, 330, 766, 22),
    c(42, 78, 30, 60, 26, 34, 58, 22, 84, 66, 24, 70, 92, 88),
    c(1.6, 1.2, 1.8, 1.1, 1.4, 1.6, 1.2, 1.7, 1.3, 1, 1.2, 1, 1.5, 1.2)), collapse = ""),
  '<circle cx="716" cy="46" r="21" fill="#ffe6a6"/><circle cx="707" cy="41" r="18" fill="#1c3550"/>')

# Kłęby popiołu: tył za samolotem, przód z drobinami lecącymi na silniki.
s8p28_puffs <- function(x, y, r, fill, opacity) paste(sprintf(
  '<circle cx="%g" cy="%g" r="%g" fill="%s" opacity="%g"/>', x, y, r, fill, opacity), collapse = "")
s8p28_ash_back <- paste0(
  s8p28_puffs(c(20, 110, 210, 320, 440, 560, 670, 780), c(96, 62, 88, 58, 82, 56, 88, 70),
    c(78, 72, 80, 74, 82, 76, 80, 78), "#75695f", 1),
  s8p28_puffs(c(60, 170, 290, 400, 510, 620, 740), c(170, 190, 178, 200, 180, 192, 176),
    c(82, 80, 84, 88, 82, 80, 86), "#8b7d70", 1))
s8p28_specks <- local({
  i <- 0:139  # ciąg R2: równomierne rozrzucenie bez losowania
  paste(sprintf('<circle cx="%g" cy="%g" r="%g" fill="#33291f"/>',
    (i * .7548777) %% 1 * 780 + 10, (i * .5698403) %% 1 * 226 + 10, 1.4 + (i %% 3) * .7), collapse = "")
})

s8p28_city <- paste0(
  '<path fill="#132638" d="M0 262Q220 246 420 258T800 250V300H0Z"/>',
  paste(sprintf('<circle cx="%g" cy="%g" r="%g" fill="#ffcf73"/>',
    seq(20, 780, 20), 268 + (seq_len(39) * 7) %% 23, 1.6 + (seq_len(39) %% 3) * .5), collapse = ""))

s8p28_label <- function(text, w) paste0(
  sprintf('<rect x="%g" y="263" width="%g" height="28" rx="6" fill="#fdf9ec" stroke="#1d3042" stroke-width="1.6"/>', 400 - w / 2, w),
  s8p28_text(400, 282, text, 15, "#1d3042", 700))

s8p28_scene <- function(i) switch(i,
  s8p_svg(800, 300, "Boeing 747 nocą, widziany od przodu. Pracują wszystkie cztery silniki.",
    s8p28_sky, s8p28_plane(TRUE), s8p28_label("11 km nad ziemią, pracują 4 z 4 silników", 340)),
  s8p_svg(800, 300, "Ten sam samolot na nocnym niebie. Wszystkie cztery silniki stoją.",
    s8p28_sky, s8p28_plane(FALSE), s8p28_label("Lot szybowy, pracuje 0 z 4 silników", 310)),
  s8p_svg(800, 300, "Samolot w chmurze popiołu wulkanicznego. Popiół trafia do wszystkich czterech silników.",
    s8p28_sky, s8p28_ash_back, s8p28_plane(FALSE), s8p28_specks,
    s8p28_label("Jedna chmura popiołu, cztery silniki", 310)),
  s8p_svg(800, 300, "Samolot pod chmurą, nad światłami miasta. Silniki znów pracują.",
    s8p28_sky, s8p28_city, s8p28_plane(TRUE), s8p28_label("Około 4 km nad ziemią, silniki znów pracują", 350)))

s8p28_frames <- list(
  list(name = "Cztery silniki",
    text = "24 czerwca 1982 roku Boeing 747 linii British Airways leciał nocą z Kuala Lumpur do Perth. Na pokładzie było 247 pasażerów. Samolot miał cztery silniki, a utrata jednego z nich nie przerywa lotu. Trudno o lepszy przykład zapasu."),
  list(name = "Awaria wszystkich silników",
    text = "Na południe od Jawy w ciągu kilku minut zgasły wszystkie cztery. Kapitan Eric Moody powiedział pasażerom, że mają mały problem: stanęły wszystkie silniki. Samolot szybował, a załoga przez kilkanaście minut próbowała je uruchomić."),
  list(name = "Wspólna przyczyna",
    text = "Silniki nie zepsuły się niezależnie od siebie. Samolot wleciał w chmurę popiołu z wulkanu Galunggung i każdy silnik zassał to samo powietrze. Radar pogodowy nie ostrzegł załogi, bo wykrywa wilgoć, a popiół był suchy. Gdyby awarie były niezależne, utrata czterech silników naraz byłaby niemal niemożliwa."),
  list(name = "Wyjście z chmury",
    text = "Poniżej chmury silniki dały się uruchomić. Jeden trzeba było później znowu wyłączyć, ale samolot wylądował w Dżakarcie i nikt nie zginął. O losie lotu zdecydowała nie tylko liczba silników, lecz także to, co było dla nich wspólne.")
)

s8p_28_ui <- s8p_frames_ui("P28", "przypadek", "Awaria czterech silników w locie British Airways 9 (1982)",
  s8p28_frames, s8p28_scene)
