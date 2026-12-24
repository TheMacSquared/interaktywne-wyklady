# Historia na otwarcie wykładu 08: lot British Airways 9 (rozdział 00).
# Narzędzia: R/risk_story.R. Kadry osadza stop_proto_hi.R jako punkt P28.
#
# Źródła faktów: „British Airways Flight 009” (Wikipedia); J. Albright,
# „Case Study: British Airways 9” (code7700.com). Źródła podają ponowny rozruch
# na wysokości 12 000–13 500 stóp (około 4 km). Noc była bezksiężycowa (nów 21 czerwca).

# Boeing 747 z boku, dziób w prawo; (0, 0) w środku kadłuba, długość około 410.
.h8_pod <- function(x, y, s = 1, on = TRUE) rs_at(x, y, sx = s, rs_p("M-26-8H14Q22-6 22 0Q22 6 14 8H-26L-34 4V-4Z", "#e8eef0"), rs_p("M-34 1H22Q21 7 14 8H-26L-34 4Z", "#9db7c4"), rs_box(12, -8, 5, 16, "#365475"),
  if (on) rs_p("M-34-4L-62 0L-34 4Z", "#ffce88") else "")
.h8_plane <- function(on = TRUE) paste0(
  rs_p("M52-22L14-62H-10L-6-22Z", "#6f8ea3"), .h8_pod(38, -37, .62, on), .h8_pod(22, -54, .54, on),
  rs_p("M-160-16L-206-98H-168L-96-24Z", "#24476a"), rs_p("M-206-98H-168L-126-52H-180Z", "#c23b2e"), rs_p("M-190-70L-151-79L-132-58L-178-52Z", "#f7fcfc"),
  rs_p("M-206-4Q-168-22-112-26H62Q82-46 116-45Q152-43 170-22Q190-14 200 4Q190 20 152 24H-92Q-164 14-206-4Z", "#f7fcfc"), rs_p("M-206-4Q-160 0-80 4H200Q190 20 152 24H-92Q-164 14-206-4Z", "#24476a"),
  rs_l("M-196-5Q-150-1-80 2H198", "#c23b2e", 2.4), rs_dots(seq(-126, 148, 10), -10, 2.5, "#ffb75f"), rs_dots(seq(78, 134, 9), -32, 2.3, "#ffb75f"), rs_p("M146-37Q160-32 168-22H150Z", "#142842"), rs_box(c(-140, -20, 112), -16, 6, 15, "#adcbd8", 1),
  rs_p("M-158-6L-222 18H-246L-198-10Z", "#8fb0c2"),
  .h8_pod(-36, 46, .92, on), .h8_pod(-84, 78, .84, on),
  rs_p("M54 10Q20 2-8 6L-132 92H-166L-74 10Q-4 22 54 10Z", "#c3d6df"), rs_p("M-40 16L-150 92H-166L-74 10Z", "#8fa9b8"), rs_dots(-150, 92, 3, "#c23b2e"))
# Cztery silniki od przodu ze znakiem pracy, od lewej do prawej.
.h8_engine <- function(x, y, on) rs_at(x, y, rs_dots(0, 0, 21, "#d6e1e6"), rs_dots(0, 0, 17, "#142842"),
  paste(vapply(seq(0, 330, 30), function(a) rs_at(0, 0, rotate = a, rs_p("M0 0C-6-4-5-13 1-15Q6-9 0 0Z", if (on) "#87c4c6" else "#4d6072")), ""), collapse = ""), rs_dots(0, 0, 4, if (on) "#ffce88" else "#8ea6b8"), rs_badge(15, 16, on, 8))
.h8_panel <- function(x, y, on, label) paste0(sprintf('<rect x="%g" y="%g" width="238" height="92" rx="10" fill="#f7fcfc" stroke="%s" stroke-width="2"/>', x, y, if (on) "#24704a" else "#931a34"),
  paste(vapply(0:3, function(i) .h8_engine(x + 35 + i * 56, y + 32, on), ""), collapse = ""), rs_text(x + 119, y + 80, label, 15, "#142842", 700))
.h8_night <- paste0(rs_box(0, 0, 800, 318, "#142842"), rs_p("M0 92Q220 72 430 94T800 82V318H0Z", "#1b3553"), rs_p("M0 168Q260 148 520 170T800 160V318H0Z", "#28496b"), rs_stars(66, 150))
.h8_seafloor <- paste0(rs_p("M0 236Q200 226 400 236T800 232V318H0Z", "#214d5f"), rs_l("M40 250h60m90 8h70m200-10h60m30 14h50", "#4d8193", 2.6, `stroke-linecap` = "round"))
# Smuga popiołu: trzy warstwy kłębów.
.h8_ash <- function(dy, fill, r = 44, shift = 0) rs_dots(seq(-20, 840, 62) + shift, 120 + dy + 14 * sin(seq(0, 13) * 1.7 + shift), r + 9 * cos(seq(0, 13) * 2.3), fill)
.h8_specks <- function(n, x0, y0, w, h, r = 1.6) rs_dots((seq_len(n) * .7548777) %% 1 * w + x0, (seq_len(n) * .5698403) %% 1 * h + y0, r + (seq_len(n) %% 3) * .6, "#2b2420")
.h8_palm <- function(x, y, s = 1, fill = "#0f1e30") rs_at(x, y, sx = s, rs_p("M-5 0Q2-46 14-86L20-84Q10-44 5 0Z", fill), paste(vapply(c(-150, -115, -70, -25, 12, 40), function(a) rs_at(17, -86, rotate = a, rs_p("M0 0Q24-18 56 2Q28-4 0 5Z", fill)), ""), collapse = ""))

h8_frames <- list(
  list(name = "Cztery silniki",
    text = "24 czerwca 1982 roku Boeing 747 linii British Airways leciał nocą z Kuala Lumpur do Perth. Na pokładzie było 247 pasażerów. Samolot miał cztery silniki, a utrata jednego z nich nie przerywa lotu. Trudno o lepszy przykład zapasu.",
    svg = rs_scene("h8-a", "Boeing 747 leci w nocy nad oceanem, wysoko nad chmurami. Pracują wszystkie cztery silniki.",
      .h8_night, .h8_seafloor, rs_cloud(610, 226, 1.1, "#3d5f80"), rs_cloud(90, 214, 1, "#3d5f80"),
      rs_at(300, 116, .h8_plane(TRUE), sx = 1.16, rotate = -3),
      rs_cloud(170, 284, 1.7, "#4b6e8f"), rs_cloud(420, 300, 1.6, "#5b7f9e"), rs_cloud(690, 296, 1.5, "#4b6e8f"), rs_p("M0 306Q200 284 420 304T800 294V318H0Z", "#5b7f9e"),
      .h8_panel(542, 24, TRUE, "pracują 4 z 4 silników"), tag = "Ocean Indyjski, 11 km nad wodą", tag_fill = rs_col$navy)),
  list(name = "Awaria wszystkich silników",
    text = "Na południe od Jawy w ciągu kilku minut zgasły wszystkie cztery. Kapitan Eric Moody powiedział pasażerom, że mają mały problem: stanęły wszystkie silniki. Samolot szybował, a załoga przez kilkanaście minut próbowała je uruchomić.",
    svg = rs_scene("h8-b", "Ten sam samolot opada w mętnym, ciemnym powietrzu. Dziób i krawędzie skrzydeł jarzą się, silniki nie pracują.",
      rs_box(0, 0, 800, 318, "#142842"), rs_p("M0 92Q220 72 430 94T800 82V318H0Z", "#1a2f49"), rs_p("M0 168Q260 148 520 170T800 160V318H0Z", "#233c58"), .h8_seafloor,
      .h8_ash(-64, "#2d3b4d", 40, 10), .h8_ash(30, "#364456", 46, 34), rs_p("M0 180Q200 160 400 186T800 176V212Q600 226 400 212T0 214Z", "#364456"),
      rs_l("M36 60Q200 74 330 116T620 214", "#adcbd8", 2, `stroke-dasharray` = "6 7"), rs_p("M612 204L632 218L610 224Z", "#adcbd8"),
      rs_at(290, 136, sx = 1.04, rotate = 9, .h8_plane(FALSE), rs_l("M170-22Q190-14 200 4Q196 12 186 17", "#8fd8f0", 4, `stroke-linecap` = "round"), rs_l("M206-16l14-10M210 0l18-2M206 14l14 8M190-28l8-14", "#c8f0fa", 2.6, `stroke-linecap` = "round"), rs_l("M-12 9L-131 91", "#8fd8f0", 3, `stroke-linecap` = "round"), rs_l("M-8 40l11-5M-7 47h12M-9 54l10 5M-59 72l10-5M-58 79h11M-60 85l9 5", "#c8f0fa", 2.2, `stroke-linecap` = "round")),
      .h8_specks(90, 10, 20, 780, 200, 1),
      .h8_panel(542, 24, FALSE, "pracuje 0 z 4 silników"), tag = "Lot szybowy na południe od Jawy", tag_fill = rs_col$navy)),
  list(name = "Wspólna przyczyna",
    text = "Silniki nie zepsuły się niezależnie od siebie. Samolot wleciał w chmurę popiołu z wulkanu Galunggung i każdy silnik zassał to samo powietrze. Radar pogodowy nie ostrzegł załogi, bo wykrywa wilgoć, a popiół był suchy. Gdyby awarie były niezależne, utrata czterech silników naraz byłaby niemal niemożliwa.",
    svg = rs_scene("h8-c", "Wulkan Galunggung wyrzuca słup popiołu. Chmura rozciąga się na trasę samolotu, w zbliżeniu popiół wpada do silnika.",
      .h8_night, rs_p("M0 246L96 214L150 226L300 214L460 232L800 222V318H0Z", "#1f3f52"),
      # Słup i chmura popiołu
      rs_p("M150 176Q120 120 156 92Q120 60 164 36L250 30Q292 58 250 92Q286 128 214 176Z", "#6b6058"), .h8_ash(-52, "#5a5049", 46, 160), .h8_ash(-26, "#6b6058", 46, 190), .h8_ash(4, "#7f7268", 38, 176), rs_p("M250 84H800V146Q560 158 330 138Z", "#7f7268"),
      rs_dots(c(150, 196, 246, 214, 176), c(66, 44, 62, 100, 108), c(38, 42, 38, 34, 32), c("#6b6058", "#7f7268", "#7f7268", "#93857a", "#7f7268")), rs_dots(c(300, 352, 410), c(44, 40, 46), c(30, 28, 26), "#93857a"),
      # Wulkan
      rs_p("M10 270L128 184L160 170H206L238 184L366 270V318H0Z", "#2c3648"), rs_p("M206 170L238 184L366 270H236L214 214Z", "#1d2636"), rs_p("M156 172Q182 184 210 172L204 158Q182 166 162 158Z", "#d7633c"), rs_l("M172 176Q166 202 178 222T170 262M196 176Q206 200 198 226", "#d7633c", 5, `stroke-linecap` = "round"), rs_l("M172 176Q166 202 178 222T170 262", "#ffce88", 1.8, `stroke-linecap` = "round"), rs_l("M182 160Q176 134 186 112M196 158Q206 138 200 122M168 158Q158 142 162 128", "#ffb75f", 3, `stroke-linecap` = "round"),
      rs_p("M0 270Q110 250 230 268T470 268T800 260V318H0Z", "#17303f"), .h8_palm(430, 306, .62), .h8_palm(468, 312, .8), rs_p("M340 300Q500 278 800 294V318H300Z", "#0f1e30"),
      rs_at(420, 110, .h8_plane(FALSE), sx = .56, rotate = 7), .h8_specks(130, 262, 50, 530, 110, 1.1),
      rs_lens("h8-cl", 690, 206, 74, "M452 142L540 176L618 194", rs_box(-74, -74, 148, 148, "#7f7268"), rs_dots(0, 0, 56, "#d6e1e6"), rs_dots(0, 0, 47, "#142842"), paste(vapply(seq(0, 330, 30), function(a) rs_at(0, 0, rotate = a, rs_p("M0 0C-16-10-14-36 2-42Q16-26 0 0Z", "#5d6f7c")), ""), collapse = ""), rs_dots(0, 0, 10, "#adb9bf"), .h8_specks(80, -68, -68, 136, 136, 2)),
      rs_card(528, 14, 256, "Jedna chmura popiołu", "to samo powietrze w czterech silnikach"), tag = "Wulkan Galunggung, Jawa", tag_fill = rs_col$navy)),
  list(name = "Wyjście z chmury",
    text = "Poniżej chmury silniki dały się uruchomić. Jeden trzeba było później znowu wyłączyć, ale samolot wylądował w Dżakarcie i nikt nie zginął. O losie lotu zdecydowała nie tylko liczba silników, lecz także to, co było dla nich wspólne.",
    svg = rs_scene("h8-d", "Samolot leci pod warstwą popiołu w stronę świateł Dżakarty. Silniki znów pracują.",
      rs_box(0, 0, 800, 318, "#1b3553"), rs_p("M0 130Q260 112 520 132T800 124V318H0Z", "#28496b"), rs_p("M0 190Q260 176 520 192T800 184V318H0Z", "#3d6280"),
      rs_box(0, 0, 800, 24, "#4d4540"), .h8_ash(-128, "#5a5049", 40, 0), .h8_ash(-116, "#6b6058", 28, 30), .h8_specks(46, 10, 4, 780, 44, 1),
      # Miasto
      local({ i <- 0:27; x <- 356 + i * 16.4; h <- c(28, 40, 22, 54, 36, 66, 30, 46, 78, 34, 52, 26, 60, 42, 30, 70, 38, 48, 24, 56, 34, 44, 62, 30, 40, 26, 50, 32)
        paste0(rs_box(x, 254 - h, 15, h, rep_len(c("#20344f", "#1a2c45", "#263f5e"), 28)), rs_dots(rep(x + 4, 2), 254 - h + rep(c(8, 17), each = 28), 1.5, "#ffce88"), rs_dots(rep(x + 10, 2), 254 - h + rep(c(13, 22), each = 28), 1.5, "#ffce88")) }),
      rs_p("M554 254L557 180H561L564 254Z", "#fffdf3"), rs_p("M556 180Q554 171 559 164Q566 171 562 180Z", "#ffb75f"),
      rs_p("M0 246Q160 232 340 248T800 246V318H0Z", "#17303f"), rs_p("M470 318L604 258H624L700 318Z", "#33455c"), rs_l("M585 318L613 260", "#fffdf3", 3, `stroke-dasharray` = "10 7"), rs_dots(c(488, 516, 542, 566, 587, 604, 625, 639, 654, 671, 690), c(310, 297, 285, 274, 265, 257, 257, 268, 281, 295, 310), c(4, 3.6, 3.2, 2.8, 2.4, 2, 2, 2.4, 2.8, 3.4, 4), "#ffce88"),
      .h8_palm(748, 312, 1.15), .h8_palm(784, 318, .85), rs_p("M680 318Q740 296 800 300V318Z", "#0f1e30"),
      rs_at(276, 150, .h8_plane(TRUE), sx = 1.1, rotate = 5), rs_p("M494 172L700 214L690 236Z", "#ffce88", opacity = .16),
      .h8_panel(542, 62, TRUE, "silniki znów pracują"), tag = "Podejście do Dżakarty", tag_fill = rs_col$navy))
)
