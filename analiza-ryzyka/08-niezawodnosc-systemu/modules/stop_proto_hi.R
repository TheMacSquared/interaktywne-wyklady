# PROTOTYPY PUNKTÓW STOP (2026-12-24) — grupa „hi”: historia na otwarcie wykładu --
#
#   s8p_28_ui — P28 przypadek (kadry SVG z R): lot British Airways 9 w chmurze
#               popiołu wulkanicznego (rozdział 00 „Wprowadzenie”)
# Wymaga: stop_proto_common.R (s8p_*), historia.R (h8_frames: rysunki, teksty
# i źródła). JS: sceny.js (scena „kadry”).

s8p_28_ui <- s8p_frames_ui("P28", "przypadek", "Awaria czterech silników w locie British Airways 9 (1982)",
  h8_frames, function(i) h8_frames[[i]]$svg)
