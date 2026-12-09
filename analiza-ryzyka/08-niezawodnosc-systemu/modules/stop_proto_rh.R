# PUNKTY STOP — grupa rh: P27 ---------------------------------------------------
#
#   s8p_27_ui — piaskownica „Zbuduj własny schemat blokowy” (P27, rozdział 8).
#               Kontener dla modules/budowniczy.js: przeglądarka rysuje schemat,
#               obsługuje przeciąganie bloków i liczy R systemu, istotności
#               Birnbauma, drogi sukcesu i przekroje minimalne.
# Wymaga: stop_proto_common.R.

s8b_css <- tags$style(HTML("
  .s8b-bar { display: flex; flex-wrap: wrap; gap: .5rem .7rem; align-items: center; margin-bottom: .5rem; }
  .s8b-bar-label { font-size: .85rem; color: var(--upwr-ink-soft); margin-left: .6rem; }
  .s8b-chip { border: 1.8px dashed var(--upwr-accent); border-radius: 6px; padding: .42rem .9rem; font-weight: 600;
    color: var(--upwr-accent); background: var(--upwr-surface); cursor: grab; touch-action: none; user-select: none; }
  .s8b-chip:focus-visible { outline: 2px solid var(--upwr-accent); outline-offset: 2px; }
  .s8b-chip.is-off { opacity: .45; cursor: not-allowed; }
  .s8b-btn { font: inherit; font-size: .92rem; padding: .36rem .8rem; border-radius: 6px; cursor: pointer;
    border: 1.4px solid var(--upwr-rule); background: var(--upwr-surface); color: var(--upwr-ink); }
  .s8b-btn:hover:not(:disabled) { border-color: var(--upwr-ink-soft); }
  .s8b-btn:disabled { opacity: .45; cursor: not-allowed; }
  .s8b-btn-danger { color: var(--upwr-accent); border-color: var(--upwr-accent); }
  .s8b-stage { overflow-x: auto; padding: .4rem 0 .2rem; border-top: 1px solid var(--upwr-rule); border-bottom: 1px solid var(--upwr-rule); }
  .s8b-svg { user-select: none; }
  .s8b-blk { cursor: grab; touch-action: none; }
  .s8b-blk:focus-visible { outline: 2px solid var(--upwr-accent); outline-offset: 2px; }
  .s8b .s8b-blk.is-sel rect { stroke: var(--upwr-accent); stroke-width: 3.6; fill: color-mix(in srgb, var(--upwr-accent) 8%, var(--upwr-surface)); }
  .s8b-blk.is-moving { opacity: .35; }
  .s8b.is-drag, .s8b.is-drag .s8b-blk { cursor: grabbing; }
  .s8b-drop { stroke: var(--upwr-accent); stroke-width: 7; stroke-linecap: round; }
  .s8b-ghost { position: fixed; z-index: 9999; pointer-events: none; transform: translate(-50%, -170%);
    padding: .34rem .8rem; border-radius: 6px; font-weight: 600; font-family: var(--upwr-sans);
    background: var(--upwr-surface); color: var(--upwr-ink); border: 2px solid var(--upwr-accent); box-shadow: 0 4px 14px rgba(0,0,0,.18); }
  .s8b-status { min-height: 1.5em; margin: .35rem 0; font-size: .95rem; color: var(--upwr-accent); font-weight: 600; }
  .s8b-editor { display: flex; flex-wrap: wrap; gap: .7rem 1.3rem; align-items: flex-end; padding: .7rem .9rem; margin-bottom: .9rem;
    border: 1px solid var(--upwr-rule); border-radius: 8px; background: var(--upwr-surface-sunken); }
  .s8b-hint { margin: 0; color: var(--upwr-ink-soft); font-size: .9em; }
  .s8b-field { display: flex; flex-direction: column; gap: .25rem; font-size: .88rem; font-weight: 600; }
  .s8b-field input[type='text'] { font: inherit; font-weight: 400; padding: .3rem .5rem; width: 12rem;
    border: 1.4px solid var(--upwr-rule); border-radius: 6px; background: var(--upwr-surface); color: var(--upwr-ink); }
  .s8b-field-r { min-width: 14rem; }
  .s8b-field-r output { font-family: var(--upwr-mono); margin-left: .3rem; }
  .s8b-field input[type='range'] { accent-color: var(--upwr-accent); width: 100%; }
  .s8b-actions { display: flex; flex-wrap: wrap; gap: .5rem; }
  .s8b-reads { justify-content: flex-start; margin: 0 0 .6rem; }
  .s8b-formula { margin: .2rem 0 .6rem; font-size: .9em; }
  .s8b-legend { color: var(--upwr-ink-subtle); font-size: .9rem; }
  .s8b-table { width: 100%; border-collapse: collapse; margin: 0 0 .8rem; font-size: .85em; }
  .s8b-table th, .s8b-table td { text-align: left; padding: .34rem .6rem .34rem 0; border-bottom: 1px solid var(--upwr-rule); vertical-align: middle; }
  .s8b-table thead th { font-size: .82rem; color: var(--upwr-ink-soft); font-weight: 600; }
  .s8b-table tbody th { font-weight: 400; }
  .s8b-table tr.is-top th { font-weight: 700; }
  .s8b-table td { font-family: var(--upwr-mono); }
  .s8b-meter { display: inline-block; width: min(11rem, 40%); height: .8rem; margin-right: .6rem; vertical-align: middle;
    border-radius: 3px; background: var(--upwr-surface-sunken); border: 1px solid var(--upwr-rule); overflow: hidden; }
  .s8b-meter i { display: block; height: 100%; background: var(--upwr-ink-subtle); }
  .s8b-table tr.is-top .s8b-meter i { background: var(--upwr-accent); }
  .s8b-sets { margin: .5rem 0 .2rem; font-size: .88em; line-height: 1.5; }
  .s8b-sets-list { display: block; margin-top: .25rem; line-height: 2; }
  .s8b-set { display: inline-block; margin: 0 .35rem 0 0; padding: 0 .55rem; line-height: 1.6; border-radius: 999px; font-size: .9rem;
    border: 1px solid var(--upwr-rule); background: var(--upwr-surface-sunken); white-space: nowrap; }
  .s8b-more { color: var(--upwr-ink-subtle); font-size: .9rem; }
"))

s8b_preset <- function(act, label) tags$button(type = "button", class = "s8b-btn", `data-s8b-act` = act, label)

s8p_27_ui <- s8p_panel("P27", "piaskownica", "Zbuduj własny schemat blokowy", s8p_css, s8b_css,
  tags$div(class = "s8b", `data-s8b` = "1",
    tags$div(class = "s8b-bar",
      tags$div(class = "s8b-chip", `data-s8b-new` = "1", role = "button", tabindex = "0",
        `aria-label` = "Nowy blok: przeciągnij na schemat albo naciśnij Enter", "+ Nowy blok"),
      tags$span(class = "s8b-bar-label", "Zacznij od:"),
      s8b_preset("mixed", "Układ mieszany"), s8b_preset("series", "Szereg"),
      s8b_preset("parallel", "Układ równoległy"), s8b_preset("lines", "Dwie linie")),
    tags$div(class = "s8b-stage", `data-s8b-stage` = "1"),
    tags$div(class = "s8b-status", `data-s8b-status` = "1", role = "status", `aria-live` = "polite"),
    tags$div(class = "s8b-editor", `data-s8b-editor` = "1"),
    tags$div(`data-s8b-results` = "1")),
  lc_caption("Lewa i prawa krawędź bloku albo grupy łączy szeregowo, górna i dolna równolegle. Schemat może mieć do ośmiu bloków; wszystkie liczby zakładają niezależne awarie elementów."))
