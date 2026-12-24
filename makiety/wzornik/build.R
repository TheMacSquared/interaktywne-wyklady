# Rscript makiety/wzornik/build.R
source("shared/lc_story.R", local = TRUE)
moods <- c(calm="Spokój", listening="Słuchanie", speaking="Mówienie", focused="Skupienie",
  reading="Czytanie", curious="Ciekawość", smile="Uśmiech", pleased="Radość",
  doubtful="Wątpliwość", worried="Niepokój", alert="Zaskoczenie", distressed="Przerażenie", tired="Zmęczenie")
assets <- list()
add <- function(group, name, view, code, note) {
  assets[[length(assets)+1L]] <<- list(group=group, name=name, view=view, code=code,
    note=note, body=eval(parse(text=code), envir=parent.frame()))
}
for (m in names(moods)) {
  add("mimika", moods[[m]], "-69 -94 140 138",
      sprintf('rs_profile("#39798a", "#204855", mood = "%s")', m),
      "Punkt odniesienia leży na kołnierzu. Zbliżenie pokazuje twarz i ramiona.")
}
add("sylwetki", "Na wprost", "-60 -176 120 186", "rs_person()", "Pozycję wyznacza punkt między stopami.")
add("sylwetki", "Zgłoszenie", "-60 -176 120 186",
    'rs_person(top = "#b74d39", shade = "#772f39", arms = "up", long = TRUE, mood = "pleased")',
    "Gest ręki pozostaje widoczny ponad linią ramion.")
add("sylwetki", "Grupa do zliczania", "0 0 120 110",
    'rs_icon(c(23, 60, 97), 72, c("#365475", "#365475", "#ad4935"), 1.5)',
    "W dużej grupie kolor może kodować kategorię.")
for (night in c(FALSE, TRUE)) {
  add("tla", if (night) "Wybrzeże nocą" else "Wybrzeże za dnia", "0 0 800 318",
      if (night) "paste0(rs_night, rs_sea(190, night = TRUE))" else "paste0(rs_coast, rs_sea(190))",
      "Horyzont pozostaje na tej samej wysokości w obu porach dnia.")
}
add("detale", "Mewy", "0 0 180 100", "rs_gulls(32, 54, 1.1)", "Detal dalekiego planu.")
add("detale", "Trawa", "-50 -60 100 70", "rs_grass(0, 0)", "Pierwszy plan u dolnej krawędzi kadru.")
add("detale", "Chmura", "-100 -60 200 100", 'rs_cloud(0, 0, fill = "#adcbd8")', "Kolor można dobrać do pory dnia.")
read <- function(path) paste(readLines(path, warn=FALSE, encoding="UTF-8"), collapse="\n")
scripts <- c("statystyka/R/story_art.js", "shared/prototypy/art.js",
             "shared/prototypy/risk.js", "shared/prototypy/panoramas.js")
payload <- jsonlite::toJSON(list(assets=assets, palette=rs_col, moods=as.list(moods)), auto_unbox=TRUE)
dir.create("dist", showWarnings=FALSE)
writeLines(c(read("makiety/wzornik/index.html"), "<script>", paste0("const catalogue = ", payload, ";"),
  vapply(scripts, read, ""), read("makiety/wzornik/catalogue.js"), "</script></body></html>"),
  "dist/wzornik.html", useBytes=TRUE)
