# ============================================================================
# Rozdział 8: Quiz — zbiór danych, hipoteza, plan, model językowy
# ============================================================================

# Pytania w JSON: scenario, question, options (4), correct (numer od 1), explanation.
.load_quiz_questions_projekt <- function() {
  json_path <- file.path(app_dir, "modules", "quiz_projekt_grupowy.json")
  jsonlite::fromJSON(json_path, simplifyDataFrame = FALSE)$questions
}

QUIZ_PROJEKT_MAX_QUESTIONS <- 8

ch8_ui <- list(
  id    = "ch8",
  num   = "8",
  title = "Quiz",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 08 · Projekt grupowy",
      num    = "08",
      title  = "Quiz",
      lead   = "Każde pytanie opisuje sytuację z pierwszej części projektu:
                wybór zbioru, sformułowanie hipotezy, plan analizy albo
                rozmowę z modelem językowym. Quiz losuje 8 pytań z puli 12;
                możesz go powtarzać."
    ),

    figure_panel(
      label = "Ryc. 8.1",
      title = "Quiz",
      # Quiz prowadzi przeglądarka (shared/lc_quiz.js): losowanie, ocena, wynik.
      lc_tile_quiz("ch8", .load_quiz_questions_projekt(), n = QUIZ_PROJEKT_MAX_QUESTIONS,
        summary = c(
          "90" = "Bardzo dobrze, możecie zaczynać kartę projektu.",
          "70" = "Dobry wynik.",
          "50" = "Warto wrócić do rozdziałów 02 i 03.",
          "0"  = "Wróć do rozdziałów 02–04 i spróbuj ponownie."
        ))
    ),

    lc_p("Następny krok to karta projektu. Wypełnijcie ją według rozdziału 1
      i sprawdźcie listą kontrolną z rozdziału 4.")
  )
)
