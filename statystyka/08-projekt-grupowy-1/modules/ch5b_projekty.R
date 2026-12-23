# ============================================================================
# Układ B, rozdziały 5–7: trzy projekty w jednym schemacie
# ============================================================================
# Każdy projekt: pomysł, dane, trudność, pytania i hipotezy, karta.

.pg_project <- function(k, kicker, short, title, lead, idea, data, problem, questions, karta, nxt) {
  sec <- function(i, head) lc_h2(sprintf("ch%d-sec-%02d", k, i), head)
  lecture_chapter(id = paste0("ch", k), num = as.character(k), title = short, content = tagList(
    lc_chapter_hero(kicker = sprintf("Rozdział 0%d · %s", k, kicker), num = paste0("0", k),
                    title = title, lead = lead),
    sec(1, "Pomysł"), idea,
    sec(2, "Dane"), data,
    sec(3, "Trudność"), problem,
    sec(4, "Pytania i hipotezy"), questions,
    sec(5, "Karta projektu"), karta,
    nxt
  ))
}

ch5_ui <- .pg_project(5, "Projekt pierwszy · Pingwiny Palmera",
  short = "Projekt 1. Pingwiny Palmera",
  title = "Predyktory i alternatywne wyjaśnienie",
  lead  = "Predyktory rzadko są od siebie niezależne. Jeśli na każdej wyspie
           żyją inne gatunki, to różnica między wyspami może być różnicą między
           gatunkami. Takie alternatywne wyjaśnienie warto dostrzec i zapisać
           przed analizą.",
  idea = tagList(
    lc_p("Jedna osoba w zespole od lat obserwuje ptaki. W opisie trzech
      gatunków pingwinów znajduje zdanie, że Gentoo jest z nich największy.
      Zespół szybko pyta szerzej: od czego zależy, ile waży pingwin?"),
    pgw_fig_question(ryc(5))
  ),
  data = tagList(
    lc_p("Zespół trafia na pomiary ze stacji badawczej Palmer na Antarktydzie.
      To prawdziwe dane: 344 pingwiny, 17 zmiennych, gotowa tabela z opisem
      i licencją CC0. Projekt jest wymyślony."),
    pgw_fig_dict(ryc(5)),
    lc_p("Do hipotez trafi sześć zmiennych. Region i stadium mają we wszystkich
      wierszach tę samą wartość, a zmienna, która się nie zmienia, nie może
      niczego wyjaśnić. W zbiorze nie ma wieku ptaków."),
    pgw_note_own_data()
  ),
  problem = tagList(
    lc_p("Zespół chce porównać między innymi wyspy. Zanim to zrobi, sprawdza,
      jakie ptaki na nich żyją, jeszcze bez patrzenia na masę."),
    pgw_fig_islands(ryc(5)),
    lc_p("Gentoo żyją tylko na Biscoe, a Chinstrap tylko na Dream. Jeśli wyspy
      różnią się masą ptaków, to może to być różnica gatunków. To właśnie
      o to pyta prowadzący na obronie z rozdziału 1. Zespół zapisuje w planie,
      że porówna wyspy także w obrębie jednego gatunku.")
  ),
  questions = tagList(
    lc_p("Z ogólnego pytania powstaje pięć hipotez. Trzy mają kierunek, a dwie
      mówią tylko, że spodziewamy się różnicy."),
    pg_fig_hypotheses(ryc(5), "pingwiny")
  ),
  karta = figure_panel(label = ryc(5), title = "Karta projektu: pingwiny Palmera",
    pg_karta(pgw_karta_values, label = "Karta projektu: pingwiny Palmera")),
  nxt = lc_chapter_next("06", "Słownik zmiennych i definicja zmiennej zależnej",
    "Drugi projekt: adopcje psów w schronisku.", "ch6")
)

ch6_ui <- .pg_project(6, "Projekt drugi · Adopcje psów w schronisku",
  short = "Projekt 2. Adopcje psów",
  title = "Słownik zmiennych i definicja zmiennej zależnej",
  lead  = "Zmienna zależna musi u wszystkich obserwacji znaczyć to samo. Ta
           sama kolumna z liczbą dni oznacza co innego dla psa adoptowanego,
           odebranego przez właściciela i takiego, który wciąż czeka, dlatego
           zespół porządkuje zmienne w słowniku i zapisuje definicję.",
  idea = tagList(
    lc_p("Dwie osoby z zespołu są wolontariuszami w schronisku dla psów.
      Widzą, że niektóre psy znajdują dom po kilku dniach, a inne czekają
      miesiącami. Pytają: od czego zależy, jak długo pies czeka na adopcję?"),
    sch_fig_question(ryc(6))
  ),
  data = tagList(
    lc_p("Schronisko udostępnia zespołowi zanonimizowany rejestr psów
      przyjętych w 2023 roku: około 1200 psów i 21 kolumn. Projekt i dane są
      wymyślone."),
    sch_fig_dict(ryc(6)),
    lc_more("Podgląd rejestru", sch_fig_preview(ryc(6)))
  ),
  problem = tagList(sch_problem(6), sch_decision()),
  questions = tagList(
    lc_p("Zespół rozkłada pytanie na hipotezy o samym psie, jego ogłoszeniu
      i jego historii. Rycina pokazuje cztery z nich, pozostałe są
      w karcie."),
    pg_fig_hypotheses(ryc(6), "schronisko")
  ),
  karta = figure_panel(label = ryc(6), title = "Karta projektu: adopcje w schronisku", sch_karta()),
  nxt = lc_chapter_next("07", "Łączenie tabel, klucz i jednostka obserwacji",
    "Trzeci projekt: telefon a koncentracja.", "ch7")
)

ch7b_ui <- .pg_project(7, "Projekt trzeci · Telefon a koncentracja",
  short = "Projekt 3. Telefon a koncentracja",
  title = "Łączenie tabel, klucz i jednostka obserwacji",
  lead  = "Gdy dane są w dwóch tabelach, najpierw wybieramy jednostkę
           obserwacji, a potem łączymy tabele po kluczu, który w obu znaczy to
           samo. Kilka pomiarów tej samej osoby nie zastąpi pomiarów kilku
           osób.",
  idea = tagList(
    lc_p("Zespół zna eksperyment z telefonem z wykładu o testowaniu hipotez:
      80 studentów, połowa z telefonem na biurku, połowa z telefonem
      w plecaku. Pyta szerzej: od czego zależy wynik testu koncentracji?"),
    tel_fig_question(ryc(7))
  ),
  data = tagList(
    lc_p("Prowadzący eksperyment udostępniają zespołowi dwie zanonimizowane
      tabele. Pierwsza to ankieta wypełniona przez uczestników, druga
      zawiera wyniki trzech serii testu. Projekt i dane są wymyślone."),
    tel_fig_dict(ryc(7)),
    lc_p("O położeniu telefonu zdecydował los, więc grupy różnią się tylko nim
      i przypadkiem. Snu i nawyków nikt nie losował, dlatego o nich można
      powiedzieć tylko, że współwystępują z wynikiem.")
  ),
  problem = tagList(tel_problem(7), tel_decision(7)),
  questions = tagList(
    lc_p("Pierwsza hipoteza dotyczy samego eksperymentu, następne korzystają także
      z ankiety."),
    pg_fig_hypotheses(ryc(7), "telefon")
  ),
  karta = figure_panel(label = ryc(7), title = "Karta projektu: telefon a koncentracja", tel_karta()),
  nxt = lc_chapter_next("08", "Polecenie dla modelu językowego i weryfikacja źródeł",
    "Jak korzystać ze sztucznej inteligencji przy szukaniu danych.", "ch8")
)
