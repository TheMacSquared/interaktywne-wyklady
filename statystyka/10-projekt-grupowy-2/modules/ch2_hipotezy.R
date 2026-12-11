# Treść stała (dawniej output$ch2_bundle na serwerze): składana przy budowaniu strony.
ch2_bundle_ui <- function() {
  cards <- lapply(tr_trop_order, function(id) {
    tr <- tr_tropy[[id]]
    tagList(
      lc_h3(tr$short),
      p(tags$strong("Pytanie:"), " ", tr$question),
      p(tags$strong("Robocza hipoteza:"), " ",
        HTML(gsub("`([^`]+)`", "<code>\\1</code>", tr$hypothesis))),
      p(tags$strong("Alternatywne wyjaśnienia:")),
      tags$ul(lapply(tr$alt, tags$li)),
        lc_note("Dostępne i brakujące zmienne", p(HTML(gsub("`([^`]+)`", "<code>\\1</code>", tr$data_check)))),
        lc_note("W analizie", p(HTML(gsub("`([^`]+)`", "<code>\\1</code>", tr$plan_check))))
      )
  })
  tagList(cards)
}

ch2_ui <- lecture_chapter(id = "ch2", num = "2", title = "Hipoteza badawcza i alternatywne wyjaśnienie", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 02 · Oceny zajęć",
    num = "02",
    title = "Hipoteza badawcza i alternatywne wyjaśnienie",
    lead = "Hipoteza badawcza to robocze przypuszczenie o związku między
            zmiennymi. Można ją zawęzić, przeformułować albo porzucić, gdy
            dane jej nie wspierają, a każda ma konkurentów, którzy
            wyjaśniliby ten sam wynik inaczej."
  ),

  proj_stage_map(current = 2),  # Pasek etapów

  lc_h2("ch2-sec-01", "Od pytania do hipotezy badawczej"),

  lc_p("W rozdziale 1 postawiliśmy cel: ", tags$em(tr_goal), " Do celu
    dobraliśmy pięć ", gloss("pytanie badawcze", "pytań badawczych"), ".
    Pytanie wskazuje kierunek, ale nie mówi, jaki wynik byłby zgodny
    z przypuszczeniem, a jaki nie. Potrzebna jest więc ",
    gloss("hipoteza badawcza", "hipoteza badawcza"), ": zdanie twierdzące
    o związku między konkretnymi zmiennymi, które dane mogą wesprzeć albo
    osłabić. Z pytania „czy atrakcyjniejsi prowadzący dostają wyższe
    oceny?” robi się hipoteza „wyższe beauty współwystępuje z wyższym
    eval”. Parę hipotez statystycznych, zerową i alternatywną (wykład 05,
    rozdział 2), zapiszemy dopiero w rozdziale 5, przy wyborze testu."),

  lc_h2("ch2-sec-02", "Alternatywne wyjaśnienia"),

  lc_p("Nawet jeśli dane wesprą hipotezę, nie musi to oznaczać, że jest
    prawdziwa w tej postaci, w jakiej ją zapisaliśmy. Ten sam wynik może
    dawać inny mechanizm. Takie konkurencyjne mechanizmy nazywamy
    alternatywnymi wyjaśnieniami. Jeśli na przykład młodsi prowadzący są
    oceniani jako atrakcyjniejsi i jednocześnie dostają wyższe oceny,
    związek wyglądu z oceną może być w części związkiem wieku z oceną.
    Zmienną, która w ten sposób wiąże się jednocześnie z badaną cechą
    i z wynikiem, nazywaliśmy w wykładzie 07 ",
    gloss("zmienna zakłócająca", "zmienną zakłócającą"), "."),

  lc_p("Każde alternatywne wyjaśnienie rodzi pytanie praktyczne: czy mamy
    dane, które pozwolą je odróżnić od hipotezy? Wiek prowadzącego
    jest w tabeli, więc tę alternatywę da się sprawdzić. Pewności siebie
    prowadzącego w tabeli nie ma, więc tej alternatywy nie wykluczymy
    żadnym rachunkiem. Brak takiej zmiennej nie przekreśla projektu, ale
    musi trafić do karty projektu jako ograniczenie."),

  lc_note("Zasada", rule = TRUE,
    "Do każdej hipotezy zapisz co najmniej jedno alternatywne wyjaśnienie
     i sprawdź, czy dane pozwalają je odróżnić od hipotezy. Jeśli
     nie pozwalają, zapisz to jako ograniczenie."
  ),

  lc_h2("ch2-sec-03", "Pięć pytań z hipotezami"),

  lc_p("Poniżej wszystkie pięć pytań zapisanych w tym samym układzie:
    pytanie, hipoteza robocza, alternatywne wyjaśnienia, dostępne
    i brakujące zmienne oraz to, co trzeba będzie uwzględnić w analizie.
    Pytania i hipotezy trafią do karty projektu w rozdziale 4."),

  figure_panel(
    label = "Ryc. 2.1",
    title = "Pytania badawcze z hipotezami i alternatywnymi wyjaśnieniami",
    ch2_bundle_ui()
  ),

  lc_p("Przy każdym pytaniu brakuje w danych czegoś, co pomogłoby
    rozstrzygnąć między hipotezą a alternatywą. Pełną listę takich
    zmiennych zbierzemy w rozdziale 6."),

  lc_p("Widać też, że alternatywy się powtarzają. Kurs, czyli jego typ,
    poziom albo wielkość, pojawia się jako możliwe wyjaśnienie przy
    wszystkich pięciu pytaniach, a płeć ma własne pytanie i jednocześnie
    jest alternatywą przy atrakcyjności. Pytania nie są więc od siebie
    niezależne. Na razie sprawdzimy je osobno, ale to nakładanie się wróci
    w rozdziale 6, a w rozdziale 7 doprowadzi do jednego modelu, w którym
    wszystkie zmienne występują razem."),

  lc_chapter_next("03", "Pojęcie, wskaźnik i zmienna",
    "Sprawdzamy, czy pojęcia z hipotez naprawdę mają odpowiedniki w danych.",
    "ch3")
  )
)
