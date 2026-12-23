# ============================================================================
# Rozdział 3: Cel badania, pytanie badawcze i hipoteza badawcza
# ============================================================================

# Galeria: robocze hipotezy i ich poprawione wersje.
ch3_examples <- list(
  sport = list(
    robocza   = "Sport wpływa na zdrowie.",
    problem   = c(
      "Nie wiadomo, jakie zmienne mierzą „sport” i „zdrowie”.",
      "Słowo „wpływa” zapowiada wniosek przyczynowy, którego dane ankietowe nie uzasadnią.",
      "Nie wiadomo, jakie grupy porównujemy."
    ),
    poprawiona = "Wśród respondentów ankiety osoby deklarujące aktywność fizyczną co najmniej trzy razy w tygodniu częściej oceniają swoje zdrowie jako dobre lub bardzo dobre niż osoby, które takiej aktywności nie deklarują.",
    alternatywa = "Wiek: młodsze osoby są częściej aktywne i częściej zdrowe. Zły stan zdrowia może też utrudniać aktywność, czyli zależność może biec w drugą stronę."
  ),
  pkb = list(
    robocza   = "Zbadamy, czy jest związek między PKB a szczęściem.",
    problem   = c(
      "To pytanie, a nie hipoteza: nie mówi, jakiego wyniku się spodziewamy.",
      "„Szczęście” nie jest zmienną; trzeba wskazać jego miarę.",
      "Nie wiadomo, co jest jednostką obserwacji."
    ),
    poprawiona = "Regiony o wyższym PKB na mieszkańca mają wyższą średnią ocenę zadowolenia z życia (skala 0–10), przy czym wśród regionów najbogatszych związek jest słabszy.",
    alternatywa = "Różnice między krajami w sposobie odpowiadania na pytania o zadowolenie; poziom bezrobocia, który wiąże się z obiema zmiennymi."
  ),
  mecze = list(
    robocza   = "Wynik meczu zależy od wielu czynników.",
    problem   = c(
      "Zdanie jest prawdziwe zawsze, więc żaden wynik go nie podważy.",
      "Nie wskazuje żadnego konkretnego czynnika."
    ),
    poprawiona = "W meczach ligowych drużyny grające u siebie wygrywają częściej niż drużyny grające na wyjeździe; przewaga ta była mniejsza w sezonie rozgrywanym bez publiczności.",
    alternatywa = "Terminarz i zmęczenie podróżą: drużyna gości mogła grać kilka dni wcześniej. Siła drużyn się nie znosi, jeśli w danych jest mało sezonów."
  ),
  nauka = list(
    robocza   = "Studenci, którzy więcej się uczą, mają lepsze oceny, bo nauka działa.",
    problem   = c(
      "Druga część zdania jest wnioskiem, a nie hipotezą.",
      "Nie wiadomo, skąd pochodzi liczba godzin nauki (deklaracja czy pomiar).",
      "Brak alternatywnego wyjaśnienia."
    ),
    poprawiona = "Wśród ankietowanych studentów deklarowana liczba godzin nauki w tygodniu jest dodatnio związana ze średnią ocen z ostatniego semestru.",
    alternatywa = "Wcześniejsze wyniki w nauce i zainteresowanie kierunkiem mogą wiązać się zarówno z czasem nauki, jak i z ocenami."
  )
)

ch3_levels <- data.frame(
  poziom = c("Obszar badawczy", "Cel badania", "Pytanie badawcze", "Hipoteza badawcza"),
  funkcja = c(
    "Wskazuje dziedzinę i źródła, w których szukamy tematu i danych.",
    "Mówi, czego chcemy się dowiedzieć i po co; spina pytania w jedną historię.",
    "Wskazuje zmienne i porównanie, na które odpowiadają dane.",
    "Mówi, jakiego wyniku się spodziewamy: że jest różnica lub związek, a jeśli mamy powód, to w którą stronę."
  ),
  przyklad = c(
    "Zdrowie i ochrona zdrowia w Polsce",
    "Sprawdzić, czy dostęp do lekarzy różnicuje stan zdrowia mieszkańców powiatów",
    "Czy w powiatach z większą liczbą lekarzy na 10 tys. mieszkańców niższy jest współczynnik zgonów niemowląt?",
    "Powiaty z większą liczbą lekarzy na 10 tys. mieszkańców mają niższy współczynnik zgonów niemowląt"
  ),
  stringsAsFactors = FALSE
)

ch3_example_view <- function(x) {
  tagList(
    lc_note("Wersja robocza", p(tags$em(x$robocza))),
    lc_note("Co jest nie tak", tags$ul(lapply(x$problem, tags$li))),
    lc_note("Wersja poprawiona", p(x$poprawiona)),
    lc_note("Alternatywne wyjaśnienie", p(x$alternatywa))
  )
}

ch3_ui <- lecture_chapter(id = "ch3", num = "3", title = "Obszar, cel, pytanie i hipoteza", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 03 · Hipotezy",
    num    = "03",
    title  = "Obszar badawczy, cel badania, pytanie i hipoteza badawcza",
    lead   = "Obszar badawczy, cel badania, pytanie badawcze i hipoteza
              badawcza to kolejne poziomy ogólności tego samego projektu.
              Najbardziej konkretna jest hipoteza: zdanie o związku albo
              różnicy wskazanych zmiennych, które dane mogą wesprzeć albo
              osłabić i które zawsze ma konkurenta w postaci alternatywnego
              wyjaśnienia."
  ),

  pg_stage_map(current = 3),

  lc_h2("ch3-sec-01", "Cztery poziomy ogólności"),

  lc_p("Sformułowania, którymi opisujemy projekt, różnią się poziomem
    ogólności. Warto umieć je rozpoznać, bo każdy poziom pełni w karcie inną
    funkcję. Obszar badawczy wskazuje dziedzinę, w której szukamy tematu.
    Cel badania to krótkie stwierdzenie, czego chcemy się dowiedzieć i po co. ",
    gloss("pytanie badawcze", "Pytanie badawcze"), " wskazuje konkretne
    zmienne i porównanie, na które odpowiadają dane. ",
    gloss("hipoteza badawcza", "Hipoteza badawcza"), " mówi, jakiej
    odpowiedzi na pytanie się spodziewamy. Wykład „Projekt grupowy II”
    przechodzi tę drogę na zbiorze ocen zajęć."),

  if (in_a) lc_p("Zespół od pingwinów ma już temat i zbiór. Teraz schodzi po
    kolejnych poziomach. Rycina pokazuje tę drogę dla jednego z jego pytań,
    o wyspę."),

  pg_fig_ladder(ryc(3), if (in_a) pgw_ladder else ch3_levels$przyklad),

  lc_more("Funkcja każdego poziomu w karcie",
    lc_table(
      ch3_levels[c("poziom", "funkcja")],
      cols = list(
        lc_col("poziom", "Poziom", "row"),
        lc_col("funkcja", "Funkcja w karcie", "text")
      ),
      narrow = "cards", prose = TRUE, label = "Cztery poziomy ogólności"
    )
  ),

  lc_p("Każdy poziom jest w projekcie potrzebny. Obszar pomaga znaleźć dane,
    cel porządkuje projekt, a pytania i hipotezy wyznaczają analizę. W karcie
    projektu każde pole wymaga odpowiedniego poziomu: w polu tematu stoi cel
    badania, w polu pytań pytania badawcze, w polu hipotez hipotezy.
    Rozpoznanie poziomu własnego sformułowania podpowiada, co jest
    następnym krokiem: od obszaru do celu prowadzi wybór zjawiska, od celu
    do pytania wskazanie zmiennych, od pytania do hipotezy zapisanie, jakiego
    wyniku się spodziewamy."),

  lc_p("Liczba pytań nie jest z góry ustalona. Zwykle rośnie razem ze
    znajomością tematu i danych: grupa, która siada nad zbiorem i rozumie
    zjawisko, zauważa kolejne porównania warte sprawdzenia. Dobrze, gdy
    pytania korzystają z różnych zmiennych i z różnych typów porównań:
    różnicy między grupami, związku dwóch zmiennych ilościowych, związku
    dwóch zmiennych jakościowych."),

  lc_h2("ch3-sec-02", "Cechy dobrej hipotezy"),

  lc_p("Na etapie karty hipotezy nie muszą być zapisane formalnie. Ważne,
    żeby pytania były konkretne, a przypuszczenia dało się sprawdzić na
    danych. Pomagają w tym cztery wskazówki."),

  tags$ol(
    tags$li(b_("Konkretne zmienne."), " Każde pojęcie w zdaniu ma odpowiednik w danych: „zdrowie” to samoocena zdrowia w ankiecie albo współczynnik zgonów, a nie ogólne pojęcie."),
    tags$li(b_("Sprawdzalność."), " Istnieje wynik, który by ją osłabił. Zdanie prawdziwe niezależnie od danych nie jest hipotezą."),
    tags$li(b_("Ostrożny język."), " Na ", gloss("dane obserwacyjne", "danych obserwacyjnych"), " piszemy „współwystępuje”, „jest wyższy w grupie”, „jest związany”, a nie „wpływa” czy „powoduje” (wykład 07)."),
    tags$li(b_("Alternatywne wyjaśnienie."), " Do każdej hipotezy zapisujemy co najmniej jedno inne wyjaśnienie tego samego wyniku i sprawdzamy, czy dane pozwalają je ocenić.")
  ),

  lc_note("Uwaga",
    p("Hipoteza nie musi mieć kierunku. „Średnie wynagrodzenie różni się
      między powiatami ziemskimi i grodzkimi” to hipoteza dwustronna:
      spodziewamy się różnicy, ale nie przesądzamy, w którą stronę.
      „W powiatach grodzkich średnie wynagrodzenie jest wyższe” to hipoteza
      jednostronna. Obie są poprawne; kierunek zapisujemy wtedy, gdy mamy
      powód, by się go spodziewać.")
  ),

  lc_note("Zasada", rule = TRUE,
    "Hipotezę zapisujemy, zanim zobaczymy wynik analizy. Hipoteza dopisana
     po fakcie zawsze się potwierdza i dlatego niczego nie sprawdza."
  ),

  if (in_a) tagList(
    lc_p("Zespół od pingwinów zapisuje pięć hipotez. Każda bierze się
      z czegoś, co zespół wie albo podejrzewa, i przy każdej od razu
      stoi inne wyjaśnienie tego samego wyniku."),
    pgw_fig_hyp(ryc(3)),
    lc_p("Trzy hipotezy mają kierunek, a dwie nie. O gatunkach zespół sądzi,
      że się różnią, ale o Adelie i Chinstrap nic nie wie. O wyspach wie
      jeszcze mniej, więc zapisuje tylko, że spodziewa się różnicy."),
    figure_panel(label = ryc(3), title = "Karta zespołu po zapisaniu hipotez", pgw_karta(3))
  ),

  lc_h2("ch3-sec-03", "Poprawianie roboczych hipotez"),

  lc_p("Pierwsze wersje hipotez są zwykle zbyt ogólne. Poniżej cztery robocze
    sformułowania z różnych tematów, jakie często pojawiają się w kartach projektów, wraz
    z opisem problemu i wersją poprawioną. Warto najpierw samodzielnie
    wskazać, co jest nie tak, a dopiero potem przeczytać komentarz."),

  figure_panel(
    label = ryc(3),
    title = "Od roboczej hipotezy do hipotezy badawczej",
    lc_toolbar(
      lc_segmented("ch3_example", "Przykład", choices = c(
        "Sport i zdrowie" = "sport",
        "PKB i szczęście" = "pkb",
        "Mecze"           = "mecze",
        "Nauka i oceny"   = "nauka"
      ), selected = "sport")
    ),
    lc_variants("ch3_example", lapply(ch3_examples, ch3_example_view))
  ),

  lc_p("W każdym przykładzie poprawiona wersja jest dłuższa i węższa od
    roboczej. To oczekiwany efekt: hipoteza ma wskazywać, co dokładnie
    policzymy. Alternatywne wyjaśnienia trafią do karty jako ograniczenia
    albo jako ", gloss("zmienna zakłócająca", "zmienne zakłócające"), ",
    które uwzględnimy w analizie."),

  lc_warn("Pułapka",
    "Hipoteza badawcza to nie to samo co hipoteza statystyczna. Na tym
     etapie piszemy zdanie o zjawisku. Parę hipotez H₀ i H₁ dla konkretnego
     testu formułujemy dopiero przy analizie, gdy wiadomo, jakiego typu
     są zmienne (wykład 05)."
  ),

  lc_chapter_next("04", "Wstępny plan analizy",
    "Każda hipoteza dostaje zmienne, porównanie i wykres.",
    "ch4")
))
