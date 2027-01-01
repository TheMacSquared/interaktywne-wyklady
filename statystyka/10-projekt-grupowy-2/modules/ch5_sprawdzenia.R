# Treść stała (dawniej output$ch5_bundle_results na serwerze): składana przy budowaniu strony.
ch5_bundle_results_ui <- function() {
  blocks <- lapply(tr_trop_order, function(id) {
    tr  <- tr_tropy[[id]]
    row <- tr_board_row(id)
    fb_type <- if (row$supported) "warning" else "ok"

    desc <- tr_desc_table(id)
    first_col <- if (tr$method == "cor") "Zmienna" else "Grupa"
    desc$iqr <- paste0(lc_num(desc$q1, 2), "–", lc_num(desc$q3, 2))
    desc_tbl <- lc_table_split(desc,
      cols = list(
        lc_col("label", first_col, "row"),
        lc_col("mean", "Średnia", digits = 2),
        lc_col("sd", "SD", digits = 2),
        lc_col("median", "Mediana", digits = 2),
        lc_col("iqr", "Q1–Q3")
      ),
      groups = list(c("mean", "sd"), c("median", "iqr")),
      label = "Statystyki opisowe (eval)"
    )

    p_disp <- if (grepl("<", row$p_label)) paste0("p ", row$p_label)
              else paste0("p = ", row$p_label)
    effect_kind <- if (tr$method == "cor") "korelacja" else "różnica średnich"

    figure_panel(label = "Hipoteza", title = tr$short,
      p(tags$strong("Pytanie:"), " ", tr$question),
      s10_plot(s10_trop_config(id)),
      tags$p(tags$strong("Statystyki opisowe (eval):")),
      desc_tbl,
      tags$p(tags$strong(paste0("Miara efektu (", effect_kind, "):")), " ",
             row$effect),
             tags$p(tags$strong("Test:"), paste0(" ", tr$test_name, "; ", p_disp)),
      lc_status(
        tags$p(lc_verdict(tags$strong("Werdykt:"), type = fb_type), " ", row$verdict)
      )
    )
  })
  div(blocks)
}

ch5_ui <- lecture_chapter(id = "ch5", num = "5", title = "Istotność statystyczna i wielkość efektu", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 05 · Oceny zajęć",
    num = "05",
    title = "Istotność statystyczna i wielkość efektu",
    lead = "Cztery z pięciu hipotez dają wynik istotny statystycznie, ale
            wszystkie efekty są małe. Istotność mówi tylko, że związek ma
            oparcie w danych, a nie, jak jest duży ani skąd się bierze."
  ),

  proj_stage_map(current = 5),  # Pasek etapów

  lc_p("Karta projektu z rozdziału 4 jest gotowa: mamy cel, pięć pytań
    z hipotezami, zmienne i plan interpretacji. Dopiero teraz dobieramy narzędzia
    statystyczne, bo dopiero teraz wiadomo, czego mają szukać. Cel badania
    pozostaje ten sam: ", tags$em(tr_goal)),

  lc_h2("ch5-sec-01", "Dobór testu i pierwsze wyniki"),

  lc_p("Narzędzie wynika z typu zmiennych, tak jak w drzewie decyzyjnym
    z rozdziału 11 wykładu 05. Atrakcyjność i odsetek odpowiedzi są ",
    gloss("zmienna ilościowa", "zmiennymi ilościowymi"), ", więc ich związek
    z oceną kursu opisuje ", gloss("korelacja"), " Pearsona z rozdziału 06
    wykładu 05. Płeć, status native speaker i status mniejszościowy dzielą
    kursy na dwie grupy, więc porównujemy oceny w grupach. Dla płci,
    gdzie obie grupy są duże, służy do tego ", gloss("test t"), " dla dwóch
    grup z rozdziału 08 wykładu 05. Dla statusu native speaker i statusu
    mniejszościowego jedna z grup jest mała (28 i 64 kursy), dlatego
    wybieramy ", gloss("test Manna-Whitneya"), " z wykładu 06,
    mniej wrażliwy na nierówne i skośne grupy."),

  lc_p("Każda hipoteza dostaje ten sam zestaw: wykres, ", gloss("statystyka opisowa", "statystyki opisowe"), " oceny
    kursu, miarę efektu, wynik testu i wstępny werdykt. Werdykt
    „hipoteza wsparta” oznacza, że ", gloss("p-wartość"), " jest mniejsza
    niż 0.05, a „hipoteza niewsparta”, że nie jest. To umowny podział na
    potrzeby zestawienia, a nie ocena hipotezy."),

  ch5_bundle_results_ui(),

  lc_p("Atrakcyjność wiąże się z oceną kursu dodatnio: r = 0.19, z 95% ",
    gloss("przedział ufności", "przedziałem ufności"), " od 0.10 do 0.28
    i p < 0.001. Podobnie, nawet nieco silniej, wiąże się z nią odsetek
    odpowiedzi (r = 0.22, p < 0.001): kursy, w których ankietę wypełniła
    większa część zapisanych, mają przeciętnie wyższe oceny. Mężczyźni
    dostają średnio 4.07 punktu, kobiety 3.90, czyli o 0.17 punktu mniej
    (p = 0.001). Największą różnicę widać przy statusie native speaker:
    28 kursów prowadzonych przez osoby, dla których angielski nie jest
    językiem ojczystym, ma średnią 3.69, pozostałe 4.02. Kursy prowadzone
    przez osoby z grup mniejszościowych mają średnią niższą o 0.12 punktu,
    ale ta różnica nie jest istotna (p = 0.072)."),

  lc_p("Wyniki istotne nie są wynikami dużymi. Rozdział 10 wykładu 05
    rozdzielał p-wartość i ", gloss("wielkość efektu"), ", i tu ta różnica
    ma znaczenie. Przy 463 kursach nawet słaby związek daje małą
    p-wartość. Korelacja r = 0.19 oznacza, że atrakcyjność wyjaśnia 3.6%
    zmienności ocen. Różnica 0.17 punktu między kobietami i mężczyznami
    to mniej więcej 0.3 ", gloss("odchylenie standardowe", "odchylenia standardowego"), " oceny (SD = 0.55),
    a różnica 0.33 dla statusu native speaker to około 0.6 SD, tyle że
    liczona na grupie 28 kursów. Każdy z tych wyników coś mówi o ocenie
    kursu, ale żaden nie tłumaczy jej w większej części."),

  lc_p("Liczebności wymagają jeszcze jednej uwagi. ",
    gloss("jednostka obserwacji", "Jednostką obserwacji"), " jest kurs,
    a nie prowadzący: 463 kursy prowadziły 94 osoby, większość z nich
    więcej niż jeden kurs. Cechy prowadzącego, takie jak ocena
    atrakcyjności czy płeć, powtarzają się więc we wszystkich jego kursach,
    a małe grupy to zajęcia zaledwie kilku osób. Wrócimy do tego
    w rozdziale 7."),

  lc_p("Werdykt nie jest też wnioskiem o przyczynie. „Wsparta” znaczy
    tylko, że związek w danych istnieje i warto zadać kolejne pytanie: czy
    to ta zmienna, czy coś, co z nią współwystępuje. „Niewsparta” nie
    zamyka tematu. Może znaczyć, że efektu nie ma, ale też,
    że grupa jest za mała albo że prosty test pomija coś, co różnicuje
    porównywane kursy."),

  los_stat_guide("opis-metod"),

  lc_h2("ch5-sec-02", "Zestawienie wyników po pierwszych testach"),

  lc_p("Wyniki pięciu testów trafiają do zestawienia, które w rozdziale 1
    zostawiliśmy puste. Każdy wiersz to jedno pytanie: narzędzie, miara
    efektu z p-wartością i wstępny werdykt."),

  figure_panel(label = "Ryc. 5.1", title = "Zestawienie wyników (po pierwszych testach)",
    tr_board_ui(reveal = tr_trop_order, show_verdict = TRUE)
  ),

  lc_p("Cztery hipotezy są wsparte, jedna nie. Zestawienie wygląda na
    gotową odpowiedź, ale każdy wiersz powstał osobno, jakby pozostałych
    zmiennych nie było. Tymczasem te zmienne nie są od siebie niezależne:
    kobiety i mężczyźni mogą prowadzić inne kursy, a atrakcyjność może
    wiązać się z wiekiem i płcią. Zanim zestawienie powie coś o celu,
    trzeba sprawdzić, jak wyniki na siebie zachodzą."),

  lc_chapter_next("06", "Alternatywne wyjaśnienia i zmienne zakłócające",
    "Zestawienie jest pełne, ale wyniki uzyskane osobno mogą się nakładać.
     Następny rozdział sprawdza, które zmienne zakłócają główny związek.",
    "ch6")
  )
)
