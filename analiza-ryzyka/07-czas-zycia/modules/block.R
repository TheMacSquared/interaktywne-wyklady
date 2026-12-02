# Blok 07: Czas życia elementu ------------------------------------------

zycie_quiz <- list(questions = list(
  list(question = "Co oznacza stały hazard rozkładu wykładniczego?", choices = c("Chwilowe tempo awarii nie zależy od wieku działającego elementu" = "constant", "Każdy element żyje dokładnie tyle samo" = "same", "Ryzyko awarii zawsze rośnie" = "grow"), correct = "constant", explanation = "Brak pamięci dotyczy warunkowego ryzyka dalszego życia, nie identycznych czasów awarii."),
  list(question = "MTTF=1500 h w modelu wykładniczym. Ile wynosi R(1000)?",
    choices = c("Około 0.667" = "a", "1500" = "b", "Około 0.513" = "c"), correct = "c",
    explanation = "R(1000)=exp(-1000/1500)."),
  list(question = "Element działa na końcu obserwacji po 1200 h. Co zapisujemy?",
    choices = c("Usuwamy element z danych" = "a", "Czas 1200 h i znacznik cenzorowania" = "b", "Awarię dokładnie po 1200 h" = "c"), correct = "b",
    explanation = "Wiemy, że T>1200 h; nie znamy dokładnego czasu przyszłej awarii."),
  list(question = "Hazard wynosi 0.002 na godzinę. Co przybliża 0.002×0.1?",
    choices = c("Szansę awarii w najbliższej 0.1 h wśród działających" = "a", "Szansę awarii od uruchomienia do teraz" = "b", "Niezawodność 0.1 h każdego modelu" = "c"), correct = "a",
    explanation = "Dla małego Δt hazard razy Δt przybliża warunkowe prawdopodobieństwo zdarzenia."),
  list(question = "Co opisuje czas do trzeciego zdarzenia jednorodnego procesu Poissona?",
    choices = c("Zawsze Weibull z β=3" = "a", "Rozkład dwumianowy" = "b", "Erlang, czyli gamma z α = 3" = "c"), correct = "c",
    explanation = "Sumujemy trzy niezależne wykładnicze czasy o tej samej intensywności.")
))
zycie_exercises <- list(
  list(
    task = "Bananpol: dla MTTF=1500 h policz R(1000) w modelu wykładniczym.",
    answer = c(
      "Ze wzoru (7.8): λ = 1/MTTF = 1/1500 na godzinę, więc R(1000) = e^(-1000/1500) = e^(-0.667) ≈ 0.513.",
      "Mimo że średni czas życia wynosi 1500 h, około 49% wentylatorów zawiedzie przed upływem 1000 h. W modelu wykładniczym przed upływem samego MTTF psuje się 1 - e⁻¹ ≈ 63% egzemplarzy."
    )
  ),
  list(
    task = "Diagnostyka: wskaż, dlaczego widoczne tylko zakończone awarie zaniżają oszacowany czas życia.",
    answer = c(
      "Do zbioru zakończonych awarii trafiają wyłącznie czasy krótsze od długości badania — długie życia są z konstrukcji ucięte. Średnia z takiego zbioru jest średnią warunkową E(T | T ≤ c), a ta zawsze leży poniżej E(T).",
      "W danych z rozdziału o cenzorowaniu po 1200 h naiwna średnia wynosi 612.5 h, podczas gdy średnia wszystkich ośmiu czasów to 1368.75 h. Egzemplarze działające wnoszą informację T > 1200 h; wzór (7.2) wlicza ich czas pracy do mianownika łącznego czasu obserwacji."
    )
  ),
  list(
    task = "Transfer: wybierz sensowny kształt Weibulla dla elementu zużywającego się i uzasadnij znak zmiany hazardu.",
    answer = c(
      "Zużycie oznacza hazard rosnący, więc β > 1 — typowo od około 2 do 4 dla łożysk, pasków czy uszczelek. Ze wzoru (7.13) hazard jest proporcjonalny do t^(β-1); dodatni wykładnik β - 1 sprawia, że h(t) rośnie z wiekiem.",
      "Przy β = 2 hazard rośnie liniowo: dwa razy starszy element ma dwa razy większe chwilowe tempo awarii. Wybór β jest hipotezą o mechanizmie, którą trzeba potwierdzić danymi i rozmową z utrzymaniem ruchu."
    )
  ),
  list(
    task = tagList(
      "Plan wymiany: wentylator ma rozkład Weibulla z β = 2 i η = 1693 h.",
      risk_parts(
        "Po ilu godzinach niezawodność spada do 0.80?",
        "Wentylator przepracował już 800 h bez awarii. Jakie jest prawdopodobieństwo, że przetrwa kolejne 300 h? Porównaj z nowym wentylatorem."
      )
    ),
    answer = list(
      risk_parts(
        "Ze wzoru (7.16): t = 1693 · (-ln 0.80)^(1/2) = 1693 · √0.2231 ≈ 1693 · 0.472 ≈ 800 h.",
        "Ze wzoru (7.17): R(1100)/R(800) = exp[-(1100/1693)² + (800/1693)²] ≈ 0.820. Nowy wentylator przetrwa 300 h z prawdopodobieństwem R(300) = exp[-(300/1693)²] ≈ 0.969. Przy hazardzie rosnącym wiek ma znaczenie: używany egzemplarz jest wyraźnie bardziej ryzykowny."
      )
    )
  ),
  list(
    task = "Cenzorowanie w liczbach: badano 10 wentylatorów przez 1000 h. Trzy zawiodły po 200, 500 i 900 h, siedem działało do końca badania. Oszacuj MTTF wzorem (7.2) przy założeniu modelu wykładniczego i porównaj z naiwną średnią z samych awarii.",
    answer = c(
      "Łączny czas obserwacji: 200 + 500 + 900 + 7 · 1000 = 8600 h. Liczba awarii: d = 3. Oszacowanie: MTTF ≈ 8600/3 ≈ 2867 h.",
      "Naiwna średnia z trzech awarii: (200 + 500 + 900)/3 ≈ 533 h — ponad pięciokrotnie mniej. Przy zaledwie trzech awariach oszacowanie jest bardzo niepewne i zależy od założenia stałego hazardu, ale nie jest systematycznie zaniżone przez pominięcie działających egzemplarzy."
    )
  )
)

# Bloki tekstu wykładu na wspólnych komponentach (lc_note, lc_h3).
zycie_reading <- function(text) {
  labels <- c("Odczyt eksperymentu", "Interpretacja")
  tagList(lapply(seq_along(text), function(i) {
    lc_note(labels[min(i, length(labels))], tags$p(text[[i]]))
  }))
}

zycie_try <- function(text) {
  lc_note("Do zrobienia", tags$p(risk_capitalize(text)))
}

zycie_note <- function(label, text) {
  tagList(lc_h3(label), lc_p(text))
}

# Liczba z kropką dziesiętną, bez końcowych zer (odczyty widgetów).
zycie_num <- function(x, digits = 1) format(round(x, digits), nsmall = 0, scientific = FALSE, trim = TRUE)

zycie_functions_table <- lc_table(
  data.frame(
    fun = c("Gęstość f(t)", "Dystrybuanta F(t)", "Niezawodność R(t)", "Hazard h(t)"),
    def = c("rozkład momentów awarii", "P(T ≤ t)", "P(T > t) = 1 - F(t)", "f(t) / R(t)"),
    question = c("Kiedy awarie są najgęstsze?", "Jaka część elementów zawiedzie do chwili t?",
                 "Jaka część dotrwa poza t?",
                 "Jak ryzykowna jest najbliższa chwila dla elementu, który wciąż działa?"),
    unit = c("1/h", "Bez jednostki", "Bez jednostki", "1/h"),
    population = c("Wszystkie nowe elementy", "Wszystkie nowe elementy",
                   "Wszystkie nowe elementy", "Elementy działające w chwili t")
  ),
  cols = list(
    lc_col("fun", "Funkcja", "row"),
    lc_col("def", "Definicja", "text"),
    lc_col("question", "Pytanie inspektora", "text"),
    lc_col("unit", "Jednostka", "text"),
    lc_col("population", "Populacja odniesienia", "text")
  ),
  caption = "Cztery funkcje, cztery pytania",
  narrow = "cards", prose = TRUE
)

# Trzy rachunki z tych samych danych (badanie przerwane po 1200 h, przykład 7.2).
zycie_three_table <- lc_table(
  data.frame(
    calc = c("średnia z rejestru: \\(2450/4\\)", "dolna granica: \\(7250/8\\)", "\\(1/\\hat\\lambda = 7250/4\\)"),
    result = c("612.5 h", "906 h", "1812.5 h"),
    alive = c("pomija je", "liczy im 1200 h, jakby wtedy zawiodły", "liczy ich godziny, ale nie liczy ich jako awarii"),
    assume = c("żadne; odpowiada na inne pytanie", "żadne; pewna dolna granica", "ryzyko awarii nie zależy od wieku")
  ),
  cols = list(
    lc_col("calc", "Rachunek", "row"),
    lc_col("result", "Wynik", "text"),
    lc_col("alive", "Co robi z działającymi", "text"),
    lc_col("assume", "Założenie", "text")
  ),
  caption = "Trzy rachunki, te same dane; prawdziwa średnia to 1368.75 h",
  narrow = "cards", prose = TRUE
)

# Ściąga: skumulowany hazard a udział awarii (R = e^(-H)).
zycie_cumhaz_table <- lc_table(
  data.frame(
    H = c("0.1", "0.7", "1", "2.3"),
    failed = c("około 10%", "około 50%", "około 63%", "około 90%"),
    name = c("termin B10", "mediana czasu życia", "przy stałym hazardzie: chwila t = MTTF", "prawie wszystkie wentylatory")
  ),
  cols = list(
    lc_col("H", "Pole pod hazardem H(t)", "row"),
    lc_col("failed", "Zawiodło do chwili t", "text"),
    lc_col("name", "Co to za chwila", "text")
  ),
  caption = "Pole pod hazardem a udział awarii",
  narrow = "cards", prose = TRUE
)

# Ściąga: kierunek hazardu a decyzja utrzymaniowa.
zycie_direction_table <- lc_table(
  data.frame(
    dir = c("maleje", "stały", "rośnie"),
    meaning = c("egzemplarz, który przetrwał początek, jest lepszy od nowego", "wiek nie ma znaczenia", "każda kolejna godzina jest groźniejsza"),
    action = c("wygrzewanie i selekcja; wymiana sprawnego szkodzi", "zapas i zabezpieczenia; wymiana sprawnego nic nie daje", "przeglądy i wymiana przed terminem")
  ),
  cols = list(
    lc_col("dir", "Hazard", "row"),
    lc_col("meaning", "Co to znaczy", "text"),
    lc_col("action", "Co robić", "text")
  ),
  caption = "Kierunek hazardu wybiera działanie",
  narrow = "cards", prose = TRUE
)

# Mapa wykładu: pytania kierownika utrzymania ruchu i rozdziały, które na nie odpowiadają.
zycie_map_table <- lc_table(
  data.frame(
    question = paste0(1:7, ". ", c("Którą ofertę kupić, skoro średnie są równe?",
                 "Co mówi badanie, w którym połowa wentylatorów jeszcze działa?",
                 "Jak ryzykowna jest najbliższa godzina dla wentylatora, który już pracuje?",
                 "Co, jeśli wentylator się nie starzeje? Ile sztuk trzymać w zapasie?",
                 "Co, jeśli się zużywa?",
                 "Dlaczego psuje się na początku i na końcu życia?",
                 "Kiedy zaplanować przegląd i czy wymieniać sprawny egzemplarz?")),
    chapter = c("MTTF", "Obserwacja cenzorowana", "Niezawodność i hazard", "Rozkład wykładniczy i gamma",
                "Rozkład Weibulla", "Krzywa wannowa", "Czas życia Bq"),
    tool = c("niezawodność R(t)", "łączny czas pracy", "hazard h(t)", "brak pamięci, czas do trzeciej awarii (gamma)",
             "kształt β i skala η", "suma trzech mechanizmów", "termin przeglądu, wymiana"),
    part = c("A", "A", "A", "A", "B", "B", "B")
  ),
  cols = list(
    lc_col("question", "Pytanie kierownika", "row"),
    lc_col("chapter", "Rozdział", "text"),
    lc_col("tool", "Narzędzie", "text"),
    lc_col("part", "Część", "text")
  ),
  caption = "Siedem pytań o jeden wentylator",
  narrow = "cards", prose = TRUE
)

zycie_block <- list(id = "zycie", title = "Czas życia elementu", chapters = list(
  list(
    id = "pytania", title = "Pytania o wentylator", hook = "Jeden wentylator, cztery decyzje",
    lead = "Każda decyzja o wentylatorze zależy od tego, jak ryzyko awarii zmienia się z jego wiekiem.",
    intro = c(
      "W dojrzewalni Bananpolu wentylator pracuje bez przerwy, a jego awaria przerywa kontrolę temperatury w komorze. Kierownik utrzymania ruchu ma dziś na biurku cztery teczki ze sprawami, a każda dotyczy tego samego urządzenia. Z tych czterech spraw wynika siedem pytań, na które odpowiadają kolejne rozdziały."
    ),
    body = list(
      # P29A: cztery sprawy na biurku (zastąpiła listę czterech spraw)
      c7p_get("c7p_29a_ui"),
      "Żadnej z tych spraw nie rozstrzygnie jedna liczba z karty katalogowej. Moment awarii jest losowy w każdym wentylatorze: nikt nie wie, kiedy zepsuje się konkretny egzemplarz. Urządzenia różnią się czym innym — tym, jak ryzyko awarii zmienia się z wiekiem. To pytanie prowadzi przez cały wykład: czy ryzyko awarii jest takie samo przez całe życie wentylatora, czy rośnie w miarę zużycia, czy może maleje, gdy wczesne wady już się ujawniły? Jeśli jest stałe, wiek egzemplarza nie ma znaczenia i wymiana sprawnego niczego nie daje. Jeśli rośnie, każda kolejna godzina jest groźniejsza od poprzedniej, a termin przeglądu staje się najważniejszą decyzją.",
      lc_h3("Mapa wykładu"),
      "Cztery sprawy z biurka rozkładają się na siedem pytań. Każdy rozdział odpowiada na jedno z nich i dokłada jedno narzędzie. Część A to pierwsze spotkanie, część B drugie.",
      zycie_map_table,
      lc_h3("Co już umiemy"),
      "Czas do awarii jest zmienną ciągłą, więc cały warsztat poprzedniego wykładu — gęstość, pola, ogony — działa również tutaj. Wraca też wykład 05: czekanie na zdarzenie, które tam liczyliśmy w próbach, tutaj mierzymy w godzinach. Dochodzi jedno nowe pojęcie, które zmieni sposób myślenia o starzeniu: hazard, czyli chwilowe tempo awarii elementu, który wciąż działa.",
      zycie_note("Dane Bananpolu",
        "Wentylatory dojrzewalni: model wykładniczy o \\(MTTF = 1500\\) h oraz model Weibulla o kształcie \\(\\beta = 2\\) i skali \\(\\eta = 1693\\) h. Jednostka: godzina pracy; horyzont: czas do awarii wentylatora. Liczby są fikcyjne.")
    )
  ),
  list(
    id = "mttf", title = "MTTF", hook = "Ta sama średnia żywotność, inne ryzyko",
    lead = "Ta sama średnia nie gwarantuje tej samej niezawodności w wymaganym czasie pracy.",
    intro = "Pierwsze pytanie kierownika: którą ofertę kupić, skoro obie karty podają ten sam średni czas życia? Po roku eksploatacji jedna hala wentylatorów może wyglądać wyraźnie lepiej od drugiej. Średnia nie mówi, jak awarie rozkładają się w czasie — a właśnie od tego zależy, czy element dotrwa do końca okresu pracy.",
    sections = list(list(
      id = "srednia", title = "Czym jest MTTF",
      text = "MTTF (mean time to failure) to wartość oczekiwana czasu życia \\(E(T)\\) — jedna liczba z całego rozkładu, dokładnie tak jak \\(E(X) = np\\) w wykładzie o partiach. Dwa rozkłady o tej samej średniej mogą mieć zupełnie różne udziały wczesnych awarii, a dla planu utrzymania liczą się właśnie one.",
      body = list(
        c(
          "Obie karty katalogowe podają ten sam MTTF, 1500 godzin. Kierownik utrzymania ruchu pyta jednak o coś innego: jaka część wentylatorów dotrwa do planowego przeglądu po 1000 godzinach? Na to pytanie średnia nie odpowiada, bo nie mówi, jak awarie rozkładają się wokół niej.",
          "Żeby odpowiedzieć, musimy nazwać wielkość losową, o której mówimy. W wykładzie 05 liczyliśmy dyskretne próby do zdarzenia; tu zegar biegnie w sposób ciągły, a zdarzeniem jest awaria."
        ),
        risk_definition("7.1", "Czas życia", c(
          "Czas życia \\(T\\) to nieujemna zmienna losowa mierząca czas od ustalonego początku (uruchomienia, montażu, ostatniej wymiany) do pierwszej awarii elementu. Definicja wymaga trzech ustaleń: co rozpoczyna zegar, w jakiej jednostce go mierzymy (godziny pracy, cykle, kilometry) i co uznajemy za awarię."
        )),
        risk_definition("7.2", "Funkcja niezawodności", c(
          "Funkcja niezawodności \\(R(t) = P(T > t)\\) to prawdopodobieństwo, że element przepracuje bez awarii dłużej niż \\(t\\). Gdy \\(t\\) jest wymaganym czasem pracy, czyli czasem, przez który element ma działać bez awarii (na przykład do planowego przeglądu), \\(R(t)\\) jest prawdopodobieństwem, że element go przetrwa. Wśród wielu jednakowych elementów uruchomionych jednocześnie \\(R(t)\\) jest udziałem tych, które w chwili \\(t\\) wciąż działają."
        )),
        "Pytanie kierownika utrzymania ruchu to pytanie o \\(R(1000\\,\\text{h})\\). Sama wielkość nie jest nowa: w wykładzie 06 liczyliśmy ogon \\(P(X > c) = 1 - F(c)\\), a w wykładzie 05 szansę \\(P(X > x) = (1 - p)^x\\), że zdarzenie jeszcze nie nastąpiło. Tutaj progiem jest wymagany czas pracy, a ogon dostaje własną nazwę i symbol, bo wróci w każdym kolejnym wykładzie.",
        risk_definition("7.3", "MTTF", c(
          "Średni czas do awarii (MTTF, mean time to failure) to wartość oczekiwana czasu życia: \\(MTTF = E(T)\\). Dla zmiennej ciągłej o gęstości \\(f(t)\\) oblicza się ją wzorem (7.1)."
        )),
        risk_formula("⟦1|MTTF⟧=E(T)=\\int_{0}^{\\infty} ⟦2|t⟧\\,⟦3|f(t)\\,dt⟧", num = "7.1",
          notes = list("średni czas do awarii", "moment awarii", "prawdopodobieństwo awarii wokół chwili t"),
          note_colors = c("indygo", "bursztyn", "niebo")),
        "Gęstość \\(f(t)\\) pojawia się tu przed formalną definicją; dokładnie zdefiniujemy ją w definicji 7.5, a na razie wystarczy intuicja: \\(f(t)\\) opisuje, jak gęsto awarie skupiają się wokół chwili \\(t\\).",
        "Wzór (7.1) jest ciągłą wersją średniej ważonej: każdy możliwy moment awarii \\(t\\) mnożymy przez jego „wagę” \\(f(t)\\,dt\\) i sumujemy. Wynik jest jedną liczbą. Dwie gęstości o zupełnie różnych kształtach mogą dać tę samą całkę — tak jak dwie klasy o różnym rozkładzie ocen mogą mieć tę samą średnią. Zanim policzymy, dlaczego tak jest, zagłosuj.",
        risk_vote_panel("c7_vote", "c7_vote_feedback", tagList("Czy ten sam ", lc_term_ref("mttf", "MTTF"), " oznacza takie samo ", lc_term_ref("R", "R(1000 h)"), "?"), c("Tak" = "yes", "Nie — znaczenie ma cały rozkład" = "distribution", "Tylko dla Weibulla" = "weibull"), full_width = FALSE, correct = "distribution",
          feedback = list(
            "distribution" = lc_status(lc_verdict(tags$strong("Nie."), type = "ok"),
                                       " Rozkłady o tym samym MTTF mogą mieć odmienne R(t)."),
            ".other" = lc_status(lc_verdict(tags$strong("Nie."), type = "warning"),
                                 " Rozkłady o tym samym MTTF mogą mieć odmienne R(t).")
          )),
        # P1: scena dwóch ofert po głosowaniu, przed przykładem 7.1
        c7p_get("c7p_1_ui"),
        risk_example("7.1", "Dwie oferty, jedna średnia",
          problem = list(
            tags$div(class = "life-offers",
              tags$section(class = "life-offer",
                tags$p(tags$strong("Oferta A:"), " rozkład wykładniczy"),
                tags$p("\\(MTTF = 1500\\) h; ", withMathJax("\\(R(t)=e^{-t/1500}\\)"))
              ),
              tags$section(class = "life-offer",
                tags$p(tags$strong("Oferta B:"), " rozkład Weibulla"),
                tags$p("\\(\\beta = 2\\), \\(\\eta = 1693\\) h; \\(MTTF \\approx 1500\\) h; ", withMathJax("\\(R(t)=\\exp[-(t/1693)^2]\\)"))
              )
            ),
            tags$p(tags$strong("Do obliczenia:"), " dla obu ofert wyznacz prawdopodobieństwo, że wentylator przepracuje bez awarii 500 h, 1000 h i 3000 h."),
            tags$p("Wzory na \\(R(t)\\) wyprowadzimy w dalszych rozdziałach; tu potraktuj je jako dane z kart katalogowych.")
          ),
          steps = c(
            "Oferta A: \\(R(500) = e^{-1/3} \\approx 0.717\\); \\(R(1000) = e^{-2/3} \\approx 0.513\\); \\(R(3000) = e^{-2} \\approx 0.135\\).",
            "Oferta B: \\(R(500) = \\exp[-(500/1693)^2] = \\exp(-0.0872) \\approx 0.916\\); \\(R(1000) = \\exp(-0.349) \\approx 0.705\\); \\(R(3000) = \\exp(-3.140) \\approx 0.043\\).",
            "Do 1000 h oferta B jest wyraźnie lepsza: przetrwa ją 71% zamiast 51% wentylatorów. Przy 3000 h kolejność się odwraca: B przetrwa 4%, A — 14%."
          ),
          answer = "Przy tym samym MTTF niezawodność w horyzoncie 1000 h różni się o 19 punktów procentowych, a w horyzoncie 3000 h przewaga przechodzi na drugą ofertę. O wyborze decyduje wymagany czas pracy, nie średnia."
        ),
        "Skąd bierze się ta różnica? Oferta A psuje się „równomiernie w czasie”: część egzemplarzy zawodzi bardzo wcześnie, a część żyje kilka razy dłużej niż średnia. Oferta B się zużywa: wczesne awarie są rzadkie, ale awarie skupiają się wokół 1000–2500 godzin. Obie średnie wychodzą takie same, bo w ofercie A krótkie życia równoważą się bardzo długimi.",
        # P2B: dwie gęstości o tej samej średniej, jedna pod drugą
        c7p_get("c7p_2b_ui"),
        risk_check("c7_chk_mttf",
          "Dwa typy wentylatorów mają MTTF = 1500 h. Które stwierdzenie jest uprawnione bez znajomości rozkładów?",
          c("Oba mają taką samą niezawodność po 1000 h" = "same_r", "W obu połowa egzemplarzy psuje się przed 1500 h" = "half", "Średnio żyją tyle samo, ale R(t) w konkretnym horyzoncie może się różnić" = "mean_only"),
          correct = "mean_only",
          explanation = "MTTF to tylko wartość oczekiwana. Przykład 7.1 pokazuje dwa rozkłady o tej samej średniej i R(1000) równym 0.513 oraz 0.705.",
          hints = c(same_r = "Porównaj wartości R(1000) w przykładzie 7.1.", half = "Połowa egzemplarzy psuje się przed medianą, nie przed średnią. W modelu wykładniczym przed upływem MTTF psuje się aż około 63% egzemplarzy.")
        )
      )
    ))
  ),
  list(
    id = "cenzorowanie", title = "Obserwacja cenzorowana", hook = "Działa do dziś — to też jest informacja",
    lead = "Element nadal działający na końcu badania wnosi informację: jego czas życia jest co najmniej tak długi.",
    intro = c(
      "Drugie pytanie kierownika: co mówi badanie, w którym połowa wentylatorów jeszcze działa? Badanie trwałości zakończyło się po 1200 godzinach, a cztery z ośmiu egzemplarzy wciąż pracowały. Ich czas życia nie jest całkiem nieznany — wiemy, że przekroczył 1200 godzin, i ta informacja musi zostać w analizie.",
      "Rozdział ma trzy kroki. Najpierw błąd, który zdarza się w praktyce: średnia liczona z rejestru awarii, w którym działających wentylatorów po prostu nie ma. Potem pierwsza poprawka, która nie wymaga żadnych założeń i daje pewną dolną granicę średniego czasu życia. Na końcu druga poprawka, która daje szacunek MTTF, ale za cenę założenia o tym, jak wentylatory się psują."
    ),
    body = list(
      c(
        "Dane o czasie życia rzadko przychodzą kompletne. Badanie ma budżet i termin, egzemplarze montuje się w różnych tygodniach, część z nich zostaje zdemontowana z przyczyn niezwiązanych z awarią. W każdym z tych przypadków dla części elementów znamy nie czas życia, lecz tylko dolne ograniczenie: „działał co najmniej tyle”. Taką obserwację nazywamy cenzorowaną.",
        "W badaniu Bananpolu osiem wentylatorów ma rzeczywiste czasy życia 220, 480, 760, 990, 1350, 1750, 2300 i 3100 h. W prawdziwym badaniu tych liczb nie znamy — widzimy je tylko do końca obserwacji. Symulacja pozwala nam spojrzeć na nie z góry i porównać, co zobaczyłby analityk przy różnych terminach zakończenia badania."
      ),
      # P3: scena od rejestru awarii do pełnego obrazu badania, przed definicją
      c7p_get("c7p_3_ui"),
      risk_definition("7.4", "Obserwacja cenzorowana prawostronnie", c(
        "Obserwacja czasu życia jest cenzorowana prawostronnie w chwili \\(c\\), jeśli do chwili \\(c\\) element nie uległ awarii, a potem przestaliśmy go obserwować. Zapisujemy wtedy parę (\\(c\\), cenzorowana) i wiemy tylko, że \\(T > c\\). Obserwację zakończoną awarią zapisujemy jako (\\(t\\), awaria)."
      )),
      # Protokół badania: ten sam dokument co rejestr awarii z P3, wypełniony poprawnie.
      c7p_get("c7p_protocol_ui")
    ),
    sections = list(
      list(
        id = "os-czasu", title = "Błąd: średnia z rejestru awarii",
        body = list(
          # PROTOTYP P30: trzy rachunki w skrócie, kadry idą z narracją trzech podrozdziałów
          c7p_get("c7p_30_ui"),
          c(
            "Skąd bierze się ten błąd, skoro na rysunku widać go od razu? Stąd, że analityk rzadko dostaje rysunek. Dostaje rejestr awarii albo listę reklamacji: tabelę, w której są wyłącznie egzemplarze zepsute. Wentylator, który działa, nie ma w niej wiersza. Średnia z kolumny „czas do awarii” jest wtedy naturalnym odruchem i trafia do raportu jako średnia żywotność.",
            "W naszym badaniu rejestr ma cztery wpisy, a średnia z nich to \\(2450/4 = 612.5\\) h. Ta liczba odpowiada na pytanie, ile średnio przepracowały wentylatory, które zdążyły się zepsuć przed końcem badania. O to nikt nie pytał. Jest mniejsza niż czas pracy każdego z czterech egzemplarzy, które wciąż działają, i rośnie, gdy badanie trwa dłużej, choć wentylatory są te same. Nie jest szacunkiem czasu życia, tylko błędem, który trzeba umieć rozpoznać."
          )
        )
      ),
      list(
        id = "dolna-granica", title = "Pierwsza poprawka: dolna granica bez założeń",
        body = list(
          c(
            "Najprostsza poprawka zwraca działającym wentylatorom ich wiersze. Każdemu wpisujemy tyle godzin, ile naprawdę przepracował w badaniu: do awarii albo do końca obserwacji. Średnia z ośmiu takich czasów to \\(7250/8 \\approx 906\\) h.",
            "Ten rachunek traktuje cztery działające wentylatory tak, jakby zawiodły dokładnie w chwili zakończenia badania. Każdy z nich będzie żył dłużej, więc prawdziwa średnia jest na pewno większa. Dostajemy dolną granicę średniego czasu życia, do której nie potrzeba żadnego założenia o tym, jak wentylatory się psują: wynika z samych danych. Im dłużej trwa badanie, tym bliżej prawdy leży ta granica."
          ),
          zycie_note("Co wiemy na pewno", "Średni czas życia wentylatora wynosi co najmniej 906 h. Rejestr awarii podawał 612.5 h, czyli mniej, niż dane pozwalają stwierdzić bez żadnego modelu.")
        )
      ),
      list(
        id = "szacunek", title = "Druga poprawka: godziny pracy na awarię",
        body = list(
          c(
            "Dolna granica to jeszcze nie szacunek. Żeby go dostać, trzeba coś założyć o przyszłości działających wentylatorów. Najprostsze założenie brzmi: awaria jest tak samo prawdopodobna w każdej godzinie pracy, niezależnie od wieku wentylatora. Wtedy każda przepracowana godzina — zakończona awarią czy nie — jest jednakowo „narażona”, a naturalny szacunek intensywności awarii to liczba awarii podzielona przez łączny czas pracy wszystkich egzemplarzy. To założenie nazwiemy stałym hazardem i sprawdzimy w rozdziale o rozkładzie wykładniczym."
          ),
          zycie_note("Założenie rachunku", "Szacunek \\(\\hat\\lambda\\) ze wzoru (7.2) ma sens tylko wtedy, gdy ryzyko awarii nie zależy od wieku elementu. W tym przykładzie obserwację kończymy w ustalonej chwili; do sumy czasu pracy wliczamy także egzemplarze nadal działające."),
          risk_formula("⟦1|\\hat\\lambda⟧=\\frac{⟦2|d⟧}{⟦3|\\sum_{i=1}^{n} t_i⟧},\\qquad \\widehat{MTTF}=\\frac{1}{\\hat\\lambda}=\\frac{\\sum_{i=1}^{n} t_i}{d}", num = "7.2",
            notes = list("oszacowana intensywność awarii", "liczba awarii", "łączny czas pracy wszystkich egzemplarzy"),
            note_colors = c("terakota", "accent", "szalwia"), above = 2),
          "Daszek nad symbolem oznacza wartość oszacowaną z danych. \\(\\hat\\lambda\\) to oszacowana intensywność awarii, czyli liczba awarii na godzinę pracy, a jej odwrotność \\(1/\\hat\\lambda\\) to oszacowany średni czas do awarii \\(\\widehat{MTTF}\\). Tego zapisu używamy dalej. Licznik w \\(1/\\hat\\lambda\\) jest ten sam co w dolnej granicy: łączny czas pracy. Zmienia się mianownik. Dolna granica dzieli godziny przez liczbę wentylatorów, a \\(1/\\hat\\lambda\\) przez liczbę awarii, bo działające egzemplarze dołożyły godzin, ale nie dołożyły awarii.",
          risk_example("7.2", "Badanie przerwane po 1200 h",
            problem = "Badanie ośmiu wentylatorów przerwano po 1200 h. Awarie wystąpiły po 220, 480, 760 i 990 h; cztery egzemplarze działały do końca. Policz średnią z rejestru awarii, dolną granicę średniego czasu życia oraz \\(\\hat\\lambda\\) i \\(1/\\hat\\lambda\\) ze wzoru (7.2).",
            steps = c(
              "Rejestr awarii: \\(220 + 480 + 760 + 990 = 2450\\) h, średnia \\(2450/4 = 612.5\\) h.",
              "Czas pracy egzemplarzy działających: \\(4 \\cdot 1200 = 4800\\) h. Łącznie \\(\\sum t_i = 7250\\) h.",
              "Dolna granica: \\(7250/8 \\approx 906\\) h.",
              "Wzór (7.2): liczba awarii \\(d = 4\\), więc \\(\\hat\\lambda = 4/7250 \\approx 0.00055\\) na godzinę, a \\(1/\\hat\\lambda = 7250/4 = 1812.5\\) h."
            ),
            answer = "Rejestr awarii daje 612.5 h, dolna granica 906 h, szacunek \\(1/\\hat\\lambda\\) około 1813 h. Średnia ośmiu rzeczywistych czasów to 1368.75 h: leży powyżej dolnej granicy, bo musi, i poniżej szacunku \\(1/\\hat\\lambda\\), który opiera się na czterech awariach i na założeniu, że ryzyko awarii nie zależy od wieku."
          ),
          zycie_three_table,
          # P5: trzy rachunki na jednej taśmie łącznego czasu pracy
          c7p_get("c7p_5_ui"),
          zycie_try("ustaw koniec badania na 1200 h i odczytaj trzy rachunki. Potem przesuń suwak do 800 h i do 2500 h. Zaznacz „Pokaż prawdziwe czasy życia” i sprawdź, po której stronie prawdziwej średniej leży każdy z nich."),
          # P4: piaskownica — trzy rachunki przy różnych końcach badania
          c7p_get("c7p_4_ui"),
          zycie_reading(c(
            "Przy 1200 h panel pokazuje 612.5 h, około 906 h i 1812.5 h. Przy 800 h awarie są trzy: średnia z rejestru spada do około 487 h, dolna granica do około 683 h, a szacunek \\(1/\\hat\\lambda\\) wynosi 1820 h. Przy 2500 h awarii jest siedem i liczby zbliżają się do siebie: około 1121 h, 1294 h i 1479 h. Prawdziwa średnia to 1368.75 h.",
            "Średnia z rejestru i dolna granica rosną z długością badania, bo dłuższe badanie widzi dłuższe życia; dolna granica zawsze leży bliżej prawdy. Szacunek \\(1/\\hat\\lambda\\) w tych danych wychodzi powyżej prawdziwej średniej i schodzi do niej dopiero, gdy prawie wszystkie wentylatory zawiodą. To cena założenia: tych osiem wentylatorów nie psuje się ze stałym ryzykiem. Żaden z trzech rachunków nie trafia w prawdę, ale tylko pierwszy jest błędem."
          )),
          "Czy szacunek \\(1/\\hat\\lambda\\) zawsze zawyża? Nie. Kierunek błędu zależy od tego, jak ryzyko awarii zmienia się z wiekiem. Galeria pokazuje to samo badanie, przerwane po 1200 h, w trzech halach o tej samej średniej 1500 h.",
          # Galeria: trzy parki o tej samej średniej, szacunek (7.2) trafia, zawyża albo zaniża
          c7p_get("c7p_bias_ui"),
          zycie_reading(c(
            "Przy stałym ryzyku \\(1/\\hat\\lambda\\) wychodzi około 1500 h, czyli trafia. Przy zużyciu wychodzi około 2570 h, a przy wczesnych wadach około 1100 h, choć we wszystkich trzech halach prawdziwa średnia jest ta sama.",
            "Wzór mierzy tempo awarii w oknie badania i zakłada, że potem będzie takie samo. Przy zużyciu badanie widzi tylko spokojny początek życia (16 awarii z 40) i przedłuża go w nieskończoność, więc zawyża. Przy wczesnych wadach widzi najgorszy okres (25 awarii z 40), więc zaniża. Szacunek \\(1/\\hat\\lambda\\) jest dobry dokładnie wtedy, gdy jego założenie jest prawdziwe; jak to sprawdzić i czym go zastąpić, pokaże druga część wykładu."
          )),
          "Wzór (7.2) jest najprostszym przykładem ogólnej zasady: obserwacja cenzorowana wchodzi do analizy z informacją, którą rzeczywiście niesie. Bez założenia o ryzyku niezależnym od wieku robi się to przez funkcję wiarygodności albo estymator Kaplana–Meiera; na tym kursie nie estymujemy parametrów, ale musimy umieć rozpoznać, kiedy ktoś zrobił to źle.",
          risk_check("c7_chk_cenzor",
            "Dlaczego średnia z samych zakończonych awarii rośnie, gdy przedłużamy badanie tych samych wentylatorów?",
            c("Bo wentylatory z czasem pracują coraz lepiej" = "better", "Bo do zbioru awarii dochodzą dłuższe czasy życia, wcześniej ucięte" = "longer", "To efekt przypadku, który zniknie przy większej próbie" = "chance"),
            correct = "longer",
            explanation = "Krótkie badanie widzi tylko krótkie życia. Każde przedłużenie dopuszcza dłuższe czasy, więc średnia z awarii rośnie, choć rozkład czasu życia się nie zmienia. Ten efekt jest systematyczny, a nie losowy.",
            hints = c(better = "Rzeczywiste czasy życia w symulacji są stałe; zmienia się tylko to, co widzimy.", chance = "Większa próba nie pomoże, jeśli nadal ucinamy długie czasy życia. To błąd systematyczny.")
          )
        )
      ),
      list(
        id = "transfer", title = "Przykład transferowy: badania przeżycia",
        text = "Cenzorowanie to codzienność badań klinicznych: pacjenci, u których zdarzenie nie wystąpiło do końca obserwacji, wnoszą informację „co najmniej tyle”. Metody analizy przeżycia — z krzywą Kaplana–Meiera na czele — powstały właśnie po to, żeby tej informacji nie wyrzucać. Inżynieria niezawodności i medycyna używają tu tego samego aparatu."
      )
    ),
    pitfall = "Usunięcie działających elementów z danych systematycznie skraca obraz czasu życia."
  ),
  list(
    id = "jezyk", title = "Niezawodność i hazard", hook = "„Jak długo” i „czy do jutra” to różne pytania",
    lead = "Cztery funkcje odpowiadają na różne pytania o ten sam czas życia.",
    intro = "Trzecie pytanie: jak ryzykowna jest najbliższa godzina dla wentylatora, który już pracuje? Odpowiedź wymaga języka czterech funkcji. Brzmią groźnie, ale to cztery spojrzenia na jeden rozkład — znając jedną, można wyprowadzić pozostałe. Nowością jest hazard: dzieli gęstość przez niezawodność, więc pyta o ryzyko najbliższej chwili wśród elementów, które dożyły do t. To warunkowe spojrzenie — mianownik R(t) robi tu dokładnie to, co warunek B w wykładzie drugim.",
    sections = list(
      list(
        id = "zmienna", title = "Zmienna losowa T",
        text = "Czas życia elementu opisujemy zmienną losową \\(T\\): czasem od uruchomienia do awarii. Wszystkie cztery funkcje mówią o tym samym \\(T\\) — dystrybuanta \\(F(t) = P(T \\le t)\\) to prawdopodobieństwo awarii do chwili \\(t\\), a niezawodność \\(R(t) = P(T > t)\\) to prawdopodobieństwo przetrwania poza \\(t\\). O tę zmienną pytaliśmy już w głosowaniu o MTTF: średnia \\(E(T)\\) jest tylko jedną liczbą z całego rozkładu.",
        body = list(
          risk_definition("7.5", "Dystrybuanta i gęstość czasu życia", c(
            "Dystrybuanta czasu życia \\(F(t) = P(T \\le t)\\) to prawdopodobieństwo, że element zawiedzie najpóźniej w chwili \\(t\\); jest dopełnieniem funkcji niezawodności \\(R(t)\\) z definicji 7.2. Gęstość \\(f(t)\\) opisuje, jak gęsto rozłożone są momenty awarii: prawdopodobieństwo awarii w krótkim przedziale \\((t,\\, t + \\Delta t]\\) wynosi w przybliżeniu \\(f(t)\\,\\Delta t\\)."
          )),
          risk_formula("⟦1|R(t)⟧=1-⟦2|F(t)⟧,\\qquad ⟦3|f(t)⟧=F'(t)=-R'(t)", num = "7.3",
            notes = list("niezawodność: działa po chwili t", "dystrybuanta: zawiodło do chwili t", "gęstość momentów awarii"),
            note_colors = c("szalwia", "accent", "niebo")),
          c(
            "Z definicji wynika kilka własności, które warto umieć sprawdzić na każdym wykresie. \\(R(0) = 1\\), bo nowy element działa. \\(R(t)\\) nigdy nie rośnie: kto przetrwał 2000 h, przetrwał też 1000 h, więc zdarzenie \\(\\{T > 2000\\}\\) zawiera się w \\(\\{T > 1000\\}\\). Gdy \\(t\\) rośnie bez końca, \\(R(t)\\) dąży do zera — każdy element kiedyś zawiedzie. Gęstość jest spadkiem niezawodności w jednostce czasu: im szybciej ubywa działających egzemplarzy, tym większa \\(f(t)\\).",
            "Te trzy funkcje opisują jednak całą populację nowych elementów. Utrzymanie ruchu zadaje inne pytanie: ten konkretny wentylator działa już od 1000 godzin — jak ryzykowna jest dla niego najbliższa godzina? Odpowiedź wymaga warunkowania na przetrwanie."
          )
        )
      ),
      list(
        id = "hazard", title = "Hazard: ryzyko najbliższej chwili",
        body = list(
          # P7: okno na parku — gęstość a hazard, przed definicją
          c7p_get("c7p_7_ui"),
          risk_definition("7.6", "Hazard", c(
            "Hazard (funkcja intensywności awarii) \\(h(t)\\) to granica ilorazu warunkowego prawdopodobieństwa awarii w przedziale \\((t,\\, t + \\Delta t]\\), pod warunkiem przetrwania do chwili \\(t\\), przez długość przedziału \\(\\Delta t\\), gdy \\(\\Delta t\\) dąży do zera. Hazard mierzy chwilowe tempo awarii wśród elementów, które wciąż działają; ma jednostkę 1/h."
          )),
          risk_formula("R(t)=1-F(t),\\qquad ⟦1|h(t)⟧=\\frac{⟦2|f(t)⟧}{⟦3|R(t)⟧}", num = "7.4",
            notes = list("hazard", "gęstość: awarie na wszystkie uruchomione elementy", "niezawodność: elementy, które dożyły t"),
            note_colors = c("terakota", "niebo", "szalwia"), above = 2),
          risk_derivation("h(t) = f(t)/R(t)", c(
            "Zaczynamy od prawdopodobieństwa warunkowego z wykładu 02. Zdarzenie „awaria w \\((t,\\, t + \\Delta t]\\)” zawiera się w zdarzeniu „przetrwanie do \\(t\\)”, więc iloczyn obu zdarzeń to po prostu awaria w tym przedziale.",
            "Licznik to przyrost dystrybuanty, który dla małego \\(\\Delta t\\) jest w przybliżeniu równy \\(f(t)\\,\\Delta t\\). Po podzieleniu przez \\(\\Delta t\\) i przejściu do granicy zostaje iloraz gęstości i niezawodności."
          ), lines = c(
            "P(t < T ≤ t + Δt | T > t) = P(t < T ≤ t + Δt) / P(T > t)",
            "                           = [F(t + Δt) - F(t)] / R(t)",
            "                           ≈ f(t) · Δt / R(t)",
            "h(t) = lim (Δt → 0) P(t < T ≤ t + Δt | T > t) / Δt = f(t) / R(t)"
          )),
          "Wzór (7.4) mówi, że gęstość i hazard różnią się tylko mianownikiem. Gęstość odpowiada na pytanie „jaka część wszystkich nowych elementów zawiedzie w okolicy chwili \\(t\\)”, hazard — „jaka część tych, które dożyły \\(t\\)”. Gdy działających zostaje mało, \\(R(t)\\) w mianowniku jest małe i hazard może być duży, choć gęstość jest już niewielka.",
          zycie_functions_table,
          zycie_note("Jednostki: prawdopodobieństwo a tempo awarii", "\\(F(t)\\) i \\(R(t)\\) są bezwymiarowymi prawdopodobieństwami. Gęstość \\(f(t)\\) i hazard \\(h(t)\\) mają jednostkę 1/h, gdy czas mierzymy w godzinach. Hazard nie jest prawdopodobieństwem i może być większy od 1/h: dopiero \\(h(t)\\,\\Delta t\\) przybliża prawdopodobieństwo awarii w krótkim przedziale, warunkowo dla działającego elementu."),
          lc_h3("Tempo to nie wynik: analogia z prędkością"),
          "Jednostka „na godzinę” mówi, w jakich jednostkach podajemy tempo, a nie, co się stanie w najbliższej godzinie. Tak samo jest z prędkością: 60 km/h nie znaczy, że za godzinę będziesz 60 km dalej, bo za minutę możesz hamować. To tempo w tej chwili. Gęstość i hazard są takimi chwilowymi tempami, a cała czwórka funkcji ma w podróży swoje odpowiedniki: przejechana część trasy, część, która została, prędkość i prędkość w stosunku do tego, co zostało.",
          # P31: cztery funkcje jako podróż (zastąpił tabelę „Cztery funkcje jako podróż”)
          c7p_get("c7p_31_ui"),
          "Ostatni kadr tłumaczy, dlaczego gęstość i hazard się rozjeżdżają. Pod koniec podróży możesz jechać wolno (mała gęstość), ale jeśli zostały ci dwa kilometry, w kilka minut pokonasz dużą część tego, co zostało (duży hazard). I tak jak drogę dostajesz z prędkości dopiero po pomnożeniu przez czas, i to na odcinku, na którym prędkość się nie zmienia, tak prawdopodobieństwo dostajesz dopiero jako \\(f(t)\\,\\Delta t\\) albo \\(h(t)\\,\\Delta t\\) dla krótkiego \\(\\Delta t\\). Przy dużym tempie odcinek musi być krótki: element o hazardzie 2 na godzinę nie zawiedzie w ciągu godziny „z prawdopodobieństwem 2”, tylko około 0.86, a w ciągu minuty około 0.033.",
          risk_formula("P(⟦1|t<T\\le t+\\Delta t⟧\\mid ⟦2|T>t⟧)\\approx ⟦3|h(t)⟧\\,⟦4|\\Delta t⟧", num = "7.5",
            notes = list("awaria w najbliższym krótkim przedziale", "warunek: działa w chwili t", "hazard", "długość przedziału"),
            note_colors = c("accent", "szalwia", "terakota", "niebo"), above = c(2, 4)),
          # Gotowość (przyjęta 2026-12-02) zamiast notki „Granica modelu: pierwsza awaria a naprawy”; wzór bez numeru.
          lc_h3("Gotowość: element, który się naprawia"),
          "Niezawodność \\(R(t)\\) pyta o przetrwanie całego wymaganego czasu pracy bez żadnej awarii. Wentylator w dojrzewalni po awarii jest jednak naprawiany i wraca do pracy, więc ma sens także inne pytanie: przez jaką część czasu wentylator działa? Odpowiada na nie gotowość. Gotowość w stanie ustalonym \\(A\\) to udział czasu, w którym element jest sprawny, gdy po każdej awarii następuje naprawa, liczony w długim horyzoncie pracy. Średni czas naprawy oznaczamy MTTR.",
          risk_formula("⟦1|A⟧=\\frac{⟦2|MTTF⟧}{MTTF+⟦3|MTTR⟧}",
            notes = list("gotowość: udział czasu działania", "średni czas pracy do awarii", "średni czas naprawy"),
            note_colors = c("szalwia", "indygo", "accent"), above = 2),
          "Wentylator oferty A ma \\(MTTF = 1500\\) h. Jeśli naprawa trwa średnio 24 h, gotowość wynosi \\(A = 1500/1524 \\approx 0.984\\): wentylator działa przez około 98.4% czasu. Ten sam wentylator przepracuje wymagane 1000 h bez żadnej awarii tylko z prawdopodobieństwem \\(R(1000) \\approx 0.513\\). Obie liczby są poprawne, bo odpowiadają na różne pytania. Szybszy serwis podnosi gotowość (przy MTTR = 12 h \\(A \\approx 0.992\\)), ale nie zmienia \\(R(t)\\): wentylator psuje się tak samo często.",
          # P27: scena — praca, naprawa, praca
          c7p_get("c7p_27_ui"),
          "Wybór miary zależy od skutków awarii. Gdy krótka przerwa jest uciążliwa, ale nie groźna, opisuje ją gotowość. Gdy jedna awaria w trakcie pracy oznacza stratę, na przykład partię bananów przegrzaną w nocy, liczy się niezawodność w wymaganym czasie pracy. Gotowość nie zastępuje też hazardu: liczba kolejnych awarii na godzinę w systemie naprawialnym opisuje proces zliczający, a nie hazard czasu do pierwszej awarii. MTTF dotyczy pierwszej awarii, MTBF odstępów między awariami; nie mieszaj tych wielkości.",
          risk_example("7.3", "Cztery funkcje w jednej chwili",
            problem = "Wentylator ma wykładniczy czas życia z \\(MTTF = 1500\\) h, czyli \\(R(t) = e^{-t/1500}\\). Oblicz \\(F(1000)\\), \\(R(1000)\\), \\(f(1000)\\) i \\(h(1000)\\). Następnie oszacuj prawdopodobieństwo, że wentylator, który działa po 1000 h, zawiedzie w ciągu najbliższych 10 h.",
            steps = c(
              "\\(R(1000) = e^{-1000/1500} \\approx 0.513\\), więc \\(F(1000) = 1 - 0.513 \\approx 0.487\\).",
              "Ze wzoru (7.3): \\(f(t) = -R'(t) = \\tfrac{1}{1500}\\, e^{-t/1500}\\), więc \\(f(1000) \\approx 0.513/1500 \\approx 0.000342\\) na godzinę.",
              "Ze wzoru (7.4): \\(h(1000) = f(1000)/R(1000) = 1/1500 \\approx 0.000667\\) na godzinę.",
              "Ze wzoru (7.5): \\(P(\\text{awarii w ciągu 10 h} \\mid \\text{działa po 1000 h}) \\approx 0.000667 \\cdot 10 \\approx 0.0067\\). Dokładnie: \\(1 - e^{-10/1500} \\approx 0.0066\\) — przybliżenie jest bardzo dobre, bo przedział jest krótki."
            ),
            answer = "\\(F \\approx 0.487\\), \\(R \\approx 0.513\\), \\(f \\approx 0.00034\\) na godzinę, \\(h \\approx 0.00067\\) na godzinę. Hazard jest prawie dwa razy większy od gęstości, bo odnosi się tylko do połowy populacji, która dożyła 1000 h."
          ),
          zycie_try("zostaw model A (stały hazard) i przesuwaj czas \\(t\\) od 0 do 4000 h. Porównaj, jak zmieniają się \\(F(t)\\) i \\(R(t)\\) na górnym wykresie oraz jak przebiegają \\(f(t)\\) i \\(h(t)\\) na dolnym. Potem przełącz na model B i sprawdź, co dzieje się z hazardem."),
          # P8: cztery funkcje bez przeskalowania
          c7p_get("c7p_8_ui"),
          zycie_reading(c(
            "Dla \\(t = 1000\\) h panel pokazuje \\(F \\approx 0.487\\), \\(R \\approx 0.513\\), \\(f \\approx 0.000342\\) na godzinę i \\(h \\approx 0.000667\\) na godzinę, jak w przykładzie 7.3. Suma \\(F\\) i \\(R\\) zawsze wynosi 1. Gęstość i hazard mają jednostkę 1/h, dlatego stoją na osobnym wykresie. W modelu A hazard jest poziomą linią, a gęstość zaczyna się w tym samym punkcie i opada razem z \\(R(t)\\), bo \\(f(t) = h(t) \\cdot R(t)\\). W modelu B hazard rośnie od zera.",
            "Najważniejsza obserwacja: gęstość maleje, choć hazard stoi w miejscu. Mniej awarii w okolicy 3000 h nie oznacza, że stare wentylatory są bezpieczniejsze — po prostu mało który dożył tego wieku. O ryzyku dla działającego egzemplarza mówi hazard, nie gęstość."
          )),
          # P25A: styczna do F(t) przedłużona do jedynki, klamra 1/h(t)
          c7p_get("c7p_25a_ui"),
          risk_check("c7_chk_gestosc",
            "W modelu wykładniczym gęstość f(t) maleje z czasem. Co to mówi o wentylatorze, który przepracował już 3000 h?",
            c("Jest bezpieczniejszy niż nowy, bo awarie są rzadsze" = "safer", "Ma takie samo chwilowe ryzyko awarii jak nowy" = "same", "Jest bardziej ryzykowny, bo przekroczył MTTF" = "riskier"),
            correct = "same",
            explanation = "Gęstość maleje, bo maleje liczba działających egzemplarzy. Hazard h(t) = f(t)/R(t) jest w tym modelu stały i równy 1/1500 na godzinę, więc dla działającego egzemplarza wiek nie ma znaczenia.",
            hints = c(safer = "Gęstość dotyczy wszystkich nowych egzemplarzy, a nie tych, które przetrwały. Podziel f(t) przez R(t).", riskier = "Przekroczenie średniej nie zmienia hazardu w modelu wykładniczym. Sprawdź wzór (7.4).")
          )
        )
      ),
      list(
        id = "od-hazardu", title = "Od hazardu do niezawodności",
        body = list(
          c(
            "Wzór (7.4) można odwrócić. Inżynier często zna nie gęstość, lecz mechanizm: wie, że hazard jest stały, rośnie liniowo z wiekiem albo maleje po docieraniu. Z takiej hipotezy o hazardzie da się jednoznacznie odtworzyć niezawodność, a z niej — gęstość i średnią. Dzięki temu cztery funkcje naprawdę są czterema widokami jednego obiektu.",
            "Kluczowa jest skumulowana funkcja hazardu \\(H(t)\\) — pole pod krzywą hazardu od zera do \\(t\\). Mierzy ona łączne „narażenie” elementu na awarię od chwili uruchomienia."
          ),
          risk_formula("⟦1|H(t)⟧=\\int_{0}^{t} ⟦2|h(u)⟧\\,du,\\qquad ⟦3|R(t)⟧=e^{-⟦1|H(t)⟧}", num = "7.6",
            notes = list("skumulowany hazard: pole pod hazardem", "hazard", "niezawodność"),
            note_colors = c("bursztyn", "terakota", "szalwia")),
          risk_derivation("R(t) = e^(-H(t))", c(
            "Ze wzorów (7.3) i (7.4) hazard to \\(-R'(t)/R(t)\\), czyli pochodna funkcji \\(-\\ln R(t)\\). Całkujemy od 0 do \\(t\\) i korzystamy z tego, że \\(R(0) = 1\\), więc \\(\\ln R(0) = 0\\)."
          ), lines = c(
            "h(t) = f(t)/R(t) = -R'(t)/R(t) = -[ln R(t)]'",
            "∫₀ᵗ h(u) du = -ln R(t) + ln R(0) = -ln R(t)",
            "R(t) = exp(-H(t))"
          )),
          "Ta sama logika daje drugi, często wygodniejszy wzór na MTTF. Zamiast całkować \\(t \\cdot f(t)\\), wystarczy zsumować pole pod krzywą niezawodności.",
          lc_h3("Średnia jako pole pod niezawodnością"),
          risk_formula("⟦1|MTTF⟧=⟦2|\\int_{0}^{\\infty}⟧ ⟦3|R(t)⟧\\,dt", num = "7.7",
            notes = list("średni czas do awarii", "pole pod krzywą", "niezawodność"),
            note_colors = c("indygo", "bursztyn", "szalwia"), above = 2),
          risk_derivation("MTTF jako pole pod R(t)", c(
            "Czas życia \\(T\\) można zapisać jako „sumę” jedynek: dla każdej chwili \\(t < T\\) element jeszcze działa. Formalnie \\(T = \\int_0^\\infty \\mathbf{1}\\{T > t\\}\\,dt\\), gdzie \\(\\mathbf{1}\\{T > t\\}\\) równa się 1, gdy element działa w chwili \\(t\\), i 0 w przeciwnym razie.",
            "Wartość oczekiwana wskaźnika to prawdopodobieństwo zdarzenia, więc \\(E(\\mathbf{1}\\{T > t\\}) = R(t)\\). Zamiana kolejności wartości oczekiwanej i całki daje wzór (7.7)."
          )),
          # P9: MTTF jako pole pod R(t) — kadry na parku
          c7p_get("c7p_9_ui"),
          risk_example("7.4", "Hazard rośnie liniowo",
            problem = "Utrzymanie ruchu zakłada, że hazard wentylatora rośnie proporcjonalnie do wieku: \\(h(t) = 2t/1693^2\\) na godzinę. Wyznacz \\(R(t)\\) i oblicz \\(R(1000)\\) oraz \\(h(1000)\\).",
            steps = c(
              "Ze wzoru (7.6): \\(H(t) = \\int_0^t 2u/1693^2\\,du = t^2/1693^2 = (t/1693)^2\\).",
              "\\(R(t) = \\exp[-(t/1693)^2]\\). To dokładnie model oferty B z przykładu 7.1.",
              "\\(H(1000) = (1000/1693)^2 \\approx 0.349\\), więc \\(R(1000) = e^{-0.349} \\approx 0.705\\).",
              "\\(h(1000) = 2 \\cdot 1000/1693^2 \\approx 0.000698\\) na godzinę — prawie tyle samo co stały hazard oferty A (0.000667)."
            ),
            answer = "\\(R(1000) \\approx 0.705\\). W chwili 1000 h oba modele mają prawie równy hazard, ale oferta B dochodzi do niego od zera, więc do tego momentu zgromadziła mniejszy skumulowany hazard (0.349 wobec 0.667) i ma wyższą niezawodność."
          ),
          # P10: pole pod hazardem decyduje o niezawodności
          c7p_get("c7p_10_ui")
        )
      )
    )
  ),
  list(
    id = "wykladniczy", title = "Rozkład wykładniczy i gamma", hook = "Urządzenie, które się nie starzeje",
    lead = "Stały hazard daje model bez pamięci; suma kilku takich etapów daje rozkład gamma z parametrem kształtu α, a dla całkowitego α — rozkład Erlanga.",
    intro = c(
      "Czwarte pytanie: co, jeśli wentylator się nie starzeje, i ile sztuk trzymać wtedy w zapasie? Najprostsza hipoteza o hazardzie brzmi: jest stały. Element nie dociera się i nie zużywa — psuje się od losowych zaburzeń, które w każdej godzinie są tak samo prawdopodobne. Ta hipoteza wyznacza dokładnie jeden rozkład: wykładniczy, ciągły odpowiednik geometrycznego z wykładu piątego.",
      "Konsekwencją stałego hazardu jest brak pamięci: wentylator pracujący od 1000 godzin ma przed sobą dokładnie taki sam rozkład dalszego życia jak fabrycznie nowy. Jeśli dane pokazują, że stare egzemplarze psują się częściej niż nowe, model wykładniczy jest z góry wykluczony — żaden dobór \\(\\lambda\\) tego nie naprawi."
    ),
    sections = list(
      list(
        id = "staly-hazard", title = "Stały hazard",
        body = list(
          # P24: scena — wentylator za wentylatorem, czas do awarii przy stałym ryzyku
          c7p_get("c7p_24_ui"),
          "Po kilkuset wentylatorach histogram ma kształt, którego nie da się pomylić: najwyższy słupek stoi przy zerze, a potem słupki równo maleją. Wiele wentylatorów zawodzi wcześnie, nieliczne żyją kilka razy dłużej niż średnia. Tak wygląda czas do awarii, gdy ryzyko nie zależy od wieku. Ten kształt ma nazwę i wzór.",
          c(
            "Ze wzoru (7.6) hipoteza „hazard równy stałej \\(\\lambda\\)” od razu wyznacza niezawodność: skumulowany hazard rośnie liniowo, \\(H(t) = \\lambda t\\), więc \\(R(t) = e^{-\\lambda t}\\). Gęstość jest pochodną dystrybuanty, a MTTF — polem pod krzywą niezawodności ze wzoru (7.7), czyli \\(\\int_0^\\infty e^{-\\lambda t}\\,dt = 1/\\lambda\\). Cały rozkład wyznacza jedna liczba."
          ),
          risk_definition("7.7", "Rozkład wykładniczy", c(
            "Czas życia \\(T\\) ma rozkład wykładniczy z parametrem \\(\\lambda > 0\\) (intensywnością awarii), jeśli jego hazard jest stały i równy \\(\\lambda\\). Gęstość, niezawodność i średnią podaje wzór (7.8)."
          )),
          risk_formula("⟦1|f(t)⟧=\\lambda e^{-\\lambda t},\\qquad ⟦2|R(t)⟧=e^{-\\lambda t},\\qquad ⟦3|h(t)=\\lambda⟧,\\qquad ⟦4|MTTF=1/\\lambda⟧", num = "7.8",
            notes = list("gęstość", "niezawodność", "stały hazard", "średni czas do awarii"),
            note_colors = c("niebo", "szalwia", "terakota", "indygo"), above = c(2, 4)),
          risk_derivation("wykładniczy jako granica geometrycznego", c(
            "Podzielmy czas pracy na krótkie kroki długości \\(\\Delta\\), na przykład jednej godziny. Jeśli w każdym kroku awaria zdarza się niezależnie z prawdopodobieństwem \\(p = \\lambda\\Delta\\), liczba kroków do awarii ma rozkład geometryczny z wykładu 05, a ze wzoru (5.2) \\(P(X > n) = (1 - p)^n\\).",
            "Chwila \\(t\\) odpowiada \\(n = t/\\Delta\\) krokom. Gdy kroki stają się coraz krótsze, \\((1 - \\lambda\\Delta)^{t/\\Delta}\\) dąży do \\(e^{-\\lambda t}\\). Dla \\(MTTF = 1500\\) h i kroków godzinnych \\((1 - 1/1500)^{1000} \\approx 0.5133\\), a dokładne \\(e^{-1000/1500} \\approx 0.5134\\)."
          ), lines = c(
            "P(T > t) ≈ (1 - λΔ)^(t/Δ)",
            "ln P(T > t) ≈ (t/Δ) · ln(1 - λΔ) ≈ (t/Δ) · (-λΔ) = -λt",
            "P(T > t) → e^(-λt)   gdy Δ → 0"
          )),
          c(
            "Wykładniczy dziedziczy po geometrycznym najważniejszą własność. We wzorze (5.4) pokazaliśmy, że seria kontroli bez wykrycia nie przybliża wykrycia. W czasie ciągłym brzmi to tak: jeśli element przetrwał \\(s\\) godzin, prawdopodobieństwo, że przetrwa jeszcze \\(t\\) godzin, jest takie samo jak dla elementu nowego."
          ),
          lc_h3("Brak pamięci: przyszłość działającego elementu"),
          risk_formula("P(⟦1|T>s+t⟧\\mid ⟦2|T>s⟧)=⟦3|P(T>t)⟧=e^{-\\lambda t}", num = "7.9",
            notes = list("przetrwa jeszcze t godzin", "warunek: przepracował już s godzin", "jak nowy element"),
            note_colors = c("szalwia", "wrzos", "indygo")),
          # P11: ocalali wyglądają jak nowi
          c7p_get("c7p_11_ui"),
          "Dowód jest przepisaniem dowodu wzoru (5.4): \\(P(T > s + t \\mid T > s) = R(s + t)/R(s) = e^{-\\lambda(s+t)} / e^{-\\lambda s} = e^{-\\lambda t}\\). W języku hazardu brak pamięci jest oczywisty — skoro ryzyko najbliższej chwili nie zależy od wieku, to dalsza przyszłość elementu też od niego nie zależy.",
          risk_example("7.5", "Wentylator po 1000 godzinach",
            problem = list(
              "Wentylator o wykładniczym czasie życia z \\(MTTF = 1500\\) h przepracował bez awarii 1000 h.",
              risk_parts(
                "Jakie jest prawdopodobieństwo, że przetrwa kolejne 500 h?",
                "Porównaj z nowym wentylatorem.",
                "Jaka część nowych wentylatorów zawodzi przed upływem MTTF i ile wynosi mediana czasu życia?"
              )
            ),
            steps_type = "a",
            steps = c(
              "Ze wzoru (7.9): \\(P(T > 1500 \\mid T > 1000) = e^{-500/1500} = e^{-1/3} \\approx 0.717\\).",
              "Nowy wentylator: \\(R(500) = e^{-1/3} \\approx 0.717\\) — dokładnie to samo.",
              "\\(F(MTTF) = 1 - e^{-\\lambda \\cdot 1/\\lambda} = 1 - e^{-1} \\approx 0.632\\). Mediana \\(m\\) spełnia \\(e^{-m/1500} = 0.5\\), więc \\(m = 1500 \\cdot \\ln 2 \\approx 1040\\) h."
            ),
            answer = "(a) i (b) około 0.717; (c) około 63% wentylatorów zawodzi przed upływem średniej, a połowa — przed 1040 h. Średnią 1500 h podnoszą rzadkie, bardzo długie życia z prawego ogona, jak w rozkładzie geometrycznym."
          ),
          zycie_try("zmieniaj MTTF od 300 do 4000 h i obserwuj wartość \\(R(1000\\,\\text{h})\\) w panelu. Sprawdź, dla jakiego MTTF niezawodność w horyzoncie 1000 h przekracza 0.7."),
          # P12: piaskownica stałego hazardu w przeglądarce
          c7p_get("c7p_12_ui"),
          zycie_reading(c(
            "Przy \\(MTTF = 1500\\) h panel pokazuje \\(R(1000\\,\\text{h}) \\approx 0.513\\). Podwojenie MTTF do 3000 h podnosi tę wartość do około 0.717, a \\(MTTF = 4000\\) h daje około 0.779. Przy \\(MTTF = 500\\) h niezawodność w horyzoncie 1000 h spada do 0.135. Kształt krzywej zawsze jest ten sam — zmienia się tylko skala osi czasu, a w chwili \\(t = MTTF\\) krzywa przechodzi przez \\(e^{-1} \\approx 0.368\\).",
            "Ta sztywność jest zaletą i wadą zarazem. Zaletą, bo jedyny parametr szacuje się wprost z danych jako λ̂ ze wzoru (7.2). Wadą, bo model nie ma czym opisać docierania ani zużycia. Jeśli dane pokazują starzenie, trzeba sięgnąć po rodzinę z dodatkowym parametrem kształtu."
          )),
          # P26: scena — styczna do F(t) zawsze 1500 h dalej (brak pamięci w obrazie)
          c7p_get("c7p_26_ui"),
          risk_check("c7_chk_pamiec",
            "Wentylator z wykładniczym czasem życia (MTTF = 1500 h) przepracował 2000 h. Ile wynosi oczekiwany dalszy czas jego pracy?",
            c("1500 h" = "full", "0 h — przekroczył już średnią" = "zero", "Około 500 h" = "rest"),
            correct = "full",
            explanation = "Z braku pamięci (7.9) dalszy czas życia działającego elementu ma ten sam rozkład wykładniczy co czas życia nowego, więc jego średnia wynosi nadal 1500 h.",
            hints = c(zero = "MTTF nie jest terminem ważności. W modelu wykładniczym wiek nie zmienia rozkładu dalszego życia.", rest = "Odejmowanie przepracowanego czasu od średniej zakłada zużycie. W modelu wykładniczym zużycia nie ma — wzór (7.9).")
          )
        ),
        pitfall = "Brak pamięci nie pasuje do wyraźnego docierania ani zużycia."
      ),
      list(
        id = "gamma", title = "Rozkład gamma i przypadek Erlanga",
        text = c(
          "W wykładzie piątym czekaliśmy na \\(r\\)-te wykrycie, licząc dyskretne próby; gamma robi to samo w czasie ciągłym. Liczbę zdarzeń, na którą czekamy, oznaczamy tu przez \\(\\alpha\\) — to ta sama wielkość co \\(r\\) z wykładu piątego, a w rozkładzie gamma nazywa się ją parametrem kształtu. Model zdarzeń w czasie nazywamy jednorodnym procesem Poissona, gdy zdarzenia pojawiają się pojedynczo, ze stałą intensywnością \\(\\lambda\\), a liczby zdarzeń w rozłącznych odcinkach czasu są niezależne; liczba zdarzeń w przedziale \\([0, t]\\) ma wtedy rozkład Poissona o średniej \\(\\lambda t\\). W jednorodnym procesie Poissona o intensywności \\(\\lambda\\) czas do zdarzenia numer \\(\\alpha\\) (na przykład do trzeciej awarii: \\(\\alpha = 3\\)) jest sumą \\(\\alpha\\) niezależnych czasów wykładniczych o tej samej intensywności — tak jak ujemny dwumianowy był sumą \\(r\\) oczekiwań geometrycznych. Ta paralela to nie przypadek, lecz ta sama konstrukcja w dwóch skalach czasu.",
          "Erlang jest rozkładem gamma o całkowitym parametrze kształtu \\(\\alpha\\): sumą \\(\\alpha\\) niezależnych etapów o wykładniczych czasach — na przykład czasem do trzeciej awarii w jednorodnym procesie Poissona, gdy \\(\\alpha = 3\\). Ogólny rozkład gamma dopuszcza dowolne \\(\\alpha > 0\\). Kształt niecałkowity traci interpretację etapów, ale pozwala modelować hazard rosnący (\\(\\alpha > 1\\)) albo malejący (\\(\\alpha < 1\\)) i dopasowywać rozkład do danych bez sztucznego zaokrąglania."
        ),
        body = list(
          # P13: scena magazynu z trzema zapasowymi wentylatorami
          c7p_get("c7p_13_ui"),
          risk_definition("7.8", "Rozkład gamma", c(
            "Czas \\(T\\) ma rozkład gamma z parametrem kształtu \\(\\alpha > 0\\) i intensywnością \\(\\lambda > 0\\), jeśli jego gęstość dana jest wzorem (7.10). Dla całkowitego \\(\\alpha\\) rozkład nazywamy rozkładem Erlanga; opisuje on wtedy czas do zdarzenia numer \\(\\alpha\\), czyli sumę \\(\\alpha\\) niezależnych czasów wykładniczych z parametrem \\(\\lambda\\). Dla \\(\\alpha = 1\\) otrzymujemy rozkład wykładniczy.", "W literaturze spotkasz też zapis z literą \\(k\\). Sugeruje on całkowite \\(\\alpha\\), czyli rozkład Erlanga: czas do \\(k\\)-tej awarii."
          )),
          risk_formula("f(t)=\\frac{\\lambda^{\\alpha}t^{\\alpha-1}e^{-\\lambda t}}{⟦1|\\Gamma(\\alpha)⟧},\\qquad ⟦2|E(T)=\\alpha/\\lambda⟧,\\qquad ⟦3|\\operatorname{Var}(T)=\\alpha/\\lambda^{2}⟧", num = "7.10",
            notes = list("funkcja gamma", "średnia", "wariancja"),
            note_colors = c("wrzos", "indygo", "bursztyn"),
            legend = c("\\alpha" = "parametr kształtu (dla Erlanga: liczba etapów)", "\\lambda" = "intensywność pojedynczego etapu (1/h)")),
          # P33: te same trzy pytania w krokach i w czasie (proces Poissona), po wprowadzeniu gammy
          "Skąd bierze się rozkład gamma? Z tego samego schematu co w wykładzie 05, tylko w czasie ciągłym: te same trzy pytania można zadać o kontrole co krok i o awarie na osi czasu.",
          c7p_get("c7p_33_ui"),
          c7po_table,
          "Rozkład Poissona i proces Poissona to nie to samo. Rozkład Poissona opisuje jedną liczbę: ile awarii przyjdzie w ustalonym okienku czasu. Proces Poissona opisuje całą oś czasu, a z niego biorą się wszystkie trzy rozkłady z prawej kolumny tabeli. Słowo „jednorodny” znaczy, że intensywność \\(\\lambda\\) jest stała w czasie. Proces Poissona powstaje jednak tylko wtedy, gdy odstępy między awariami są wykładnicze, czyli hazard jest stały. Gdyby na stanowisko montować wentylatory oferty B (\\(\\beta = 2\\)), awarie też by się powtarzały, ale tworzyłyby proces odnowy, a nie proces Poissona: ryzyko zależałoby od wieku zamontowanego egzemplarza.",
          "Średnia i wariancja wynikają z tego samego rachunku co wzór (5.5): średnia sumy to suma \\(\\alpha\\) średnich \\(1/\\lambda\\), a wariancja sumy niezależnych składników to suma \\(\\alpha\\) wariancji \\(1/\\lambda^2\\). Do planowania potrzebujemy jednak prawdopodobieństwa, że zdarzenie numer \\(\\alpha\\) nastąpi dopiero po chwili \\(t\\). Tu działa ta sama sztuczka, która w wykładzie 05 dała wzór (5.7).",
          risk_formula("⟦1|P(T_\\alpha>t)⟧=⟦2|P(N(t)\\le \\alpha-1)⟧=\\sum_{j=0}^{\\alpha-1} ⟦3|e^{-\\lambda t}\\frac{(\\lambda t)^{j}}{j!}⟧", num = "7.11",
            notes = list("zdarzenie numer α po chwili t", "do chwili t mniej niż α zdarzeń", "dokładnie j zdarzeń do chwili t (Poisson)"),
            note_colors = c("szalwia", "wrzos", "niebo"), above = 2),
          risk_derivation("wzór (7.11)", c(
            "Zdarzenie numer \\(\\alpha\\) nastąpi po chwili \\(t\\) wtedy i tylko wtedy, gdy do chwili \\(t\\) zdarzeń było mniej niż \\(\\alpha\\). To dwa opisy tego samego zdarzenia — jeden w języku czasu oczekiwania, drugi w języku liczby zdarzeń. Dokładnie tak we wzorze (5.7) zamienialiśmy „\\(r\\)-te wykrycie najpóźniej w \\(n\\)-tej kontroli” na „co najmniej \\(r\\) wykryć w \\(n\\) kontrolach”.",
            "W jednorodnym procesie Poissona \\(N(t)\\) ma rozkład Poissona o średniej \\(\\lambda t\\), więc wystarczy zsumować \\(\\alpha\\) pierwszych prawdopodobieństw tego rozkładu."
          )),
          risk_example("7.6", "Czy zapas wentylatorów wystarczy?",
            problem = "Na jednym stanowisku w dojrzewalni po każdej awarii od razu montuje się nowy wentylator, a awarie pojawiają się jak jednorodny proces Poissona — średnio jedna na 500 h. Magazyn ma trzy wentylatory zapasowe; zapas wyczerpuje się w chwili trzeciej awarii. Jaki jest średni czas do wyczerpania zapasu i jakie jest prawdopodobieństwo, że zapas nie wyczerpie się przed upływem 1000 h?",
            steps = c(
              "Czas do trzeciej awarii \\(T_3\\) ma rozkład Erlanga z \\(\\alpha = 3\\) i \\(\\lambda = 1/500\\) na godzinę. Ze wzoru (7.10): \\(E(T_3) = 3 \\cdot 500 = 1500\\) h, a odchylenie standardowe \\(\\sqrt{3} \\cdot 500 \\approx 866\\) h.",
              "Ze wzoru (7.11) z \\(\\lambda t = 1000/500 = 2\\): \\(P(T_3 > 1000) = e^{-2} \\cdot (1 + 2 + 2^2/2) = 5e^{-2} \\approx 0.677\\).",
              "Dla porównania: gdyby zapas był jeden, \\(P(T_1 > 1000) = e^{-2} \\approx 0.135\\)."
            ),
            answer = "Średnio 1500 h; z prawdopodobieństwem około 0.68 zapas wystarczy na 1000 h. Mniej więcej w jednym okresie na trzy trzeba będzie zamówić wentylatory wcześniej — średnia sama nie wystarcza do planu, tak jak w wykładzie 05."
          ),
          zycie_try("zacznij od \\(\\alpha = 1\\) i porównaj kształt z krzywą wykładniczą. Potem ustaw \\(\\alpha = 3\\) (przykład 7.6) i \\(\\alpha = 8\\). Obserwuj, gdzie leży szczyt gęstości i jak zmienia się jej symetria."),
          # P14: piaskownica kształtu k w przeglądarce
          c7p_get("c7p_14_ui"),
          zycie_reading(c(
            "Wykres używa skali 500 h, czyli \\(\\lambda = 1/500\\), jak w przykładzie 7.6. Dla \\(\\alpha = 1\\) gęstość jest najwyższa w zerze i opada wykładniczo. Dla \\(\\alpha = 3\\) szczyt przesuwa się do \\((\\alpha - 1) \\cdot 500 = 1000\\) h, a średnia wynosi 1500 h. Dla \\(\\alpha = 8\\) średnia to 4000 h, szczyt leży przy 3500 h, a kształt jest wyraźnie bardziej symetryczny — ten sam efekt, który w wykładzie 05 widzieliśmy dla ujemnego dwumianowego przy rosnącym \\(r\\).",
            "Dla \\(\\alpha = 0.5\\) gęstość w pobliżu zera jest bardzo duża: ogólna gamma z \\(\\alpha < 1\\) opisuje sytuację, w której wiele awarii zdarza się tuż po uruchomieniu, a hazard maleje. Takiej wartości nie da się czytać jako „pół etapu” — to już tylko parametr kształtu."
          )),
          risk_check("c7_chk_gamma",
            "Na stanowisku z natychmiastową wymianą awarie pojawiają się średnio raz na 500 h (proces Poissona). Ile wynosi średni czas do czwartej awarii?",
            c("500 h" = "one", "2000 h" = "four", "125 h" = "quarter"),
            correct = "four",
            explanation = "Czas do czwartej awarii jest sumą czterech niezależnych czasów wykładniczych o średniej 500 h, więc ze wzoru (7.10) E(T₄) = 4 · 500 = 2000 h.",
            hints = c(one = "500 h to średni odstęp między kolejnymi awariami. Ile takich odstępów trzeba zsumować?", quarter = "Czekanie na więcej zdarzeń trwa dłużej, nie krócej. Wzór (7.10): E(T) = α/λ.")
          )
        ),
        takeaway = "Most przez Poissona: przy stałej intensywności, niezależnych przyrostach i pojedynczych zdarzeniach liczba zdarzeń \\(N(t)\\) ma rozkład Poissona o średniej \\(\\lambda t\\). Czas do pierwszego zdarzenia jest wykładniczy, do zdarzenia numer \\(\\alpha\\) — Erlanga. Stała średnia liczba zgłoszeń nie wystarcza, jeśli zgłoszenia przychodzą grupami albo zależą od wcześniejszych."
      )
    )
  ),
  list(
    id = "weibull", title = "Rozkład Weibulla", hook = "Nie każde urządzenie starzeje się tak samo",
    lead = "Parametr β opisuje kierunek zmiany hazardu, η skalę czasu, a ten sam MTTF może kryć różne R(t).",
    intro = c(
      "Piąte pytanie: co, jeśli wentylator się zużywa? Weibull jest domyślnym językiem inżynierii niezawodności, bo jednym parametrem odpowiada na najważniejsze pytanie diagnostyczne: co dzieje się z hazardem. β < 1 oznacza hazard malejący (egzemplarze z wczesnymi defektami szybko odpadają), β = 1 odtwarza rozkład wykładniczy, a β > 1 — hazard rosnący, charakterystyczny dla zużycia.",
      "Drugi parametr, η, jest czystą skalą czasu: mówi, kiedy rzeczy się dzieją, a nie jak. Przy każdym β niezawodność w chwili t = η wynosi e⁻¹ ≈ 0.37 — to punkt orientacyjny, po którym łatwo czytać wykresy."
    ),
    body = list(
      lc_h2("zycie-czesc-b", "Część B: od starzenia do planu przeglądów"),
      "Tu zaczyna się druga część wykładu. Z części pierwszej potrzebujemy trzech narzędzi: wzoru (7.4), który definiuje hazard jako ryzyko najbliższej chwili dla działającego elementu, wzoru (7.6), który z hipotezy o hazardzie odtwarza niezawodność, oraz wzoru (7.7), który z niezawodności daje MTTF. Rozkład wykładniczy okazał się modelem jednej hipotezy — hazardu stałego — i dlatego nie potrafi opisać ani docierania, ani zużycia.",
      "Druga część odpowiada na pytanie, które w dojrzewalni jest najważniejsze: co zrobić, gdy hazard zmienia się z wiekiem? Zbudujemy model z parametrem kształtu, porównamy urządzenia o tym samym MTTF, rozłożymy krzywą wannową na mechanizmy i zamienimy wszystko w plan przeglądu.",
      # P15: scena na otwarcie części B — trzy dzienniki awarii
      c7p_get("c7p_15_ui")
    ),
    sections = list(
      list(
        id = "parametry", title = "β i η",
        body = list(
          c(
            "W przykładzie 7.4 hazard rósł liniowo i otrzymaliśmy R(t) = exp[-(t/1693)²]. Uogólnijmy ten pomysł: niech skumulowany hazard będzie potęgą czasu, H(t) = (t/η)^β. Wykładnik β decyduje o tym, czy narażenie narasta coraz szybciej, równomiernie czy coraz wolniej, a η ustala, w jakiej skali czasu to się dzieje."
          ),
          risk_definition("7.9", "Rozkład Weibulla", c(
            "Czas życia T ma rozkład Weibulla z parametrem kształtu β > 0 i parametrem skali η > 0, jeśli jego skumulowany hazard wynosi H(t) = (t/η)^β, a więc niezawodność dana jest wzorem (7.12)."
          )),
          risk_formula("R(t)=\\exp[-(t/\\eta)^\\beta]", num = "7.12",
            legend = c("\\beta" = "parametr kształtu (bez jednostki)", "\\eta" = "parametr skali, czyli charakterystyczny czas życia (h)")),
          "Hazard otrzymujemy, różniczkując skumulowany hazard. To wzór, w którym widać cały mechanizm Weibulla:",
          risk_formula("h(t)=\\frac{\\beta}{\\eta}\\left(\\frac{t}{\\eta}\\right)^{\\beta-1},\\qquad f(t)=h(t)\\,R(t)", num = "7.13"),
          c(
            "Czas występuje w hazardzie w potędze β - 1. Gdy β > 1, wykładnik jest dodatni i hazard rośnie z wiekiem — model zużycia. Gdy β = 1, wykładnik jest zerowy, hazard jest stały i równy 1/η — to rozkład wykładniczy z MTTF = η. Gdy β < 1, wykładnik jest ujemny i hazard maleje — model wczesnych defektów. Dla żadnego β hazard nie może najpierw maleć, a potem rosnąć: kierunek zmiany jest ustalony raz na zawsze.",
            "Średni czas życia wynika ze wzoru (7.7). Całka pola pod krzywą exp[-(t/η)^β] prowadzi do funkcji gamma, tej samej, która pojawiła się w gęstości (7.10)."
          ),
          lc_h3("Od parametrów Weibulla do średniej"),
          risk_formula("MTTF=\\eta\\,\\Gamma\\!\\left(1+\\frac{1}{\\beta}\\right)", num = "7.14",
            legend = c("\\Gamma" = "funkcja gamma; Γ(2) = 1, Γ(1.5) = √π/2 ≈ 0.886")),
          risk_derivation("wzór (7.14)", c(
            "Podstawiamy u = (t/η)^β, czyli t = η · u^(1/β) i dt = (η/β) · u^(1/β - 1) du. Całka z wzoru (7.7) przechodzi w definicję funkcji gamma."
          ), lines = c(
            "MTTF = ∫₀^∞ exp[-(t/η)^β] dt",
            "     = (η/β) · ∫₀^∞ u^(1/β - 1) · e^(-u) du",
            "     = (η/β) · Γ(1/β) = η · Γ(1 + 1/β)"
          )),
          figure_panel(label = "Porównanie", title = "Jak czytać parametr β", full_width = FALSE,
            lc_table(
              data.frame(
                shape = c("β < 1", "β = 1", "β > 1"),
                hazard = c("Maleje", "Stały", "Rośnie"),
                mechanism = c("Wczesne defekty; egzemplarze, które przetrwały start, mają niższy hazard.",
                              "Model wykładniczy; wiek nie zmienia rozkładu dalszego życia.",
                              "Zużycie; kolejne godziny pracy zwiększają hazard.")
              ),
              cols = list(
                lc_col("shape", "Kształt", "row"),
                lc_col("hazard", "Hazard", "text"),
                lc_col("mechanism", "Interpretacja mechanizmu", "text")
              ),
              narrow = "stack-last"
            )
          ),
          risk_example("7.7", "Wentylator zużywający się",
            problem = "Wentylator oferty B ma rozkład Weibulla z β = 2 i η = 1693 h. Oblicz R(1000), h(500), h(1000), h(2000), R(1693) oraz MTTF.",
            steps = c(
              "Ze wzoru (7.12): R(1000) = exp[-(1000/1693)²] = exp(-0.349) ≈ 0.705.",
              "Ze wzoru (7.13) z β = 2: h(t) = 2t/1693². Stąd h(500) ≈ 0.000349, h(1000) ≈ 0.000698 i h(2000) ≈ 0.001396 na godzinę — hazard rośnie proporcjonalnie do wieku.",
              "R(1693) = exp(-1) ≈ 0.368 — w chwili t = η zawsze pozostaje około 37% działających egzemplarzy.",
              "Ze wzoru (7.14): MTTF = 1693 · Γ(1.5) ≈ 1693 · 0.886 ≈ 1500 h — tyle samo co w ofercie A."
            ),
            answer = "R(1000) ≈ 0.705; hazard podwaja się przy podwojeniu wieku (0.00035 → 0.00070 → 0.00140 na godzinę); R(1693) ≈ 0.368; MTTF ≈ 1500 h."
          ),
          # PROTOTYP P32: styczna coraz bliżej — analog sceny P26 dla oferty B (hazardy z przykładu 7.7)
          c7p_get("c7p_32_ui"),
          zycie_try("zacznij od β = 2 i η = 1693 h, czyli oferty B. Następnie ustaw β = 1 i η = 1500 h, a potem β = 0.5 i η = 1693 h. Za każdym razem odczytaj kierunek hazardu, R(1000 h) i h(1000 h) w panelu; na dolnym wykresie zwróć uwagę na przebieg h(t) tuż po uruchomieniu."),
          # P16A: piaskownica β i η (zastąpiła widget „R(t) i h(t) reagują razem”)
          c7p_get("c7p_16a_ui"),
          zycie_reading(c(
            "Dla β = 2 i η = 1693 h panel pokazuje hazard rosnący, R(1000 h) ≈ 0.705 i h(1000 h) ≈ 0.000698 na godzinę, jak w przykładzie 7.7; dolny wykres to prosta linia wychodząca z zera. Dla β = 1 i η = 1500 h hazard jest poziomy, a R(1000 h) ≈ 0.513 — odtworzyliśmy ofertę A. Dla β = 0.5 (przy η = 1693 h) hazard startuje bardzo wysoko i szybko opada: w chwili 100 h wynosi około 0.0012, a w chwili 1000 h około 0.00038 na godzinę; R(1000 h) spada do około 0.46.",
            "Zmiana η przy stałym β nie zmienia kształtu żadnej krzywej, tylko rozciąga lub ściska oś czasu. To dlatego η nazywa się parametrem skali: dwie serie wentylatorów o tym samym mechanizmie awarii, ale różnej jakości wykonania, różnią się η, a nie β."
          )),
          risk_check("c7_chk_beta",
            "Element ma rozkład Weibulla z β = 3. Ile razy wzrośnie jego hazard, gdy wiek wzrośnie dwukrotnie?",
            c("2 razy" = "two", "4 razy" = "four", "8 razy" = "eight"),
            correct = "four",
            explanation = "Ze wzoru (7.13) hazard jest proporcjonalny do t^(β-1) = t². Podwojenie wieku mnoży hazard przez 2² = 4. Czynnik 8 = 2³ dotyczy skumulowanego hazardu H(t) = (t/η)³.",
            hints = c(two = "Hazard rośnie liniowo tylko dla β = 2. Jaki jest wykładnik β - 1 dla β = 3?", eight = "2³ = 8 to wzrost skumulowanego hazardu H(t). Hazard ma wykładnik β - 1.")
          )
        ),
        takeaway = "Dobór β nie jest kosmetyką statystyczną, lecz hipotezą o mechanizmie awarii. Zanim dopasujesz parametry do danych, zapytaj inżyniera utrzymania: czy ten element się dociera, zużywa, czy psuje losowo?"
      ),
      list(
        id = "same-mttf", title = "Ten sam MTTF, inne R(t)",
        text = c(
          "Wracamy do głosowania z początku wykładu, tym razem z rachunkiem. Trzy modele Weibulla — o hazardzie malejącym, stałym i rosnącym — skalibrowano tak, żeby wszystkie miały MTTF równy dokładnie 1500 godzin. Karta katalogowa nie odróżni ich od siebie.",
          "Przesuń wymagany czas pracy i odczytaj trzy wartości R(t) na pionowej linii. Dla krótkich okresów pracy najlepszy jest model zużyciowy (β > 1): awarie przychodzą późno, ale zbiorowo. Dla długich okresów pracy przewaga się odwraca. Wniosek praktyczny: porównywanie urządzeń po MTTF bez wymaganego czasu pracy jest porównywaniem nieporównywalnego."
        ),
        body = list(
          risk_example("7.8", "Kalibracja do wspólnego MTTF",
            problem = "Wyznacz η dla trzech modeli Weibulla o MTTF = 1500 h i kształtach β = 0.7, β = 1 i β = 2.5. Następnie oblicz R(1000) dla każdego z nich.",
            steps = c(
              "Ze wzoru (7.14): η = MTTF / Γ(1 + 1/β).",
              "β = 0.7: Γ(1 + 1/0.7) ≈ 1.266, więc η ≈ 1185 h. β = 1: Γ(2) = 1, więc η = 1500 h. β = 2.5: Γ(1.4) ≈ 0.887, więc η ≈ 1691 h.",
              "Ze wzoru (7.12): R(1000) ≈ exp[-(1000/1185)^0.7] ≈ 0.41; R(1000) = e^(-1000/1500) ≈ 0.51; R(1000) ≈ exp[-(1000/1691)^2.5] ≈ 0.76."
            ),
            answer = "η ≈ 1185, 1500 i 1691 h; R(1000) ≈ 0.41, 0.51 i 0.76. Przy tej samej średniej różnica w niezawodności przy wymaganym czasie pracy 1000 h sięga 35 punktów procentowych."
          ),
          zycie_try("zacznij od wymaganego czasu pracy 1000 h i odczytaj trzy wartości R(t) na pionowej linii. Przełącz na linie życia: te same liczby to wentylatory, które w każdej z trzech hal sięgają za kreskę. Potem przesuwaj wymagany czas pracy w prawo i znajdź moment, w którym model β = 2.5 traci prowadzenie."),
          # PROTOTYP P17: ten sam MTTF, inny ranking — krzywe R(t) i linie życia w jednym panelu (zastępuje widget trzech modeli)
          c7p_get("c7p_17_ui"),
          zycie_reading(c(
            "Dla okresu pracy 1000 h pionowa linia przecina krzywe przy wartościach 0.41 (β = 0.7), 0.51 (β = 1) i 0.76 (β = 2.5), zgodnie z przykładem 7.8. Model zużyciowy przestaje być najlepszy około 1830 h, kiedy jego krzywa przecina krzywą wykładniczą, a około 1940 h spada także poniżej krzywej β = 0.7. Około 2600 h krzywa wykładnicza przecina krzywą β = 0.7 i od tej chwili model z malejącym hazardem jest najlepszy. Przy 3000 h wartości R wynoszą 0.147, 0.135 i zaledwie 0.015.",
            "Mechanizm jest ten sam co w przykładzie 7.1. Model β = 0.7 traci wiele egzemplarzy wcześnie, ale te, które przetrwały, żyją bardzo długo. Model β = 2.5 prawie nie traci egzemplarzy na początku, ale później zużycie dopada wszystkie niemal jednocześnie. Średnie się wyrównują, a niezawodności w wymaganym czasie pracy — nie."
          )),
          risk_check("c7_chk_misja",
            "Wentylator ma pracować bez przeglądu przez 3000 h. Który z trzech modeli o MTTF = 1500 h daje najwyższą niezawodność w wymaganym czasie pracy?",
            c("β = 2.5, bo nie ma wczesnych awarii" = "wear", "β = 0.7" = "early", "Wszystkie jednakowo, bo mają ten sam MTTF" = "equal"),
            correct = "early",
            explanation = "R(3000) wynosi około 0.147 dla β = 0.7, 0.135 dla β = 1 i tylko 0.015 dla β = 2.5. Przy długim okresie pracy zużycie eliminuje prawie wszystkie wentylatory, a egzemplarze modelu z malejącym hazardem, które przetrwały start, żyją długo.",
            hints = c(wear = "Brak wczesnych awarii pomaga w krótkim okresie pracy. Co dzieje się z hazardem β = 2.5 po 2000 h?", equal = "Wróć do przykładu 7.1: ta sama średnia nie oznacza tego samego R(t).")
          )
        ),
        decision = "Wybieraj urządzenie pod konkretny wymagany czas pracy: porównuj R(t) w horyzoncie eksploatacji, nie sam MTTF z katalogu."
      )
    )
  ),
  list(
    id = "wanna", title = "Krzywa wannowa", hook = "Psuje się na początku i na końcu",
    lead = "Wczesne defekty, okres stabilny i zużycie tworzą trzy składowe hazardu.",
    intro = "Szóste pytanie: dlaczego urządzenia psują się na początku i na końcu życia? Podręcznikowa krzywa wannowa — wysoki hazard na początku, płaski środek, wznoszący koniec — bywa błędnie przedstawiana jako „kształt rozkładu Weibulla”. Tymczasem pojedynczy Weibull ma hazard monotoniczny: może odtworzyć jedno ramię wanny, nigdy całą. Wanna powstaje z nałożenia trzech mechanizmów, z których każdy ma własny przebieg i własne lekarstwo.",
    sections = list(
      list(
        id = "mechanizmy", title = "Trzy mechanizmy, trzy interwencje",
        bullets = c(
          "wczesne defekty (hazard malejący) — może pomagać docieranie i kontrola odbiorcza; skuteczność wymaga sprawdzenia mechanizmu;",
          "awarie losowe (hazard stały) — pomaga redundancja i ochrona przed zaburzeniami zewnętrznymi;",
          "zużycie (hazard rosnący) — może pomagać wymiana profilaktyczna we właściwym momencie."
        ),
        body = list(
          c(
            "Wentylator w dojrzewalni może zawieść z kilku niezależnych powodów. Wadliwy lut w sterowniku ujawni się zwykle w pierwszych setkach godzin. Przepięcie w sieci może przyjść w dowolnej chwili, niezależnie od wieku. Łożysko wyciera się powoli i jego ryzyko rośnie z każdą godziną. Wentylator działa, dopóki nie zadziała żaden z tych mechanizmów — jego czas życia to najkrótszy z trzech czasów.",
            "„Awarie losowe” to tylko nazwa: losowe są wszystkie trzy mechanizmy, a tu chodzi o ten, którego hazard jest stały, czyli niezależny od wieku.",
            "Jak z trzech hazardów zrobić jeden? Odpowiedź daje reguła mnożenia dla zdarzeń niezależnych z wykładu 02 i wzór (7.6)."
          ),
          # P18: scena trzech zegarów przed wzorem (7.15)
          c7p_get("c7p_18_ui"),
          risk_formula("⟦1|R(t)⟧=⟦2|R_1(t)\\,R_2(t)\\,R_3(t)⟧,\\qquad ⟦3|h(t)⟧=⟦4|h_1(t)+h_2(t)+h_3(t)⟧", num = "7.15",
            notes = list("niezawodność: nie zadziałał żaden mechanizm", "iloczyn niezawodności trzech mechanizmów",
              "hazard całkowity", "suma hazardów trzech mechanizmów"),
            note_colors = c("szalwia", "niebo", "terakota", "bursztyn"), above = c(2, 4),
            legend = c("R_i(t),\\ h_i(t)" = "niezawodność i hazard i-tego mechanizmu")),
          risk_derivation("sumowanie hazardów", c(
            "Czas życia to T = min(T₁, T₂, T₃). Element działa w chwili t wtedy i tylko wtedy, gdy żaden mechanizm jeszcze nie zadziałał, więc przy niezależnych mechanizmach niezawodności się mnożą.",
            "Logarytm iloczynu jest sumą logarytmów, więc ze wzoru (7.6) skumulowane hazardy się sumują. Różniczkując, dostajemy sumę hazardów."
          ), lines = c(
            "R(t) = P(T₁ > t, T₂ > t, T₃ > t) = R₁(t) · R₂(t) · R₃(t)",
            "H(t) = -ln R(t) = H₁(t) + H₂(t) + H₃(t)",
            "h(t) = H'(t) = h₁(t) + h₂(t) + h₃(t)"
          )),
          "Wzór (7.15) tłumaczy wannę bez żadnej dodatkowej teorii. Wczesne defekty dają składnik malejący, awarie losowe — stały, zużycie — rosnący. Suma najpierw maleje, bo dominuje pierwszy składnik, potem jest prawie płaska, a na końcu rośnie. Każdy składnik z osobna może być Weibullem; suma już nie.",
          # P20: jeden Weibull nie zrobi wanny
          c7p_get("c7p_20_ui"),
          risk_example("7.9", "Który mechanizm dominuje?",
            problem = "W modelu z widgetu hazardy (w jednostkach względnych) wynoszą: wczesne defekty h₁(t) = 1.2 · e^(-t/350), awarie losowe h₂(t) = 0.12, zużycie h₃(t) = (t/4000)³ przy nasileniu zużycia równym 1. Oblicz trzy składowe i hazard całkowity dla t = 100, 1000 i 3000.",
            steps = c(
              "t = 100: h₁ = 1.2 · e^(-0.286) ≈ 0.902; h₂ = 0.12; h₃ = (0.025)³ ≈ 0.00002. Suma ≈ 1.022.",
              "t = 1000: h₁ = 1.2 · e^(-2.857) ≈ 0.069; h₂ = 0.12; h₃ = 0.25³ ≈ 0.016. Suma ≈ 0.205.",
              "t = 3000: h₁ ≈ 0.0002; h₂ = 0.12; h₃ = 0.75³ ≈ 0.422. Suma ≈ 0.542."
            ),
            answer = "Na początku dominują wczesne defekty (88% hazardu), w środku — awarie losowe (około 59%), a pod koniec — zużycie (około 78%). Minimum hazardu całkowitego przypada w tym modelu około t ≈ 1310."
          ),
          zycie_try("zacznij od nasilenia zużycia 1 i znajdź na wykresie dno wanny. Następnie ustaw nasilenie 2 i 0.2. Obserwuj, jak zmienia się położenie dna i które ramię wanny reaguje na suwak."),
          # P19: piaskownica wanny (zastąpiła widget „Suma trzech składowych”)
          c7p_get("c7p_19_ui"),
          zycie_reading(c(
            "Suwak zmienia wyłącznie składową zużycia, więc lewe ramię wanny się nie rusza. Przy nasileniu 1 dno leży około t ≈ 1310, przy nasileniu 2 przesuwa się wcześniej, do około 1160, a przy nasileniu 0.2 — później, do około 1700. Mocniejsze zużycie skraca okres stabilny z prawej strony i podnosi całą prawą część krzywej.",
            "To obraz, który warto przenieść na decyzje. Środkowy, płaski odcinek wanny jest okresem, w którym element zachowuje się prawie jak wykładniczy — wymiana profilaktyczna niewiele tu daje. Na lewym ramieniu pomaga kontrola odbiorcza i docieranie, na prawym — wymiana przed wejściem w strefę zużycia."
          )),
          risk_check("c7_chk_wanna",
            "Dlaczego pojedynczy rozkład Weibulla nie może opisać pełnej krzywej wannowej?",
            c("Bo jego hazard jest monotoniczny: dla danego β tylko rośnie, tylko maleje albo jest stały" = "monotone", "Bo ma tylko dwa parametry, a wanna ma trzy odcinki" = "params", "Bo Weibull nie dopuszcza hazardu malejącego" = "no_decrease"),
            correct = "monotone",
            explanation = "Ze wzoru (7.13) hazard Weibulla jest proporcjonalny do t^(β-1), więc zmienia się zawsze w jednym kierunku. Wanna wymaga zmiany kierunku, a tę daje dopiero suma hazardów (7.15).",
            hints = c(params = "Liczba parametrów to nie wszystko. Przyjrzyj się wykładnikowi β - 1 we wzorze (7.13).", no_decrease = "Weibull z β < 1 ma hazard malejący. Problem leży w czymś innym.")
          )
        )
      )
    ),
    takeaway = "Wanna jest kształtem hazardu, który można uzyskać przez nałożenie trzech mechanizmów: wczesnych defektów, awarii losowych i zużycia. Dlatego plan przeglądów oparty na jednym dopasowanym modelu może być trafny w środku życia elementu, a mylny na jego początku i końcu.",
    pitfall = "Pojedynczy Weibull ma hazard monotoniczny; nie tworzy pełnej krzywej wannowej."
  ),
  list(
    id = "przeglad", title = "Czas życia Bq", hook = "Wymiana na zapas nie zawsze pomaga",
    lead = "Czas interwencji wynika z wymaganego R(t), kosztów i mechanizmu awarii.",
    intro = c(
      "Siódme pytanie wraca do planu przeglądów z biurka kierownika i brzmi konkretnie: po ilu godzinach zaplanować przegląd wentylatora, żeby ryzyko awarii przed przeglądem pozostało akceptowalne? Suwak poniżej liczy R(t) dla modelu zużyciowego Weibulla (β = 2, η = 1693 h) — przesuwaj czas przeglądu i obserwuj, jak rośnie ryzyko.",
      "Zauważ, że sensowność wymiany profilaktycznej zależy od mechanizmu: przy hazardzie rosnącym wcześniejsza wymiana naprawdę redukuje ryzyko, ale przy stałym hazardzie wymiana sprawnego elementu na nowy niczego nie zmienia — nowy ma dokładnie ten sam hazard co stary. Plan przeglądów bez hipotezy o hazardzie jest strzałem w ciemno."
    ),
    sections = list(
      list(
        id = "wymagana", title = "Od wymaganej niezawodności do terminu",
        body = list(
          c(
            "Kierownik utrzymania ruchu formułuje wymaganie: do chwili przeglądu awarii może doznać co najwyżej 10% wentylatorów. W języku funkcji czasu życia to warunek R(t) ≥ 0.90. Zamiast szukać terminu na wykresie metodą prób, możemy odwrócić wzór na niezawodność. W przemyśle taki czas ma własną nazwę."
          ),
          risk_definition("7.10", "Czas życia Bq", c(
            "Czas życia \\(B_q\\) to chwila, do której zawodzi \\(q\\) procent elementów, czyli rozwiązanie równania \\(F(t) = q/100\\) albo równoważnie \\(R(t) = 1 - q/100\\). Najczęściej podaje się \\(B_{10}\\) — czas, do którego przetrwa 90% egzemplarzy."
          )),
          lc_note("Skąd litera B?", tags$p("Literę B zwykle odczytuje się od angielskiego bearing, czyli łożysko: miara wywodzi się z norm trwałości łożysk tocznych, gdzie trwałość L10 to czas, który przetrwa 90% łożysk (dziś norma ISO 281), i stamtąd przeszła do całej inżynierii niezawodności. W literaturze niemieckiej spotyka się też odczytanie Brauchbarkeitsdauer, czyli okres przydatności. Statystycznie Bq to po prostu kwantyl rzędu q/100 rozkładu czasu życia.")),
          "Wymaganie kierownika zapisujemy jako wymaganą niezawodność \\(R^*\\): część wentylatorów, która ma dotrwać do przeglądu. To ta sama informacja co q w definicji 7.10, tylko liczona od strony działających: \\(R^* = 1 - q/100\\), więc dla B10 \\(R^* = 0.90\\). Najpóźniejszy termin przeglądu, który spełnia wymaganie, oznaczamy \\(t_{R^*}\\); jest to dokładnie czas życia Bq. Dla rozkładu Weibulla da się go policzyć wprost.",
          risk_formula("⟦1|t_{R^*}⟧=B_{100(1-R^*)}=⟦2|\\eta⟧\\,\\left(-\\ln ⟦3|R^*⟧\\right)^{1/⟦4|\\beta⟧}", num = "7.16",
            notes = list("najpóźniejszy termin przeglądu", "skala Weibulla", "wymagana niezawodność", "kształt Weibulla"),
            note_colors = c("accent", "niebo", "szalwia", "bursztyn"), above = c(1, 3)),
          "Wzór (7.16) otrzymujemy, rozwiązując równanie \\(\\exp[-(t/\\eta)^\\beta] = R^*\\) ze wzoru (7.12): logarytmujemy obie strony, mnożymy przez \\(-1\\) i podnosimy do potęgi \\(1/\\beta\\). Dla \\(\\beta = 1\\) dostajemy \\(t_{R^*} = -MTTF \\cdot \\ln R^*\\), czyli termin w modelu wykładniczym.",
          risk_example("7.10", "Termin B10 dla wentylatora",
            problem = "Wentylator ma rozkład Weibulla z β = 2 i η = 1693 h. Wyznacz termin przeglądu, do którego zawiedzie co najwyżej 10% wentylatorów (B10). Powtórz dla 5% oraz dla modelu wykładniczego z MTTF = 1500 h.",
            steps = c(
              "Ze wzoru (7.16): t = 1693 · (-ln 0.90)^(1/2) = 1693 · √0.1054 ≈ 1693 · 0.325 ≈ 550 h.",
              "Dla R* = 0.95: t = 1693 · √0.0513 ≈ 383 h.",
              "Model wykładniczy: t = -1500 · ln 0.90 ≈ 1500 · 0.1054 ≈ 158 h."
            ),
            answer = "B10 ≈ 550 h, B5 ≈ 383 h. W modelu wykładniczym o tym samym MTTF B10 wynosi tylko 158 h — ale tam, jak zobaczymy, przegląd z wymianą niczego nie poprawia."
          ),
          zycie_try("przy wymaganiu R* = 0.90 odczytaj termin dla oferty B i porównaj go z wynikiem przykładu 7.10 oraz z terminem dla oferty A. Potem przesuwaj czas do przeglądu, ustaw 1000 h i odczytaj ryzyko awarii; na koniec zmień wymaganie na 0.95 i 0.80."),
          # P21A: termin przeglądu na krzywej R(t) (zastąpił panel „Decyzja”)
          c7p_get("c7p_21a_ui"),
          zycie_reading(c(
            "Przy R* = 0.90 panel pokazuje termin 550 h dla oferty B (dokładnie 549.5 h, jak w przykładzie 7.10) i tylko 158 h dla oferty A: ta sama średnia, a termin ponad trzy razy krótszy. Przy R* = 0.95 terminy to 383 i 77 h, przy R* = 0.80 — 800 i 335 h. Przy domyślnych 1000 h ryzyko awarii przed przeglądem w ofercie B wynosi około 0.295, prawie trzy razy więcej, niż dopuszcza wymaganie 0.90; przy 1500 h przekracza połowę (0.544).",
            "Zwróć uwagę, jak szybko rośnie ryzyko przy β = 2. Między 500 a 1000 h ryzyko wzrasta z około 0.084 do 0.295, czyli ponad trzykrotnie przy dwukrotnie dłuższym okresie. To bezpośrednia konsekwencja rosnącego hazardu: każda kolejna godzina jest groźniejsza od poprzedniej."
          )
        )
      )),
      list(
        id = "wymiana", title = "Czy wymiana profilaktyczna pomaga?",
        body = list(
          c(
            "Przegląd ma sens tylko wtedy, gdy coś zmienia: wykrywa zużycie i prowadzi do wymiany albo naprawy. Żeby ocenić, czy wymiana się opłaca, trzeba porównać przyszłość używanego egzemplarza z przyszłością nowego. Potrzebna jest niezawodność warunkowa — to samo pytanie, które we wzorze (7.9) zadaliśmy dla modelu wykładniczego, ale teraz dla dowolnego rozkładu."
          ),
          lc_h3("Porównaj element używany z nowym"),
          risk_formula("R(t\\mid s)=P(T>s+t\\mid T>s)=\\frac{R(s+t)}{R(s)}=e^{-[H(s+t)-H(s)]}", num = "7.17",
            legend = c("s" = "wiek elementu, który wciąż działa", "t" = "planowany dalszy czas pracy")),
          risk_example("7.11", "Stary czy nowy wentylator?",
            problem = "Wentylator przepracował 1000 h bez awarii. Oblicz prawdopodobieństwo, że przetrwa kolejne 500 h, i porównaj z nowym wentylatorem. Zrób to dla modelu Weibulla (β = 2, η = 1693 h) i dla modelu wykładniczego (MTTF = 1500 h).",
            steps = c(
              "Weibull, egzemplarz używany: ze wzoru (7.17) R(1500)/R(1000) = exp[-(1500/1693)² + (1000/1693)²] = exp(-0.785 + 0.349) = exp(-0.436) ≈ 0.647.",
              "Weibull, egzemplarz nowy: R(500) = exp[-(500/1693)²] ≈ 0.916.",
              "Model wykładniczy: z braku pamięci (7.9) oba prawdopodobieństwa są równe e^(-500/1500) ≈ 0.717."
            ),
            answer = "Przy zużyciu wymiana podnosi szansę przetrwania kolejnych 500 h z 0.647 do 0.916. Przy stałym hazardzie wymiana nie zmienia niczego: 0.717 przed i po. Oba wyniki zobaczysz na wykresie w panelu poniżej."
          ),
          zycie_try("panel startuje od przykładu 7.11. Przełącz zużycie i stały hazard i porównaj wyniki z rozwiązaniem; potem zmieniaj wiek s i sprawdź, kiedy wymiana daje najwięcej, a przy wczesnych defektach — kiedy szkodzi."),
          # P22: używany a nowy na kolejne 500 h, z wynikiem przykładu 7.11 na wykresie
          c7p_get("c7p_22_ui"),
          risk_check("c7_chk_wymiana",
            "Element ma stały hazard. Co da wymiana sprawnego egzemplarza na nowy po 1000 h pracy?",
            c("Znacząco zmniejszy ryzyko awarii w kolejnym okresie" = "helps", "Nie zmieni ryzyka awarii w kolejnym okresie" = "nothing", "Zwiększy ryzyko, bo nowy egzemplarz ma wczesne defekty" = "worse"),
            correct = "nothing",
            explanation = "Przy stałym hazardzie niezawodność warunkowa (7.17) nie zależy od wieku s: używany i nowy egzemplarz mają ten sam rozkład dalszego życia. Wymiana kosztuje, a ryzyka nie zmienia.",
            hints = c(helps = "Porównaj wyniki dla modelu wykładniczego w przykładzie 7.11.", worse = "W modelu wykładniczym nie ma wczesnych defektów — hazard jest stały od pierwszej godziny. Ten argument wymagałby hazardu malejącego.")
          ),
          "Rachunek pokazuje, dlaczego hipoteza o hazardzie musi poprzedzać plan. Jeśli dominującym mechanizmem jest zużycie, wymiana w okolicy B10 realnie obniża ryzyko. Jeśli dominują awarie losowe, lepiej wydać pieniądze na redundancję lub ochronę przed zaburzeniami. Jeśli dominują wczesne defekty, wymiana może wręcz zaszkodzić, bo wprowadza do hali nowe, jeszcze niesprawdzone egzemplarze."
        )
      )
    ),
    decision = "Podaj model, wymagany czas pracy i prawdopodobieństwo dotrwania. Przegląd sam nie odnawia elementu: trzeba określić, co wykrywa i czy prowadzi do wymiany lub naprawy. MTTF samo nie wyznacza harmonogramu."
  ),
  list(
    id = "sciaga", title = "Ściąga i sprawdzenie", hook = "Najpierw mechanizm, potem termin",
    lead = "Czas → cenzorowanie → R(t) i h(t) → mechanizm → plan; interpretuj funkcje czasu życia; jedyną estymacją w wykładzie jest λ̂ z danych cenzorowanych (7.2).",
    intro = c(
      "Zanim przejdziesz do quizu, sprawdź, czy umiesz odpowiedzieć na pięć pytań poniżej dla dowolnego elementu ze swojego otoczenia — od baterii w laptopie po pasek rozrządu. To one, a nie wzory, są szkieletem analizy czasu życia.",
      "Quiz pyta o interpretacje — zwłaszcza o to, co naprawdę znaczy stały hazard — a ćwiczenia prowadzą od rachunku R(t) przez diagnozę cenzorowania po dobór kształtu Weibulla do mechanizmu."
    ),
    sections = list(
      list(
        id = "podsumowanie", title = "Podsumowanie",
        body = list(
          lc_h3("Czas życia, dane i cztery funkcje"),
          "Wykład zaczął się od dwóch wentylatorów o tym samym MTTF (7.1) i różnej niezawodności w horyzoncie 1000 h. Żeby zrozumieć tę różnicę, opisaliśmy czas życia czterema funkcjami: dystrybuantą, niezawodnością i gęstością (7.3) oraz hazardem (7.4), czyli ryzykiem najbliższej chwili dla elementu, który wciąż działa. Skumulowany hazard pozwala przejść od hipotezy o mechanizmie do niezawodności (7.6), a pole pod krzywą niezawodności daje MTTF (7.7). Dane o czasie życia są zwykle cenzorowane i elementów działających nie wolno z nich usuwać; najprostszy szacunek (7.2) wlicza ich czas pracy.",
          lc_h3("Stały hazard i czas oczekiwania"),
          "Stały hazard wyznacza rozkład wykładniczy (7.8) — ciągłą wersję geometrycznego z wykładu 05 — i jego brak pamięci (7.9), odpowiednik wzoru (5.4). Suma α wykładniczych etapów daje rozkład gamma i Erlanga (7.10), a tożsamość (7.11) łączy czas do zdarzenia numer α z liczbą zdarzeń Poissona, tak jak wzór (5.7) łączył ujemny dwumianowy z dwumianowym.",
          lc_h3("Starzenie i decyzja o wymianie"),
          "Część B dodała parametr kształtu. W modelu Weibulla (7.12) kierunek zmiany hazardu (7.13) wyznacza β, a MTTF (7.14) zależy od obu parametrów — dlatego modele o tej samej średniej różnią się niezawodnością w wymaganym czasie pracy. Pełna krzywa wannowa wymaga sumy hazardów kilku mechanizmów (7.15). Plan przeglądu wynika z wymaganej niezawodności (7.16), a o sensie wymiany decyduje niezawodność warunkowa (7.17): przy zużyciu wymiana pomaga, przy stałym hazardzie nic nie zmienia."
        )
      ),
      list(
        id = "hazard-zasady", title = "Hazard: zasady kciuka",
        body = list(
          "Sześć reguł, które pozwalają czytać hazard bez liczenia całek. Liczby dotyczą oferty A, czyli hazardu 0.000667 na godzinę.",
          lc_h3("Hazard razy krótki czas to szansa awarii"),
          "Dla działającego elementu szansa awarii w najbliższym krótkim odcinku to w przybliżeniu \\(h \\cdot \\Delta t\\). Reguła jest dobra, dopóki wynik nie przekracza około 0.1. W najbliższych 10 h szansa wynosi około 0.0067, w najbliższych 100 h około 0.067. Dla 1000 h iloczyn daje 0.667, a prawdziwa szansa to 0.487: tu reguła już nie działa.",
          lc_h3("Odwrotność hazardu to skala czasu"),
          "Wielkość \\(1/h\\) mówi, po jakim czasie należy się spodziewać awarii, gdyby ryzyko zostało na obecnym poziomie. Przy stałym hazardzie to dokładnie MTTF: \\(1/0.000667 \\approx 1500\\) h. Wentylator, którego hazard urósł do 0.0014 na godzinę, zachowuje się w tej chwili jak urządzenie o średnim czasie życia około 700 h.",
          lc_h3("Liczy się pole pod hazardem"),
          "O niezawodności decyduje skumulowany hazard, czyli pole pod \\(h\\) od zera do \\(t\\): \\(R(t) = e^{-H(t)}\\). Dla małych pól zachodzi po prostu \\(F(t) \\approx H(t)\\). Cztery punkty warto pamiętać.",
          zycie_cumhaz_table,
          lc_h3("Kierunek hazardu mówi, co robić"),
          zycie_direction_table,
          lc_h3("Hazardy niezależnych mechanizmów się dodają"),
          "Jeśli element może zawieść z kilku niezależnych powodów, jego hazard jest sumą hazardów, jak we wzorze (7.15). To samo dotyczy elementów połączonych szeregowo, o czym będzie następny wykład: dziesięć jednakowych elementów o stałym hazardzie ma razem MTTF dziesięć razy krótszy.",
          lc_h3("Przy stałym hazardzie 63% zawodzi przed średnią"),
          "Do chwili \\(t = MTTF\\) zawodzi około 63% egzemplarzy, a mediana to około \\(0.7 \\cdot MTTF\\). Dla 1500 h połowa wentylatorów zawodzi przed 1040 h, a nie przed 1500 h."
        ),
        pitfall = "Hazard nie jest prawdopodobieństwem ani gęstością: ma jednostkę „na godzinę”, może być większy od 1, a mało awarii w okolicy 3000 h nie znaczy, że stare egzemplarze są bezpieczne. Malejący hazard całej partii też nie dowodzi, że egzemplarze się poprawiają: wystarczy, że wadliwe sztuki odpadają pierwsze."
      ),
      list(id = "lista", title = "Pięć pytań", bullets = c("Co rozpoczyna i kończy czas życia?", "Jaki jest wspólny czas pracy?", "Czy obserwacje działające są cenzorowane?", "Czy hazard jest stały, rośnie czy maleje?", "Jak wynik zmienia decyzję utrzymaniową?"), widget = risk_assessment_ui("c7", zycie_quiz, zycie_exercises)),
      list(id = "most", title = "Co dalej", text = "Dotąd badaliśmy pojedynczy element. W następnym wykładzie połączymy funkcje niezawodności R_i(t) kilku elementów w niezawodność całego systemu — i okaże się, że wynik zależy nie tylko od elementów, ale i od architektury.")
    )
  )
))
zycie_chapters <- risk_block_chapters(zycie_block)
