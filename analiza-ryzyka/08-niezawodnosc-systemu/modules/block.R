# Blok 08: Niezawodność systemu -----------------------------------------

system_quiz <- list(questions = list(
  list(question = "Dla dwóch niezależnych gałęzi równoległych system zawodzi, gdy…", choices = c("zawiodą obie gałęzie" = "both", "zawiedzie dowolna jedna" = "one", "zawsze po średnim czasie życia" = "mean"), correct = "both", explanation = "W układzie równoległym sukces wymaga co najmniej jednej działającej gałęzi."),
  list(question = "Niezależne elementy w szeregu mają R=0.9 i 0.8. Jakie jest R systemu?",
    choices = c("0.98" = "a", "0.85" = "b", "0.72" = "c"), correct = "c",
    explanation = "System wymaga obu elementów: 0.9×0.8=0.72."),
  list(question = "Dwie gałęzie mają R=0.9 i wspólne zasilanie o R=0.99. Jakie jest R układu?",
    choices = c("0.81" = "a", "0.9801" = "b", "0.99" = "c"), correct = "b",
    explanation = "Warunkowo bez utraty zasilania redundancja daje 0.99; całość 0.99×0.99."),
  list(question = "φ(x_A,x_B,x_C)=x_A. Czy ten trzyczęściowy model jest koherentny?",
    choices = c("Nie, B i C są nieistotne" = "a", "Tak, bo φ jest niemalejąca" = "b", "Nie, bo φ czasami wynosi zero" = "c"), correct = "a",
    explanation = "Koherentność wymaga monotoniczności i istotności każdego uwzględnionego elementu."),
  list(question = "Czy zwykły wzór na równoległe R wystarcza dla rezerwy uruchamianej po awarii?",
    choices = c("Tak, zawsze są dwa elementy" = "a", "Tak, jeśli mają identyczny MTTF" = "b", "Nie, trzeba określić oczekiwanie i przełączenie" = "c"), correct = "c",
    explanation = "Rezerwa oczekująca ma inny czas pracy i dodatkowy mechanizm przełączenia.")
))
system_exercises <- list(
  list(
    task = "Struktura: zapisz tabelę ośmiu stanów dla φ=x_C·[1-(1-x_A)(1-x_B)]. Sprawdź monotoniczność i istotność każdego elementu; porównaj z φ=x_A, gdy w modelu pozostają także B i C.",
    answer = c(
      "Stany zapisujemy jako (x_A, x_B, x_C). φ = 1 tylko dla (1, 0, 1), (0, 1, 1) i (1, 1, 1); w pozostałych pięciu stanach — (0, 0, 0), (1, 0, 0), (0, 1, 0), (1, 1, 0), (0, 0, 1) — φ = 0.",
      "Monotoniczność: zmiana dowolnego x_i z 0 na 1 nigdy nie zamienia jedynki w zero, bo φ jest iloczynem x_C i funkcji niemalejącej względem x_A i x_B. Istotność: A rozstrzyga przy (x_B, x_C) = (0, 1), bo φ(0, 0, 1) = 0 i φ(1, 0, 1) = 1; B symetrycznie przy (x_A, x_C) = (0, 1); C rozstrzyga przy (x_A, x_B) = (1, 1). Funkcja jest koherentna.",
      "Dla φ = x_A stany B i C nigdy nie zmieniają wyniku, więc są nieistotne i model trzyelementowy nie jest koherentny — albo B i C są w nim zbędne, albo pominięto drogę sukcesu, na której mają znaczenie."
    )
  ),
  list(
    task = "Bananpol: policz R systemu szeregowego dla R1=0.92, R2=0.95 i R3=0.98.",
    answer = "Ze wzoru (8.2): R_s = 0.92 · 0.95 · 0.98 = 0.85652 ≈ 0.857. Prawdopodobieństwo awarii systemu w wymaganym czasie pracy to około 0.143 — więcej niż awaria najsłabszego elementu (0.08). Wynik jest poprawny tylko przy wspólnym czasie pracy i niezależności elementów."
  ),
  list(
    task = "Diagnostyka: wskaż, dlaczego wspólne zasilanie podważa zwykły rachunek redundancji.",
    answer = c(
      "Wzór (8.3) mnoży prawdopodobieństwa awarii gałęzi, a to wymaga niezależności. Wspólne zasilanie jest zdarzeniem, które samo wyłącza obie gałęzie naraz, więc awarie gałęzi są dodatnio zależne: P(obie zawodzą) jest większe od iloczynu P(A zawodzi) · P(B zawodzi).",
      "Poprawny rachunek wydziela wspólne zasilanie jako osobny blok szeregowy albo jawne zdarzenie wspólne (wzór 8.10). Przy q = 0.01 i wentylatorach 0.92 i 0.95 ryzyko rośnie z 0.004 do około 0.014, a ponad 70% tego ryzyka pochodzi z jednej wspólnej przyczyny."
    )
  ),
  list(
    task = "Transfer: zapisz logikę sukcesu systemu hamulcowego z dwiema niezależnymi gałęziami i wspólnym sterownikiem.",
    answer = c(
      "Sukces: sterownik S działa oraz działa co najmniej jedna gałąź hamulcowa. Funkcja struktury: φ = x_S · [1 - (1 - x_1)(1 - x_2)]. Niezawodność: R = R_S · [1 - (1 - R_1)(1 - R_2)] — ta sama postać co wzór (8.4).",
      "Na przykład przy R_S = 0.99 i R_1 = R_2 = 0.95 dostajemy 0.99 · (1 - 0.05²) = 0.99 · 0.9975 ≈ 0.988. Sterownik jest wąskim gardłem: jego istotność Birnbauma wynosi 0.9975, a każdej gałęzi tylko 0.99 · 0.05 ≈ 0.05."
    )
  ),
  list(
    task = "Beta-factor: dwa jednakowe wentylatory mają niezawodność 0.92 na 1000 h (model wykładniczy), a udział awarii ze wspólnej przyczyny wynosi β = 0.05. Oblicz R układu równoległego i porównaj z rachunkiem przy pełnej niezależności.",
    answer = c(
      "Niezależnie: 1 - 0.08² = 0.9936, czyli ryzyko 0.0064.",
      "Ze wzoru (8.12): λ = -ln 0.92 / 1000 ≈ 8.34 · 10⁻⁵ na godzinę. Część wspólna: e^(-0.05·λ·1000) ≈ 0.99584; część niezależna: (1 - e^(-0.95·λ·1000))² ≈ 0.00580. R ≈ 0.99584 · (1 - 0.00580) ≈ 0.9901, czyli ryzyko około 0.0099.",
      "Pięcioprocentowy udział wspólnej przyczyny zwiększa ryzyko o około 55% (0.0099 / 0.0064 ≈ 1.55)."
    )
  ),
  list(
    task = "Ile gałęzi: jedna gałąź ma R = 0.8. Ile niezależnych gałęzi równoległych potrzeba do R ≥ 0.999? Co się zmieni, jeśli wszystkie gałęzie dzielą zasilanie o q = 0.01?",
    answer = c(
      "Ze wzoru (8.14): n ≥ ln(0.001) / ln(0.2) ≈ 4.29, więc n = 5. Sprawdzenie: 1 - 0.2⁴ = 0.9984 < 0.999, a 1 - 0.2⁵ = 0.99968.",
      "Przy wspólnym zasilaniu R = 0.99 · [1 - 0.2ⁿ] < 0.99 dla każdego n. Cel 0.999 jest nieosiągalny samą liczbą gałęzi; trzeba poprawić zasilanie albo je zdublować."
    )
  )
)

system_sciaga_widget <- figure_panel(
  label = "Ściąga 8.1",
  title = "Architektury, funkcje struktury i wzory",
  full_width = TRUE,
  lc_table(
    data.frame(
      layout = c("Szeregowy", "Równoległy", "Mieszany C + A/B", "Wspólna przyczyna",
                 "n jednakowych gałęzi"),
      success = c("działają wszystkie elementy", "działa co najmniej jeden", "C oraz (A lub B)",
                  "brak zdarzenia wspólnego i sukces układu", "działa co najmniej jedna"),
      structure = c("x₁x₂⋯xₙ = min xᵢ", "1 - ∏(1 - xᵢ) = max xᵢ", "x_C·[1 - (1 - x_A)(1 - x_B)]",
                    "x_Z̄ · φ(x)", "max xᵢ"),
      reliability = c("∏ Rᵢ — wzór (8.2)", "1 - ∏(1 - Rᵢ) — wzór (8.3)",
                      "R_C·[1 - (1 - R_A)(1 - R_B)] — wzór (8.4)", "(1 - q)·R_niez — wzór (8.10)",
                      "1 - (1 - r)ⁿ — wzór (8.13)")
    ),
    cols = list(
      lc_col("layout", "Układ", "row"),
      lc_col("success", "Sukces, gdy…", "text"),
      lc_col("structure", "φ(x)", "text"),
      lc_col("reliability", "R systemu (niezależne elementy)", "text")
    ),
    narrow = "cards"
  )
)

# Nazwy kroków redukcji układu mieszanego (kropki lc_step_nav i znacznik opisu).
s8_reduction_steps <- c("Zdefiniuj sukces", "Zredukuj A/B", "Połącz szeregowo")
s8_reduction_texts <- c("Zdefiniuj sukces: C działa oraz A lub B działa.", "Zredukuj A/B: R_AB=1-(1-R_A)(1-R_B).", "Połącz szeregowo: R_sys=R_C·R_AB.")

system_block <- list(id = "system", title = "Niezawodność systemu", chapters = list(
  list(
    id = "intuicja", title = "Logika sukcesu systemu",
    lead = "Te same części, trzy różne systemy. Niezawodność systemu zależy od logiki sukcesu, nie tylko od listy części.",
    intro = c(
      "Nocna awaria chłodzenia dojrzewalni: staje jeden z dwóch wentylatorów. Czy instalacja zawiodła? Na to pytanie nie da się odpowiedzieć, dopóki nie wiadomo, czego od niej wymagamy."
    ),
    body = list(
      # Panel otwierający: pierwszy kadr sceny P1 jako obraz do wprowadzenia.
      s8p_get("s8p_1_open_ui"),
      c(
        "W wykładzie o czasie życia niezawodność R(t) była własnością jednego urządzenia: prawdopodobieństwem, że przetrwa do chwili t. Dojrzewalnia bananów nie jest jednak jednym urządzeniem. Chłodzenie to czujnik temperatury, sterownik, wentylatory i zasilanie, a kierownika zmiany interesuje tylko jedno pytanie: czy przez najbliższe tysiąc godzin w komorze utrzyma się właściwa temperatura. Ten wykład skleja niezawodności elementów w jedną liczbę: niezawodność systemu.",
        "Zanim przejdziemy do wzorów, zatrzymaj się przy najprostszej sytuacji: dwa elementy, każdy o niezawodności 0.9. Ile wynosi niezawodność systemu? Zaznacz odpowiedź, zanim zaczniesz liczyć."
      ),
      risk_vote_panel("s8_vote", "s8_vote_feedback", "Dwa elementy mają R=0.9. Czy R systemu wynosi 0.81, 0.9 czy 0.99?", c("0.81" = "series", "0.90" = "single", "0.99" = "parallel"),
        feedback = list(".other" = lc_status(
          tags$strong("Każda odpowiedź może być poprawna:"),
          " 0.81, gdy potrzebne są oba elementy; 0.90, gdy potrzebny jest tylko jeden z nich; 0.99, gdy wystarczy którykolwiek."
        ))),
      "Pytanie było celowo niedookreślone. Nie powiedzieliśmy, czy system potrzebuje obu elementów, jednego konkretnego, czy któregokolwiek z nich. Każda z trzech liczb jest poprawną odpowiedzią na inne pytanie — i właśnie dlatego lista części wraz z ich niezawodnościami nie wystarcza do obliczenia niezawodności systemu. Te trzy pytania łatwo zobaczyć na jednej nocy w dojrzewalni.",
      # Scena P1 po głosowaniu, przed przykładem 8.1 (przed głosowaniem zdradzałaby odpowiedź).
      s8p_get("s8p_1_ui"),
      risk_example("8.1", "Trzy logiki sukcesu",
        problem = list(
          "Dwa niezależne elementy E₁ i E₂ mają niezawodność 0.9 w tym samym wymaganym czasie pracy. Oblicz R systemu, gdy:",
          risk_parts(
            "System wymaga obu elementów.",
            "System wymaga tylko E₁, a E₂ jest dla funkcji obojętny.",
            "Wystarczy, że działa którykolwiek z nich."
          )
        ),
        steps = c(
          "Sukces = {E₁ działa} ∩ {E₂ działa}. Z niezależności P = 0.9 · 0.9 = 0.81.",
          "Sukces = {E₁ działa}. P = 0.9; stan E₂ nie ma znaczenia.",
          "Porażka = {E₁ zawodzi} ∩ {E₂ zawodzi}, P(porażki) = 0.1 · 0.1 = 0.01, więc P(sukcesu) = 0.99."
        ),
        steps_type = "a",
        answer = "0.81, 0.90 i 0.99. Te same części dają trzy różne systemy; o wyniku rozstrzyga definicja sukcesu, a nie katalog elementów."
      ),
      c(
        "Wariant (b) wygląda na sztuczny, ale zdarza się często: urządzenie stoi w tej samej hali, a do badanej funkcji nie należy. O tym, które elementy w ogóle wchodzą do systemu, rozstrzyga definicja funkcji; wrócimy do tego w następnym rozdziale.",
        "Liczby 0.81, 0.90 i 0.99 wyglądają podobnie. Żeby zobaczyć, jak bardzo się różnią, policz porażki zamiast sukcesów. Poniżej dziennik stu okresów pracy tych samych dwóch elementów; najpierw obejrzyj go bez żadnej logiki, potem przełączaj logiki."
      ),
      # P2A: dziennik stu okresów pracy, potem trzy logiki (dokładne liczby z przykładu 8.1)
      s8p_get("s8p_2a_ui"),
      "Dziennik jest w każdej logice ten sam; zmienia się tylko to, które okresy pracy liczymy jako porażkę. W wariancie (a) system zawodzi w 19 okresach pracy na 100, w wariancie (c) w jednym. Dziewiętnastokrotna różnica ryzyka przy identycznych częściach to najlepszy argument, że architektura jest pełnoprawną zmienną decyzyjną.",
      risk_check("s8_chk_logika",
        "Ktoś twierdzi, że dwa wentylatory po R = 0.9 dają system o R = 0.99. Jakie założenia przyjął, choć ich nie wypowiedział?",
        c("Że wystarcza jeden wentylator, a awarie są niezależne" = "both", "Że wentylatory są nowe" = "new", "Że oba muszą działać naraz" = "series"),
        correct = "both",
        explanation = "0.99 = 1 - 0.1 · 0.1 wymaga dwóch rzeczy: jeden wentylator wystarcza do funkcji i awarie nie mają wspólnej przyczyny (mnożenie prawdopodobieństw awarii). Do drugiego założenia wrócimy w rozdziale o awarii ze wspólnej przyczyny.",
        hints = c(new = "Wiek wentylatora jest już zawarty w R = 0.9. Jakie założenie o logice i zależności ukrywa liczba 0.99?", series = "Gdyby oba musiały działać, wynik wynosiłby 0.9 · 0.9 = 0.81.")
      ),
      "Wykład prowadzi przez kolejne kroki tego rachunku: definicję sukcesu i wymaganego czasu pracy, układy szeregowe i równoległe, układy mieszane i ich zapis funkcją struktury, niezawodność w czasie, wspólne przyczyny awarii oraz wybór redundancji i elementu do poprawy."
    )
  ),
  list(
    id = "definicja", title = "Niezawodność systemu i schemat blokowy",
    lead = "Najpierw definiujemy, co system ma zrobić i przez jak długi czas, a potem rysujemy drogi sukcesu.",
    intro = c(
      "„System działa” to zdanie bez treści, dopóki nie powiemy, co dokładnie ma robić: utrzymywać temperaturę poniżej progu? podnieść alarm w ciągu minuty? pracować bez przerwy przez tysiąc godzin? Każda definicja sukcesu wyznacza inny zbiór wymaganych elementów — i inną liczbę na końcu rachunku.",
      "Drugi filar to wspólny czas pracy. Niezawodność 0.92 „na tysiąc godzin” i 0.95 „na rok” nie są liczbami z tej samej analizy; ich iloczyn nie znaczy nic. Zanim pomnożysz cokolwiek, sprowadź wszystkie R_i do jednego horyzontu."
    ),
    callout = list(
      label = "Dane Bananpolu",
      text = "Instalacja chłodzenia dojrzewalni: R wentylatora 0.92, R czujnika 0.95, R zasilania 0.98 — wszystkie dla wspólnego czasu pracy 1000 h. P utraty wspólnego zasilania: 0.01. Liczby są fikcyjne.",
      color = "uwaga"
    ),
    sections = list(
      list(
        id = "sukces", title = "Niezawodność systemu na wymagany czas pracy",
        body = list(
          # PROTOTYP P3: scena na otwarcie sekcji, przed definicją 8.1
          s8p_get("s8p_3_ui"),
          c(
            "Definicja sukcesu jest decyzją, a nie faktem technicznym. W dojrzewalni można przyjąć, że chłodzenie działa, gdy temperatura w komorze nie przekracza 14.5 °C (próg przyjęty w przykładzie); ale można też wymagać, żeby dodatkowo działał alarm przekroczenia, bo bez niego awaria wyjdzie na jaw dopiero rano. Druga definicja dołącza do systemu czujnik i kanał alarmowy — i obniża niezawodność, bo wymaga więcej.",
            "Drugą decyzją jest horyzont. Z wykładu o czasie życia wiemy, że R(t) maleje z czasem, więc bez t liczba nie ma sensu. Dla systemu obowiązuje ta sama zasada: niezawodność systemu to funkcja czasu, a do jednego rachunku wchodzą tylko niezawodności elementów liczone dla tego samego t."
          ),
          risk_definition("8.1", "Niezawodność systemu", c(
            "Niech T_s oznacza czas od uruchomienia do pierwszej chwili, w której system przestaje realizować zdefiniowaną funkcję. Niezawodność systemu na wymagany czas pracy t to prawdopodobieństwo, że system realizuje tę funkcję nieprzerwanie przez cały przedział [0, t].",
            "Definicja ma trzy obowiązkowe składniki: opis funkcji (co jest sukcesem), wymagany czas pracy t oraz warunki pracy, w których podane są niezawodności elementów."
          )),
          risk_formula("⟦1|R_s(t)⟧=P(⟦2|T_s⟧>⟦3|t⟧)", num = "8.1",
            notes = list("niezawodność systemu", "czas życia systemu: chwila pierwszej utraty funkcji", "wymagany czas pracy, wspólny dla wszystkich elementów"),
            note_colors = c("szalwia", "indygo", "bursztyn"), above = 2),
          "Wzór (8.1) jest dosłownie tym samym, co definicja niezawodności elementu z wykładu 07, zastosowanym do czasu życia całego systemu. Cała trudność polega na tym, jak T_s zależy od czasów życia elementów — to wyznacza architektura. Zanim ją opiszemy, zobaczmy, co się dzieje, gdy wymagane czasy pracy się nie zgadzają.",
          risk_example("8.2", "Dwa horyzonty w jednej karcie",
            problem = "W dokumentacji wentylator ma R = 0.92 na 1000 h, a czujnik R = 0.95 „na rok pracy ciągłej” (8760 h). System wymaga obu elementów. Oblicz R systemu na wymagany czas pracy 1000 h, zakładając wykładnicze czasy życia, i porównaj z naiwnym iloczynem 0.92 · 0.95.",
            steps = c(
              "W modelu wykładniczym R(t) = e^(-λt), więc R(t₂) = R(t₁)^(t₂/t₁) — niezawodność na krótszy wymagany czas pracy to potęga niezawodności na dłuższy.",
              "Czujnik na 1000 h: 0.95^(1000/8760) = 0.95^0.114 ≈ 0.9942.",
              "System: 0.92 · 0.9942 ≈ 0.915.",
              "Naiwny iloczyn: 0.92 · 0.95 = 0.874 — to niezawodność na okres pracy, którego nie ma: wentylator liczony na 1000 h, czujnik na rok."
            ),
            answer = "Około 0.915, a nie 0.874. Pomieszanie horyzontów zawyżyło ryzyko prawie półtora raza (0.126 zamiast 0.085); przy odwrotnym pomieszaniu równie łatwo je zaniżyć. Przeliczenie wymaga założenia o kształcie R(t) — tu wykładniczego."
          ),
          # PROTOTYPY P4A i P4B: dwa horyzonty z przykładu 8.2
          s8p_variant("P4A — kadry na osi czasu."),
          s8p_get("s8p_4a_ui"),
          s8p_variant("P4B — piaskownica: wspólny czas pracy na suwaku."),
          s8p_get("s8p_4b_ui"),
          risk_check("s8_chk_misja",
            "Element A ma R = 0.90 na 500 h, element B ma R = 0.90 na 2000 h. Który jest bardziej niezawodny na wymagany czas pracy 1000 h?",
            c("B, bo na dłuższym horyzoncie ma tę samą niezawodność" = "b", "A i B są jednakowe, bo oba mają 0.90" = "same", "A, bo jego liczba dotyczy krótszego czasu" = "a"),
            correct = "b",
            explanation = "Dla każdego rozsądnego modelu R(t) maleje z czasem. B osiąga 0.90 dopiero po 2000 h, więc na 1000 h ma R > 0.90, a A po 1000 h ma R < 0.90. Liczby bez horyzontu nie da się porównać.",
            hints = c(same = "Liczba 0.90 dotyczy różnych czasów. Co się dzieje z R(t) elementu A po przekroczeniu 500 h?", a = "Krótszy horyzont przy tej samej wartości R oznacza szybsze starzenie, a nie lepszy element.")
          )
        )
      ),
      list(
        id = "check", title = "Kontrakt modelu",
        text = "Z powyższych rozważań wynika krótka lista warunków, które musi spełnić każda analiza niezawodności systemu, zanim pojawi się pierwsze mnożenie. Warto ją traktować jak kontrakt: jeśli któryś punkt jest niespełniony, liczba na końcu nie ma jasnej interpretacji.",
        bullets = c("jednoznaczna funkcja systemu", "ten sam horyzont dla wszystkich R_i", "stany elementów adekwatne do funkcji", "jawne zależności i wspólne zasoby"),
        body = "Trzeci punkt bywa pomijany. Stan „działa / nie działa” musi odnosić się do funkcji: wentylator, który się kręci, ale daje połowę wydajności, dla definicji „utrzymać 14.5 °C w pełnym załadunku” jest w stanie awarii. Czwarty punkt rozwiniemy w rozdziale o wspólnej przyczynie.",
        pitfall = "Nie wolno mnożyć niezawodności podanych dla różnych wymaganych czasów pracy."
      ),
      list(
        id = "schemat", title = "Schemat blokowy systemu",
        text = c(
          "Zanim pojawią się wzory, narysujmy logikę. Schemat blokowy niezawodności (RBD) czyta się jednym pytaniem: czy da się przejść od lewej do prawej krawędzi wyłącznie przez działające bloki? Bloki ustawione w szereg muszą działać wszystkie; bloki w równoległych gałęziach zastępują się nawzajem.",
          "Przełącz trzy architektury zbudowane z tych samych elementów. Fizycznie nic się nie zmienia — te same urządzenia stoją w tej samej hali. Zmienia się wyłącznie to, które z nich są wymagane naraz, a które mogą się zastąpić."
        ),
        body = list(
          risk_definition("8.2", "Schemat blokowy niezawodności", c(
            "Schemat blokowy niezawodności (RBD, reliability block diagram) to graf, w którym każdy element systemu jest blokiem, a linie łączą wejście z wyjściem schematu. System działa wtedy i tylko wtedy, gdy istnieje droga od wejścia do wyjścia przechodząca wyłącznie przez działające bloki.",
            "Schemat zapisuje logikę sukcesu dla ustalonej funkcji, a nie fizyczne połączenia elektryczne czy przepływ powietrza."
          )),
          risk_try("przełącz kolejno „Szeregowy”, „Równoległy” i „Mieszany”. Dla każdego schematu wskaż, ile bloków musi zawieść, żeby zniknęła ostatnia droga od lewej do prawej."),
          figure_panel(label = "Schemat", title = "Trzy architektury tych samych elementów", width_mode = "wide",
            lc_toolbar(selectInput("s8_diagram", "Układ", selectize = FALSE,
              c("Szeregowy" = "series", "Równoległy" = "parallel", "Mieszany" = "mixed"))),
            # Trzy schematy narysowane przy budowaniu (modules/wykresy.R); lista wybiera widoczny.
            lc_variants("s8_diagram", list(
              series = s8_diagram_svg("series"), parallel = s8_diagram_svg("parallel"), mixed = s8_diagram_svg("mixed"))),
            lc_caption("Blok to element, linia to wymaganie drogi sukcesu; schemat opisuje logikę niezawodności, nie fizyczne połączenia.")),
          # PROTOTYPY P5A i P5B: klikalny schemat
          s8p_variant("P5A — jeden schemat z przełącznikiem architektury."),
          s8p_get("s8p_5a_ui"),
          s8p_variant("P5B — trzy schematy obok siebie."),
          s8p_get("s8p_5b_ui"),
          c(
            "W układzie szeregowym jest jedna droga i przechodzi przez wszystkie bloki, więc wystarczy awaria dowolnego z nich. W układzie równoległym każda gałąź jest osobną drogą; system traci ostatnią drogę dopiero przy awarii obu wentylatorów. W układzie mieszanym sterownik C leży na każdej drodze — jego awaria wystarczy — natomiast wentylatory trzeba „wyłączyć” oba.",
            "Ta liczba — najmniejszy zbiór elementów, których awaria przerywa wszystkie drogi — wróci w wykładzie o drzewie błędów pod nazwą minimalnego zbioru przekrojów. Już teraz widać, że element leżący samotnie na wszystkich drogach jest kandydatem na wąskie gardło systemu."
          )
        ),
        pitfall = "Schemat niezawodnościowy nie musi pokrywać się ze schematem instalacji: dwa fizycznie odległe urządzenia mogą tworzyć jeden szereg logiczny."
      )
    )
  ),
  list(
    id = "szereg", title = "Układ szeregowy i równoległy",
    lead = "Jeden słaby element psuje wszystko albo nic. Szereg działa tylko wtedy, gdy działają wszystkie elementy; redundancję liczymy przez awarię wszystkich gałęzi.",
    intro = "Czujnik wykrywa przegrzanie, sterownik przetwarza sygnał, wentylator chłodzi. Wystarczy, że zawiedzie jedno ogniwo, a funkcja chłodzenia znika — to definicja układu szeregowego. Zanim pojawi się wzór, sprawdź w przełączniku stanów, które kombinacje utrzymują system przy życiu.",
    sections = list(
      list(
        id = "szereg", title = "Wszystkie muszą działać",
        body = list(
          risk_definition("8.3", "Układ szeregowy", c(
            "Układ n elementów jest szeregowy, jeśli działa wtedy i tylko wtedy, gdy działają wszystkie elementy. Równoważnie: awaria dowolnego elementu jest awarią systemu, a czas życia systemu to T_s = min(T₁, …, Tₙ)."
          )),
          risk_try("odznaczaj po jednym elemencie, potem po dwa. Policz, ile z ośmiu możliwych kombinacji stanów daje „System działa”."),
          figure_panel(label = "Stany", title = "Wszystkie muszą działać", checkboxGroupInput("s8_series_states", "Działające elementy", choices = c("Czujnik" = "sensor", "Sterownik" = "controller", "Wentylator" = "fan"), selected = c("sensor", "controller", "fan")),
            # Werdykt wybiera przeglądarka z zaznaczonych pól (conditionalPanel bez serwera).
            conditionalPanel("input.s8_series_states.length == 3", lc_status(
              lc_verdict(tags$strong("System działa."), type = "ok"), " Układ szeregowy wymaga wszystkich elementów.")),
            conditionalPanel("input.s8_series_states.length < 3", lc_status(
              lc_verdict(tags$strong("System nie działa."), type = "warning"), " Układ szeregowy wymaga wszystkich elementów.")),
            full_width = TRUE),
          # PROTOTYP P6: osiem stanów szeregu
          s8p_get("s8p_6_ui"),
          "Kombinacja wygrywająca jest dokładnie jedna: wszyscy działają. Skoro system wymaga wszystkich elementów naraz, a awarie są niezależne, prawdopodobieństwa działania mnożą się wzdłuż łańcucha:",
          risk_formula("⟦1|R_s⟧=⟦2|\\prod_{i=1}^{n}⟧ ⟦3|R_i⟧", num = "8.2",
            notes = list("niezawodność układu szeregowego", "iloczyn po n elementach w szeregu", "niezawodność i-tego elementu na wspólny czas pracy"),
            note_colors = c("szalwia", "bursztyn", "niebo"), above = 2),
          risk_derivation("iloczyn dla szeregu", c(
            "Sukces systemu to zdarzenie „działa E₁ i działa E₂ i … i działa Eₙ”, czyli przecięcie n zdarzeń. Z wykładu 02 wiemy, że dla zdarzeń niezależnych prawdopodobieństwo przecięcia jest iloczynem prawdopodobieństw. Bez niezależności trzeba by mnożyć prawdopodobieństwa warunkowe: P(E₁) · P(E₂ | E₁) · …, i to one niosą informację o wspólnych zasobach."
          ), lines = c("R_s = P(E₁ ∩ E₂ ∩ … ∩ Eₙ)", "    = P(E₁) · P(E₂) · … · P(Eₙ)     (niezależność)", "    = R₁ · R₂ · … · Rₙ")),
          "Iloczyn liczb mniejszych od jedności maleje z każdym czynnikiem, więc długie szeregi są bezlitosne: dziesięć elementów po R = 0.95 daje systemowe R ≈ 0.60. W układzie szeregowym system jest co najwyżej tak niezawodny jak najsłabszy element — a dotkliwość tej straty rośnie z długością łańcucha.",
          # PROTOTYP P7: długi łańcuch
          s8p_get("s8p_7_ui"),
          risk_example("8.3", "Ile ogniw zmieści się w łańcuchu?",
            problem = "Linia sterowania chłodzeniem składa się z jednakowych, niezależnych modułów, każdy o R = 0.99 na wymagany czas pracy 1000 h. System wymaga wszystkich modułów. Ilu modułów można użyć, żeby R systemu nie spadło poniżej 0.90? Porównaj wynik dokładny z przybliżeniem R_s ≈ 1 - Σ(1 - R_i).",
            steps = c(
              "Ze wzoru (8.2): R_s = 0.99ⁿ ≥ 0.90, czyli n ≤ ln 0.90 / ln 0.99 ≈ 10.48.",
              "Sprawdzenie: 0.99¹⁰ ≈ 0.904, a 0.99¹¹ ≈ 0.895 — jedenasty moduł przekracza próg.",
              "Przybliżenie: przy małych prawdopodobieństwach awarii ryzyko szeregu to w przybliżeniu suma ryzyk, 10 · 0.01 = 0.10, czyli R_s ≈ 0.90 — nieco zaniżone względem 0.904, bo pomija sytuacje, w których zawodzą dwa moduły naraz."
            ),
            answer = "Najwyżej 10 modułów. Każdy moduł dokłada około jednego punktu procentowego ryzyka, więc budżet ryzyka szeregu rozdziela się mniej więcej addytywnie między elementy."
          ),
          risk_check("s8_chk_szereg",
            "Do szeregu wentylator (0.92) i czujnik (0.95) dokładamy bardzo dobry przekaźnik o R = 0.999. Co się stanie z R systemu?",
            c("Wzrośnie, bo przekaźnik jest lepszy od pozostałych" = "up", "Spadnie, choć nieznacznie" = "down", "Nie zmieni się" = "same"),
            correct = "down",
            explanation = "Każdy element szeregu mnoży R przez liczbę mniejszą od 1: 0.92 · 0.95 = 0.874, a po dodaniu przekaźnika 0.874 · 0.999 ≈ 0.873. W szeregu nie ma elementów, które „podnoszą średnią”.",
            hints = c(up = "Niezawodności w szeregu się nie uśredniają, tylko mnożą. Pomnóż 0.874 przez 0.999.", same = "Zmiana jest mała, ale czy iloczyn przez 0.999 może pozostać bez zmian?")
          )
        ),
        pitfall = "Iloczyn R_i zakłada niezależność elementów; wspólne zasoby i zależności trzeba dodać do modelu jawnie — wrócimy do tego przy wspólnej przyczynie."
      ),
      list(
        id = "rownolegle", title = "Układ równoległy",
        text = "Dwa wentylatory pracują równocześnie, ale jeden wystarcza do wymaganej wydajności. Zakładamy, że awaria jednego nie zmienia obciążenia ani charakterystyki drugiego. Rezerwa oczekująca na uruchomienie to inny model: trzeba uwzględnić stan podczas oczekiwania i niezawodność przełącznika. System równoległy działa, dopóki działa co najmniej jedna gałąź, więc zawodzi tylko wtedy, gdy zawiodą wszystkie naraz. Przełącz stany gałęzi i znajdź jedyną kombinację, która kładzie system.",
        body = list(
          risk_definition("8.4", "Układ równoległy (redundancja czynna)", c(
            "Układ n elementów jest równoległy, jeśli działa wtedy i tylko wtedy, gdy działa co najmniej jeden element. Wszystkie gałęzie pracują od początku okresu pracy (redundancja czynna, gorąca), a czas życia systemu to T_s = max(T₁, …, Tₙ)."
          )),
          figure_panel(label = "Stany", title = "Co najmniej jedna gałąź musi działać", checkboxGroupInput("s8_parallel_states", "Działające wentylatory", choices = c("A" = "a", "B" = "b"), selected = c("a", "b")),
            conditionalPanel("input.s8_parallel_states.length >= 1", lc_status(
              lc_verdict(tags$strong("System działa."), type = "ok"), " Wystarcza co najmniej jedna gałąź.")),
            conditionalPanel("input.s8_parallel_states.length < 1", lc_status(
              lc_verdict(tags$strong("System nie działa."), type = "warning"), " Wystarcza co najmniej jedna gałąź.")),
            full_width = TRUE),
          # PROTOTYP P8: cztery stany układu równoległego
          s8p_get("s8p_8_ui"),
          "Tym razem przegrywająca kombinacja jest jedna — i to jest zaproszenie do triku z dopełnieniem, znanego z wykładu o wielu próbach: zamiast wielu scenariuszy sukcesu liczymy jeden scenariusz porażki.",
          risk_formula("⟦1|R_p⟧=1-⟦2|\\prod_{i=1}^{n}(1-R_i)⟧", num = "8.3",
            notes = list("niezawodność układu równoległego", "prawdopodobieństwo, że zawiodą wszystkie gałęzie"),
            note_colors = c("szalwia", "accent"),
            legend = c("1-R_i" = "prawdopodobieństwo awarii i-tej gałęzi w wymaganym czasie pracy")),
          "Przy niezależnych gałęziach prawdopodobieństwa awarii się mnożą — dwie gałęzie po R = 0.9 dają awarię systemu 0.1 · 0.1 = 0.01, czyli R = 0.99. Wzór (8.3) jest lustrzanym odbiciem wzoru (8.2): w szeregu mnożymy niezawodności, w układzie równoległym — zawodności. Dlatego dobrze jest zapamiętać regułę „szereg: iloczyn R; równolegle: iloczyn 1 - R”.",
          risk_example("8.4", "Dwa wentylatory w dojrzewalni",
            problem = "Wentylator A ma R = 0.92 na 1000 h, a wentylator B, nowszego typu, R = 0.95. Jeden wentylator wystarcza do utrzymania temperatury. Oblicz R układu dwóch wentylatorów i sprawdź wynik drugą metodą.",
            steps = c(
              "Ze wzoru (8.3): P(obie gałęzie zawodzą) = 0.08 · 0.05 = 0.004, więc R_p = 1 - 0.004 = 0.996.",
              "Sprawdzenie wzorem na sumę zdarzeń: P(A ∪ B) = P(A) + P(B) - P(A ∩ B) = 0.92 + 0.95 - 0.92 · 0.95 = 1.87 - 0.874 = 0.996.",
              "Porównanie: sam wentylator A zawodzi z prawdopodobieństwem 0.08, sam B — 0.05; układ — 0.004."
            ),
            answer = "R = 0.996. Ryzyko spada dwudziestokrotnie względem samego wentylatora A (0.08 → 0.004), o ile awarie wentylatorów są naprawdę niezależne."
          ),
          risk_check("s8_chk_rown",
            "Dlaczego R układu równoległego nie wynosi 0.92 + 0.95 = 1.87?",
            c("Bo suma liczy dwa razy sytuację, w której działają oba wentylatory" = "overlap", "Bo wentylatory są zależne" = "dep", "Bo wzór na sumę działa tylko dla trzech elementów" = "three"),
            correct = "overlap",
            explanation = "Zdarzenia „działa A” i „działa B” nie wykluczają się. Suma P(A) + P(B) liczy dwukrotnie ich część wspólną; po odjęciu P(A ∩ B) = 0.874 otrzymujemy 0.996, tak jak z dopełnienia.",
            hints = c(dep = "Nawet przy pełnej niezależności suma przekracza 1. Czego nie odjęliśmy?", three = "Wzór na sumę dwóch zdarzeń ma trzy składniki. Którego brakuje w 0.92 + 0.95?")
          )
        ),
        pitfall = "Wzór 1-∏(1-R_i) zakłada niezależność awarii gałęzi; wspólna przyczyna potrafi zniweczyć redundancję."
      ),
      list(
        id = "przelacznik", title = "Przełącznik architektury",
        text = "Ten widget to eksperyment kontrolowany: dwa elementy o ustalonych niezawodnościach i jeden przełącznik logiki. Zanim klikniesz, oszacuj: o ile system równoległy będzie lepszy od szeregowego przy R₁ = 0.92 i R₂ = 0.95? Potem sprawdź, jak różnica reaguje na pogorszenie jednego z elementów.",
        body = list(
          risk_try("przy domyślnych suwakach przełącz układ z szeregowego na równoległy. Potem obniż R₂ do 0.60 i znów porównaj oba układy."),
          risk_sf_panel("Architektura", "Te same R, inny system", "s8m_arch",
            controls = list(selectInput("s8_arch", "Układ", selectize = FALSE, c("Szeregowy" = "series", "Równoległy" = "parallel")),
                            lc_sf_slider("s8_r1", "R₁", .5, 1, .92, .01), lc_sf_slider("s8_r2", "R₂", .5, 1, .95, .01)),
            reads = list(risk_sf_read("arch_r", "R systemu", color = upwr_accent), risk_sf_read("arch_risk", "Ryzyko systemu"))),
          # PROTOTYPY P9A i P9B: te same R, dwie architektury naraz
          s8p_variant("P9A — kwadrat czterech pól."),
          s8p_get("s8p_9a_ui"),
          s8p_variant("P9B — słupki obu architektur naraz."),
          s8p_get("s8p_9b_ui"),
          c(
            "Przy domyślnych wartościach układ szeregowy daje 0.874 — mniej niż którykolwiek element — a równoległy 0.996 — więcej niż którykolwiek element. Słupek systemu zawsze leży poniżej najniższego słupka elementu w szeregu i powyżej najwyższego w układzie równoległym.",
            "Po obniżeniu R₂ do 0.60 szereg spada do 0.92 · 0.60 = 0.552, a układ równoległy tylko do 1 - 0.08 · 0.40 = 0.968. Szereg jest wrażliwy na każdy słaby element, redundancja maskuje słabą gałąź, dopóki druga jest dobra. Ta asymetria zadecyduje w ostatnim rozdziale o tym, który element opłaca się poprawiać."
          )
        ),
        takeaway = "Suwaki się nie zmieniły — zmieniła się tylko logika sukcesu. To najważniejsza obserwacja tego wykładu: lista części nie wyznacza niezawodności, dopóki nie powiemy, które z nich naprawdę muszą działać razem."
      )
    )
  ),
  list(
    id = "mieszany", title = "Układ mieszany i funkcja struktury",
    lead = "Każdy układ da się rozebrać na proste kawałki. Redukujemy najpierw gałęzie równoległe, potem łączymy wynik z elementem szeregowym, a całą logikę sukcesu zapisujemy jedną funkcją.",
    intro = c(
      "Prawdziwe instalacje rzadko są czystym szeregiem albo czystą redundancją. Chłodzenie dojrzewalni to sterownik (wymagany zawsze) i dwa wentylatory (zastępowalne). Takie układy liczy się przez redukcję: zwiń każdą grupę równoległą do jednego zastępczego bloku, a potem pomnóż powstały szereg.",
      "Redukcja działa także w czasie: podstawiając R_i(t) z wykładu o czasie życia, otrzymujemy krzywą niezawodności całego systemu. Zwróć uwagę na jej położenie — system nigdy nie jest lepszy od najsłabszego wymaganego szeregu, a względna przewaga redundancji topnieje z wymaganym czasem pracy."
    ),
    sections = list(
      list(
        id = "redukcja", title = "Redukcja krok po kroku",
        body = list(
          c(
            "Redukcja wykorzystuje prostą własność wzorów (8.2) i (8.3): grupa niezależnych elementów połączonych równolegle zachowuje się jak jeden blok o niezawodności R_p, a grupa połączona szeregowo — jak jeden blok o niezawodności R_s. Schemat zwija się więc od środka, aż zostanie jeden blok. Warunek: grupy nie mogą dzielić elementów, bo wtedy ich zastępcze bloki nie są niezależne."
          ),
          risk_try("klikaj „Dalej” i przy każdym kroku zapisz, który fragment schematu z poprzedniego rozdziału został właśnie zastąpiony jednym blokiem."),
          figure_panel(label = "Krok po kroku", title = "Sterownik C oraz wentylatory A/B", lc_toolbar(lc_step_nav("s8_step", s8_reduction_steps, start = 1L)),
            # Opis kroku wybiera przeglądarka (conditionalPanel bez serwera).
            lapply(seq_along(s8_reduction_steps), function(k) conditionalPanel(
              c("input.s8_step <= 1", "input.s8_step == 2", "input.s8_step >= 3")[[k]],
              lc_step_text(paste0("Krok ", k, " z 3 · ", s8_reduction_steps[[k]]), s8_reduction_texts[[k]]))),
            full_width = TRUE),
          # PROTOTYP P10: schemat zwija się krok po kroku
          s8p_get("s8p_10_ui"),
          "Trzy kroki redukcji, które właśnie przeszliśmy, składają się w gotowy wzór całego układu:",
          risk_formula("⟦1|R_{sys}⟧=⟦2|R_C⟧\\,⟦3|[1-(1-R_A)(1-R_B)]⟧", num = "8.4",
            notes = list("niezawodność układu", "sterownik (blok szeregowy)", "zastępczy blok równoległy wentylatorów"),
            note_colors = c("szalwia", "terakota", "niebo"), above = 2,
            legend = c("R_A, R_B" = "niezawodności wentylatorów")),
          "Nawias kwadratowy to zredukowany blok równoległy wentylatorów; sterownik mnoży go szeregowo.",
          risk_example("8.5", "Chłodzenie ze sterownikiem",
            problem = "Przyjmijmy, że sterownik C ma R = 0.98, a wentylatory — jak w przykładzie 8.4 — 0.92 i 0.95. Oblicz R systemu oraz porównaj je z niezawodnością samego sterownika i z układem, w którym jest tylko wentylator A.",
            steps = c(
              "Krok 1 — blok równoległy: R_AB = 1 - 0.08 · 0.05 = 0.996.",
              "Krok 2 — szereg z C: R_sys = 0.98 · 0.996 = 0.97608.",
              "Wariant bez redundancji: 0.98 · 0.92 = 0.9016.",
              "Ryzyko: 1 - 0.97608 ≈ 0.024 wobec 1 - 0.98 = 0.020 dla samego sterownika."
            ),
            answer = "R_sys ≈ 0.976. Redundancja wentylatorów obniża ryzyko z około 0.098 do 0.024, ale ponad 80% pozostałego ryzyka (0.020 z 0.024) to sterownik — wąskie gardło, którego redundancja nie dotyczy."
          )
        )
      ),
      list(
        id = "czas", title = "Systemowa R(t)",
        body = list(
          c(
            "Dotąd każde R_i było jedną liczbą dla ustalonego wymaganego czasu pracy. Z wykładu 07 wiemy jednak, że R_i(t) to cała funkcja czasu. Wzory (8.2)–(8.4) obowiązują dla każdego t osobno, więc wystarczy podstawić w nich R_i(t), żeby dostać R_s(t) — krzywą niezawodności całego systemu.",
            "Najprostszy przypadek to elementy o wykładniczych czasach życia, R_i(t) = e^(-λᵢt). Dla szeregu iloczyn wykładników daje znowu wykładnik: szereg elementów wykładniczych ma wykładniczy czas życia z intensywnością równą sumie intensywności. Układ równoległy już tej własności nie ma."
          ),
          risk_formula("⟦1|R_s(t)⟧=e^{-⟦2|(\\lambda_1+\\cdots+\\lambda_n)⟧t},\\qquad ⟦3|MTTF_s⟧=\\frac{1}{\\lambda_1+\\cdots+\\lambda_n}", num = "8.5",
            notes = list("niezawodność układu szeregowego", "intensywności awarii się dodają", "średni czas do awarii układu"),
            note_colors = c("szalwia", "terakota", "indygo"), above = 2,
            legend = c("\\lambda_i" = "intensywność awarii i-tego elementu (1/MTTF_i)")),
          risk_formula("⟦1|R_p(t)⟧=⟦2|e^{-\\lambda_A t}+e^{-\\lambda_B t}⟧-⟦3|e^{-(\\lambda_A+\\lambda_B)t}⟧", num = "8.6",
            notes = list("niezawodność dwóch gałęzi równoległych", "każda gałąź osobno", "obie naraz: odjęte, bo liczone dwa razy"),
            note_colors = c("szalwia", "niebo", "accent"), above = 2,
            legend = c("\\lambda_A, \\lambda_B" = "intensywności awarii dwóch gałęzi równoległych")),
          risk_derivation("MTTF układu równoległego", c(
            "Średni czas życia to pole pod krzywą niezawodności: MTTF = ∫₀^∞ R(t) dt (wykład 07). Całkując każdy składnik wzoru (8.6) osobno, dostajemy MTTF_p = 1/λ_A + 1/λ_B - 1/(λ_A + λ_B).",
            "Dla dwóch jednakowych gałęzi (λ_A = λ_B = λ) to 2/λ - 1/(2λ) = 3/(2λ): druga gałąź wydłuża średni czas życia o połowę, a nie dwukrotnie. Hazard układu równoległego nie jest stały — na początku jest bliski zeru, a z czasem rośnie do λ, gdy zostaje jedna gałąź."
          ), lines = c("MTTF_p = ∫ [e^(-λ_A t) + e^(-λ_B t) - e^(-(λ_A+λ_B)t)] dt", "       = 1/λ_A + 1/λ_B - 1/(λ_A + λ_B)", "λ_A = λ_B = λ:  MTTF_p = 3/(2λ)")),
          risk_example("8.6", "R systemu na 1000 h z MTTF elementów",
            problem = "W widgecie poniżej elementy mają wykładnicze czasy życia: wentylator A — MTTF 1800 h, wentylator B — 2000 h, sterownik — 2500 h (wartości ilustracyjne, inne niż w danych Bananpolu). Oblicz R systemu mieszanego na wymagany czas pracy 1000 h oraz średni czas do awarii systemu.",
            steps = c(
              "R_A(1000) = e^(-1000/1800) ≈ 0.574; R_B(1000) = e^(-0.5) ≈ 0.607; R_C(1000) = e^(-0.4) ≈ 0.670.",
              "Blok równoległy: R_AB = 1 - 0.426 · 0.393 ≈ 0.832.",
              "System ze wzoru (8.4): R_sys ≈ 0.670 · 0.832 ≈ 0.558.",
              "MTTF: całka z R_C(t) · R_AB(t) = 1/(λ_C + λ_A) + 1/(λ_C + λ_B) - 1/(λ_A + λ_B + λ_C) ≈ 1470.6 h."
            ),
            answer = "R_sys(1000) ≈ 0.558, MTTF systemu ≈ 1470 h. System ma niższą niezawodność niż sam wentylator A (0.574), bo sterownik o R = 0.670 jest wymagany na każdej drodze sukcesu. Dla porównania szereg wszystkich trzech elementów miałby MTTF = 1/(1/1800 + 1/2000 + 1/2500) ≈ 687 h."
          ),
          risk_try("ustaw wymagany czas pracy na 1000 h i odczytaj R systemu. Potem przesuń suwak na 100 h i na 3000 h; za każdym razem porównaj krzywą systemu z krzywą sterownika i wentylatora A."),
          risk_sf_panel("Czas", "Elementy i system mieszany", "s8m_time", legend = TRUE,
            controls = lc_sf_slider("s8_mission", "Wymagany czas pracy (h)", 100, 3000, 1000, 50),
            reads = list(risk_sf_read("time_a", "R wentylatora A"), risk_sf_read("time_b", "R wentylatora B"),
                         risk_sf_read("time_c", "R sterownika"), risk_sf_read("time_sys", "R systemu", color = upwr_accent))),
          # PROTOTYPY P11A i P11B: systemowa R(t), dwie puenty
          s8p_variant("P11A — puenta „system leży pod najsłabszym szeregiem”."),
          s8p_get("s8p_11a_ui"),
          s8p_variant("P11B — puenta „przewaga redundancji topnieje z wymaganym czasem pracy”."),
          s8p_get("s8p_11b_ui"),
          c(
            "Ta sama redukcja działa w czasie: krzywe elementów i całego systemu muszą używać wspólnego czasu pracy, a krzywa systemu zawsze leży poniżej najsłabszego wymaganego szeregu — tutaj poniżej krzywej sterownika. Przy 1000 h panel pokazuje R systemu 0.558.",
            "Warto porównać, ile redundancja wentylatorów zmniejsza ryzyko w zależności od t. Prawdopodobieństwo awarii bloku A/B to prawdopodobieństwo awarii A pomnożone przez 1 - R_B(t). Przy 100 h ten mnożnik wynosi około 0.05 — redundancja zmniejsza ryzyko dwudziestokrotnie. Przy 1000 h mnożnik to około 0.39, a przy 3000 h już około 0.78. W długim okresie pracy druga gałąź sama jest prawdopodobnie zepsuta, zanim będzie potrzebna."
          ),
          risk_check("s8_chk_czas",
            "Dwa elementy o wykładniczych czasach życia z intensywnościami λ₁ i λ₂ połączono szeregowo. Jaki rozkład ma czas życia systemu?",
            c("Wykładniczy z intensywnością λ₁ + λ₂" = "exp", "Wykładniczy z intensywnością λ₁ · λ₂" = "prod", "Nie jest wykładniczy, bo hazard rośnie" = "notexp"),
            correct = "exp",
            explanation = "R_s(t) = e^(-λ₁t) · e^(-λ₂t) = e^(-(λ₁+λ₂)t), wzór (8.5). Intensywności awarii szeregu się sumują. Rosnący hazard ma natomiast układ równoległy.",
            hints = c(prod = "Przy mnożeniu potęg o tej samej podstawie wykładniki się dodają.", notexp = "Rosnący hazard dotyczy układu równoległego. Pomnóż e^(-λ₁t) przez e^(-λ₂t).")
          )
        )
      ),
      list(
        id = "struktura", title = "Stany elementów i stan systemu",
        text = c(
          "Checkboksy z poprzednich sekcji wykonywały w tle prostą matematykę: brały wektor stanów elementów i zwracały stan systemu. Ta operacja ma nazwę — funkcja struktury φ — i zapisuje architekturę bez ani jednego prawdopodobieństwa. Rozdzielenie logiki (φ) od liczb (R_i) to porządek, który wróci w następnym wykładzie, przy drzewach błędów.",
          "Stan elementu i zapisujemy jako x_i: 1 gdy działa, 0 gdy zawiódł. Funkcja struktury φ przypisuje wektorowi stanów elementów stan całego systemu. Przełączniki stanów w rozdziale o układach robiły dokładnie to: dla szeregu φ(x)=x₁x₂⋯xₙ, dla układu równoległego φ(x)=1-(1-x₁)⋯(1-xₙ), a dla naszego układu mieszanego φ(x)=x_C·[1-(1-x_A)(1-x_B)]."
        ),
        body = list(
          risk_definition("8.5", "Wektor stanów i funkcja struktury", c(
            "Wektor stanów systemu złożonego z n elementów to x = (x₁, …, xₙ), gdzie xᵢ = 1, gdy i-ty element działa, i xᵢ = 0, gdy zawiódł. Wektorów stanów jest 2ⁿ.",
            "Funkcja struktury to funkcja φ: {0, 1}ⁿ → {0, 1}, która każdemu wektorowi stanów przypisuje stan systemu: φ(x) = 1, gdy system realizuje funkcję, i φ(x) = 0 w przeciwnym razie."
          )),
          risk_formula("⟦1|\\varphi(x_1,\\ldots,x_n)⟧\\in\\{0,1\\},\\qquad ⟦2|x_i⟧\\in\\{0,1\\}",
            notes = list("funkcja struktury: 1, gdy system działa", "stan i-tego elementu: 1 działa, 0 zepsuty"),
            note_colors = c("szalwia", "niebo")),
          "Dla stanów zero-jedynkowych iloczyn to minimum, a „jedynka minus iloczyn dopełnień” to maksimum. Pozwala to zapisać dwa podstawowe układy bardzo zwięźle:",
          risk_formula("⟦1|\\varphi_{szer}(x)⟧=\\prod_{i=1}^{n}x_i=⟦2|\\min_i x_i⟧,\\qquad ⟦3|\\varphi_{rów}(x)⟧=1-\\prod_{i=1}^{n}(1-x_i)=⟦4|\\max_i x_i⟧", num = "8.7",
            notes = list("układ szeregowy", "działa, gdy działają wszystkie", "układ równoległy", "działa, gdy działa choć jeden"),
            note_colors = c("bursztyn", "szalwia", "niebo", "terakota"), above = c(1, 3)),
          c(
            "Teraz dołączamy prawdopodobieństwa. Stany elementów są losowe: Xᵢ = 1 z prawdopodobieństwem Rᵢ. Stan systemu φ(X) jest więc zmienną zero-jedynkową, a jej wartość oczekiwana to prawdopodobieństwo, że wynosi 1. Ta prosta obserwacja łączy logikę z liczbami."
          ),
          risk_formula("⟦1|R_s⟧=P\\big(\\varphi(X)=1\\big)=E\\big[\\varphi(X)\\big]=⟦2|\\sum_{x:\\,\\varphi(x)=1}⟧\\;⟦3|\\prod_{i=1}^{n}R_i^{x_i}(1-R_i)^{1-x_i}⟧", num = "8.8",
            notes = list("niezawodność systemu", "suma po stanach, w których system działa", "prawdopodobieństwo stanu x (elementy niezależne)"),
            note_colors = c("szalwia", "bursztyn", "niebo"), above = 2,
            legend = c("X" = "losowy wektor stanów elementów")),
          risk_example("8.7", "Niezawodność z tabeli stanów",
            problem = "Dla układu mieszanego z przykładu 8.5 (R_C = 0.98, R_A = 0.92, R_B = 0.95) wypisz stany, w których φ = 1, i oblicz R_s ze wzoru (8.8). Porównaj z wynikiem redukcji.",
            steps = c(
              "φ(x) = x_C · [1 - (1 - x_A)(1 - x_B)] = 1 dla trzech wektorów (x_A, x_B, x_C): (1, 1, 1), (1, 0, 1), (0, 1, 1).",
              "(1, 1, 1): 0.92 · 0.95 · 0.98 = 0.85652.",
              "(1, 0, 1): 0.92 · 0.05 · 0.98 = 0.04508.",
              "(0, 1, 1): 0.08 · 0.95 · 0.98 = 0.07448.",
              "Suma: 0.85652 + 0.04508 + 0.07448 = 0.97608."
            ),
            answer = "0.97608 — dokładnie tyle co z redukcji w przykładzie 8.5. Tabela stanów jest wolniejsza, ale działa dla każdej struktury, także takiej, której nie da się zredukować do szeregów i równoległości."
          ),
          # PROTOTYP P12: tabela stanów jako osiem schematów
          s8p_get("s8p_12_ui")
        )
      ),
      list(
        id = "koherentnosc", title = "System koherentny",
        text = "Nie każda funkcja zero-jedynkowa opisuje rozsądny system. Wszystkie układy, które dotąd liczyliśmy, mają dwie własności, które inżynier przyjmuje za oczywiste — i które warto nazwać, bo ich naruszenie jest sygnałem błędu w modelu.",
        bullets = c("naprawa elementu nigdy nie pogarsza stanu systemu — φ jest niemalejąca względem każdego x_i", "każdy element jest istotny — istnieje układ stanów pozostałych elementów, w którym jego stan rozstrzyga o wyniku", "wszystkie układy z tego wykładu: szeregowy, równoległy i mieszany, są koherentne"),
        body = list(
          risk_definition("8.6", "System koherentny", c(
            "Dla wektorów stanów piszemy x ≤ y, gdy xᵢ ≤ yᵢ dla każdego i. Przez (1ᵢ, x) i (0ᵢ, x) oznaczamy wektor x, w którym i-tą współrzędną zastąpiono odpowiednio jedynką i zerem.",
            "Funkcja struktury φ jest monotoniczna, jeśli x ≤ y pociąga φ(x) ≤ φ(y). Element i jest istotny, jeśli istnieje wektor x, dla którego φ(1ᵢ, x) = 1 i φ(0ᵢ, x) = 0. System jest koherentny, jeśli jego funkcja struktury jest monotoniczna i wszystkie elementy są istotne."
          )),
          "Z definicji wynika użyteczne oszacowanie. W systemie koherentnym awaria wszystkich elementów oznacza awarię systemu, a działanie wszystkich — działanie systemu. Stąd każdy system koherentny leży między szeregiem a układem równoległym tych samych elementów:",
          risk_formula("⟦1|\\prod_{i=1}^{n}R_i⟧\\;\\le\\;⟦2|R_s⟧\\;\\le\\;⟦3|1-\\prod_{i=1}^{n}(1-R_i)⟧", num = "8.9",
            notes = list("jakby wszystko w szeregu: dolna granica", "niezawodność systemu", "jakby wszystko równolegle: górna granica"),
            note_colors = c("accent", "szalwia", "niebo"), above = 2),
          # PROTOTYP P13: te same kafle dla szeregu, układu mieszanego i równoległego
          s8p_get("s8p_13_ui"),
          risk_derivation("oszacowanie (8.9)", c(
            "Ponieważ każdy element jest istotny, istnieje stan, w którym φ = 1; z monotoniczności φ(1, …, 1) = 1. Analogicznie istnieje stan z φ = 0, więc φ(0, …, 0) = 0. Jeśli wszystkie xᵢ = 1, to φ(x) = 1 = min xᵢ; w pozostałych przypadkach min xᵢ = 0 ≤ φ(x). Jeśli wszystkie xᵢ = 0, to φ(x) = 0 = max xᵢ; w pozostałych przypadkach max xᵢ = 1 ≥ φ(x).",
            "Mamy więc min xᵢ ≤ φ(x) ≤ max xᵢ dla każdego x. Biorąc wartości oczekiwane i korzystając z (8.7)–(8.8), otrzymujemy (8.9). Dla układu z przykładu 8.7: 0.85652 ≤ 0.97608 ≤ 1 - 0.08 · 0.05 · 0.02 = 0.99992."
          )),
          # PROTOTYP P14: układ niekoherentny
          s8p_get("s8p_14_ui"),
          risk_check("s8_chk_koh",
            "System dwóch elementów ma funkcję struktury φ(x_A, x_B) = x_A · (1 - x_B). Czy jest koherentny?",
            c("Nie — naprawa B wyłącza system, więc φ nie jest monotoniczna" = "nonmono", "Tak — oba elementy są istotne" = "yes", "Nie — element A jest nieistotny" = "irrel"),
            correct = "nonmono",
            explanation = "φ(1, 0) = 1, ale φ(1, 1) = 0: przejście B ze stanu awarii do stanu działania psuje system. Oba elementy są istotne, lecz brak monotoniczności wystarcza, by system nie był koherentny. Taki zapis zwykle oznacza, że „stan B” opisuje coś innego niż działanie, np. błędne zadziałanie zabezpieczenia.",
            hints = c(yes = "Istotność to tylko połowa definicji. Porównaj φ(1, 0) i φ(1, 1).", irrel = "Sprawdź, czy przy x_B = 0 stan A zmienia wynik.")
          )
        ),
        pitfall = "Element, którego stan nigdy nie wpływa na φ, łamie koherentność i zwykle sygnalizuje błąd modelu: albo element jest zbędny w schemacie, albo pominęliśmy drogę, na której ma znaczenie."
      )
    )
  ),
  list(
    id = "wspolna", title = "Awaria ze wspólnej przyczyny",
    lead = "Zapas nie pomoże, gdy padnie zasilanie. Utrata wspólnego zasilania jest osobnym zdarzeniem w architekturze.",
    intro = c(
      "Obietnica z wykładu drugiego zostaje spełniona: wspólne zasilanie wraca w pełnej skali. Dwa wentylatory na papierze dają R = 0.996 — ale oba wpięte są w tę samą rozdzielnicę. Utrata zasilania wyłącza obie gałęzie naraz, więc nie jest szumem w danych, lecz osobnym zdarzeniem, które trzeba dopisać do architektury.",
      "Model jest prosty: z prawdopodobieństwem q pada wspólny zasób i system nie działa niezależnie od stanu gałęzi; z prawdopodobieństwem 1-q obowiązuje zwykły rachunek redundancji. Krzywa poniżej pokazuje, jak szybko nawet małe q zjada obiecany zysk z drugiego wentylatora."
    ),
    sections = list(
      list(
        id = "zdarzenie", title = "Wspólna przyczyna jako zdarzenie",
        body = list(
          # PROTOTYP P15: scena na otwarcie rozdziału, przed definicją 8.7
          s8p_get("s8p_15_ui"),
          c(
            "Wzór (8.3) mnoży prawdopodobieństwa awarii gałęzi, a to wolno zrobić tylko wtedy, gdy awarie są niezależne. W dojrzewalni istnieje co najmniej jeden mechanizm, który tę niezależność łamie: obie gałęzie czerpią prąd z jednej rozdzielnicy. Gdy rozdzielnica pada, oba wentylatory stają w tej samej sekundzie — nie jest to zbieg dwóch awarii, lecz jedna awaria o dwóch skutkach.",
            "Najczystszym sposobem ujęcia takiej zależności jest wydzielenie jej przyczyny jako osobnego zdarzenia. Zamiast mówić „awarie wentylatorów są skorelowane”, mówimy: istnieje zdarzenie Z (utrata zasilania), które wyłącza obie gałęzie; poza nim gałęzie zawodzą niezależnie."
          ),
          risk_definition("8.7", "Awaria ze wspólnej przyczyny", c(
            "Awaria ze wspólnej przyczyny (CCF, common cause failure) to zdarzenie, które w tym samym czasie powoduje utratę funkcji kilku elementów — zwykle elementów redundantnych. Jej źródłem jest wspólny zasób (zasilanie, sterowanie, chłodzenie), wspólne środowisko (pożar, zalanie, wibracje) albo wspólny błąd ludzki lub projektowy (ta sama pomyłka serwisanta, wada serii)."
          )),
          "Jeśli Z zachodzi z prawdopodobieństwem q i poza nim gałęzie są niezależne, to ze wzoru na prawdopodobieństwo całkowite (wykład 02) dostajemy: R = P(Z̄) · R_niez + P(Z) · 0. Drugi składnik znika, bo po utracie zasilania system nie działa niezależnie od stanu gałęzi.",
          risk_formula("⟦1|R⟧=⟦2|(1-q)⟧⟦3|R_{bez\\ wspólnej\\ awarii}⟧", num = "8.10",
            notes = list("niezawodność z awarią wspólną", "brak zdarzenia wspólnego", "układ obliczony przy niezależnych gałęziach"),
            note_colors = c("szalwia", "accent", "niebo"), above = 2,
            legend = c("q" = "prawdopodobieństwo zdarzenia wspólnego w wymaganym czasie pracy")),
          "W języku schematu blokowego wzór (8.10) to nic innego jak dopisanie bloku „zasilanie” szeregowo przed układem równoległym. Wspólna przyczyna przestaje być ukrytą korelacją, a staje się elementem architektury, który da się policzyć, ocenić i poprawić.",
          risk_example("8.8", "Rozdzielnica w dojrzewalni",
            problem = "Wentylatory 0.92 i 0.95 pracują równolegle, a prawdopodobieństwo utraty wspólnego zasilania w wymaganym czasie pracy wynosi q = 0.01. Oblicz R układu i ustal, jaka część ryzyka pochodzi ze wspólnej przyczyny.",
            steps = c(
              "Bez wspólnej przyczyny: R_niez = 0.996 (przykład 8.4).",
              "Ze wzoru (8.10): R = 0.99 · 0.996 = 0.98604; ryzyko 1 - 0.98604 = 0.01396.",
              "Ryzyko przed uwzględnieniem zasilania: 0.004. Wzrost: 0.01396 / 0.004 ≈ 3.5 raza.",
              "Udział wspólnej przyczyny: 0.01 / 0.01396 ≈ 0.72."
            ),
            answer = "R ≈ 0.986. Około 72% ryzyka to jedno zdarzenie — utrata zasilania — którego redundancja wentylatorów w ogóle nie dotyka. Następny wentylator nic tu nie da; pomoże tylko poprawa lub zdublowanie zasilania."
          ),
          risk_try("zacznij od q = 0 i odczytaj R. Następnie ustaw q = 0.01 (dane Bananpolu) i q = 0.05; porównaj spadek R z ryzykiem 0.004, które obiecywał sam układ równoległy."),
          risk_sf_panel("Zależność", "Wspólne zasilanie", "s8m_common",
            controls = lc_sf_slider("s8_common", "P(utraty wspólnego zasilania)", 0, .15, .01, .005),
            reads = list(risk_sf_read("common_r", "R z przyczyną wspólną", color = upwr_accent), risk_sf_read("common_risk", "Ryzyko"),
                         risk_sf_read("common_share", "Udział wspólnej przyczyny")),
            config = s8_common_config),
          # PROTOTYPY P16A i P16B: ile zostaje z obietnicy redundancji
          s8p_variant("P16A — linia R(q) z obiecanym 0.996."),
          s8p_get("s8p_16a_ui"),
          s8p_variant("P16B — ryzyko w podziale na przyczyny."),
          s8p_get("s8p_16b_ui"),
          c(
            "Linia jest prosta, bo R zależy od q liniowo: każdy punkt procentowy q odbiera prawie cały punkt procentowy niezawodności. Przy q = 0.01 panel pokazuje 0.986, przy q = 0.05 R spada do 0.95 · 0.996 ≈ 0.946 — ryzyko 0.054, trzynaście i pół raza większe niż obiecane 0.004. Przy q = 0.15 zostaje około 0.847.",
            "Porównaj to z wkładem wentylatorów: poprawa jednego z nich o kilka punktów procentowych zmienia ryzyko bloku równoległego o tysięczne części. Gdy q jest rzędu ryzyka pojedynczej gałęzi, wspólna przyczyna dominuje całą analizę."
          ),
          risk_check("s8_chk_wsp",
            "Przy q = 0.01 dokładamy trzeci, niezależny wentylator o R = 0.90 (wciąż na tej samej rozdzielnicy). Jak zmieni się ryzyko układu?",
            c("Spadnie około dziesięciokrotnie" = "ten", "Spadnie nieznacznie, bo dominuje wspólne zasilanie" = "slight", "Nie zmieni się wcale" = "none"),
            correct = "slight",
            explanation = "Blok wentylatorów zmieni ryzyko z 0.004 na 0.0004, ale całość to 1 - 0.99 · (1 - 0.0004) ≈ 0.0104 zamiast 0.01396. Ryzyko nie spadnie poniżej q = 0.01, ile by nie było wentylatorów.",
            hints = c(ten = "Dziesięciokrotnie spada tylko ryzyko bloku wentylatorów. Co z członem (1 - q)?", none = "Blok wentylatorów się poprawia, więc ryzyko nieco spada. Ile najwyżej?")
          )
        )
      ),
      list(
        id = "beta", title = "Model beta-factor",
        body = list(
          c(
            "Jawne zdarzenie wspólne wymaga, żeby przyczynę dało się nazwać i oszacować jej q. Często znamy tylko całkowitą intensywność awarii elementu, a z danych branżowych wiemy, jaka część awarii elementów redundantnych zdarza się „parami”. Tę informację wykorzystuje najpopularniejszy model zależności w analizach niezawodności — model beta-factor.",
            "Intensywność awarii każdego elementu λ dzielimy na dwie części: niezależną, dotyczącą tylko tego elementu, i wspólną, która w tej samej chwili wyłącza wszystkie elementy grupy. Parametr β to udział części wspólnej; w praktyce przyjmuje się zwykle wartości od około 0.01 do 0.1."
          ),
          risk_formula("⟦1|\\lambda⟧=⟦2|\\lambda_N⟧+⟦3|\\lambda_W⟧,\\qquad \\lambda_W=⟦4|\\beta⟧\\lambda,\\qquad \\lambda_N=(1-\\beta)\\lambda", num = "8.11",
            notes = list("całkowita intensywność awarii elementu", "część niezależna", "część wspólna: wyłącza całą grupę", "udział awarii ze wspólnej przyczyny"),
            note_colors = c("terakota", "niebo", "accent", "bursztyn"), above = c(2, 4)),
          "Dla dwóch jednakowych gałęzi równoległych wspólna część działa jak blok szeregowy o niezawodności e^(-βλt), a części niezależne tworzą zwykły układ równoległy. Łącząc wzory (8.3) i (8.10):",
          risk_formula("⟦1|R_p(t)⟧=⟦2|e^{-\\beta\\lambda t}⟧\\Big[⟦3|1-\\big(1-e^{-(1-\\beta)\\lambda t}\\big)^{2}⟧\\Big]", num = "8.12",
            notes = list("dwie gałęzie z awarią wspólną", "brak awarii wspólnej", "para równoległa z awariami niezależnymi"),
            note_colors = c("szalwia", "accent", "niebo"), above = 2),
          risk_example("8.9", "Ile kosztuje β = 0.1?",
            problem = "Dwa jednakowe wentylatory mają niezawodność 0.92 na 1000 h (model wykładniczy). Oblicz R układu równoległego na 1000 h przy β = 0 i przy β = 0.1.",
            steps = c(
              "λ = -ln 0.92 / 1000 ≈ 8.34 · 10⁻⁵ na godzinę; λt ≈ 0.0834.",
              "β = 0: R = 1 - 0.08² = 0.9936, ryzyko 0.0064.",
              "β = 0.1: część wspólna e^(-0.1 · 0.0834) ≈ 0.9917, czyli ryzyko wspólne ≈ 0.0083; część niezależna gałęzi e^(-0.9 · 0.0834) ≈ 0.9277, więc obie zawodzą niezależnie z prawdopodobieństwem 0.0723² ≈ 0.0052.",
              "Ze wzoru (8.12): R ≈ 0.9917 · (1 - 0.0052) ≈ 0.9865, ryzyko ≈ 0.0135."
            ),
            answer = "Ryzyko rośnie z 0.0064 do 0.0135 — ponad dwukrotnie — choć każdy wentylator z osobna ma nadal R = 0.92. Dziesięcioprocentowy udział awarii wspólnych wystarcza, by to one stały się głównym składnikiem ryzyka układu."
          ),
          # PROTOTYP P17: beta-factor
          s8p_get("s8p_17_ui"),
          "Model beta-factor jest przybliżeniem: zakłada, że zdarzenie wspólne wyłącza zawsze wszystkie gałęzie i że β nie zależy od liczby gałęzi. Jego wartość dydaktyczna jest jednak duża — pokazuje, że niezawodności elementów nie wystarczą do policzenia redundancji; potrzebny jest jeszcze jeden parametr opisujący zależność."
        )
      )
    ),
    pitfall = "Suwak P(utraty wspólnego zasilania) nie zastępuje opisu mechanizmu wspólnej przyczyny."
  ),
  list(
    id = "redundancja", title = "Redundancja i istotność Birnbauma",
    lead = "Kolejna gałąź poprawia R, lecz wnosi koszt i coraz mniejszy przyrost; ta sama poprawa elementu ma różną wartość w różnych miejscach architektury.",
    intro = c(
      "Skoro drugi wentylator tak pomaga, czemu nie zamontować czterech? Rachunek odpowiada krzywą nasycenia. Przy gałęziach o R = 0.9 pierwsza dodatkowa gałąź obniża zawodność z 0.1 do 0.01, a druga z 0.01 do 0.001. Każda redukuje ryzyko dziesięciokrotnie, ale druga oszczędza w liczbach bezwzględnych już tylko 0.009, podczas gdy koszt każdej gałęzi jest taki sam.",
      "W praktyce granicę opłacalności wyznaczają dwa czynniki, których krzywa nie pokazuje: wspólne przyczyny (od pewnego momentu to one dominują ryzyko i kolejne gałęzie nie pomagają wcale) oraz koszty pośrednie — miejsce, obsługa, dodatkowe punkty awarii."
    ),
    sections = list(
      list(
        id = "nasycenie", title = "Malejąca korzyść redundancji",
        body = list(
          # PROTOTYP P18: scena na otwarcie rozdziału
          s8p_get("s8p_18_ui"),
          "Dla n jednakowych, niezależnych gałęzi o niezawodności r wzór (8.3) przyjmuje prostą postać, a odwracając go, dostajemy liczbę gałęzi potrzebną do osiągnięcia celu R*:",
          risk_formula("⟦1|R_n⟧=1-⟦2|(1-r)^{n}⟧", num = "8.13",
            notes = list("niezawodność n gałęzi równoległych", "zawodzą wszystkie n gałęzi"),
            note_colors = c("szalwia", "accent"),
            legend = c("r" = "niezawodność jednej gałęzi", "n" = "liczba gałęzi równoległych")),
          risk_formula("⟦1|n⟧\\ \\ge\\ \\frac{\\ln(1-⟦2|R^{*}⟧)}{\\ln(1-⟦3|r⟧)}", num = "8.14",
            notes = list("potrzebna liczba gałęzi", "docelowa niezawodność układu", "niezawodność jednej gałęzi"),
            note_colors = c("indygo", "szalwia", "niebo"), above = 2),
          "Każda gałąź mnoży ryzyko przez ten sam czynnik 1 - r. Względna korzyść jest więc stała, ale bezwzględna maleje geometrycznie: przy r = 0.9 kolejne gałęzie podnoszą R o 0.09, 0.009, 0.0009 i tak dalej. Jeśli każda gałąź kosztuje tyle samo, koszt jednostki zmniejszonego ryzyka rośnie z każdą gałęzią dziesięciokrotnie.",
          risk_example("8.10", "Cel 0.9999",
            problem = "Gałąź chłodzenia ma r = 0.9. Ile gałęzi potrzeba, żeby układ osiągnął R ≥ 0.9999? Jak zmienia się odpowiedź, jeśli wszystkie gałęzie dzielą zasilanie o q = 0.01?",
            steps = c(
              "Ze wzoru (8.14): n ≥ ln(0.0001) / ln(0.1) = 4.",
              "Kontrola ze wzoru (8.13): n = 1, 2, 3, 4 daje R = 0.9; 0.99; 0.999; 0.9999.",
              "Ze wspólnym zasilaniem (wzór 8.10): R = 0.99 · (1 - 0.1ⁿ), czyli 0.891; 0.9801; 0.98901; 0.989901 — i nigdy nie przekroczy 0.99."
            ),
            answer = "Bez wspólnej przyczyny wystarczą 4 gałęzie. Ze wspólnym zasilaniem cel jest nieosiągalny dla dowolnego n; już trzecia gałąź daje tylko około 0.009, a czwarta niecałą jedną tysięczną."
          ),
          risk_try("przy R jednej gałęzi 0.9 przesuwaj liczbę gałęzi od 1 do 6 i zapisuj przyrost R po każdym kroku. Potem zmień R gałęzi na 0.6 i powtórz."),
          risk_sf_panel("Trade-off", "Liczba gałęzi i koszt", "s8m_redundancy",
            controls = list(lc_sf_slider("s8_branches", "Liczba gałęzi", 1, 6, 2, 1), lc_sf_slider("s8_branch_r", "R jednej gałęzi", .5, .99, .9, .01)),
            reads = list(risk_sf_read("red_r", "R", color = upwr_accent), risk_sf_read("red_gain", "Przyrost od poprzedniej gałęzi"),
                         risk_sf_read("red_cost", "Koszt demonstracyjny"))),
          # PROTOTYPY P19A i P19B: krzywa nasycenia i sufit wspólnej przyczyny
          s8p_variant("P19A — R na osi liniowej."),
          s8p_get("s8p_19a_ui"),
          s8p_variant("P19B — ryzyko na osi logarytmicznej, z celem 0.9999."),
          s8p_get("s8p_19b_ui"),
          c(
            "Przy r = 0.9 krzywa po drugiej gałęzi jest praktycznie pozioma: panel pokazuje R = 0.990 dla dwóch gałęzi i koszt 200 jednostek, a każda następna gałąź dokłada 100 jednostek kosztu za coraz mniej. Przy słabej gałęzi (r = 0.6) krzywa rośnie dłużej, bo pojedyncza gałąź zostawia dużo ryzyka do usunięcia — redundancja najwięcej daje tam, gdzie elementy są słabe.",
            "Widget zakłada pełną niezależność gałęzi. Po lekturze poprzedniego rozdziału wiemy, że realna krzywa ma sufit na poziomie 1 - q: od chwili, gdy ryzyko bloku równoległego spadnie poniżej ryzyka wspólnej przyczyny, dokładanie gałęzi przestaje mieć sens."
          ),
          risk_check("s8_chk_nas",
            "Przy r = 0.9 przejście z 2 do 3 gałęzi podnosi R z 0.99 do 0.999. O ile podniesie je przejście z 3 do 4 gałęzi?",
            c("O 0.0009" = "small", "O 0.009, tyle samo co poprzednio" = "same", "O 0.09" = "big"),
            correct = "small",
            explanation = "Ryzyko spada z 0.001 do 0.0001, więc R rośnie o 0.0009. Każda gałąź zmniejsza ryzyko dziesięciokrotnie, ale bezwzględny przyrost też jest dziesięciokrotnie mniejszy niż poprzednio.",
            hints = c(same = "Stały jest czynnik, przez który mnożymy ryzyko, a nie przyrost R. Policz 1 - 0.1⁴.", big = "0.09 to przyrost przy przejściu z jednej do dwóch gałęzi.")
          )
        ),
        takeaway = "Przy niezależnych, jednakowych gałęziach każda kolejna redukuje stały ułamek pozostałego ryzyka, lecz coraz mniejszą wartość bezwzględną, a koszt rośnie liniowo. Wielkość korzyści zależy jednak od niezawodności gałęzi i od wspólnych przyczyn: zależne zasilanie potrafi odebrać redundancji większość obiecanego zysku."
      ),
      list(
        id = "kzn", title = "Układ k z n",
        body = list(
          "Między szeregiem a układem równoległym jest cała rodzina pośrednich architektur. Układ k z n działa, gdy działa co najmniej k z n elementów. Szereg to układ n z n, układ równoległy to 1 z n, a typowy przykład pośredni to głosowanie 2 z 3: trzy czujniki temperatury, z których alarm uznajemy, gdy zgłoszą go co najmniej dwa.",
          "Dla n jednakowych, niezależnych elementów o niezawodności r liczba działających elementów ma rozkład dwumianowy z wykładu 04, więc niezawodność układu to suma prawdopodobieństw, że działa k, k + 1, …, n elementów:",
          risk_formula("⟦1|R_{k\\,z\\,n}⟧=⟦2|\\sum_{j=k}^{n}⟧\\binom{n}{j}\\,r^{j}(1-r)^{n-j},\\qquad ⟦3|R_{2\\,z\\,3}=3r^{2}-2r^{3}⟧",
            notes = list("działa co najmniej k z n elementów", "suma po liczbie j działających: od k do n", "przykład: dwa z trzech"),
            note_colors = c("szalwia", "bursztyn", "niebo"), above = 2,
            legend = c("k" = "najmniejsza liczba działających elementów", "n" = "liczba elementów", "r" = "niezawodność jednego elementu")),
          "Dla r = 0.9 układ 2 z 3 ma niezawodność 3 · 0.81 - 2 · 0.729 = 0.972: mniej niż dwa elementy równolegle (0.99), ale więcej niż jeden element. W zamian pojedynczy fałszywy odczyt nie wywołuje alarmu — dlatego głosowanie stosuje się tam, gdzie liczą się oba rodzaje błędów.",
          # PROTOTYP P20: k z n na kaflach stanów
          s8p_get("s8p_20_ui")
        )
      ),
      list(
        id = "transfer", title = "Przykład transferowy: kopie zapasowe",
        text = "Ta sama krzywa opisuje kopie zapasowe danych. Druga kopia radykalnie zmniejsza ryzyko utraty, trzecia już umiarkowanie — a wszystkie trzy trzymane w tej samej serwerowni dzielą wspólną przyczynę: pożar, zalanie, ransomware. Reguła 3-2-1 (trzy kopie, dwa nośniki, jedna poza lokalizacją) to inżynieria wspólnych przyczyn, nie mnożenie gałęzi.",
        # PROTOTYP P21: scena z kopiami zapasowymi
        body = list(s8p_get("s8p_21_ui"))
      ),
      list(
        id = "poprawa", title = "Który element poprawić?",
        text = c(
          "Budżet pozwala poprawić jeden element o dwie setne niezawodności. Który wybrać? W szeregu niezależnych elementów o dodatnich R identyczny dopuszczalny przyrost bezwzględny daje największy zysk dla najsłabszego elementu. W układzie mieszanym decyduje także położenie gałęzi. Wartość poprawy zależy od miejsca elementu w architekturze: wzmacnianie gałęzi równoległej, którą i tak ktoś zastępuje, daje ułamek tego, co wzmocnienie wąskiego gardła w szeregu.",
          "Porównanie poniżej liczy dokładnie to: systemowy zysk z identycznej poprawy w trzech różnych miejscach. To pierwsza wersja analizy wrażliwości, która w wykładzie o drzewach błędów stanie się rankingiem interwencji."
        ),
        body = list(
          c(
            "Pytanie „o ile wzrośnie R systemu, gdy R_i wzrośnie o Δ?” ma dokładną odpowiedź dzięki jednej obserwacji. Rozważmy dwa scenariusze: element i na pewno działa albo na pewno nie działa. Ze wzoru na prawdopodobieństwo całkowite R_s = R_i · R_s(1ᵢ) + (1 - R_i) · R_s(0ᵢ), gdzie R_s(1ᵢ) i R_s(0ᵢ) to niezawodność systemu w tych dwóch scenariuszach. Przy niezależnych elementach żadna z tych dwóch liczb nie zależy od R_i — R_s jest funkcją liniową R_i."
          ),
          risk_definition("8.8", "Istotność Birnbauma", c(
            "Istotność Birnbauma elementu \\(i\\) to różnica \\(I_B(i) = R_s(1_i) - R_s(0_i)\\): o ile wzrasta niezawodność systemu, gdy element \\(i\\) zmienia się z pewnie zepsutego w pewnie działający. Równoważnie jest to prawdopodobieństwo, że element \\(i\\) jest krytyczny — że pozostałe elementy są w stanie, w którym jego stan rozstrzyga o systemie."
          )),
          risk_formula("⟦1|I_B(i)⟧=⟦2|\\frac{\\partial R_s}{\\partial R_i}⟧=⟦3|R_s(1_i)-R_s(0_i)⟧,\\qquad \\Delta R_s=I_B(i)\\,⟦4|\\Delta R_i⟧", num = "8.15",
            notes = list("istotność Birnbauma elementu i", "wrażliwość systemu na element i", "system z działającym minus z zepsutym elementem i", "poprawa niezawodności elementu i"),
            note_colors = c("accent", "bursztyn", "szalwia", "niebo"), above = c(2, 4)),
          "Dla szeregu istotność elementu to iloczyn niezawodności pozostałych elementów, więc największa jest dla elementu najsłabszego — stąd reguła z początku sekcji. Dla gałęzi równoległej istotność zawiera czynnik 1 - R innej gałęzi, bo element jest krytyczny tylko wtedy, gdy jego zastępca już zawiódł.",
          # PROTOTYP P22: kiedy element rozstrzyga
          s8p_get("s8p_22_ui"),
          risk_example("8.11", "Wąskie gardło czy gałąź redundantna?",
            problem = list(
              risk_parts(
                "Szereg Bananpolu: wentylator 0.92, czujnik 0.95, zasilanie 0.98. Oblicz zysk z poprawy każdego elementu o 0.02.",
                "Układ mieszany z przykładu 8.5 (R_C = 0.98, R_A = 0.92, R_B = 0.95): oblicz istotności Birnbauma i zysk z poprawy każdego elementu o 0.01."
              )
            ),
            steps = c(
              "I_B(wentylator) = 0.95 · 0.98 = 0.931; I_B(czujnik) = 0.92 · 0.98 = 0.9016; I_B(zasilanie) = 0.92 · 0.95 = 0.874. Zyski przy Δ = 0.02: 0.01862; 0.01803; 0.01748 — różnice są niewielkie, bo wszystkie elementy są dość dobre.",
              "I_B(C) = R_AB = 0.996; I_B(A) = R_C · (1 - R_B) = 0.98 · 0.05 = 0.049; I_B(B) = R_C · (1 - R_A) = 0.98 · 0.08 = 0.0784. Zyski przy Δ = 0.01: sterownik 0.00996; wentylator A 0.00049; wentylator B 0.00078."
            ),
            steps_type = "a",
            answer = "W szeregu najwięcej daje poprawa najsłabszego wentylatora, choć przewaga jest mała. W układzie mieszanym poprawa sterownika daje około dwudziestokrotnie więcej niż poprawa wentylatora A — tej samej wielkości poprawa ma zupełnie inną wartość w zależności od miejsca w architekturze."
          ),
          risk_try("odczytaj trzy zyski w panelu i porównaj je z krokiem (a) przykładu 8.11. Zastanów się, jak zmieniłaby się kolejność, gdyby zasilanie miało R = 0.90."),
          risk_sf_panel("Porównanie", "Spadek ryzyka po poprawie R o 0.02", "s8m_improvement",
            # Liczby stałe: policzone w R (modules/wykresy.R).
            reads = list(lc_readout("Wentylator", s8_improvement_config$reads[[1]]), lc_readout("Czujnik", s8_improvement_config$reads[[2]]),
                         lc_readout("Zasilanie", s8_improvement_config$reads[[3]])),
            ratio = "3/1", max_height = "260px", config = s8_improvement_config, full_width = TRUE),
          # PROTOTYP P23: ta sama poprawa w trzech miejscach
          s8p_get("s8p_23_ui"),
          c(
            "Panel pokazuje zyski 0.019, 0.018 i 0.017 — kolejność zgodna z istotnością Birnbauma, bo każdy zysk to 0.02 · I_B. Gdyby zasilanie spadło do 0.90, jego istotność wynosiłaby wciąż 0.874, ale wentylatora i czujnika spadłyby do 0.95 · 0.90 = 0.855 i 0.92 · 0.90 = 0.828 — najcenniejsza stałaby się poprawa zasilania, czyli nowego najsłabszego ogniwa.",
            "Istotność mówi, ile daje poprawa, ale nie ile kosztuje. Poprawa sterownika z 0.98 do 0.99 może wymagać wymiany na model przemysłowy, a poprawa wentylatora — tylko częstszego serwisu. Dlatego ranking istotności jest punktem wyjścia do decyzji, a nie decyzją."
          ),
          risk_check("s8_chk_poprawa",
            "W układzie mieszanym (C = 0.98, A = 0.92, B = 0.95) możesz poprawić R jednego elementu o 0.01. Który wybór daje największy wzrost R systemu?",
            c("Sterownik C" = "c", "Wentylator A, bo jest najsłabszy" = "a", "Wentylator B" = "b"),
            correct = "c",
            explanation = "I_B(C) = 0.996, a I_B(A) = 0.049 i I_B(B) = 0.0784. Sterownik jest na każdej drodze sukcesu, a wentylator A jest krytyczny tylko wtedy, gdy B już zawiódł.",
            hints = c(a = "Reguła „popraw najsłabszy” działa w czystym szeregu. Kiedy wentylator A rozstrzyga o systemie?", b = "Wentylator B jest krytyczny tylko wtedy, gdy A już zawiódł. Porównaj z elementem, który jest na każdej drodze.")
          )
        ),
        decision = "Porównuj zmianę wyniku systemowego, koszt i wykonalność; nie wybieraj automatycznie najsłabszego elementu."
      )
    )
  ),
  list(
    id = "sciaga", title = "Ściąga i sprawdzenie",
    lead = "Najpierw architektura, potem rachunek. Funkcja → wymagany czas pracy → architektura → zależności → wynik; rachunek ma odzwierciedlać fizyczną architekturę.",
    intro = c(
      "Rachunek systemowy sprowadza się do dwóch wzorów i jednej dyscypliny: iloczyn dla szeregu, dopełnienie iloczynu dla redundancji, i bezwzględny wymóg wspólnego czasu pracy oraz jawnych wspólnych przyczyn. Pięć kroków poniżej wystarcza do audytu każdej analizy — własnej i cudzej.",
      "Quiz sprawdza logikę sukcesu i porażki w obu układach, koherentność modelu i rezerwę oczekującą. Ćwiczenia zaczynają się od zapisu funkcji struktury, prowadzą przez rachunek szeregowy, diagnozę wspólnego zasilania i logikę systemu hamulcowego — transfer warsztatu poza chłodnię — a kończą na modelu beta-factor i doborze liczby gałęzi."
    ),
    sections = list(
      list(
        id = "podsumowanie", title = "Podsumowanie",
        text = c(
          "Wykład zaczął się od obserwacji, że te same części mogą tworzyć systemy o bardzo różnej niezawodności. Dlatego rachunek zaczyna się od definicji: funkcji systemu i wspólnego czasu pracy (8.1). Logikę sukcesu zapisujemy schematem blokowym, a dwa podstawowe układy mają lustrzane wzory — iloczyn niezawodności dla szeregu (8.2) i iloczyn zawodności dla układu równoległego (8.3). Układy mieszane redukujemy etapami (8.4), a w czasie podstawiamy R_i(t): szereg elementów wykładniczych jest wykładniczy (8.5), układ równoległy już nie (8.6).",
          "Funkcja struktury oddziela logikę od liczb (8.7), a niezawodność systemu jest jej wartością oczekiwaną (8.8). Systemy koherentne — monotoniczne i bez zbędnych elementów — leżą zawsze między szeregiem a układem równoległym (8.9). Wszystkie te wzory zakładają niezależność; wspólną przyczynę dopisujemy do architektury jako jawne zdarzenie (8.10) albo przez model beta-factor (8.11)–(8.12). Nawet małe q lub β potrafi zdominować ryzyko układu redundantnego.",
          "Decyzje projektowe wynikają z dwóch ostatnich narzędzi. Liczba gałęzi (8.13)–(8.14) daje malejącą bezwzględną korzyść i ma sufit wyznaczony przez wspólne przyczyny. Istotność Birnbauma (8.15) mówi, ile daje poprawa elementu w konkretnym miejscu architektury — wąskie gardło szeregowe jest zwykle warte więcej niż gałąź redundantna. Ostateczny wybór łączy ten zysk z kosztem i wykonalnością."
        ),
        # PROTOTYP P24A: domknięcie w kadrach
        body = list(
          s8p_variant("P24A — schemat rośnie krok po kroku."),
          s8p_get("s8p_24a_ui")
        )
      ),
      list(id = "tabela", title = "Ściąga wzorów", widget = system_sciaga_widget),
      list(id = "lista", title = "Pięć kroków", bullets = c("Zdefiniuj sukces systemu", "Ustal wspólny czas pracy", "Zredukuj logikę etapami", "Dodaj jawne wspólne przyczyny", "Sprawdź wrażliwość na interwencje"),
        # PROTOTYP P24B: mapa pięciu kroków z wynikami
        body = list(
          s8p_variant("P24B — mapa pięciu kroków z wynikiem każdego kroku."),
          s8p_get("s8p_24b_ui")
        ),
        widget = risk_assessment_ui("s8", system_quiz, system_exercises)),
      list(id = "most", title = "Co dalej", text = "Opisaliśmy logikę sukcesu: kiedy system działa. Następny wykład odwróci perspektywę i zapyta, jakie kombinacje przyczyn prowadzą do awarii — to ta sama algebra, ale czytana od strony zdarzenia szczytowego.")
    )
  )
))
system_chapters <- risk_block_chapters(system_block)
