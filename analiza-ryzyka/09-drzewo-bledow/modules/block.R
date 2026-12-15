# Blok 09: Analiza drzewa błędów ----------------------------------------

fta_quiz <- list(questions = list(
  list(question = "Czy dla bramki OR wolno zawsze dodać prawdopodobieństwa wejść?", choices = c("Nie — suma podwójnie liczy część wspólną" = "no", "Tak — OR z definicji jest sumą" = "yes", "Tylko gdy wartości są większe od 0.5" = "large"), correct = "no", explanation = "Dla niezależnych wejść używamy 1-∏(1-p_i); dla zdarzeń rozłącznych suma jest dokładna; dla niezależnych rzadkich zdarzeń stanowi przybliżenie."),
  list(question = "Dla I ∩ (D ∪ S), jakie są minimalne przekroje?",
    choices = c("{D,S}" = "a", "{I,D,S} jako jedyny" = "b", "{I,D} i {I,S}" = "c"), correct = "c",
    explanation = "Każdy z dwóch zestawów wystarcza; usunięcie dowolnego jego elementu odbiera wystarczalność."),
  list(question = "Ten sam liść C o q=0.05 pojawia się dwa razy pod AND. Ile wynosi P(C ∩ C)?",
    choices = c("0.0975" = "a", "0.05" = "b", "0.0025" = "c"), correct = "b",
    explanation = "C ∩ C=C; powtórzenie rysunku nie tworzy niezależnego zdarzenia."),
  list(question = "Magazyn ma dwie instalacje gaśnicze, z których każda sama gasi pożar. Kiedy zawodzi ochrona?",
    choices = c("Gdy zawiodą obie — AND" = "a", "Gdy zawiedzie jedna — OR" = "b", "Zawsze przy zapłonie" = "c"), correct = "a",
    explanation = "Logika jest inna niż w łańcuchu, w którym detekcja i wykonanie są wymagane razem."),
  list(question = "Co trzeba założyć w P(I)[1-(1-d)(1-s)], gdzie d=P(D | I), s=P(S | I)?",
    choices = c("Niezależność I od skutku TOP" = "a", "Rozłączność D i S" = "b", "Niezależność D i S warunkowo przy I" = "c"), correct = "c",
    explanation = "Reguła iloczynu z warunkowaniem jest ogólna; niezależność potrzebna jest do dopełnienia iloczynu wewnątrz OR.")
))
fta_exercises <- list(
  list(
    task = "Architektura: dla P(I)=0.005, d=0.05 i s=0.08 porównaj łańcuch wymagający obu funkcji z dwiema instalacjami gaśniczymi, z których każda sama gasi pożar i zawodzi z prawdopodobieństwem 0.05 albo 0.08. Następnie dodaj wspólną przyczynę q=0.01 do łańcucha i wyznacz minimalne przekroje.",
    answer = c(
      "Łańcuch (obie funkcje wymagane, niepowodzenia łączy OR): P(TOP) = 0.005 · [1 - 0.95 · 0.92] = 0.005 · 0.126 = 0.00063. Dwie instalacje gaśnicze (niepowodzenia łączy AND): P(TOP) = 0.005 · 0.05 · 0.08 = 0.00002. Te same liczby dają ryzyko różne o czynnik 31.5, wyłącznie przez architekturę.",
      "Wspólna przyczyna w łańcuchu: TOP = I ∩ (C ∪ D₀ ∪ S₀), a d = 0.05 i s = 0.08 traktujemy jako lokalne niepowodzenia bez C. Ze wzoru (9.8): P(TOP) = 0.005 · [0.01 + 0.99 · 0.126] ≈ 0.000674, o około 7% więcej niż bez C. Minimalne przekroje: {I, C}, {I, D₀}, {I, S₀}."
    )
  ),
  list(
    task = "Bananpol: policz P(TOP) dla zapłonu 0.005 oraz OR warunkowych niepowodzeń detekcji 0.05 i modułu tłumienia 0.08 przy I.",
    answer = c(
      "Bramka OR przy I, wzór (9.2): P(D ∪ S | I) = 1 - (1 - 0.05)(1 - 0.08) = 1 - 0.874 = 0.126.",
      "Bramka AND z zapłonem, wzór (9.4): P(TOP) = 0.005 · 0.126 = 0.00063, czyli około 6.3 nieopanowanego pożaru na 10 000 magazyno-lat. Przybliżenie rzadkich zdarzeń dałoby 0.005 · 0.13 = 0.00065 — o około 3% za dużo."
    )
  ),
  list(
    task = "Diagnostyka: znajdź powtórzone zdarzenie bazowe i wyjaśnij ryzyko podwójnego liczenia.",
    answer = c(
      "Szukamy liści o tej samej nazwie albo tym samym fizycznym źródle w różnych gałęziach: wspólne zasilanie, ta sama ekipa serwisowa, ta sama partia czujników, ta sama procedura. W drzewie Bananpolu powtarza się zapłon I — występuje w obu minimalnych przekrojach — a po dodaniu wspólnej przyczyny także C, które wyłącza detekcję i tłumienie.",
      "Rachunek bramka po bramce traktuje każde wystąpienie jak osobne, niezależne zdarzenie. Pod OR zawyża to wynik (to samo zdarzenie liczymy dwa razy), pod AND zaniża go, często o rząd wielkości (q² zamiast q). Poprawna droga: redukcja boolowska do minimalnych przekrojów, w których każde zdarzenie występuje raz, i rachunek na przekrojach (przykłady 9.5 i 9.6)."
    )
  ),
  list(
    task = "Transfer: zbuduj małe drzewo utraty zasilania aparatury medycznej, oddzielając wspólną przyczynę.",
    answer = c(
      "Przykładowe zdarzenie szczytowe: przerwa w zasilaniu respiratora na sali intensywnej terapii dłuższa niż 10 sekund w ciągu roku. Zasilanie sieciowe S i zasilacz awaryjny U zastępują się nawzajem, więc ich niepowodzenia łączy AND. Oba źródła przechodzą jednak przez wspólną listwę rozdzielczą W przy łóżku.",
      "Poprawny zapis nie kopiuje W do obu gałęzi, tylko wyciąga je jako osobny liść pod bramką OR na szczycie: TOP = W ∪ (S ∩ U). Minimalne przekroje: {W} oraz {S, U}. Przekrój jednoelementowy {W} to pojedynczy punkt awarii — pierwszy kandydat do przeprojektowania, na przykład przez zasilanie UPS z osobnej listwy."
    )
  ),
  list(
    task = "Istotność: dla drzewa Bananpolu (P(I)=0.005, d=0.05, s=0.08) oblicz istotność Birnbauma każdego liścia i spadek P(TOP) po obniżeniu każdego parametru o 20%. Czy kolejność zależy od wielkości redukcji?",
    answer = c(
      "Ze wzoru (9.9): I_B(I) = 1 - 0.95 · 0.92 = 0.126; I_B(D) = 0.005 · 0.92 = 0.0046; I_B(S) = 0.005 · 0.95 = 0.00475.",
      "Ze wzoru (9.10) przy r = 0.2: zapłon 0.2 · 0.005 · 0.126 = 0.000126; tłumienie 0.2 · 0.08 · 0.00475 = 0.000076; detekcja 0.2 · 0.05 · 0.0046 = 0.000046. Kolejność nie zależy od r, bo spadek jest proporcjonalny do r dla każdego liścia; od r zależy tylko skala słupków."
    )
  ),
  list(
    task = "Przybliżenie: przy P(I)=0.005 i gorszych barierach d=s=0.30 porównaj dokładne P(TOP) z przybliżeniem rzadkich zdarzeń. Czy przybliżenie wolno tu zastosować bez komentarza?",
    answer = c(
      "Dokładnie: P(D ∪ S | I) = 1 - 0.7 · 0.7 = 0.51, więc P(TOP) = 0.005 · 0.51 = 0.00255. Przybliżenie: 0.005 · (0.30 + 0.30) = 0.003.",
      "Przybliżenie zawyża wynik o około 18%. Samo P(TOP) jest małe, ale wejścia bramki OR już nie — a to od nich zależy błąd przybliżenia. Tu trzeba liczyć dokładnie albo przynajmniej podać, że wynik jest górnym oszacowaniem."
    )
  )
)

fta_block <- list(id = "fta", title = "Analiza drzewa błędów", chapters = list(
  list(
    id = "top", title = "Zdarzenie szczytowe",
    lead = "Najpierw nazwij awarię, której się boisz. Zdarzenie szczytowe musi opisywać konkretny niepożądany stan, system i horyzont; poziomy drzewa rozdzielają skutek, logikę mechanizmu i zdarzenia bez dalszego rozwijania.",
    intro = c(
      "W Bananpolu nie było dotąd pożaru magazynu, więc w rejestrach nie ma danych, z których dałoby się policzyć jego ryzyko. Są za to protokoły po pożarach w innych firmach z branży. Analiza drzewa błędów (FTA) czyta taki protokół w tym samym kierunku, w którym go spisano: od skutku do przyczyn."
    ),
    body = list(
      # Panel otwierający: pierwsza kartka sceny P1 jako obraz do wprowadzenia.
      f9p_get("f9p_1_open_ui")
    ),
    sections = list(
      list(
        id = "most", title = "Od sukcesu do awarii",
        text = "W wykładzie o niezawodności opisywaliśmy logikę sukcesu systemu: kiedy całość działa. Drzewo błędów odwraca perspektywę: budujemy logikę awarii i pytamy, jakie kombinacje przyczyn prowadzą do jednego, z góry nazwanego skutku.",
        body = list(
          # Scena P1: dwa protokoły po pożarze, ogień i dziury w ochronie.
          f9p_get("f9p_1_ui"),
          c(
            "Ta zmiana kierunku ma praktyczny powód. Schemat blokowy z wykładu 08 wymaga, żeby najpierw dało się wyliczyć wszystkie elementy, bez których system nie działa. Przy pożarze magazynu nie ma takiej listy: przyczyną może być zwarcie, niedopałek albo przegrzany wózek, a opanowanie zależy od ludzi, czujników i instalacji. Łatwiej zacząć od jednego jasno opisanego skutku i schodzić w dół, pytając za każdym razem: co musiało się stać, żeby to nastąpiło?",
            "Bananpol chce zbudować takie drzewo dla własnego magazynu, zanim cokolwiek się zapali. Najpierw trzeba ustalić, co dokładnie stoi na szczycie. Oceń trzy kandydatury."
          ),
          risk_vote_panel("f9_vote", "f9_vote_feedback", "Która definicja jest audytowalna?", c("Nieopanowany pożar magazynu w ciągu roku" = "good", "Problem z bezpieczeństwem" = "vague", "Awaria" = "failure"), correct = "good",
            feedback = list(
              "good" = lc_status(lc_verdict(tags$strong("Tak."), type = "ok"),
                                 " Ta definicja określa wszystko, czego potrzebuje audyt:",
                                 tags$ul(
                                   tags$li(tags$strong("Stan:"), " pożar nieopanowany, czyli niezatrzymany przez instalację ani obsługę."),
                                   tags$li(tags$strong("Obiekt:"), " magazyn Bananpolu."),
                                   tags$li(tags$strong("Horyzont:"), " jeden rok."))),
              ".other" = lc_status(lc_verdict(tags$strong("Zbyt ogólnie."), type = "warning"),
                                   " Brakuje jednoznacznych parametrów audytu: nie wiadomo, o jaki stan chodzi, w jakim obiekcie ani w jakim czasie.")
            )),
          # Trzy składniki pogrubione na prośbę prowadzącego (2026-12-14): wracają w definicji 9.1.
          tags$p("„Problem z bezpieczeństwem” i „awaria” nie mówią, o jaki stan chodzi, w jakim obiekcie ani w jakim czasie. Każdy uczestnik analizy dopisze do nich inne scenariusze, więc drzewo rozrośnie się bez końca, a wynik liczbowy nie będzie miał jednostki. Pierwsza definicja nazywa ",
            tags$strong("stan"), " (pożar nieopanowany, czyli taki, którego nie ugasiła instalacja ani obsługa), ",
            tags$strong("obiekt"), " (magazyn Bananpolu) i ", tags$strong("horyzont"),
            " (jeden rok). Dopiero taka definicja pozwala zapytać o prawdopodobieństwo.")
        )
      ),
      list(
        id = "definicja", title = "Co musi zawierać zdarzenie szczytowe",
        text = "Dobra definicja zdarzenia szczytowego ma cztery składniki. Panel odsłania je po kolei, a na końcu stosuje do propozycji kierownika logistyki: „Awaria chłodni”.",
        body = list(
          # Kadry P2: cztery składniki definicji, przed definicją 9.1 i przykładem 9.1.
          f9p_get("f9p_2_ui"),
          risk_definition("9.1", "Zdarzenie szczytowe", c(
            "Zdarzenie szczytowe (TOP, od ang. top event) to jednoznacznie opisany niepożądany stan analizowanego systemu, dla którego budujemy drzewo błędów. Definicja wskazuje co najmniej: stan (co się stało), granice systemu (gdzie), horyzont lub warunki eksploatacji (kiedy i w jakim trybie pracy) oraz kryterium, po którym rozstrzygamy, że stan zaszedł."
          )),
          c(
            "Kryterium rozstrzygnięcia jest najczęściej pomijanym składnikiem. „Nieopanowany” może znaczyć: pożar, który przeniósł się poza strefę zapłonu; pożar, do którego wezwano straż; albo pożar, który zniszczył towar o wartości powyżej ustalonego progu. Każda z tych wersji prowadzi do nieco innego drzewa. Nie ma jednej właściwej. Ważne, żeby wybór był jawny i żeby wszyscy uczestnicy analizy używali tego samego.",
            "Horyzont ma też znaczenie rachunkowe. Prawdopodobieństwo zapłonu podajemy na jeden rok; dla pięciu lat byłoby inne. To ta sama reguła, co pytanie „na jak długo?” z wykładu 08: do jednego rachunku wchodzą tylko liczby policzone dla tego samego horyzontu."
          ),
          risk_example("9.1", "Poprawianie definicji zdarzenia szczytowego",
            problem = "Kierownik logistyki proponuje zdarzenie szczytowe: „Awaria chłodni”. Popraw tę definicję tak, żeby spełniała definicję 9.1, i wskaż, które decyzje musiałeś podjąć.",
            steps = c(
              "Stan: „awaria” jest niejednoznaczna. Czy chodzi o zatrzymanie sprężarki, czy o skutek dla towaru? Dla analizy ryzyka lepiej nazwać skutek: temperatura w komorze przekracza dopuszczalny próg.",
              "Granice systemu: która chłodnia i które komory? Na przykład komora dojrzewalni nr 2 wraz z zasilaniem i sterowaniem.",
              "Kryterium: jaki próg i jak długo? Na przykład temperatura powyżej 14.5 °C (próg z wykładu 08) przez ponad 2 godziny, zarejestrowana przez rejestrator komory.",
              "Horyzont: jeden rok eksploatacji w trybie normalnej pracy."
            ),
            answer = "„Temperatura w komorze dojrzewalni nr 2 przekracza 14.5 °C przez ponad 2 godziny, co najmniej raz w roku eksploatacji.” Każdy składnik to decyzja analityka; wszystkie muszą być zapisane w nagłówku drzewa."
          )
        )
      ),
      list(
        id = "poziomy", title = "Zdarzenia szczytowe, pośrednie i bazowe",
        text = "Drzewo ma trzy rodzaje węzłów i każdy pełni inną rolę: skutek na szczycie, mechanizm w środku, przyczyny z liczbami na dole. Tak wygląda drzewo, które Bananpol zbuduje dla swojego magazynu.",
        body = list(
          # Kadry P3: trzy piętra drzewa i granica systemu, przed definicją 9.2.
          f9p_get("f9p_3_ui"),
          risk_definition("9.2", "Zdarzenie bazowe i zdarzenie pośrednie", c(
            "Zdarzenie bazowe (liść drzewa) to zdarzenie, którego w danej analizie nie rozkładamy dalej; przypisujemy mu prawdopodobieństwo albo stan (zachodzi / nie zachodzi). Zdarzenie pośrednie to zdarzenie, które jest wynikiem bramki logicznej (definicja 9.3) łączącej zdarzenia niższego poziomu."
          )),
          "Zanim pójdziemy dalej, nazwijmy wszystkie elementy rysunku, bo będą wracać w każdym rozdziale. Drzewo rośnie od korzenia (zdarzenia szczytowego) w dół, a jego liśćmi są zdarzenia bazowe.",
          # Piaskownica P25: nazwy elementów drzewa, potem klikanie i odkrywanie pojęć.
          f9p_get("f9p_25_ui"),
          c(
            "W drzewie Bananpolu mamy trzy zdarzenia bazowe: zapłon I (powstanie ognia w magazynie; w literaturze: zdarzenie inicjujące), brak detekcji D (czujka milczy) i niepowodzenie modułu tłumienia S (instalacja nie gasi). Zdarzeniem pośrednim jest „zabezpieczenia zawiodły”, czyli D lub S. Parametry D i S są warunkowe: d = P(D | I) i s = P(S | I) opisują zachowanie barier w chwili, gdy pożar już się zaczął. To ważne, bo czujnik, który jest sprawny w codziennych testach, może zawieść w dymie i temperaturze prawdziwego pożaru.",
            "Granica „bazowości” jest decyzją analityka, nie właściwością świata. Brak detekcji można zostawić jako liść z parametrem z karty czujnika albo rozwinąć w osobne poddrzewo. Reguła praktyczna: rozwijaj dotąd, aż dojdziesz do zdarzeń, dla których masz dane albo które ktoś potrafi bezpośrednio poprawić.",
            "Z drzewa wynika też, czego nie modelujemy. Nie ma w nim zachowania ludzi, dostępu straży ani rozmieszczenia towaru. Te czynniki nie są nieistotne; w tej wersji analizy zostały poza granicą systemu z definicji 9.1. Do konsekwencji takich decyzji wrócimy w rozdziale o kompletności drzewa."
          ),
          risk_check("f9_chk_poziom",
            "Zespół rozwija „brak detekcji” na „uszkodzenie czujki” oraz „odcięcie zasilania centrali”. Jaką rolę pełni teraz „brak detekcji”?",
            c("Zdarzenie bazowe" = "base", "Zdarzenie pośrednie" = "inter", "Zdarzenie szczytowe" = "top"),
            correct = "inter",
            explanation = "Po rozwinięciu „brak detekcji” jest wynikiem bramki (tu OR) łączącej dwa liście, więc staje się zdarzeniem pośrednim. Parametr d nie jest już wpisywany ręcznie, lecz liczony z parametrów nowych liści.",
            hints = c(base = "Zdarzenie bazowe to takie, którego nie rozwijamy dalej. Czy tu je rozwinięto?", top = "Zdarzenie szczytowe jest jedno — nieopanowany pożar magazynu.")
          )
        )
      )
    )
  ),
  list(
    id = "konstruktor", title = "Bramki AND i OR",
    lead = "Pytanie operacyjne brzmi: czy wystarczy jedna przyczyna, czy potrzebna jest kombinacja? Zbudowaną logikę sprawdzamy, zanim pojawi się jakiekolwiek prawdopodobieństwo.",
    intro = c(
      "Przy każdym rozgałęzieniu drzewa zadajesz jedno pytanie: czy do zdarzenia nadrzędnego wystarczy dowolna z przyczyn, czy potrzebne są wszystkie naraz? Magazyn Bananpolu chronią detekcja i tłumienie. Zanim narysujesz bramkę, zdecyduj, jak łączą się ich awarie."
    ),
    body = list(
      risk_vote_panel("f9_vote_gate", "f9_vote_gate_feedback", "Magazyn chronią detekcja i tłumienie. Ochrona zawodzi, gdy zawiodą obie (AND), czy gdy zawiedzie którakolwiek (OR)?",
        c("Obie — AND" = "and", "Którakolwiek — OR" = "or"),
        feedback = list(".other" = lc_status(
          # Werdykt-żart z zajęć: najlepsza odpowiedź na pytania prowadzącego.
          tags$div(style = "font-size:2.6rem;font-weight:800;letter-spacing:.05em;line-height:1.15;margin:.1em 0 .25em;color:var(--upwr-accent)", "TO ZALEŻY"),
          tags$strong("Obie odpowiedzi mogą być poprawne:"),
          " OR, gdy detekcja musi uruchomić tłumienie i potrzebne są obie funkcje; AND, gdy magazyn ma dwie instalacje, z których każda sama gasi pożar."
        )))
    ),
    sections = list(
      list(
        id = "bramki", title = "Bramka AND i bramka OR",
        text = "Pytanie było niedookreślone: nie powiedzieliśmy, jak urządzenia są połączone. Poniżej te same dwie usterki w dwóch instalacjach gaśniczych.",
        body = list(
          # Scena P4B: łańcuch wymaganych funkcji a dwie samodzielne instalacje.
          f9p_get("f9p_4b_ui"),
          risk_definition("9.3", "Bramki AND i OR", c(
            "Bramka AND (koniunkcja) oznacza, że zdarzenie wyjściowe zachodzi wtedy i tylko wtedy, gdy zachodzą wszystkie zdarzenia wejściowe: wyjście = A₁ ∩ A₂ ∩ … ∩ Aₙ.",
            "Bramka OR (alternatywa) oznacza, że zdarzenie wyjściowe zachodzi wtedy i tylko wtedy, gdy zachodzi co najmniej jedno zdarzenie wejściowe: wyjście = A₁ ∪ A₂ ∪ … ∪ Aₙ."
          )),
          "Wybór bramki jest opisem instalacji. W łańcuchu brak sygnału z detekcji albo niesprawny moduł tłumienia wystarcza, żeby pożar nie został stłumiony: to OR niepowodzeń. Przy dwóch instalacjach, z których każda sama gasi pożar, ochrona zawodzi dopiero wtedy, gdy zawiodą obie: to AND niepowodzeń. Zdanie „mamy detekcję i tłumienie” niczego nie rozstrzyga, bo spójnik „i” opisuje w nim listę wymaganych funkcji, a nie warunek awarii. W magazynie Bananpolu detekcja uruchamia tłumienie, więc dalej pracujemy z łańcuchem."
        )
      ),
      list(
        id = "logika", title = "Tabela stanów drzewa",
        text = c(
          "Logika drzewa Bananpolu brzmi: pożar wymyka się spod kontroli, gdy nastąpi zapłon ORAZ zawiedzie co najmniej jedno z zabezpieczeń, detekcja LUB tłumienie. W zapisie zbiorowym: TOP = I ∩ (D ∪ S).",
          "Zanim wpiszesz do drzewa pierwszą liczbę, przetestuj samą logikę. Trzy liście dają 2³ = 8 kombinacji stanów; tabela jest mała i warto ją przejść w całości. Ten test wyłapuje najdroższe błędy analizy, czyli złą bramkę albo brakującą przyczynę, wtedy, gdy poprawka kosztuje jeszcze tylko chwilę. Rachunek na błędnej strukturze jest bezbłędnie policzoną odpowiedzią na niewłaściwe pytanie."
        ),
        body = list(
          risk_try("zacznij od pustego drzewa i zapalaj liście pojedynczo, potem parami. Zanim klikniesz, przewidź, czy szczyt się zapali. Ile z ośmiu kombinacji aktywuje zdarzenie szczytowe?"),
          # Piaskownica P6A: klikane drzewo z tabelą stanów.
          f9p_get("f9p_6a_ui"),
          lc_action("f9_show_combos", "Pokaż wszystkie osiem kombinacji", variant = "outline"),
          # Galeria P6B: odpowiedź odsłaniana po przejściu tabeli.
          lc_reveal("f9_show_combos", id = "f9_combos", f9p_get("f9p_6b_ui")),
          "Zdarzenie szczytowe aktywują dokładnie trzy kombinacje: {I, D}, {I, S} oraz {I, D, S}. Wszystkie zawierają zapłon, więc żadna kombinacja samych awarii barier nie wywołuje pożaru. Dwie pierwsze są najmniejsze: usunięcie z nich czegokolwiek wyłącza TOP. To pierwsze spotkanie z minimalnymi przekrojami, które w rozdziale czwartym posłużą do liczenia dużych drzew."
        )
      ),
      list(
        id = "dualnosc", title = "Dualność drzewa błędów i schematu blokowego",
        text = "Drzewo błędów i schemat blokowy z wykładu 08 opisują ten sam system; różnią się tylko tym, czy mówimy językiem sukcesu, czy awarii. Najłatwiej zobaczyć to na dwóch wentylatorach dojrzewalni, których niezawodności 0.92 i 0.95 znamy z poprzedniego wykładu.",
        body = list(
          # Panel P7: schemat blokowy i drzewo błędów tego samego systemu, przed wzorami.
          f9p_get("f9p_7_ui"),
          c(
            "Układ szeregowy zawodzi, gdy zawiedzie którykolwiek element: to bramka OR niepowodzeń. Układ równoległy zawodzi, gdy zawiodą wszystkie gałęzie: to bramka AND niepowodzeń. Drzewo błędów jest więc funkcją struktury z poprzedniego wykładu, zapisaną dla awarii zamiast sukcesu.",
            "Przejście między językami to prawo de Morgana: dopełnienie sumy jest iloczynem dopełnień. „Nie (A lub B)” znaczy „nie A i nie B”. Jeśli w drzewie błędów zamienimy każde zdarzenie na jego dopełnienie, a każdą bramkę OR na AND i odwrotnie, otrzymamy drzewo sukcesu, czyli schemat blokowy. Dla niezależnych zdarzeń wejściowych o prawdopodobieństwach p₁, …, pₙ dostajemy dwa wzory, które znasz już w wersji dla niezawodności."
          ),
          risk_formula("P(A_1\\cap\\cdots\\cap A_n)=\\prod_{i=1}^{n}p_i", num = "9.1",
            legend = c("A_i" = "i-te zdarzenie wejściowe bramki AND", "p_i" = "jego prawdopodobieństwo; wejścia niezależne")),
          risk_formula("P(A_1\\cup\\cdots\\cup A_n)=1-\\prod_{i=1}^{n}(1-p_i)", num = "9.2",
            legend = c("1-p_i" = "prawdopodobieństwo, że i-te wejście nie zachodzi", "\\prod(1-p_i)" = "prawdopodobieństwo, że nie zachodzi żadne wejście")),
          "Wzór (9.2) liczy OR przez dopełnienie: bramka OR nie zachodzi tylko wtedy, gdy nie zachodzi żadne wejście. Gdy p_i = 1 - R_i jest prawdopodobieństwem awarii elementu, iloczyn Π(1 - p_i) = Π R_i to niezawodność układu szeregowego. Stąd dualność:",
          risk_formula("\\begin{aligned}P(\\text{OR awarii}) &= 1-R_{\\text{szereg}},\\\\[0.6em] P(\\text{AND awarii}) &= 1-R_{\\text{równoległy}}\\end{aligned}", num = "9.3",
            legend = c("R_{\\text{szereg}}" = "niezawodność układu szeregowego", "R_{\\text{równoległy}}" = "niezawodność układu równoległego")),
          risk_example("9.2", "Ta sama para barier w dwóch językach",
            problem = list(
              "Wracamy do magazynu. Przy zaistniałym zapłonie dwa elementy ochrony działają z prawdopodobieństwami 0.95 i 0.92 (niezależnie), czyli tak samo jak wentylatory z panelu wyżej. Oblicz prawdopodobieństwo niepowodzenia ochrony w dwóch wariantach. Każdy wynik policz dwiema drogami: drzewem błędów i schematem blokowym.",
              risk_parts(
                "Elementy to detekcja (0.95) i moduł tłumienia (0.92); potrzebne są oba, bo czujka uruchamia tłumienie.",
                "Elementy to dwie instalacje gaśnicze A (0.95) i B (0.92), jak w panelu P4B; każda sama gasi pożar."
              )
            ),
            steps = c(
              "Drzewo: OR niepowodzeń, wzór (9.2): 1 - (1 - 0.05)(1 - 0.08) = 1 - 0.874 = 0.126. Schemat: układ szeregowy, R = 0.95 · 0.92 = 0.874, więc awaria 1 - 0.874 = 0.126.",
              "Drzewo: AND niepowodzeń, wzór (9.1): 0.05 · 0.08 = 0.004. Schemat: układ równoległy, R = 1 - 0.05 · 0.08 = 0.996, więc awaria 0.004. Obie drogi dają te same liczby, bo to ten sam system; zmienia się tylko język opisu, zgodnie z (9.3)."
            ),
            steps_type = "a",
            answer = "(a) 0.126; (b) 0.004. Różnica między architekturami to czynnik 31.5 przy tych samych liczbach."
          ),
          risk_check("f9_chk_brama",
            "Układ szeregowy trzech czujników zawodzi, gdy zawiedzie którykolwiek z nich. Jaką bramką zapiszesz jego awarię w drzewie błędów?",
            c("AND trzech awarii" = "and", "OR trzech awarii" = "or", "AND trzech sukcesów" = "and_ok"),
            correct = "or",
            explanation = "Awaria dowolnego elementu szeregu wystarcza, więc wejścia łączy OR. Równoważnie: sukces szeregu to AND sukcesów, a z prawa de Morgana jego dopełnienie to OR awarii.",
            hints = c(and = "AND awarii opisuje układ równoległy: system pada dopiero, gdy padną wszystkie.", and_ok = "AND sukcesów to opis działania szeregu, a drzewo błędów zapisuje awarię.")
          )
        )
      )
    )
  ),
  list(
    id = "rachunek", title = "Prawdopodobieństwo zdarzenia szczytowego",
    lead = "Liczymy od liści do korzenia. Najpierw liczymy niepowodzenie wymaganych funkcji przy zapłonie, potem ważymy je P(I).",
    intro = c(
      "Struktura przeszła test logiczny, więc do drzewa mogą wejść liczby. Wchodzą od dołu: każdy liść dostaje prawdopodobieństwo, a każda bramka zamienia swoje wejścia w jedną liczbę."
    ),
    callout = list(
      label = "Dane Bananpolu",
      text = "Małe drzewo pożaru magazynu: P(zapłonu w roku) 0.005, P(braku detekcji | zapłon) 0.05, P(niepowodzenia modułu tłumienia | zapłon) 0.08. Analizujemy co najwyżej jeden zapłon w roku; parametry barier dotyczą tego zapłonu. Moduł tłumienia oznacza zdolność wykonawczą przy poprawnym sygnale. W modelu bazowym detekcja i tłumienie zawodzą niezależnie; w rozdziale o wspólnej przyczynie sprawdzimy wariant, w którym dzielą zasilanie. Liczby są fikcyjne.",
      color = "uwaga"
    ),
    sections = list(
      list(
        id = "algorytm", title = "Rachunek od liści do korzenia",
        body = list(
          # Kadry P8: rachunek bramka po bramce i skala 10 000 magazyno-lat, przed wzorem 9.4.
          f9p_get("f9p_8_ui"),
          c(
            "Rachunek od liści do korzenia jest prosty mechanicznie: każdą bramkę zastępujemy jedną liczbą, zaczynając od najniższego poziomu. Bramka AND niezależnych wejść daje iloczyn (9.1), bramka OR dopełnienie iloczynu dopełnień (9.2). Wynik bramki staje się wejściem bramki poziom wyżej i tak aż do szczytu.",
            "Drugi krok ma subtelność. Parametry d = P(D | I) i s = P(S | I) są warunkowe względem I, więc nie mnożymy „niezależnych” prawdopodobieństw, tylko stosujemy regułę iloczynu z wykładu 02: P(I ∩ B) = P(I) · P(B | I), gdzie B = D ∪ S. Ta reguła jest zawsze prawdziwa. Założenie niezależności pojawia się w jednym miejscu: wewnątrz bramki OR, gdy D i S łączymy wzorem (9.2) przy ustalonym I."
          ),
          risk_formula("P(\\mathrm{TOP})=P(I)\\,[1-(1-P(D\\mid I))(1-P(S\\mid I))]", num = "9.4",
            legend = c("P(I)" = "prawdopodobieństwo zapłonu w roku", "P(D\\mid I)=d" = "prawdopodobieństwo braku detekcji przy zapłonie", "P(S\\mid I)=s" = "prawdopodobieństwo niepowodzenia modułu tłumienia przy zapłonie")),
          risk_derivation("wzór (9.4)", c(
            "Zdarzenie szczytowe to TOP = I ∩ (D ∪ S). Reguła iloczynu daje P(TOP) = P(I) · P(D ∪ S | I).",
            "Wewnątrz bramki OR przechodzimy do dopełnienia: D ∪ S nie zachodzi dokładnie wtedy, gdy nie zachodzi ani D, ani S. Przy warunkowej niezależności D i S względem I prawdopodobieństwo tego dopełnienia to iloczyn."
          ), lines = c(
            "P(D ∪ S | I) = 1 - P(D' ∩ S' | I)",
            "             = 1 - P(D' | I) · P(S' | I)",
            "             = 1 - (1 - d)(1 - s)",
            "P(TOP)       = P(I) · [1 - (1 - d)(1 - s)]"
          )),
          risk_example("9.3", "Nieopanowany pożar magazynu",
            problem = "Dla danych Bananpolu (P(I) = 0.005, d = 0.05, s = 0.08) oblicz P(TOP) rachunkiem od liści do korzenia. Zinterpretuj wynik w skali 10 000 magazyno-lat.",
            steps = c(
              "Poziom 1, bramka OR przy I: P(D ∪ S | I) = 1 - 0.95 · 0.92 = 1 - 0.874 = 0.126.",
              "Poziom 2, bramka AND z zapłonem: P(TOP) = 0.005 · 0.126 = 0.00063.",
              "Skala: 0.00063 · 10 000 = 6.3. Spośród 10 000 magazyno-lat średnio około 6 kończy się nieopanowanym pożarem.",
              "Kontrola rzędu wielkości: zapłon zdarza się w 50 na 10 000 magazyno-lat, a bariery zawodzą w 12.6% z nich — 50 · 0.126 = 6.3."
            ),
            answer = "P(TOP) = 0.00063, czyli około 6.3 nieopanowanego pożaru na 10 000 magazyno-lat."
          )
        )
      ),
      list(
        id = "parametry", title = "Wrażliwość wyniku na parametry",
        body = list(
          risk_try("zacznij od stanu bazowego i sprawdź wynik przykładu 9.3. Potem podwój P(zapłonu), a osobno podwój P(braku detekcji). Porównaj, jak zmienia się P(TOP) w obu przypadkach."),
          # Piaskownica P9: liczby na drzewie i siatka 10 000 magazyno-lat.
          f9p_get("f9p_9_ui"),
          c(
            "W stanie bazowym panel pokazuje P(D ∪ S | I) = 0.126 i P(TOP) = 0.000630. Podwojenie P(zapłonu) do 0.010 podwaja wynik do 0.00126: zapłon wchodzi przez AND, więc działa proporcjonalnie. Podwojenie braku detekcji do 0.10 zmienia wynik słabiej: P(D ∪ S | I) = 1 - 0.90 · 0.92 = 0.172, a P(TOP) = 0.00086, czyli wzrost o około 37%.",
            "Ta asymetria jest pierwszym sygnałem, że miejsce liścia w drzewie decyduje o jego wadze. Wrócimy do niej w rozdziale o istotności."
          ),
          risk_check("f9_chk_bariery",
            "Załóżmy, że czujka i instalacja zawodzą równie często: P(D | I) = P(S | I) = 0.05. Co jest ważniejsze z punktu widzenia ryzyka pożaru?",
            c("Czujka milczy (D)" = "d", "Instalacja nie gasi (S)" = "s", "Tak samo ważne" = "same"),
            correct = "same",
            explanation = tags$ul(
              tags$li("Rachunek nie wie, czym jest liść. Widzi tylko jego miejsce w drzewie i jego prawdopodobieństwo."),
              tags$li("Miejsce: D i S stoją w tej samej bramce OR."),
              tags$li("Liczby: przy równych P podwojenie którejkolwiek daje P(D ∪ S | I) = 1 − 0.90 · 0.95 = 0.145 i P(TOP) = 0.000725."),
              tags$li("W przykładzie Bananpolu (0.05 i 0.08) różnica między D i S bierze się wyłącznie z liczb, nie z tego, że to czujka albo instalacja.")
            ),
            hints = c(
              d = "Czym D różni się od S w rachunku? Sprawdź ich miejsce w drzewie i ich prawdopodobieństwa, a nie to, jakim są urządzeniem.",
              s = "Czym S różni się od D w rachunku? Sprawdź ich miejsce w drzewie i ich prawdopodobieństwa, a nie to, jakim są urządzeniem."
            )
          ),
          "Rachunek bramka po bramce ma jedno ważne ograniczenie: działa poprawnie tylko wtedy, gdy każde zdarzenie bazowe występuje w drzewie jeden raz. Zanim do niego dojdziemy, potrzebne jest narzędzie, które pokazuje wszystkie drogi do szczytu naraz: minimalne przekroje."
        )
      )
    ),
    takeaway = "Liczby weszły do drzewa dopiero wtedy, gdy jego struktura była gotowa. Odwrotna kolejność — najpierw dostępne dane, potem logika — może ukryć wspólną przyczynę albo narzucić strukturę wygodną dla danych, a nie wierną mechanizmowi."
  ),
  list(
    id = "przekroje", title = "Minimalny przekrój",
    lead = "Najkrótsze drogi do awarii. Minimalny przekrój wystarcza do TOP, ale żaden jego właściwy podzbiór już nie wystarcza.",
    intro = c(
      "Duże drzewo trudno ogarnąć wzrokiem, ale można je streścić listą najkrótszych dróg do szczytu. W tabeli stanów widzieliśmy je już jako najmniejsze kombinacje, które zapalają zdarzenie szczytowe, a piaskownice wykładu 08 wypisywały je jako zbiory bloków przerywające wszystkie drogi sukcesu."
    ),
    body = list(
      # Galeria P11A: przekrój jako zapalona ścieżka, z przekrojem niebędącym minimalnym.
      f9p_get("f9p_11a_ui")
    ),
    sections = list(
      list(
        id = "definicja", title = "Przekrój i minimalny przekrój",
        body = list(
          risk_definition("9.4", "Przekrój i minimalny przekrój", c(
            "Przekrój (cut set) to zbiór zdarzeń bazowych, których łączne zajście wystarcza do zajścia zdarzenia szczytowego, niezależnie od stanu pozostałych zdarzeń bazowych.",
            "Minimalny przekrój to przekrój, z którego nie można usunąć żadnego elementu bez utraty tej własności. Rząd przekroju to liczba jego elementów."
          )),
          "W drzewie Bananpolu {I, D, S} jest przekrojem, ale nie minimalnym: po usunięciu S zostaje {I, D}, które nadal wystarcza. Minimalność dotyczy zawierania, a nie najmniejszej liczebności w całym drzewie.",
          f9p_cards_ui("Dwa minimalne przekroje drzewa Bananpolu", list(
            c("K₁ = {I, D}", "zapłon i milcząca czujka", "P(K₁) = 0.005 · 0.05 = 0.00025"),
            c("K₂ = {I, S}", "zapłon i instalacja, która nie gasi", "P(K₂) = 0.005 · 0.08 = 0.0004")),
            caption = "Oba przekroje mają rząd 2 i oba zawierają zapłon."),
          "Przekroje czyta się jak diagnozę architektury. Przekrój jednoelementowy to pojedynczy punkt awarii, czyli najpilniejszy sygnał do przeprojektowania; nasze drzewo takiego nie ma. Zdarzenie wspólne dla wielu przekrojów (u nas zapłon) wskazuje, gdzie jedna interwencja osłabia kilka scenariuszy naraz: wyeliminowanie I wyłącza oba, a wyeliminowanie D albo S tylko jeden."
        )
      ),
      list(
        id = "algebra", title = "Wyznaczanie minimalnych przekrojów",
        text = "Minimalne przekroje wyznacza się algebrą zbiorów, tą samą, której używaliśmy do zdarzeń w wykładzie 01. Zaczynamy od szczytu, zastępujemy każdą bramkę jej wejściami (AND jako iloczyn, OR jako sumę), rozwijamy nawiasy do postaci sumy iloczynów i porządkujemy wynik dwiema regułami.",
        body = list(
          f9p_cards_ui("Dwie reguły porządkowania", list(
            c("Idempotentność", "A ∩ A = A oraz A ∪ A = A", "zdarzenie powtórzone liczymy raz"),
            c("Pochłanianie", "A ∪ (A ∩ B) = A", "mniejszy zbiór wystarcza, większy jest zbędny"))),
          "Dla drzewa Bananpolu rozwinięcie jest jednokrokowe: TOP = I ∩ (D ∪ S) = (I ∩ D) ∪ (I ∩ S). Każdy iloczyn w tej sumie to jeden minimalny przekrój. Ogólnie zdarzenie szczytowe jest sumą swoich minimalnych przekrojów, a każdy przekrój iloczynem swoich zdarzeń bazowych.",
          risk_formula("\\mathrm{TOP}=K_1\\cup K_2\\cup\\cdots\\cup K_m,\\qquad P(K_j)=\\prod_{i\\in K_j}p_i", num = "9.5",
            legend = c("K_j" = "j-ty minimalny przekrój", "m" = "liczba minimalnych przekrojów", "p_i" = "prawdopodobieństwo zdarzenia bazowego i; zdarzenia niezależne")),
          risk_check("f9_chk_mcs",
            "Drzewo ma minimalne przekroje {A}, {B, C} i {B, D}. Który z tych zbiorów jest przekrojem, ale nie minimalnym?",
            c("{A, B}" = "ab", "{B, C}" = "bc", "{C, D}" = "cd"),
            correct = "ab",
            explanation = "{A, B} wystarcza do TOP, bo zawiera {A}, ale po usunięciu B nadal wystarcza — więc nie jest minimalny. {B, C} jest minimalnym przekrojem, a {C, D} w ogóle nie jest przekrojem: nie zawiera żadnego z minimalnych.",
            hints = c(bc = "{B, C} jest na liście minimalnych przekrojów. Szukamy zbioru, który wystarcza, ale ma zbędny element.", cd = "Czy {C, D} zawiera w całości którykolwiek minimalny przekrój? Jeśli nie, nie wystarcza do TOP.")
          )
        )
      ),
      list(
        id = "sets", title = "Prawdopodobieństwo zdarzenia szczytowego z przekrojów",
        body = list(
          "Zdarzenie szczytowe jest sumą przekrojów (9.5), więc P(TOP) to prawdopodobieństwo sumy zdarzeń. Wzoru (9.2) nie wolno tu użyć: przekroje dzielą zdarzenia bazowe (w drzewie Bananpolu oba zawierają zapłon), więc nie są niezależne. Działa za to zasada włączeń i wyłączeń znana z rachunku na zbiorach: P(A ∪ B) = P(A) + P(B) − P(A ∩ B). Dodajemy pola obu zbiorów, a część wspólną, policzoną dwa razy, odejmujemy. Przy większej liczbie zbiorów poprawki się przeplatają: odejmujemy części wspólne par, dodajemy trójek, odejmujemy czwórek i tak dalej.",
          risk_formula("\\begin{aligned}P(\\mathrm{TOP}) = {} & \\sum_{j}P(K_j)-\\sum_{j<k}P(K_j\\cap K_k)\\\\ & +\\sum_{j<k<l}P(K_j\\cap K_k\\cap K_l)-\\cdots+(-1)^{m+1}P(K_1\\cap\\cdots\\cap K_m)\\end{aligned}", num = "9.6",
            legend = c("K_j\\cap K_k" = "jednoczesne zajście obu przekrojów: zachodzą wszystkie zdarzenia bazowe z Kⱼ i z Kₖ", "m" = "liczba minimalnych przekrojów")),
          risk_example("9.4", "P(TOP) z minimalnych przekrojów",
            problem = "Oblicz P(TOP) drzewa Bananpolu z listy minimalnych przekrojów, z zasady włączeń i wyłączeń.",
            steps = c(
              "Przekroje: P(K₁) = 0.00025, P(K₂) = 0.0004.",
              "Część wspólna: K₁ ∩ K₂ = {I, D, S}; w iloczynie I występuje raz (idempotentność), więc P(K₁ ∩ K₂) = 0.005 · 0.05 · 0.08 = 0.00002.",
              "Ze wzoru (9.6): P(TOP) = 0.00025 + 0.0004 − 0.00002 = 0.00063."
            ),
            answer = "P(TOP) = 0.00063, dokładnie tyle, co w przykładzie 9.3. Obie drogi, bramka po bramce i przez przekroje, dają ten sam wynik."
          ),
          "Przy dwóch przekrojach wzór ma trzy składniki. Ile ich będzie, gdy drzewo urośnie?",
          f9p_get("f9p_20_ui"),
          "Przy m przekrojach wzór (9.6) ma 2ᵐ − 1 składników:",
          lc_table(
            data.frame(
              m = c("2", "4", "9", "20", "100"),
              exact = c("3", "15", "511", "1 048 575", "około 1.3 · 10³⁰")
            ),
            cols = list(
              lc_col("m", "Liczba przekrojów m", "row"),
              lc_col("exact", "Składniki wzoru (9.6)", "text")
            ),
            caption = "Liczba składników wzoru włączeń i wyłączeń"
          ),
          "Drzewa błędów elektrowni czy zakładów chemicznych mają setki i tysiące minimalnych przekrojów. Pełny rachunek z zasady włączeń i wyłączeń jest wtedy poza zasięgiem nawet komputera, więc potrzebny jest skrót."
        )
      ),
      list(
        id = "przyblizenie", title = "Przybliżenie rzadkich zdarzeń",
        text = "Skrót podpowiada pierwszy wiersz wzoru (9.6): sama suma prawdopodobieństw przekrojów. Kolejne wiersze to części wspólne kilku przekrojów naraz, czyli iloczyny wielu małych liczb, więc szybko maleją.",
        body = list(
          "W drzewie Bananpolu suma daje 0.00025 + 0.0004 = 0.00065 wobec dokładnego 0.00063, a przy dwóch źródłach zapłonu 0.00104 wobec 0.00101. W obu przypadkach suma zawyża wynik o około 3%. Dołożenie drugiego wiersza daje oszacowanie z dołu, więc wynik dokładny leży między dwiema prostymi liczbami.",
          risk_formula("\\sum_j P(K_j)-\\sum_{j<k}P(K_j\\cap K_k)\\;\\le\\;P(\\mathrm{TOP})\\;\\le\\;\\sum_j P(K_j)", num = "9.7",
            legend = c("\\sum_j P(K_j)" = "przybliżenie rzadkich zdarzeń (górne oszacowanie)", "\\sum_{j<k}P(K_j\\cap K_k)" = "części wspólne par przekrojów; to samo działa dla bramki OR, gdy Kⱼ to jej niezależne wejścia, a P(Kⱼ ∩ Kₖ) = pⱼ · pₖ")),
          risk_example("9.5", "Kiedy suma wystarcza?",
            problem = list(
              "Porównaj dokładny wynik bramki OR z przybliżeniem rzadkich zdarzeń (wejścia bramki grają rolę przekrojów):",
              risk_parts(
                "Dla trzech wejść 0.05; 0.08; 0.02.",
                "Dla dwóch wejść 0.30 i 0.30."
              )
            ),
            steps = c(
              "Dokładnie: 1 - 0.95 · 0.92 · 0.98 = 1 - 0.85652 = 0.14348. Suma: 0.15. Dolne oszacowanie z (9.7): 0.15 - (0.004 + 0.001 + 0.0016) = 0.1434. Błąd sumy: 0.15 / 0.14348 ≈ 1.045, czyli około 4.5% za dużo.",
              "Dokładnie: 1 - 0.7 · 0.7 = 0.51. Suma: 0.60, o około 18% za dużo. Dla dwóch wejść dolne oszacowanie jest dokładne: 0.60 - 0.09 = 0.51."
            ),
            steps_type = "a",
            answer = "Przy wejściach rzędu kilku procent suma myli się o kilka procent; przy wejściach rzędu 0.3 błąd sięga kilkunastu procent. O jakości przybliżenia decydują prawdopodobieństwa wejść bramki, a nie wynik końcowy."
          ),
          "Skąd bierze się błąd sumy i jak zależy od prawdopodobieństw poszczególnych zdarzeń, najlepiej widać na najmniejszym przypadku: bramce OR drzewa Bananpolu z dwoma wejściami.",
          # Panel P10: suma liczy część wspólną dwa razy.
          f9p_get("f9p_10_ui"),
          "Suma liczy dwukrotnie sytuację, w której zawodzą obie bariery naraz. Dla dwóch wejść poprawka jest dokładnie znana: P(D ∪ S | I) = P(D | I) + P(S | I) − P(D ∩ S | I). Przy niezależności część wspólna to 0.05 · 0.08 = 0.004, więc 0.13 − 0.004 = 0.126. Im mniejsze prawdopodobieństwa wejść, tym mniejszy narożnik i tym mniejszy błąd sumy; przy wejściach rzędu kilkudziesięciu procent narożnik przestaje być pomijalny.",
          lc_note("Zasada kciuka", tags$p("Suma zawyża wynik względnie najwyżej o mniej więcej połowę samej sumy. Gdy prawdopodobieństwa wejść sumują się do 0.1, błąd wynosi najwyżej kilka procent, a gdy do 0.2, najwyżej około 10%. Jeśli przekroje mają wspólne zdarzenie, regułę stosuje się do wejść bramki OR pod tym zdarzeniem, a nie do P(K_j): w drzewie Bananpolu liczy się 0.05 + 0.08 = 0.13, a nie 0.00025 + 0.0004.")),
          risk_check("f9_chk_przybl",
            "Zdarzenie szczytowe ma prawdopodobieństwo 0.0003, ale jest wynikiem bramki OR dwóch wejść po 0.4 pomnożonej przez małe P(I). Czy przybliżenie rzadkich zdarzeń w tej bramce jest bezpieczne?",
            c("Tak, bo wynik jest bardzo mały" = "yes", "Nie, bo wejścia bramki nie są rzadkie" = "no", "Tak, bo przybliżenie zawsze zaniża wynik" = "under"),
            correct = "no",
            explanation = "Błąd sumy wynosi tu 0.4 · 0.4 = 0.16 wobec dokładnego 0.64 — suma 0.8 zawyża wynik bramki o 25%. Małe P(I) nie poprawia tego błędu, tylko go przenosi.",
            hints = c(yes = "Błąd przybliżenia zależy od iloczynów wejść bramki OR. Policz 0.4 · 0.4.", under = "Suma liczy część wspólną podwójnie, więc zawyża wynik, nie zaniża.")
          )
        )
      )
    )
  ),
  list(
    id = "powtorzenia", title = "Powtórzone zdarzenie i wspólna przyczyna",
    lead = "Ten sam liść narysowany dwa razy to jedno zdarzenie. Naiwny rachunek zawyża wynik pod OR i zaniża pod AND, a wspólna przyczyna dopisuje do drzewa własny przekrój.",
    intro = c(
      "W wykładzie 08 komorę dojrzewalni chłodziły dwa wentylatory, z których każdy sam wystarczał, a oba zasilała jedna rozdzielnica. To samo chłodzenie narysujemy teraz jako drzewo błędów i policzymy je tak, jak dotąd: bramka po bramce."
    ),
    body = list(
      # Kadry P13: system z wykładu 08 jako drzewo z powtórzonym liściem.
      f9p_get("f9p_13_ui")
    ),
    sections = list(
      list(
        id = "powtorzenie", title = "Powtórzone zdarzenie bazowe",
        text = "W większych drzewach to samo zdarzenie bazowe, na przykład utrata zasilania, błąd tego samego zespołu albo ta sama partia komponentów, pojawia się w kilku gałęziach. Rysunek może je pokazywać wielokrotnie, ale rachunek musi pamiętać, że to jedno zdarzenie: zachodzi albo nie zachodzi wszędzie naraz.",
        body = list(
          risk_example("9.6", "Dwa wentylatory i jedna rozdzielnica",
            problem = list(
              "Komorę chłodzą wentylatory A i B; każdy sam wystarcza, więc chłodzenie zawodzi dopiero przy awarii obu torów (AND). Tor zawodzi, gdy stanie jego wentylator albo gdy zawiedzie wspólna rozdzielnica Z (OR). Zatem: chłodzenie zawodzi = (Z ∪ A) ∩ (Z ∪ B).",
              "Przyjmij dane z wykładu 08: P(Z) = 0.01, P(A) = 0.08 i P(B) = 0.05, wszystkie niezależne. Oblicz prawdopodobieństwo awarii chłodzenia:",
              risk_parts(
                "Naiwnie, bramka po bramce.",
                "Z minimalnych przekrojów."
              )
            ),
            steps = c(
              "Naiwnie: tor A 1 - 0.99 · 0.92 = 0.0892, tor B 1 - 0.99 · 0.95 = 0.0595; AND dwóch torów 0.0892 · 0.0595 ≈ 0.00531. Rachunek traktuje dwa wystąpienia Z jak dwa niezależne zdarzenia.",
              "Rozwijamy: (Z ∪ A) ∩ (Z ∪ B) = Z ∪ (Z ∩ B) ∪ (A ∩ Z) ∪ (A ∩ B). Pochłanianie usuwa oba iloczyny zawierające Z: zostaje Z ∪ (A ∩ B). Minimalne przekroje: {Z} (rzędu 1) i {A, B} (rzędu 2). Ze wzoru (9.6): P = 0.01 + 0.004 - 0.01 · 0.004 = 0.01396. Przybliżenie rzadkich zdarzeń: 0.014. Porównanie: 0.01396 / 0.00531 ≈ 2.6."
            ),
            steps_type = "a",
            answer = "Poprawnie 0.01396, czyli dopełnienie niezawodności 0.98604 z wykładu 08; rachunek naiwny zaniża wynik ponad dwa i pół raza. Redukcja ujawnia też pojedynczy punkt awarii {Z}, którego rysunek z dwoma torami nie pokazywał wprost."
          ),
          "Kierunek błędu zależy od bramki, pod którą spotykają się kopie. Najprostszy przypadek to to samo zdarzenie o prawdopodobieństwie q wpisane dwa razy pod jedną bramkę: poprawny wynik to q, błędne OR daje 1 - (1 - q)², a błędne AND daje q².",
          risk_try("ustaw q na 0.05, a potem przesuń suwak do 0.01 i do 0.20. Porównaj, jak zmienia się odległość każdego błędnego wyniku od poprawnego."),
          # Panel P12: powtórzony liść pod OR i pod AND na jednej osi.
          f9p_get("f9p_12_ui"),
          c(
            "Przy q = 0.05 poprawna wartość to 0.050. Błędne OR daje 1 - 0.95² = 0.0975, prawie dwa razy za dużo. Błędne AND daje 0.05² = 0.0025, dwadzieścia razy za mało. Im mniejsze q, tym gorzej wypada AND: przy q = 0.01 kwadrat zaniża wynik stukrotnie. Pomyłka pod bramką AND jest groźniejsza, bo daje wrażenie redundancji tam, gdzie jej nie ma.",
            "Ten sam mechanizm działa w drzewie pożaru w łagodniejszą stronę. Zapłon I występuje w obu przekrojach. Gdyby potraktować przekroje jak niezależne zdarzenia i połączyć je wzorem (9.2), wyszłoby około 0.00064990 zamiast 0.00063, czyli 3% za dużo."
          ),
          risk_check("f9_chk_powt",
            "W drzewie liść Z występuje w dwóch gałęziach połączonych bramką AND. Analityk policzył je jak niezależne kopie. Jaki jest najbardziej prawdopodobny skutek?",
            c("Wynik zawyżony" = "over", "Wynik zaniżony" = "under", "Wynik poprawny, bo niezależność kopii nie ma znaczenia" = "ok"),
            correct = "under",
            explanation = "Pod AND iloczyn niezależnych kopii daje q² zamiast q (albo ogólniej zaniża wspólny składnik), co sugeruje redundancję, której nie ma. Pod OR ten sam błąd zawyżałby wynik.",
            hints = c(over = "Zawyżenie to skutek powtórzenia pod OR. Co robi iloczyn q · q z małą liczbą q?", ok = "Porównaj P(Z ∩ Z) = q z iloczynem q · q.")
          )
        )
      ),
      list(
        id = "wspolna", title = "Wspólna przyczyna w drzewie błędów",
        text = c(
          "Wracamy do magazynu. Jeśli utrata zasilania wyłącza jednocześnie detekcję i tłumienie, poprawka liczbowa nie wystarczy: trzeba przebudować drzewo. Wspólna przyczyna C staje się osobnym zdarzeniem bazowym, a minimalne przekroje wyznaczamy od nowa.",
          "D = C ∪ D₀ i S = C ∪ S₀, więc TOP = I ∩ (C ∪ D₀ ∪ S₀). D₀ i S₀ oznaczają lokalne niepowodzenia bez wspólnej przyczyny; q = P(C | I)."
        ),
        body = list(
          # Scena P14: wspólna przyczyna krok po kroku w drzewie Bananpolu.
          f9p_get("f9p_14_ui"),
          risk_formula("P(\\mathrm{TOP})=P(I)\\,\\bigl[q+(1-q)\\bigl(1-(1-d_0)(1-s_0)\\bigr)\\bigr]", num = "9.8",
            legend = c("q=P(C\\mid I)" = "prawdopodobieństwo wspólnego niepowodzenia obu funkcji przy zapłonie", "d_0, s_0" = "lokalne niepowodzenia detekcji i tłumienia bez przyczyny C")),
          "Wzór (9.8) czyta się jak drzewo: albo zachodzi wspólna przyczyna (q), albo nie zachodzi (1 - q) i wtedy działa zwykła bramka OR lokalnych niepowodzeń. Zapis przez przekroje daje to samo: TOP = (I ∩ C) ∪ (I ∩ D₀) ∪ (I ∩ S₀). Nowy przekrój {I, C} ma dwa elementy, tak samo jak pozostałe; nie musi być krótszy ani dominujący.",
          risk_example("9.7", "Ile kosztuje wspólne zasilanie?",
            problem = list(
              "Przyjmij q = 0.01 oraz lokalne d₀ = 0.05 i s₀ = 0.08. Oblicz P(TOP) i porównaj z wersjami bez wspólnej przyczyny:",
              risk_parts(
                "Dla łańcucha z drzewa Bananpolu.",
                "Dla wariantu z dwiema instalacjami gaśniczymi A i B z przykładu 9.2 (b), z których każda sama gasi pożar, a obie biorą prąd z tej samej rozdzielnicy. Lokalne niepowodzenia A₀ i B₀ mają prawdopodobieństwa 0.05 i 0.08."
              )
            ),
            steps = c(
              "Łańcuch, wzór (9.8): 0.005 · [0.01 + 0.99 · 0.126] = 0.005 · 0.13474 ≈ 0.000674. Bez C: 0.00063. Wzrost o około 7%.",
              "Dwie instalacje: TOP = I ∩ (C ∪ (A₀ ∩ B₀)), więc P(TOP) = 0.005 · [0.01 + 0.99 · 0.004] = 0.005 · 0.01396 ≈ 0.0000698. Bez C: 0.005 · 0.004 = 0.00002. Wzrost 3.49-krotny. W tym wariancie przekrój {I, C} jest rzędu 2, a przekrój {I, A₀, B₀} rzędu 3: wspólna przyczyna skraca najkrótszą drogę do katastrofy."
            ),
            steps_type = "a",
            answer = "(a) ≈ 0.000674, (b) ≈ 0.0000698. Wspólna przyczyna najmocniej uderza w redundancję: w łańcuchu dodaje kilka procent, w układzie z dwiema instalacjami zjada większość zysku z redundancji."
          ),
          "Nawet gdy lokalne niepowodzenia sprowadzimy do zera, wynik nie spadnie poniżej P(I) · q: przekroju {I, C} nie da się usunąć poprawianiem pojedynczych urządzeń. To ten sam sufit, który w wykładzie 08 ograniczał zysk z kolejnych gałęzi. Wzór (9.8) wymaga parametrów lokalnych; nie dodajemy q do danych, które już zawierają wspólną przyczynę.",
          risk_check("f9_chk_wspolna",
            "Dane o niezawodności detekcji (d = 0.05) pochodzą z przeglądów, w których liczono także awarie spowodowane zanikiem zasilania. Co trzeba zrobić, dodając do drzewa osobny liść C?",
            c("Nic — dodać C z q i zostawić d = 0.05" = "keep", "Oczyścić d z przypadków zaniku zasilania, żeby otrzymać d₀" = "clean", "Usunąć D z drzewa, bo zawiera się w C" = "drop"),
            correct = "clean",
            explanation = "Jeśli d już zawiera wspólną przyczynę, dodanie C liczy ją podwójnie. Wzór (9.8) wymaga lokalnych parametrów d₀ i s₀, z których wyłączono C.",
            hints = c(keep = "Wtedy zanik zasilania byłby w drzewie dwa razy: raz w d, raz w q.", drop = "D ma też przyczyny lokalne, niezwiązane z zasilaniem.")
          )
        )
      )
    )
  ),
  list(
    id = "ranking", title = "Istotność Birnbauma i istotność krytyczna",
    lead = "Nie każda poprawa ma tę samą wartość. Poprawiamy po kolei każdy liść i obserwujemy spadek P(TOP).",
    intro = c(
      "Drzewo z liczbami odpowiada wreszcie na pytanie zarządu: co poprawić najpierw? Zaczynamy od pytania prostszego: jak bardzo P(TOP) zależy od stanu jednego liścia. Porównujemy dwa światy: w pierwszym liść na pewno zachodzi, w drugim na pewno nie zachodzi, a pozostałe liście zachowują swoje prawdopodobieństwa."
    ),
    body = list(
      # Panel P15: dwa światy jednego liścia, przed wzorem 9.9.
      f9p_get("f9p_15_ui")
    ),
    sections = list(
      list(
        id = "birnbaum", title = "Istotność Birnbauma",
        body = list(
          "Tę miarę już znamy: to istotność Birnbauma z definicji 8.8, zapisana w języku awarii. W wykładzie 08 pytaliśmy, o ile wzrasta niezawodność systemu, gdy element na pewno działa zamiast na pewno nie działać, i liczyliśmy naprawy, które zapalają lampkę. Tu pytamy, o ile wzrasta P(TOP), gdy zdarzenie bazowe na pewno zachodzi. Obie wersje dają tę samą liczbę: prawdopodobieństwo, że pozostałe zdarzenia ułożyły się tak, iż stan zdarzenia i przesądza o wyniku.",
          risk_formula("I_B(i)=P(\\mathrm{TOP}\\mid i)-P(\\mathrm{TOP}\\mid \\text{nie }i)=\\frac{\\partial P(\\mathrm{TOP})}{\\partial p_i}", num = "9.9",
            legend = c("I_B(i)" = "istotność Birnbauma zdarzenia i", "P(\\mathrm{TOP}\\mid i)" = "prawdopodobieństwo zdarzenia szczytowego, gdy zdarzenie i na pewno zachodzi (po „nie i”: gdy na pewno nie zachodzi)", "p_i" = "prawdopodobieństwo zdarzenia i")),
          risk_derivation("dlaczego różnica równa się pochodnej", c(
            "Przy niezależnych zdarzeniach bazowych P(TOP) jest liniowe względem każdego p_i z osobna: rozkładając względem stanu zdarzenia i, dostajemy P(TOP) = p_i · P(TOP | i) + (1 - p_i) · P(TOP | nie i). Współczynnik przy p_i to właśnie różnica z (9.9), a więc i pochodna."
          ), lines = c(
            "P(TOP) = p_i · A + (1 - p_i) · B",
            "       = B + p_i · (A - B)",
            "∂P(TOP)/∂p_i = A - B = I_B(i)"
          )),
          risk_example("9.8", "Istotności w drzewie Bananpolu",
            problem = "Oblicz istotność Birnbauma zapłonu I, braku detekcji D i niepowodzenia tłumienia S dla P(I) = 0.005, P(D | I) = 0.05, P(S | I) = 0.08.",
            steps = c(
              "I: gdy I zachodzi, P(TOP) = 0.126; gdy nie — 0. I_B(I) = 0.126.",
              "D: gdy D zachodzi, TOP = I, więc P = 0.005; gdy nie — TOP = I ∩ S, więc P = 0.005 · 0.08 = 0.0004. I_B(D) = 0.0046 = 0.005 · (1 - 0.08).",
              "S: analogicznie 0.005 - 0.005 · 0.05 = 0.00475 = 0.005 · (1 - 0.05)."
            ),
            answer = "I_B(I) = 0.126, I_B(D) = 0.0046, I_B(S) = 0.00475. Istotność Birnbauma mierzy wrażliwość na bezwzględną zmianę p_i — ale zmiana P(zapłonu) o 0.01 i zmiana braku detekcji o 0.01 to w praktyce zupełnie różne przedsięwzięcia."
          )
        )
      ),
      list(
        id = "krytycznosc", title = "Istotność krytyczna",
        text = "Istotność Birnbauma mierzy skutek bezwzględnej zmiany p_i, a nie uwzględnia, jak duże jest samo p_i. Obniżenie P(I) z 0.005 do 0.004 to poprawa o 20%, a obniżenie P(D | I) z 0.05 do 0.04 również o 20%, choć bezwzględnie dziesięć razy większa. Zanim porównamy liście, ustalmy, co znaczy „ta sama poprawa”.",
        body = list(
          # Scena P24: redukcja bezwzględna i względna na liczbach, definicja parametru r.
          f9p_get("f9p_24_ui"),
          "Redukcję względną oznaczamy literą r: to ułamek, o który obniżamy parametr liścia, więc p_i zastępujemy przez (1 − r) · p_i. Przy r = 0.2 każdy parametr spada o 20% swojej wartości, przy r = 0.5 o połowę. Piaskownica poniżej pozwala zmieniać r i sprawdzić, czy ranking od niego zależy.",
          risk_try("zostaw redukcję 0.5 i odczytaj kolejność słupków. Potem zmień redukcję na 0.2 i 0.9. Czy kolejność się zmienia?"),
          # Piaskownica P16A: ta sama względna redukcja każdego liścia, stała oś.
          f9p_get("f9p_16a_ui"),
          "Z liniowości P(TOP) względem p_i wynika, że obniżenie p_i do (1 - r) · p_i zmniejsza wynik dokładnie o r · p_i · I_B(i). Podzielone przez P(TOP) daje to miarę, która nie zależy od r.",
          risk_formula("\\Delta P_i=r\\,p_i\\,I_B(i)=r\\,P(\\mathrm{TOP})\\,I_{CR}(i),\\qquad I_{CR}(i)=\\frac{p_i\\,I_B(i)}{P(\\mathrm{TOP})}", num = "9.10",
            legend = c("r" = "względna redukcja parametru, np. 0.5", "\\Delta P_i" = "spadek P(TOP) po redukcji liścia i", "I_{CR}(i)" = "istotność krytyczna liścia i (definicja 9.5 poniżej)")),
          risk_definition("9.5", "Istotność krytyczna", c(
            "Istotność krytyczna zdarzenia bazowego i to względny spadek P(TOP) przypadający na względny spadek p_i. Równoważnie: prawdopodobieństwo, że zdarzenie i zaszło i było krytyczne, pod warunkiem że zaszło zdarzenie szczytowe."
          )),
          c(
            "Przy r = 0.5 słupki mają wysokości 0.000315 dla zapłonu, 0.000190 dla tłumienia i 0.000115 dla detekcji, czyli 50%, 30% i 18% wyjściowego P(TOP). Istotności krytyczne wynoszą więc 1, około 0.60 dla tłumienia i około 0.37 dla detekcji.",
            "Zmiana r skaluje wszystkie słupki w tej samej proporcji i nie zmienia kolejności, tak jak mówi wzór (9.10). Zapłon wygrywa, bo każdy scenariusz przez nią przechodzi: należy do obu minimalnych przekrojów. Tłumienie wyprzedza detekcję, bo zawodzi częściej (0.08 wobec 0.05), więc jego przekrój {I, S} odpowiada za większą część ryzyka.",
            "Ranking nie mówi, ile kosztuje każda poprawa. Gdyby obniżenie P(I) o połowę wymagało na przykład 200 tys. zł, a taka sama względna poprawa tłumienia 20 tys. zł, to drugi wariant usuwałby 30% ryzyka za dziesiątą część ceny pierwszego. Takie zestawienia w złotych robi ostatni wykład."
          ),
          lc_note("Dla dociekliwych", tags$p("W literaturze spotkasz też miarę Fussella–Vesely’ego: udział w P(TOP) przekrojów zawierających dane zdarzenie. Dla zapłonu wynosi 1, dla detekcji 0.00025 / 0.00063 ≈ 0.40, dla tłumienia 0.0004 / 0.00063 ≈ 0.63, czyli kolejność jest ta sama co dla istotności krytycznej. Różne miary odpowiadają na nieco różne pytania, ale w małych drzewach zwykle prowadzą do tego samego rankingu.")),
          risk_check("f9_chk_rank",
            "Dlaczego obniżenie P(I) o połowę obniża P(TOP) dokładnie o połowę?",
            c("Bo I należy do każdego minimalnego przekroju, a P(TOP) jest proporcjonalne do P(I)" = "all", "Bo I ma największe prawdopodobieństwo w drzewie" = "largest", "Bo redukcja o połowę zawsze działa proporcjonalnie" = "always"),
            correct = "all",
            explanation = "P(TOP) = P(I) · P(D ∪ S | I), więc wynik jest wprost proporcjonalny do P(I). Istotność krytyczna I równa się 1, bo I występuje w każdym scenariuszu.",
            hints = c(largest = "P(I) = 0.005 jest najmniejszym parametrem w drzewie.", always = "Połowa d obniża P(TOP) tylko o około 18%. Co odróżnia I od D?")
          )
        )
      )
    ),
    decision = "Ranking jest wskazówką do rozmowy o kosztach i wykonalności, nie automatycznym wyborem."
  ),
  list(
    id = "granice", title = "Kompletność drzewa i przegląd ekspercki",
    lead = "Dokładny rachunek nie naprawi złego drzewa. Drzewo błędów zna tylko te przyczyny, które ktoś przewidział: niekompletnej struktury ani słabych danych nie naprawi żaden rachunek, więc audytujemy jedno i drugie.",
    intro = c(
      "Drzewo błędów modeluje tylko te scenariusze, które ktoś przewidział. W drugim protokole z pierwszego rozdziału czujka zadziałała, ale zawór instalacji był zamknięty po przeglądzie. W drzewie Bananpolu takiego liścia nie ma."
    ),
    body = list(
      # Kadry P17: zapomniany zawór dopisany do drzewa.
      f9p_get("f9p_17_ui")
    ),
    sections = list(
      list(
        id = "kompletnosc", title = "Kompletność drzewa",
        body = list(
          "Przyczyna nieobecna w drzewie ma w rachunku prawdopodobieństwo zero. Nie dlatego, że jest niemożliwa, lecz dlatego, że nikt o niej nie pomyślał. Niekompletność zawsze działa w jedną stronę: brakujący liść pod bramką OR może tylko podnieść wynik, więc drzewo niekompletne zaniża ryzyko. Nie da się tego wykryć rachunkiem, bo rachunek jest bezbłędny dla drzewa, które dostał. Pomagają listy kontrolne typowych przyczyn, przegląd przez osoby spoza zespołu i porównanie z protokołami z incydentów w podobnych obiektach.",
          risk_example("9.9", "Pominięte zdarzenie bazowe cd.",
            problem = "Przegląd ekspercki wskazuje brakującą przyczynę: po konserwacji zawór zasilający instalację tłumienia bywa pozostawiany zamknięty. Przy zapłonie zdarza się to z prawdopodobieństwem 0.02, niezależnie od D i S. Jak zmienia się P(TOP) i lista minimalnych przekrojów?",
            steps = c(
              "Zamknięty zawór V wystarcza, żeby tłumienie zawiodło, więc dołącza do bramki OR: TOP = I ∩ (D ∪ S ∪ V).",
              "Ze wzoru (9.2): P(D ∪ S ∪ V | I) = 1 - 0.95 · 0.92 · 0.98 = 0.14348.",
              "P(TOP) = 0.005 · 0.14348 ≈ 0.000717, o około 14% więcej niż 0.00063.",
              "Nowy minimalny przekrój: {I, V}. Pozostałe: {I, D}, {I, S}."
            ),
            answer = "P(TOP) rośnie do około 0.000717 (+14%), a lista przekrojów zyskuje {I, V}. Przed przeglądem ten scenariusz miał w rachunku prawdopodobieństwo zero."
          ),
          risk_check("f9_chk_granice",
            "Zespół uzupełnia drzewo o przeoczoną przyczynę, dołączając ją do istniejącej bramki OR. Co może się stać z P(TOP)?",
            c("Może tylko wzrosnąć albo pozostać bez zmian" = "up", "Może tylko zmaleć" = "down", "Może zmienić się w dowolną stronę" = "any"),
            correct = "up",
            explanation = "Dodanie wejścia do bramki OR powiększa zbiór sytuacji prowadzących do jej wyjścia, a w drzewie złożonym wyłącznie z bramek AND i OR (drzewie koherentnym) większe wyjście bramki nie może obniżyć P(TOP). Dlatego niekompletne drzewo zaniża ryzyko.",
            hints = c(down = "Nowa przyczyna to nowy sposób, w jaki bramka OR może zajść.", any = "Czy w drzewie złożonym tylko z AND i OR większe prawdopodobieństwo liścia może obniżyć P(TOP)?")
          )
        )
      ),
      list(
        id = "dane", title = "Niepewność danych i statyczność drzewa",
        text = "Druga granica to jakość danych w liściach: wynik dziedziczy niepewność najsłabszego parametru. Tę niepewność można przynajmniej pokazać.",
        body = list(
          # Panel P18: przedział P(TOP) z niepewnego d.
          f9p_get("f9p_18_ui"),
          "Jeśli o d wiemy tylko tyle, że leży między 0.02 a 0.10, wzór (9.4) daje P(TOP) od 0.005 · (1 - 0.98 · 0.92) = 0.000492 do 0.005 · (1 - 0.90 · 0.92) = 0.00086. Uczciwy raport podaje taki przedział obok wartości punktowej i wskazuje, który parametr go najbardziej rozszerza.",
          "Trzecia granica to statyczność. Drzewo zapisuje, które zdarzenia zaszły, ale nie w jakiej kolejności ani jak szybko. Detekcja, która zadziała po dwudziestu minutach, jest w drzewie „sprawna”, choć w praktyce przegapiła moment, w którym tłumienie mogło jeszcze pomóc. Takie zależności modeluje się drzewami zdarzeń albo analizą czasową; w FTA trzeba je przynajmniej wpisać do definicji zdarzeń, np. „brak detekcji w ciągu 2 minut od zapłonu”."
        )
      ),
      list(
        id = "audit", title = "Przegląd ekspercki",
        text = "Dojrzała analiza kończy się przeglądem, a nie odczytem wyniku. Recenzent drzewa zadaje pięć pytań.",
        body = list(
          f9p_cards_ui("Pięć pytań przeglądu eksperckiego", list(
            c("Zdarzenie szczytowe", "Czy jest jednoznaczne?", "stan, granice, kryterium, horyzont"),
            c("Lista przyczyn", "Czego w drzewie brakuje?", "zawór zamknięty po przeglądzie"),
            c("Niezależność", "Gdzie ją założono?", "wspólne zasilanie, ta sama ekipa"),
            c("Jednostki i horyzonty", "Czy są zgodne?", "zapłon na rok, bariery na jeden zapłon"),
            c("Dane", "Które są niepewne albo fikcyjne?", "d między 0.02 a 0.10")))
        )
      )
    )
  ),
  list(
    id = "przypadki", title = "Studia przypadków",
    lead = "Trzy drzewa spoza Bananpolu: żywność, szpital, baza paliw. Każde uczy czegoś, czego małe drzewo pożaru nie pokazało.",
    intro = c(
      "Drzewo pożaru magazynu miało trzy liście i dwa przekroje, więc każdy krok dało się policzyć w pamięci. Prawdziwe drzewa są większe, a ich pułapki trudniej zauważyć. Trzy przypadki w tym rozdziale są uproszczone, ale ich struktura pochodzi z realnych problemów; liczby są ilustracyjne."
    ),
    body = list(
      f9p_cards_ui("Trzy studia przypadków", list(
        c("That’s a Lot of Nuts", "Powtórzone zdarzenie", "jeden czujnik w dwóch barierach"),
        c("Szpital", "Przekroje i istotność", "skaner w dwóch przekrojach, ryzyko gdzie indziej"),
        c("Baza paliw", "Drzewo w głąb i dane w liściach", "wskaźnik, który zacinał się już wcześniej")))
    ),
    sections = list(
      list(
        id = "orzechy", title = "Skażona partia masła orzechowego",
        text = "Firma That’s a Lot of Nuts produkuje masło orzechowe, około 500 partii rocznie. Zdarzenie szczytowe: partia skażona bakteriami Salmonella trafia do sklepów. Przed tym chronią dwie bariery: prażenie orzechów, które zabija bakterie, oraz kontrola końcowa, czyli dziennik temperatur HACCP i badanie laboratoryjne próbki.",
        body = list(
          f9p_get("f9p_21_ui"),
          "Na rysunku drzewo wygląda na dobrze zabezpieczone: skażenie musi przejść przez prażenie i przez dwa ogniwa kontroli. Czujnik X występuje jednak w dwóch gałęziach, więc pierwszego rysunku nie wolno liczyć bramka po bramce. Taki rachunek potraktowałby oba wystąpienia X jak dwa niezależne czujniki i dałby około 0.0000023 na partię, ponad sześć razy za mało. Są dwie poprawne drogi: wyznaczyć minimalne przekroje albo przerysować drzewo tak, żeby czujnik wystąpił raz. Oba zapisy opisują to samo zdarzenie szczytowe; drugi wystarczy liczyć od dołu. Dwa przekroje zawierają czujnik i badanie laboratoryjne, a dziennik HACCP nie wnosi w nich nic, bo kłamie razem z piecem.",
          risk_check("f9_chk_orzechy",
            "Firma That’s a Lot of Nuts montuje drugi, niezależny czujnik, który zapisuje dziennik HACCP. Jak zmieni się P(TOP)?",
            c("Spadnie około sześciu razy" = "six", "Prawie się nie zmieni, bo czujnik zawodzi rzadko" = "none", "Spadnie dwa razy, bo czujniki są dwa" = "two"),
            correct = "six",
            explanation = "Z niezależnym czujnikiem w dzienniku zdarzenie X przestaje się powtarzać, a rachunek bramka po bramce staje się poprawny. Wynik to dokładnie liczba, którą wcześniej dawał rachunek naiwny: około 0.0000023 na partię zamiast 0.0000143. Znikają przekroje {A, X, L} i {W, X, L}, które dawały większość ryzyka.",
            hints = c(none = "Czujnik zawodzi rzadko, ale jest w przekrojach, które dają większość ryzyka. Co się z nimi stanie?", two = "Liczba czujników nie dzieli wyniku. Policz, które przekroje znikną.")
          )
        )
      ),
      list(
        id = "szpital", title = "Niewłaściwy lek w szpitalu",
        text = "Na oddziale podaje się kilka tysięcy dawek leków tygodniowo. Zdarzenie szczytowe: pacjent dostaje lek inny niż powinien. To drzewo ma u szczytu bramkę OR, bo każda z trzech dróg wystarcza, a pod nią bramki AND: błąd i bariera, która go nie zatrzymała.",
        body = list(
          f9p_get("f9p_22_ui"),
          "Liczba przekrojów, w których występuje zdarzenie, nie mówi jeszcze, jak bardzo jest ważne. Skaner stoi w dwóch przekrojach, ale oba dotyczą rzadkich błędów. Większość ryzyka siedzi w przekroju {E₁, F}, do którego skaner nie ma dostępu. Istotność krytyczna z rozdziału 6 pokazuje to wprost: o kolejności decyduje udział przekrojów w P(TOP), a nie liczba wystąpień na rysunku.",
          risk_check("f9_chk_szpital",
            "Dyrekcja może sfinansować jedną zmianę. Która obniży P(TOP) bardziej?",
            c("Wsparcie farmaceuty: P(F) spada o połowę" = "f", "Pilnowanie skanowania: P(K) spada o połowę" = "k", "Obie tak samo, bo każda dotyczy jednej bariery" = "same"),
            correct = "f",
            explanation = "Przekrój {E₁, F} daje około 67% ryzyka, więc połowa P(F) obniża P(TOP) o około jedną trzecią. Połowa P(K) skraca oba przekroje ze skanerem, ale razem dają one tylko około 33%, więc wynik spada o około jedną szóstą.",
            hints = c(k = "Skaner jest w dwóch przekrojach. Ile razem wnoszą do P(TOP)?", same = "Porównaj udziały przekrojów, w których stoją F i K.")
          )
        )
      ),
      list(
        id = "paliwo", title = "Przelanie zbiornika paliwa",
        text = "W grudniu 2005 roku w bazie paliw Buncefield w Wielkiej Brytanii przelał się zbiornik benzyny, a chmura oparów eksplodowała. Wskaźnik poziomu zaciął się, a niezależny wyłącznik wysokiego poziomu nie zadziałał, bo po teście nie przywrócono go do pracy. Drzewo poniżej jest uproszczone, a liczby są ilustracyjne.",
        body = list(
          f9p_get("f9p_23_ui"),
          "Projekt zakładał dwie niezależne bariery za operatorem i wynik na poziomie raz na tysiąc lat. Ten wynik dziedziczy jednak jakość danych w liściach: wskaźnik, który zacina się regularnie, zmienia go o rząd wielkości. Analiza drzewa błędów nie kończy się więc na rachunku. Wymaga aktualizowania liczb danymi z eksploatacji i przeglądu, który zapyta, czy wyłącznik po teście naprawdę wraca do pracy.",
          risk_check("f9_chk_paliwo",
            "Analiza daje przelanie raz na około 1 000 lat, ale dziennik zmian pokazuje, że wskaźnik poziomu zacinał się kilka razy w ostatnim kwartale. Co z tego wynika?",
            c("Wynik jest nieaktualny: trzeba poprawić P(G) i przeliczyć drzewo" = "update", "Wynik jest bezpieczny, bo każdy przekrój ma co najmniej trzy zdarzenia" = "safe", "Wskaźnik trzeba usunąć z drzewa, bo jest zawodny" = "remove"),
            correct = "update",
            explanation = "Rząd przekrojów nie chroni przed złymi danymi. P(G) rzędu 0.1 zamiast 0.001 zwiększa wynik około dziesięciu razy. Wskaźnik zostaje w drzewie: to zawodne ogniwo, którego udział właśnie urósł.",
            hints = c(safe = "Przekrój rzędu 3 oznacza trzy zdarzenia naraz, ale jedno z nich może okazać się częste. Co się wtedy dzieje z iloczynem?", remove = "Usunięcie liścia z drzewa to założenie, że nigdy nie zawodzi.")
          )
        )
      )
    ),
    takeaway = "Duże drzewo nie wybacza skrótów: powtórzone zdarzenie zmienia wynik kilkukrotnie, liczba wystąpień na rysunku myli przy ustalaniu priorytetów, a jedna nieaktualna liczba w liściu przesuwa wynik o rząd wielkości."
  ),
  list(
    id = "sprawdzenie", title = "Ściąga i sprawdzenie",
    lead = "Najpierw logika, potem liczby. Zdarzenie szczytowe → bramki → rachunek → przekroje → istotność; quiz i ćwiczenia sprawdzają zarówno logikę drzewa, jak i rachunek.",
    intro = c(
      "Cały wykład szedł na jednym drzewie, które odpowiadało po kolei na pięć pytań: co, jak, ile, którędy i co najpierw."
    ),
    body = list(
      # Domknięcie P19A: jedno drzewo, pięć warstw.
      f9p_get("f9p_19a_ui")
    ),
    sections = list(
      list(
        id = "podsumowanie", title = "Podsumowanie",
        text = c(
          "Analiza drzewa błędów zaczyna się od zdania, nie od liczby: audytowalnej definicji zdarzenia szczytowego (definicja 9.1). Drzewo rozkłada ten stan na zdarzenia pośrednie i bazowe, łącząc je bramkami AND i OR. Dla niezależnych wejść bramka AND daje iloczyn (9.1), a bramka OR dopełnienie iloczynu dopełnień (9.2). Dzięki dualności (9.3) drzewo błędów jest schematem blokowym zapisanym w języku awarii.",
          "Rachunek od liści do korzenia (9.4) jest poprawny, gdy każdy liść występuje w drzewie raz. Ogólniejszą drogą są minimalne przekroje (9.5): zdarzenie szczytowe jest ich sumą, a P(TOP) liczymy z zasady włączeń i wyłączeń albo przybliżeniem rzadkich zdarzeń (9.5, 9.7). Powtórzone zdarzenia i wspólne przyczyny (9.8) trzeba zredukować algebraicznie, zanim cokolwiek pomnożymy.",
          "Miary istotności (9.9, 9.10) zamieniają drzewo w ranking: w drzewie Bananpolu najważniejszy jest zapłon, bo należy do każdego przekroju. Ranking otwiera dopiero rozmowę o kosztach, a wynik całej analizy jest tak dobry, jak kompletność drzewa i jakość danych w liściach."
        )
      ),
      list(
        id = "sciaga", title = "Ściąga",
        text = "Pięć reguł wystarcza do audytu małego drzewa, własnego i cudzego. Quiz sprawdza regułę OR i rozumienie przekrojów; ćwiczenia prowadzą przez rachunek małego drzewa, polowanie na powtórzone zdarzenia bazowe i budowę własnego drzewa poza Bananpolem.",
        body = list(
          f9p_cards_ui("Pięć reguł drzewa błędów", list(
            c("Najpierw logika", "Liczby wchodzą na końcu", "tabela stanów przed rachunkiem"),
            c("Bramka AND", "Potrzebne wszystkie wejścia", "iloczyn: 0.05 · 0.08 = 0.004"),
            c("Bramka OR", "Wystarczy jedno wejście", "dopełnienie: 1 − 0.95 · 0.92 = 0.126"),
            c("Powtórzony liść", "To jedno zdarzenie", "najpierw przekroje, potem mnożenie"),
            c("Kompletność", "Brakujący liść ma zero", "niekompletne drzewo zaniża ryzyko")))
        ),
        widget = risk_assessment_ui("f9", fta_quiz, fta_exercises)
      ),
      list(id = "most", title = "Co dalej", text = "Masz komplet narzędzi: od definicji zdarzenia po drzewo błędów. Ostatni wykład połączy je w jedno studium — z teczki danych Bananpolu, przez karty obliczeniowe, do czterozdaniowej rekomendacji dla zarządu.")
    )
  )
))
fta_chapters <- risk_block_chapters(fta_block)
