# ============================================================================
# Rozdział 7: Polecenie dla modelu językowego i weryfikacja źródeł
# ============================================================================

ch7_tasks <- data.frame(
  zadanie = c(
    "Wybór tematu i pytań badawczych",
    "Lista zmiennych potrzebnych do pytań",
    "Wskazanie instytucji i typów źródeł",
    "Słowa kluczowe do wyszukiwania, także po angielsku",
    "Wyjaśnienie dokumentacji zbioru",
    "Krytyka hipotez i alternatywne wyjaśnienia",
    "Kod do pobrania i łączenia tabel",
    "Konkretne liczby i statystyki „z pamięci”",
    "Wygenerowanie danych do projektu"
  ),
  ocena = c(
    "nie", "dobrze", "dobrze, ze sprawdzeniem", "dobrze",
    "dobrze, ze sprawdzeniem", "dobrze", "dobrze, ze sprawdzeniem",
    "nie", "nie"
  ),
  uwagi = c(
    "To zadanie zespołu: temat i pytania wynikają z waszych zainteresowań i to o nie będzie pytał prowadzący na obronie.",
    "Model podpowiada, jakie zmienne i na jakim poziomie są potrzebne do pytań, które już macie.",
    "Każdą nazwę zbioru i adres trzeba otworzyć i potwierdzić.",
    "Ułatwia korzystanie z wyszukiwarek zbiorów i repozytoriów.",
    "Porównujemy odpowiedź z tekstem dokumentacji.",
    "Model łatwo wskazuje zmienne zakłócające, o których grupa nie pomyślała.",
    "Kod uruchamiamy i sprawdzamy liczbę wierszy po każdym kroku.",
    "Model może podać liczbę, która brzmi wiarygodnie, a nie ma źródła.",
    "Dane wygenerowane zawierają tylko te zależności, które ktoś w nie wpisał."
  ),
  stringsAsFactors = FALSE
)

ch7_prompt_general <- "Znajdź mi ciekawą bazę danych na projekt ze statystyki."

ch7_prompt_context <- "Jesteśmy trzyosobową grupą studentów drugiego roku. Na zajęciach ze statystyki
przygotowujemy projekt grupowy: wybieramy temat, znajdujemy publicznie dostępny
zbiór danych, formułujemy hipotezy i sprawdzamy je metodami z kursu
(porównania grup, tabele krzyżowe, korelacja, regresja).

Nasz temat: dlaczego oczekiwana długość życia różni się między krajami i jaką
rolę obok zamożności odgrywają wydatki na zdrowie i dostęp do lekarzy.
Chcemy sprawdzić między innymi, czy wśród krajów o podobnym PKB na mieszkańca
te, które więcej wydają na zdrowie, mają dłuższe życie.

Szukamy publicznie dostępnych danych, w których dla jak największej liczby
krajów znajdziemy: oczekiwaną długość życia, PKB na mieszkańca, wydatki
na zdrowie i liczbę lekarzy. Dla każdego źródła podaj:
- instytucję i nazwę bazy albo portalu,
- które z tych zmiennych zawiera i na jakim poziomie (kraj, region),
- w jakiej postaci można pobrać dane i czy trzeba je łączyć z innym źródłem,
- jak oznaczone są kraje (nazwa, kod).

Nie proponuj innych tematów ani pytań badawczych. Jeśli nie masz pewności,
że dany zbiór istnieje albo zawiera daną zmienną, napisz to wprost.
Nie wymyślaj adresów stron."

ch7_variants <- list(
  ogolne = tagList(
    pg_prompt(ch7_prompt_general, label = "Polecenie ogólne"),
    lc_note("Czego się spodziewać",
      p("Długiej listy znanych zbiorów do ćwiczeń (pasażerowie Titanica,
        irysy, ceny domów) albo ogólnych kategorii („dane GUS”, „Kaggle”).
        Model nie wie, czego wymaga projekt, jakie metody znacie ani co was
        interesuje, więc wybiera to, co najczęściej pojawia się w podobnych
        rozmowach. Takie polecenie oddaje modelowi wybór tematu, czyli
        decyzję, która należy do zespołu.")
    )
  ),
  kontekst = tagList(
    pg_prompt(ch7_prompt_context, label = "Polecenie z kontekstem"),
    lc_note("Czego się spodziewać",
      p("Listy źródeł dla zmiennych, których grupa potrzebuje, w formacie,
        który od razu pozwala ocenić je kryteriami z rozdziału 2. Temat
        i pytania zostają przy grupie. Prośba o zaznaczenie niepewności nie
        usuwa ryzyka zmyślonych źródeł, ale je zmniejsza i ułatwia
        weryfikację.")
    )
  )
)

ch7_ui <- lecture_chapter(id = "ch7", num = "7", title = "Model językowy w szukaniu danych", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 07 · Sztuczna inteligencja",
    num    = "07",
    title  = "Polecenie dla modelu językowego i weryfikacja źródeł",
    lead   = "Model językowy pomaga znaleźć dane do tematu, który zespół już
              wybrał: podsuwa źródła i słowa kluczowe, objaśnia dokumentację
              i krytykuje hipotezy. Tematu ani pytań za zespół nie wybiera.
              Potrafi przy tym z pełnym przekonaniem podać zbiór, adres
              albo liczbę, które nie istnieją. Jakość odpowiedzi zależy od
              kontekstu w poleceniu, a każde wskazane źródło grupa sprawdza
              samodzielnie."
  ),

  lc_h2("ch7-sec-01", "Do czego model się nadaje"),

  lc_p("Model językowy (na przykład Claude, ChatGPT czy Gemini) to program,
    który na podstawie bardzo dużej ilości tekstów generuje prawdopodobną
    odpowiedź na polecenie. Nie przeszukuje baz danych, chyba że ma dostęp
    do wyszukiwarki, a nawet wtedy może źle streścić to, co znalazł. Dlatego
    nadaje się do pracy z pomysłami i tekstem, a nie jako źródło faktów."),

  figure_panel(
    label = "Ryc. 7.1",
    title = "Zadania w pierwszej części projektu",
    lc_table(
      ch7_tasks,
      cols = list(
        lc_col("zadanie", "Zadanie", "row"),
        lc_col("ocena", "Czy korzystać z modelu", "text"),
        lc_col("uwagi", "Uwagi", "text")
      ),
      narrow = "cards", prose = TRUE, label = "Zadania dla modelu językowego"
    )
  ),

  lc_h2("ch7-sec-02", "Kontekst w poleceniu"),

  lc_p("Model nie zna waszego projektu. Wszystko, czego nie ma w poleceniu,
    uzupełnia najbardziej typowym założeniem. Polecenie z kontekstem mówi,
    kim jesteście, czego wymaga projekt, jakie metody znacie, jaki temat
    i jakie pytania już macie, czego szukacie, w jakiej postaci ma przyjść odpowiedź i czego model ma nie
    robić. Porównajcie dwa polecenia."),

  figure_panel(
    label = "Ryc. 7.2",
    title = "To samo pytanie z kontekstem i bez",
    lc_toolbar(
      lc_segmented("ch7_prompt", "Polecenie", choices = c(
        "Ogólne"        = "ogolne",
        "Z kontekstem"  = "kontekst"
      ), selected = "ogolne")
    ),
    lc_variants("ch7_prompt", ch7_variants)
  ),

  lc_h2("ch7-sec-03", "Rozmowa w czterech krokach"),

  lc_p("Rozmowę z modelem warto prowadzić etapami, w tej samej kolejności co
    karta projektu. Punktem wyjścia jest temat i pytania, które grupa
    sformułowała sama. Po każdym kroku grupa podejmuje decyzję sama i dopiero
    z nią przechodzi dalej."),

  lc_h3("Zmienne potrzebne do pytań", num = "1"),
  pg_prompt("Nasz temat: [temat]. Nasze pytania badawcze: [pytania]. Jakie zmienne
są potrzebne, żeby odpowiedzieć na każde z tych pytań, i na jakim poziomie
(osoba, gmina, kraj)? Jakiego typu będą te zmienne? Nie dodawaj nowych pytań
i nie zmieniaj tematu."),

  lc_h3("Źródła danych", num = "2"),
  pg_prompt("Jakie instytucje w Polsce lub w Unii Europejskiej publikują dane
o [zjawisko] na poziomie [osoby / gminy / powiatu / kraju]? Podaj nazwę
instytucji i portalu. Zaznacz, które informacje są pewne, a które wymagają
sprawdzenia. Podaj też słowa kluczowe po polsku i po angielsku do wyszukiwarki
Google Dataset Search."),

  lc_h3("Dokumentacja zbioru", num = "3"),
  pg_prompt("Poniżej wklejam opis zmiennych ze zbioru [nazwa]. Wyjaśnij, co jest
jednostką obserwacji i jak zdefiniowano zmienne [x] i [y]. Czy coś w tym
opisie może utrudnić sprawdzenie hipotezy: [hipoteza]?

[wklejony opis zmiennych]"),

  lc_h3("Krytyka karty projektu", num = "4"),
  pg_prompt("Oto nasza karta projektu. Wskaż pytania i hipotezy, które są zbyt ogólne,
nie wskazują zmiennych z danych albo używają języka przyczynowego. Do każdej hipotezy podaj
co najmniej jedno alternatywne wyjaśnienie i zmienną, która pozwoliłaby je
sprawdzić. Nie przepisuj karty od nowa, tylko wypunktuj problemy.

[wklejona karta]"),

  lc_p("W kroku 3 model pracuje na tekście, który mu dostarczyliście, a nie
    na swojej pamięci. To najbezpieczniejszy sposób korzystania z niego:
    odpowiedź da się porównać z oryginałem. W kroku 4 prośba, by model nie
    przepisywał karty, zostawia decyzje grupie."),

  lc_h2("ch7-sec-04", "Weryfikacja odpowiedzi"),

  lc_p("Każde źródło wskazane przez model przechodzi przez tę samą kontrolę,
    zanim trafi do karty projektu."),

  tags$ol(
    tags$li("Adres otwiera się i prowadzi na stronę instytucji, którą wskazał model."),
    tags$li("Zbiór o tej nazwie istnieje i można go pobrać."),
    tags$li("Zbiór zawiera zmienne potrzebne do hipotez, na właściwym poziomie (osoba, gmina, kraj) i za właściwy rok."),
    tags$li("Dokumentacja potwierdza definicje zmiennych, które podał model."),
    tags$li("Licencja pozwala wykorzystać dane w projekcie.")
  ),

  lc_warn("Pułapka",
    "Model potrafi podać nazwę zbioru, adres i opis kolumn zbioru, który
     nie istnieje, łącząc w przekonujący sposób fragmenty prawdziwych
     źródeł. Odpowiedź brzmi tak samo pewnie, gdy jest prawdziwa i gdy
     jest zmyślona. Jedyną ochroną jest samodzielne otwarcie źródła."
  ),

  lc_note("Uwaga",
    "W karcie projektu warto krótko zapisać, do czego grupa korzystała
     z modelu językowego. Na obronie łatwiej wtedy odpowiedzieć na pytanie,
     skąd wziął się pomysł albo dane."
  ),

  lc_recap(
    "Temat i pytania wybiera zespół; model pomaga szukać do nich danych.",
    "Model językowy pomaga w pracy z tekstem, nie jest źródłem faktów.",
    "Polecenie zawiera kontekst projektu, oczekiwaną postać odpowiedzi i zakazy.",
    "Rozmowę prowadzimy etapami, a decyzje po każdym etapie podejmuje grupa.",
    "Każde źródło wskazane przez model otwieramy i sprawdzamy samodzielnie."
  ),

  lc_chapter_next("08", "Quiz",
    "Sprawdź, czy potrafisz ocenić zbiór danych i hipotezę.",
    "ch8")
))
