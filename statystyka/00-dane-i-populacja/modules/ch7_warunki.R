# ============================================================================
# CHAPTER 7: Warunki, zmienna przekształcona i filtry (LOS-stat)
# ============================================================================

.ch7_students <- data.frame(
  osoba    = c("Ania", "Bartek", "Celina", "Darek", "Ewa", "Filip", "Gosia", "Hubert"),
  kierunek = c("Biologia", "Ekonomia", "Biologia", "Informatyka", "Ekonomia", "Informatyka", "Biologia", "Ekonomia"),
  rok      = c(1, 2, 3, 1, 3, 2, 2, 1),
  dojazd   = c(25, 40, 12, 55, 18, NA, 35, 30),
  wynik    = "",
  stringsAsFactors = FALSE
)

.cond <- function(x) tags$code(x, .noWS = "outside")

# Pole warunku nad tabelą. Składnię i podpowiedzi liczy warunki.js.
ch7_condition_field <- function(df, start, examples) {
  vars <- lapply(df[setdiff(names(df), c("osoba", "wynik"))], function(x)
    list(type = if (is.numeric(x)) "num" else "text", values = x))
  tags$div(class = "lc-cond",
    `data-config` = jsonlite::toJSON(vars, auto_unbox = TRUE, na = "null"),
    tags$div(class = "lc-cond-row",
      tags$label(`for` = "ch7_condition", "Warunek"),
      tags$input(id = "ch7_condition", class = "lc-cond-input", type = "text", value = start,
        autocomplete = "off", autocapitalize = "off", autocorrect = "off", spellcheck = "false",
        `aria-describedby` = "ch7_condition_status")),
    tags$div(class = "lc-chips", role = "group", `aria-label` = "Przykładowe warunki",
      tags$span(class = "lc-chips-l", "Przykłady"),
      lapply(examples, function(x) tags$button(type = "button", class = "lc-action is-outline", `aria-pressed` = "false",
        `data-cond` = x, x))),
    tags$div(class = "lc-status lc-cond-status", id = "ch7_condition_status", role = "status",
      `aria-live` = "polite", `data-cond-status` = NA),
    lc_table(df, list(
      lc_col("osoba", "Osoba", "row"), lc_col("kierunek", tags$code("kierunek"), "text"),
      lc_col("rok", tags$code("rok")), lc_col("dojazd", tags$code("dojazd")),
      lc_col("wynik", "Wynik warunku", "text")
    ), fit = FALSE, scroll = TRUE, label = "Ośmioro studentów i wynik warunku w każdym wierszu")
  )
}

ch7_ui <- list(
  id    = "ch-warunki",
  num   = "07",
  title = "Warunki, zmienna przekształcona i filtry",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 07 · Dane i populacja",
      num    = "07",
      title  = "Warunki, zmienna przekształcona i filtry",
      lead   = "Warunek to zdanie o obserwacji, które jest prawdziwe albo fałszywe.
                Ten sam krótki zapis pozwala w LOS-stat utworzyć zmienną o dwóch
                wartościach, podzielić zmienną na kategorie i ograniczyć analizę
                do części obserwacji."
    ),

    lc_h2("ch7-warunki", "Zapis warunku"),

    lc_p("„Osoba dojeżdża dłużej niż pół godziny” to warunek. Program sprawdza go osobno
      w każdym wierszu i zapisuje ", .cond("true"), ", gdy jest spełniony, albo ",
      .cond("false"), ", gdy nie jest. W programie zapisujemy go tak: ",
      .cond("dojazd > 30"), ". Po lewej stronie stoi zmienna, w środku znak porównania,
      po prawej wartość."),

    lc_table(
      data.frame(
        sign = I(lapply(c(">", "<", ">=", "<=", "==", "!="), tags$code)),
        read = c("większe niż", "mniejsze niż", "większe lub równe", "mniejsze lub równe", "równe", "różne od"),
        ex   = I(lapply(c("dojazd > 30", "dojazd < 30", "rok >= 2", "rok <= 2", "kierunek == \"Biologia\"",
                          "kierunek != \"Biologia\""), tags$code)),
        stringsAsFactors = FALSE),
      list(lc_col("sign", "Znak", "text", width = "16%"), lc_col("read", "Jak czytać", "text"),
           lc_col("ex", "Przykład", "text", width = "46%")),
      narrow = "none", prose = TRUE, caption = "Sześć znaków porównania"
    ),

    lc_p("Równość sprawdzają dwa znaki równości. Liczby piszemy wprost, a tekst
      w prostym cudzysłowie, dokładnie tak, jak stoi w tabeli. Bez cudzysłowu program
      uzna słowo za nazwę zmiennej i zgłosi, że takiej kolumny nie ma."),

    lc_p("Warunki łączą dwa słowa. ", .cond("and"), " oznacza, że muszą być spełnione oba: ",
      .cond("rok >= 2 and dojazd < 20"), " wybiera osoby ze starszych lat, które mieszkają blisko. ",
      .cond("or"), " oznacza, że wystarczy jeden z nich. Słowo ", .cond("not"),
      " przed warunkiem go odwraca. Gdy w jednym zapisie są ", .cond("and"), " i ", .cond("or"),
      ", kolejność sprawdzania ustal nawiasami."),

    figure_panel(
      label = "Piaskownica",
      title = "Warunek sprawdzany w ośmiu wierszach",
      width_mode = "text",
      ch7_condition_field(.ch7_students, "dojazd > 30", c(
        "dojazd > 30", "dojazd >= 30", "kierunek == \"Biologia\"", "rok >= 2 and dojazd < 20",
        "kierunek == \"Biologia\" or rok == 1", "kierunek = Biologia"))
    ),

    lc_note("Spróbuj sam", kind = "try",
      "Zmień przykład albo wpisz własny warunek. Jak wybrać osoby z drugiego roku, które
       nie studiują ekonomii? Jak wybrać te, które dojeżdżają od 20 do 40 minut?
       Ostatni przykład jest błędny. Popraw go, korzystając z podpowiedzi."
    ),

    lc_p("Filip nie podał czasu dojazdu. Warunek o dojeździe nie jest dla niego ani
      prawdziwy, ani fałszywy, więc wynik jest pusty. Dlatego warunek ", .cond("dojazd > 30"),
      " i warunek ", .cond("dojazd <= 30"), " razem nie obejmują wszystkich ośmiu osób."),

    lc_table(
      data.frame(
        bad  = I(lapply(c("kierunek = \"Biologia\"", "kierunek == Biologia", "dojazd > 12,5",
                          "dojazd > 20 and < 40", "rok == 1 or 2"), tags$code)),
        good = I(lapply(c("kierunek == \"Biologia\"", "kierunek == \"Biologia\"", "dojazd > 12.5",
                          "dojazd > 20 and dojazd < 40", "rok == 1 or rok == 2"), tags$code)),
        why  = c("Równość to dwa znaki równości.",
                 "Tekst wymaga cudzysłowu.",
                 "Część dziesiętną oddziela kropka.",
                 "Po obu stronach and stoi pełny warunek.",
                 "Po obu stronach or stoi pełny warunek. Ten zapis nie zgłasza błędu, tylko daje zły wynik."),
        stringsAsFactors = FALSE),
      list(lc_col("bad", "Źle", "text", width = "30%"), lc_col("good", "Dobrze", "text", width = "34%"),
           lc_col("why", "Dlaczego", "text")),
      narrow = "cards", prose = TRUE, caption = "Najczęstsze błędy w zapisie warunku"
    ),

    lc_h2("ch7-przeksztalcona", "Zmienna przekształcona"),

    lc_p("Sam warunek dzieli obserwacje na dwie grupy. Gdy kategorii ma być więcej, na przykład
      niski, średni i wysoki odsetek, wygodniejsza jest ",
      gloss("zmienna przekształcona"), ". Tworzy ją lista
      reguł: jeżeli wartość spełnia warunek, użyj podanej kategorii. Program
      sprawdza reguły od góry i stosuje pierwszą, która pasuje. Dlatego najpierw piszemy
      warunek najbardziej wymagający."),

    lc_table(
      data.frame(
        rule = I(list(tagList("jeżeli ", .cond("lunch > 60")), tagList("jeżeli ", .cond("lunch > 30")), "w przeciwnym razie")),
        use  = c("wysoki", "średni", "niski"),
        ex   = c("75 spełnia już pierwszą regułę", "45 nie spełnia pierwszej, spełnia drugą", "12 nie spełnia żadnej"),
        stringsAsFactors = FALSE),
      list(lc_col("rule", "Reguła", "text"), lc_col("use", "Kategoria", "text"), lc_col("ex", "Przykład", "text")),
      narrow = "cards", prose = TRUE, caption = "Odsetek uczniów z dotacją do obiadów w trzech kategoriach"
    ),

    lc_p("W LOS-stat reguły wypełnia się w formularzu: z list wybiera się zmienną i znak
      porównania, a obok wpisuje wartość i nazwę kategorii. Nie trzeba więc pisać całego
      warunku. Znaki porównania są jednak te same. Progi ustalamy przed
      obejrzeniem wyników i podajemy w opisie, bo od nich zależy, kto trafi do której grupy."),

    lc_table(
      data.frame(
        need = c("Nowa wielkość z kilku kolumn", "Podział jednej zmiennej na dwie grupy",
                 "Podział na trzy kategorie lub więcej"),
        tool = c("zmienna wyliczona", "zmienna wyliczona z warunkiem", "zmienna przekształcona"),
        ex   = I(list(.cond("students / teachers"), .cond("income > 20"), "niski, średni, wysoki")),
        stringsAsFactors = FALSE),
      list(lc_col("need", "Potrzeba", "text", width = "42%"), lc_col("tool", "Narzędzie", "text"),
           lc_col("ex", "Przykład", "text")),
      narrow = "cards", prose = TRUE, caption = "Zmienna wyliczona czy przekształcona"
    ),

    los_stat_guide("zmienna-przeksztalcona"),

    lc_h2("ch7-filtry", "Filtr"),

    lc_p(gloss("filtr", "Filtr"), " zostawia w analizie tylko te obserwacje, które spełniają warunek.
      Pozostałe wiersze nie znikają ze zbioru, program po prostu ich nie liczy. Zapis warunku
      jest taki sam jak wyżej. Obserwacja z pustym wynikiem, jak Filip przy warunku
      o dojeździe, też wypada z analizy."),

    lc_note("Zasada", rule = TRUE,
      "Filtr działa na wszystkie analizy w pliku, także te wykonane wcześniej. Po jego
       włączeniu sprawdź n, a po skończonej pracy wyłącz filtr."
    ),

    lc_p("Filtr zmienia też to, o kim mówi wynik. Średnia policzona tylko dla dużych okręgów
      opisuje duże okręgi, a nie wszystkie. Dlatego w opisie wyniku podajemy warunek filtra
      i liczbę obserwacji, które po nim zostały. Filtr wybieramy na podstawie pytania,
      przed obejrzeniem wyników. Usuwanie obserwacji po to, żeby wynik wyszedł
      zgodny z oczekiwaniem, jest błędem."),

    los_stat_guide("filtr"),

    lc_recap(
      "Zmienna wyliczona to nowa kolumna obliczona formułą, osobno w każdym wierszu.",
      "Nazwy zmiennych przepisujemy dokładnie, liczby piszemy z kropką, a tekst
       w prostym cudzysłowie.",
      "Równość sprawdza ==. Warunki łączą and oraz or, a po obu stronach stoi pełny warunek.",
      "Zmienna przekształcona dzieli wartości na kategorie według reguł sprawdzanych od góry.",
      "Filtr ogranicza wszystkie analizy w pliku. Zawsze sprawdzamy, ile obserwacji zostało."
    )
  )
)
