# ============================================================================
# CHAPTER 6: Zmienna wyliczona i zapis formuł (LOS-stat)
# ============================================================================

# Cztery okręgi z CASchools: ta sama formuła w każdym wierszu.
.ch6_districts <- local({
  cas <- utils::read.csv(file.path(project_root, "05-wnioskowanie-statystyczne", "dane", "caschools.csv"),
                         stringsAsFactors = FALSE)[1:4, ]
  data.frame(school = cas$school, students = cas$students, teachers = cas$teachers,
             ratio = cas$students / cas$teachers, stringsAsFactors = FALSE)
})
.ch6_row <- .ch6_districts[3, ]

ch6_ui <- list(
  id    = "ch-formuly",
  num   = "06",
  title = "Zmienna wyliczona i zapis formuł",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 06 · Dane i populacja",
      num    = "06",
      title  = "Zmienna wyliczona i zapis formuł",
      lead   = "Zbiór danych rzadko zawiera gotową odpowiedź na nasze pytanie. Często
                potrzebną kolumnę trzeba najpierw obliczyć z tych, które już są.
                W LOS-stat służy do tego zmienna wyliczona, a sposób obliczenia
                zapisujemy krótką formułą."
    ),

    lc_h2("ch6-wyliczona", "Zmienna wyliczona"),

    lc_p("W danych o okręgach szkolnych w Kalifornii są liczba uczniów i liczba
      nauczycieli. Żadna z nich osobno nie mówi, czy w okręgu jest tłoczno: duży
      okręg ma dużo jednych i drugich. Mówi o tym dopiero ich iloraz, czyli liczba
      uczniów przypadających na jednego nauczyciela."),

    lc_p("Takiej kolumny nie ma w zbiorze, ale można ją dodać. ",
      gloss("zmienna wyliczona", "Zmienna wyliczona"), " to nowa kolumna, której
      wartości program oblicza z innych kolumn według podanej formuły. Formułę
      wpisujemy raz, a program stosuje ją osobno w każdym wierszu."),

    figure_panel(
      label = "Ryc. 6.1",
      title = "Jedna formuła, osobny wynik w każdym wierszu",
      width_mode = "text",
      lc_table(.ch6_districts, list(
        lc_col("school", "Okręg", "row"),
        lc_col("students", tags$code("students")),
        lc_col("teachers", tags$code("teachers"), digits = 1),
        lc_col("ratio", tags$code("students / teachers"), digits = 1)
      ), cell_class = list(ratio = rep("is-base", nrow(.ch6_districts))),
      fit = FALSE, scroll = TRUE, label = "Cztery okręgi i zmienna wyliczona students / teachers"),
      lc_caption("W trzecim wierszu: ", lc_fmt(.ch6_row$students), " / ", lc_fmt(.ch6_row$teachers, 1),
        " = ", lc_fmt(.ch6_row$ratio, 1), " ucznia na nauczyciela.")
    ),

    lc_p("Zmienna wyliczona pozostaje powiązana z formułą. Gdy poprawimy liczbę
      uczniów w tabeli, iloraz w tym wierszu zmieni się sam. Nie da się natomiast
      wpisać wartości ręcznie do kolumny wyliczonej."),

    lc_h2("ch6-zapis", "Zapis formuły"),

    lc_p("Formuła przypomina działanie wpisane do kalkulatora, tylko zamiast części
      liczb stoją nazwy zmiennych. Nie trzeba znać programowania. Wystarczy pięć zasad."),

    lc_list(ordered = TRUE,
      tagList(b_("Nazwa zmiennej:"), " dokładnie taka jak w nagłówku kolumny, z tą samą wielkością
        liter. Nazwę ze spacją lub myślnikiem otaczają odwrotne apostrofy: ",
        tags$code("`liczba osób`", .noWS = "outside"), "."),
      tagList(b_("Działania:"), " dodawanie ", tags$code("+"), ", odejmowanie ", tags$code("-"),
        ", mnożenie ", tags$code("*"), ", dzielenie ", tags$code("/"), " i potęgowanie ",
        tags$code("^", .noWS = "outside"), "."),
      tagList(b_("Kolejność:"), " jak w matematyce, więc mnożenie i dzielenie przed dodawaniem.
        Zmieniają ją nawiasy: ", tags$code("(read + math) / 2", .noWS = "outside"), "."),
      tagList(b_("Liczby:"), " z kropką dziesiętną, bez jednostek i bez znaku procentu: ",
        tags$code("0.5", .noWS = "outside"), ", nie 0,5."),
      tagList(b_("Znak równości:"), " nie wpisujemy go. Program sam pokazuje go przed polem formuły.")
    ),

    lc_note("Brak danych",
      "Jeśli w wierszu brakuje którejś z liczb potrzebnych do obliczenia, wynik
       w tym wierszu też jest pusty. Program nie zastępuje braku zerem."
    ),

    lc_h2("ch6-funkcje", "Funkcje w formułach"),

    lc_p("Oprócz działań formuła może zawierać funkcje. Funkcja ma nazwę pisaną wielkimi
      literami, a w nawiasie to, na czym ma działać. Kolejne elementy oddziela
      przecinek. Pełną listę otwiera przycisk ", tags$em("fx"), " obok pola formuły.
      Na początek przydają się te."),

    lc_table(
      data.frame(
        code = I(lapply(c("ROUND(income, 1)", "MEAN(read, math)", "VMEAN(read)", "read - VMEAN(read)", "LN(income)"), tags$code)),
        what = c(
          "Zaokrągla dochód do jednego miejsca po kropce.",
          "Średnia dwóch wyników w tym samym wierszu, czyli w jednym okręgu.",
          "Średnia całej kolumny. W każdym wierszu stoi ta sama liczba.",
          "O ile wynik okręgu różni się od średniej wszystkich okręgów.",
          "Logarytm naturalny, przydatny przy danych z kilkoma bardzo dużymi wartościami."),
        stringsAsFactors = FALSE),
      list(lc_col("code", "Formuła", "text", width = "36%"), lc_col("what", "Co oblicza", "text")),
      narrow = "cards", prose = TRUE,
      caption = "Przykładowe funkcje na danych o okręgach szkolnych"
    ),

    lc_p("Najłatwiej pomylić ", tags$code("MEAN"), " i ", tags$code("VMEAN", .noWS = "outside"),
      ". Pierwsza liczy w poprzek tabeli: bierze kilka zmiennych z jednego wiersza.
      Druga liczy w dół kolumny: bierze jedną zmienną ze wszystkich wierszy. Litera
      V na początku nazwy zawsze oznacza obliczenie na całej kolumnie."),

    los_stat_guide("zmienna-wyliczona"),

    lc_chapter_next(
      num       = "07",
      title     = "Warunki, zmienna przekształcona i filtry",
      lead      = "jak podzielić obserwacje na kategorie i jak wybrać ich część",
      target_id = "ch-warunki"
    )
  )
)
