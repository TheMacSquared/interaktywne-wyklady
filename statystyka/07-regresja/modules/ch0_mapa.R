# ============================================================================
# CHAPTER 0: MAPA WYKŁADU — wstęp dla czytelnika
# ============================================================================

ch0_map_ui <- list(
  id = "ch-map",
  num = "00",
  title = "Korelacja a regresja",
  duration = "5–10 min",
  content = tagList(
    lc_chapter_hero(
      kicker = "Rozdział 00 · Regresja",
      num = "00",
      title = "Korelacja a regresja",
      lead = paste(
        "Korelacja mówi, że dwie zmienne idą w parze. Regresja mówi, o ile",
        "zmienia się jedna, gdy zmienia się druga, i pozwala tę zmianę przewidzieć."
      )
    ),

    lc_p("Zaczniemy od badania, od którego regresja wzięła swoją nazwę. Dotyczyło
      ono pytania, które zadaje sobie wielu rodziców: jak wysokie będzie dziecko?"),

    h_galton,

    lc_p("Podobne pytanie zadamy o szkoły w Kalifornii. Znamy średni dochód
      mieszkańców okręgu i wyniki testów uczniów. O ile wyższego wyniku
      spodziewamy się tam, gdzie dochód jest wyższy o tysiąc dolarów? Jeśli
      punkty na wykresie układają się wzdłuż prostej, wystarczy jedna liczba:
      jej nachylenie. Jeśli wynik zależy też od innych cech okręgu, ta liczba
      miesza kilka wpływów naraz i trzeba je rozdzielić."),

    lc_h2("mapa-tematy", "Plan wykładu"),

    lc_p("Rozdziały idą od prostej z jedną zmienną do modeli z wieloma. Rozdział
      oznaczony jako pogłębienie można przy pierwszym czytaniu pominąć bez
      utraty głównego wątku i wrócić do niego przy własnym projekcie."),

    lc_map_table(
      questions = c(
        "O ile zmienia się jedna cecha, gdy zmienia się druga?",
        "Jak bardzo myli się model?",
        "Co, jeśli wynik zależy od kilku cech naraz?",
        "Co, jeśli w różnych grupach zależność wygląda inaczej? (pogłębienie)",
        "Który z kilku modeli wybrać?",
        "Co, jeśli wynik to tylko „tak” albo „nie”?"),
      chapters = c(
        "Regresja liniowa prosta",
        "Reszty, R² i RMSE",
        "Regresja wieloraka i współliniowość",
        "Zmienna wskaźnikowa i interakcja",
        "Porównanie modeli i przeuczenie",
        "Regresja logistyczna i iloraz szans"),
      tools = c(
        "nachylenie prostej, przewidywanie",
        "reszty, R², typowa pomyłka modelu",
        "współczynniki przy stałych pozostałych zmiennych",
        "predyktor jakościowy, interakcja",
        "zbiór uczący i testowy",
        "krzywa logistyczna, iloraz szans"),
      caption = "Sześć pytań o przewidywanie"
    ),

    lc_h2("mapa-zaczep", "Co już umiemy"),

    lc_p("Ze „Związków dwóch zmiennych” wraca ", gloss("korelacja"), ", która jedną
      liczbą opisuje siłę i kierunek liniowego związku. Nie mówi jednak, o ile
      średnio wzrośnie wynik ucznia, gdy dochód okręgu wzrośnie o tysiąc
      dolarów. Na to odpowiada ", gloss("regresja liniowa"), ". Z „Założeń
      testów” wracają normalność, równe wariancje i ", gloss("niezależność obserwacji"), ".
      W regresji sprawdza się je na resztach, czyli odległościach punktów od
      dopasowanej prostej."),

    lc_h2("mapa-przypadki", "Dwa zbiory danych"),

    lc_p("Wykład opiera się na dwóch zbiorach. Dane CASchools o kalifornijskich
      okręgach szkolnych niosą większość rozdziałów: na nich dopasowujemy pierwszą
      prostą, sprawdzamy reszty i budujemy model wieloraki. Dane o pingwinach
      pojawiają się tam, gdzie potrzebne są wyraźne naturalne grupy — przy
      predyktorach jakościowych, paradoksie Simpsona i interakcjach."),

    lc_table(
      data.frame(
        c1 = c("CASchools", "Palmer Penguins"),
        c2 = c(
          "regresję prostą, diagnostykę, model wieloraki i kontekst społeczny",
          "predyktory jakościowe, paradoks Simpsona i interakcje"
        ),
        c3 = c(
          "wynik wymaga ostrożnej interpretacji i dobrze otwiera rozmowę o przyczynowości",
          "trzy naturalne grupy tworzą czytelny mechanizm wizualny"
        )
      ),
      cols = list(
        lc_col("c1", "Przypadek", "row"),
        lc_col("c2", "Najlepiej pokazuje", "text"),
        lc_col("c3", "Dlaczego właśnie te dane", "text")
      ),
      narrow = "cards",
      prose = TRUE
    ),

    lc_chapter_next(
      num = "01",
      title = "Regresja liniowa prosta",
      lead = "Zaczynamy od pytania, prostej i interpretacji współczynników.",
      target_id = "ch-liniowa"
    )
  )
)
