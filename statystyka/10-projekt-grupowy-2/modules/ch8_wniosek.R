ch8_ui <- lecture_chapter(id = "ch8", num = "8", title = "Wniosek i ograniczenia badania", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 08 · Oceny zajęć",
    num = "08",
    title = "Wniosek i ograniczenia badania",
    lead = "Wniosek odpowiada na cel badania, podaje skalę efektów
            i od razu mówi, czego dane nie pozwalają rozstrzygnąć."
  ),

  proj_stage_map(current = 8),  # Pasek etapów

  lc_p("Cel, który prowadził przez cały wykład, brzmiał: ",
    tags$em(tr_goal), " Rozdziały 5–7 dostarczyły wyników: pięć prostych
    testów, przegląd ", gloss("zmienna zakłócająca", "zmiennych zakłócających"), " i serię modeli kontrolnych.
    Ten rozdział składa je we wniosek i pokazuje, co z tego trafia do
    raportu."),

  lc_h2("ch8-sec-01", "Wniosek dla ocen zajęć"),

  lc_p("Wniosek odpowiada na cel, podaje skalę efektów i od razu mówi,
    czego nie wiadomo. W naszym projekcie wygląda tak."),

  lc_p("Ocena kursu z ankiety wiąże się z cechami, które nie są jakością
    nauczania. Kursy prowadzone przez osoby oceniane jako atrakcyjniejsze
    dostają wyższe oceny, także po uwzględnieniu płci, wieku, statusu
    native speaker, typu kursu i odsetka odpowiedzi. Różnica między
    prowadzącymi z dolnych i górnych 10% oceny atrakcyjności to średnio
    około 0.29 punktu (95% ", gloss("przedział ufności"), " od 0.15 do 0.42), czyli
    mniej więcej połowa ", gloss("odchylenie standardowe", "odchylenia standardowego"), " ocen. Kursy prowadzone
    przez kobiety mają w tym samym modelu oceny niższe o około 0.20
    punktu. Ocena wiąże się też z tym, jaka część grupy wypełniła
    ankietę: przy wyższym odsetku odpowiedzi oceny są wyższe. Wszystkie te zmienne razem
    wyjaśniają jednak mniej niż jedną piątą zmienności ocen (", gloss("skorygowany R²"), " = 0.178), więc ocena z ankiety nie jest też głównie odbiciem
    wyglądu czy płci prowadzącego."),

  lc_p("Ocena z ankiety wygląda więc na wskaźnik mieszany. Może zawierać
    informację o jakości nauczania, ale zawiera też składniki, które
    z jakością nie mają oczywistego związku. Tego, ile w niej samej
    jakości, te dane nie rozstrzygną, bo nie ma w nich żadnej niezależnej
    miary tego, czego studenci się nauczyli."),

  lc_h2("ch8-sec-02", "Ograniczenia badania"),

  lc_p("Wniosek ma kilka ograniczeń, które trzeba wymienić razem z nim.
    Część z nich była znana przed analizą i stoi w karcie projektu, resztę
    dopisały wyniki."),

  tags$ul(
    tags$li("Dane obserwacyjne. Pokazują, że atrakcyjność i ocena
      współwystępują, ale nie, że jedna wpływa na drugą. Prowadzący
      oceniani jako atrakcyjniejsi mogą różnić się czymś, czego nie
      zmierzono, na przykład stylem prowadzenia."),
    tags$li("Obserwacje nie są niezależne. 463 kursy prowadziły 94 osoby,
      a cechy prowadzącego powtarzają się we wszystkich jego kursach.
      Przedziały ufności i ", gloss("p-wartość", "p-wartości"), " są przez to zbyt optymistyczne."),
    tags$li("Małe grupy. Wyniki dla statusu native speaker i mniejszości
      opierają się na 7 i 12 prowadzących. Wynik dla mniejszości zmienia
      się w zależności od zestawu ", gloss("zmienna kontrolna", "zmiennych kontrolnych"), "."),
    tags$li("Pomiar. Ocena atrakcyjności to ocena wystawiona przez
      studentów, a nie cecha osoby, i częściowo odzwierciedla wiek.
      Ocena kursu nie jest bezpośrednim pomiarem jakości nauczania."),
    tags$li("Zakres danych. Zbiór opisuje kursy jednego uniwersytetu
      w jednym okresie. Nie wiadomo, czy podobny wzór wystąpi gdzie
      indziej.")
  ),

  lc_note("Zasada", rule = TRUE,
    "Wniosek z danych obserwacyjnych mówi, co współwystępuje, w jakiej
     skali i z jaką niepewnością, a także czego dane nie pozwalają
     rozstrzygnąć i dlaczego."),

  lc_p("Takie ograniczenia nie osłabiają pracy. Pokazują, że autorzy
    rozumieją granice własnego badania, i mówią czytelnikowi, jak daleko
    może się na wniosku oprzeć. Całą drogę widać w zestawieniu wyników:
    pięć pytań, narzędzia, miary efektów i ostrożne werdykty."),

  figure_panel(label = "Ryc. 8.1", title = "Zestawienie wyników całego projektu",
    tr_board_ui(reveal = tr_trop_order, show_verdict = TRUE)
  ),

  lc_p("Zestawienie pokazuje werdykty z rozdziału 5. Wniosek z tego
    rozdziału jest od niego bogatszy o model kontrolny i ograniczenia. Tak
    jest w każdym projekcie: pierwsze testy porządkują wyniki, a wniosek
    powstaje dopiero wtedy, gdy zestawi się je razem i z tym, czego
    w danych nie ma."),

  lc_h2("ch8-sec-03", "Metody kursu w jednym projekcie"),

  lc_p("Ten projekt badawczy korzystał po trochu z każdej części kursu.
    Typy zmiennych zdecydowały, które narzędzie pasuje do której hipotezy,
    a ", gloss("statystyka opisowa", "statystyki opisowe"), " stały w każdym
    panelu rozdziału 5. Rozkłady i przedziały ufności stoją za każdym
    przedziałem i każdą p-wartością. Testy sprawdziły pojedyncze hipotezy,
    a wiedza o ich założeniach podpowiedziała, kiedy sięgnąć po ",
    gloss("test nieparametryczny"), ". ",
    gloss("regresja wieloraka", "Regresja wieloraka"), " i porównanie modeli
    pozwoliły uwzględnić zmienne razem. Pytania o jakość danych wróciły przy
    pomiarze i przy niezależności obserwacji."),

  lc_p("Metody z kursu są narzędziami do odpowiadania na pytania.
    Pojedynczy test, wykres czy model rzadko odpowiada na pytanie
    badawcze sam. Odpowiedź powstaje z ich zestawienia: z celu
    sformułowanego przed analizą, z wyników sprawdzonych na kilka
    sposobów i z uczciwie zapisanych ograniczeń. Tę samą drogę można
    przejść na własnych danych.")
  )
)
