ch7_ui <- lecture_chapter(id = "ch7", num = "7", title = "Model kontrolny", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 07 · Oceny zajęć",
    num = "07",
    title = "Model kontrolny",
    lead = "Związek atrakcyjności z oceną kursu przetrwa uwzględnienie płci,
            wieku, typu kursu i odsetka odpowiedzi, i to prawie bez zmiany.
            Między prowadzącymi ocenianymi jako mało i bardzo atrakcyjni
            to około 0.3 punktu na pięciopunktowej skali ocen."
  ),

  proj_stage_map(current = 7),  # Pasek etapów

  lc_p("Rozdział 6 skończył się dwiema obserwacjami. Wyniki zachodzą na
    siebie, a płeć, status native speaker i liczba punktów kursu wiążą się
    jednocześnie z atrakcyjnością i z oceną kursu. Testy z rozdziału 5
    nie odpowiedzą na pytanie, co zostaje z każdego związku, gdy pozostałe
    zmienne uwzględnimy naraz, bo każdy z nich patrzył na jedną zmienną. Cel
    badania pozostaje ten sam: ", tags$em(tr_goal)),

  lc_h2("ch7-sec-01", "Model kontrolny"),

  lc_p(gloss("regresja wieloraka", "Regresja wieloraka"), " z rozdziału 03
    wykładu 07 pozwala zadać to pytanie wprost. ",
    gloss("współczynnik regresji", "Współczynnik"), " przy atrakcyjności
    mówi w niej, o ile średnio różnią się oceny kursów, których prowadzący
    różnią się oceną atrakcyjności o jedną jednostkę, a pozostałe zmienne
    w modelu mają takie same. Pozostałe zmienne pełnią rolę ",
    gloss("zmienna kontrolna", "zmiennych kontrolnych"), ". W najszerszym
    modelu tego rozdziału:"),

  # Model kontrolny ze znacznikami (beauty vs zmienne kontrolne)
  lc_formula_steps(
    "⟦1|\\text{eval}⟧ = \\beta_0 + ⟦2|\\beta_1⟧ \\, ⟦3|\\text{beauty}⟧ + ⟦4|\\beta_2 \\, \\text{płeć} + \\beta_3 \\, \\text{wiek} + \\ldots + \\beta_{10} \\, \\text{response rate}⟧ + ⟦5|\\varepsilon⟧",
    notes  = list("ocena kursu", "współczynnik przy beauty", "ocena atrakcyjności",
                  "zmienne kontrolne", "reszta"),
    colors = c("niebo", "accent", "niebo", "szalwia", "bursztyn")
  ),

  lc_p("Zmienne kontrolne dokładamy warstwami, tak jak w kroku 4 wykładu
    09: najpierw sama atrakcyjność, potem cechy prowadzącego (płeć, wiek,
    mniejszość, native speaker, tenure), potem kontekst kursu (poziom,
    liczba punktów, liczba odpowiedzi), na końcu odsetek odpowiedzi. Tabela
    podaje współczynnik przy atrakcyjności, jego ", gloss("p-wartość"), " oraz dwie miary
    porównawcze z rozdziału 04 wykładu 07: ",
    gloss("skorygowany R²"), " i ", gloss("AIC"), ". Wykres
    pokazuje współczynnik w kolejnych modelach."),

  figure_panel(label = "Rycina", title = "Seria modeli kontrolnych",
    lc_linked_views(ch7_models_table_ui(),
      lc_sf_figure("s10_beta", ratio = "1.4/1", max_height = "280px", config = s10_beta_config),
      seq_along(s10_beta_config$beta))
  ),

  lc_p("Współczynnik przy atrakcyjności prawie się nie zmienia: 0.133 w modelu
    prostym, 0.136 po dodaniu cech prowadzącego, 0.156 po dodaniu kontekstu
    kursu i 0.134 w pełnym modelu, za każdym razem z p < 0.001. To inny
    obraz niż w analizie okręgów szkolnych z Kalifornii, gdzie współczynnik
    przy liczbie uczniów na nauczyciela po uwzględnieniu zamożności okręgów
    maleje do około jednej czwartej. Tu zmienne kontrolne nie tłumaczą związku. Wzrost w modelu 3
    zgadza się z tym, co pokazał rozdział 6: kursy jednopunktowe łączą
    niższą atrakcyjność z wyższą oceną, więc dopiero ich uwzględnienie
    odsłania pełniejszy związek. Rozdział 6 przewidywał to samo dla płci
    i rzeczywiście: sama płeć, dodana do modelu z atrakcyjnością, podnosi
    współczynnik do 0.149. W modelu 2 wzrost jest mniejszy, bo razem
    z płcią wchodzą pozostałe cechy prowadzącego."),

  lc_p("Kolejne warstwy wyraźnie poprawiają model jako całość. Skorygowany
    R² rośnie od 0.034 przez 0.094 i 0.141 do 0.178, a AIC spada od 757
    przez 732 i 710 do 690. Nawet pełny model wyjaśnia jednak mniej niż
    jedną piątą zmienności ocen. Większość tego, co różnicuje oceny kursów,
    leży poza zmiennymi, które mamy."),

  lc_p("Panel poniżej pozwala zbudować własny model kontrolny. Startuje od
    zestawu zmiennych zbliżonego do karty projektu: płeć, wiek, native speaker,
    poziom kursu, liczba punktów i odsetek odpowiedzi. Tabela podaje dla
    każdego ", gloss("predyktor", "predyktora"), " współczynnik, ",
    gloss("błąd standardowy"), " i p-wartość. Wiersze predyktorów istotnych
    na poziomie 0.05 są wyróżnione. Wykres pokazuje współczynniki z 95% ",
    gloss("przedział ufności", "przedziałami ufności"), "."),

  figure_panel(label = "Piaskownica", title = "Własny model kontrolny",
    # Model liczy przeglądarka (shared/lc_stats.js) z kolumn danych podanych w config
    # (modules/figures.R, rycina s10_custom).
    lc_sf_figure("s10_custom", model_layout = TRUE,
      control = checkboxGroupInput("ch7_vars", "Dodaj kontrole", inline = TRUE,
        choices = c(
          "Płeć" = "gender",
          "Wiek" = "age",
          "Mniejszość" = "minority",
          "Native speaker" = "native",
          "Tenure track" = "tenure",
          "Poziom kursu" = "division",
          "Credits" = "credits",
          "Liczba odpowiedzi" = "students",
          "Response rate" = "response.rate"
        ),
        selected = c("gender", "age", "native", "division", "credits", "response.rate")
      ),
      toolbar = lc_readouts(
        lc_readout("R² skor.", lc_sf_value("custom_adj"), color = proj_col_ctrl),
        lc_readout("AIC", lc_sf_value("custom_aic"), color = proj_col_warn),
        lc_readout("β beauty", lc_sf_value("custom_beta"), color = proj_col_hyp),
        lc_readout("p beauty", lc_sf_value("custom_p"), color = proj_col_data)
      ),
      body = tagList(tags$div(`data-role` = "coefs"), lc_sf_chart(0, "2.6/1", "260px")),
      config = s10_custom_config)
  ),

  lc_p("W modelu startowym współczynnik przy atrakcyjności wynosi 0.140
    (p < 0.001), skorygowany R² 0.167, a AIC 694. Obok atrakcyjności istotne
    są płeć (mężczyźni o 0.21 punktu wyżej), status native speaker (0.33),
    kurs jednopunktowy (0.51) i odsetek odpowiedzi (0.006 punktu na punkt
    procentowy, czyli około 0.06 na każde 10 punktów procentowych). Wiek
    i poziom kursu nie wnoszą wiele. Wiek nie przejmuje więc związku
    atrakcyjności z oceną, o co pytał koniec rozdziału 6."),

  lc_p("Jeden wynik zmienia się wyraźnie względem rozdziału 5. W pełnym
    modelu 4 współczynnik przy mniejszości wynosi -0.20 i jest istotny
    (p = 0.011), choć w prostym porównaniu różnica wynosiła -0.12 i nie
    była istotna. Hipoteza niewsparta w prostym teście wraca więc po uwzględnieniu innych cech.
    To dobra ilustracja, że werdykt z pierwszego testu nie zamyka tematu.
    Nie jest to jednak rozstrzygnięcie: grupa mniejszościowa to 12
    prowadzących, a wynik zależy od tego, jakie zmienne są w modelu."),

  lc_p("Skalę efektu atrakcyjności najłatwiej ocenić w jednostkach oceny.
    Ocena atrakcyjności jest na skali o średniej 0 i ", gloss("odchylenie standardowe", "odchyleniu
    standardowym"), " 0.79. Prowadzący z 10% najniżej ocenianych mają wartość
    około -0.98, z 10% najwyżej ocenianych około 1.15. W pełnym modelu
    (współczynnik 0.134, 95% przedział ufności od 0.071 do 0.197) taka
    różnica odpowiada ocenie kursu wyższej średnio o 0.29 punktu,
    z przedziałem od 0.15 do 0.42. To mniej więcej połowa odchylenia
    standardowego ocen kursów (0.55) i więcej niż różnica między kobietami
    i mężczyznami w tym samym modelu (0.20)."),

  # Przeliczenie współczynnika na różnicę ocen
  lc_formula_steps(
    "⟦1|\\Delta \\text{eval}⟧ = ⟦2|\\beta_1⟧ \\cdot ⟦3|\\Delta \\text{beauty}⟧",
    notes  = list("różnica ocen kursu", "współczynnik przy beauty",
                  "różnica atrakcyjności"),
    colors = c("niebo", "accent", "niebo")
  ),

  lc_p("Te przedziały są jednak zbyt wąskie. Testy i przedziały z regresji
    zakładają ", gloss("niezależność obserwacji"), ", o której mówi wykład
    o jakości danych. Tymczasem 463 kursy prowadziły 94 osoby, a ocena
    atrakcyjności jest jedna na osobę i powtarza się we wszystkich jej
    kursach. Informacji o związku atrakcyjności z oceną jest więc mniej,
    niż sugeruje liczba wierszy. Prawdziwa niepewność jest większa niż
    w tabeli, choć przy p < 0.001 trudno oczekiwać, że związek zniknie."),

  lc_h2("ch7-sec-02", "Czego model nie rozstrzygnie"),

  lc_p("Model nie zastępuje sformułowania pytania. Jego wynik da się
    zinterpretować dzięki temu, co powstało wcześniej: celowi, wiązce ",
    gloss("hipoteza badawcza", "hipotez"), ", alternatywnym wyjaśnieniom
    i opisowi pomiaru z rozdziału 3. Bez nich współczynnik 0.134 byłby
    tylko liczbą."),

  lc_p("Skoro efekt atrakcyjności przetrwał kontrolę, naturalne jest kolejne
    pytanie: czy atrakcyjność powoduje wyższe oceny, czy tylko z nimi
    współwystępuje? ", gloss("dane obserwacyjne", "Dane obserwacyjne"),
    " na to nie odpowiedzą. Model kontroluje tylko zmienne, które są
    w zbiorze. Prowadzący oceniani jako atrakcyjniejsi mogą różnić się
    czymś, czego nie zmierzono, na przykład pewnością siebie albo stylem
    prowadzenia, a to mogłoby tłumaczyć część związku. Rozstrzygnięcie ",
    gloss("przyczynowość", "przyczynowości"), " wymagałoby innego badania,
    w którym ocenę atrakcyjności zmienia się niezależnie od reszty, na
    przykład tych samych nagranych zajęć ocenianych z różnymi zdjęciami
    prowadzącego. To granica, której ten zbiór nie przekroczy, i trzeba
    ją zapisać we wniosku."),

  lc_chapter_next("08", "Wniosek i ograniczenia badania",
    "Składamy wyniki we wniosek i zapisujemy, czego dane nie pozwalają rozstrzygnąć.",
    "ch8")
  )
)
