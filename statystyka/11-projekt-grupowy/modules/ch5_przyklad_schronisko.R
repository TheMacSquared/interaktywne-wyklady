# ============================================================================
# Rozdział 5: Przykład A — adopcje psów w schronisku (zbiór wymyślony)
# ============================================================================

# Podgląd zbioru: wymyślony rejestr schroniska, 21 kolumn, kilka wierszy.
ch5_preview <- data.frame(
  id_psa              = c("P0112", "P0187", "P0203", "P0251", "P0298", "P0344", "P0390", "P0415"),
  imie                = c("Burek", "Luna", "Kropka", "Max", "Sara", "Reksio", "Mela", "Tofik"),
  miesiac_przyjecia   = c(1, 2, 2, 3, 4, 5, 5, 6),
  powod_przyjecia     = c("znaleziony", "oddany przez właściciela", "znaleziony", "interwencja",
                          "znaleziony", "oddany przez właściciela", "znaleziony", "znaleziony"),
  wiek_lata           = c(7, 2, 0.5, 4, 11, 3, 1, 9),
  plec                = c("samiec", "samica", "samica", "samiec", "samica", "samiec", "samica", "samiec"),
  wielkosc            = c("duży", "średni", "mały", "duży", "średni", "duży", "mały", "średni"),
  masa_kg             = c(34.0, 14.5, 4.2, 29.8, 17.1, 38.4, 6.0, 15.2),
  typ_rasy            = c("mieszaniec", "mieszaniec", "mieszaniec", "w typie owczarka", "mieszaniec",
                          "w typie amstaffa", "w typie jamnika", "mieszaniec"),
  umaszczenie         = c("czarne", "jasne", "łaciate", "czarne podpalane", "jasne", "pręgowane", "czarne", "jasne"),
  kastracja           = c("tak", "tak", "nie", "tak", "tak", "nie", "tak", "tak"),
  czip_przy_przyjeciu = c("nie", "tak", "nie", "nie", "tak", "tak", "nie", "nie"),
  stan_zdrowia        = c("wymaga leczenia", "dobry", "dobry", "dobry", "choroba przewlekła", "dobry", "dobry", "wymaga leczenia"),
  ocena_zachowania    = c(4, 5, 4, 2, 5, 3, 5, 4),
  akceptuje_psy       = c("tak", "tak", "tak", "nie", "tak", "nie", "tak", "tak"),
  akceptuje_koty      = c("nie", "tak", "tak", "nie", "tak", "nie", "tak", "nie"),
  liczba_zdjec        = c(2, 6, 5, 1, 3, 2, 7, 3),
  dlugosc_opisu_slow  = c(45, 160, 120, 30, 90, 55, 140, 70),
  wynik               = c("adopcja", "adopcja", "adopcja", "w schronisku", "adopcja",
                          "powrót do właściciela", "adopcja", "w schronisku"),
  dni_w_schronisku    = c(96, 18, 9, 301, 142, 3, 11, 205),
  liczba_spacerow_wolontariuszy = c(14, 4, 2, 31, 22, 0, 3, 28),
  stringsAsFactors = FALSE
)

ch5_preview_cols <- list(
  lc_col("id_psa", "id_psa", "row"),
  lc_col("imie", "imie", "text"),
  lc_col("miesiac_przyjecia", "miesiac_przyjecia"),
  lc_col("powod_przyjecia", "powod_przyjecia", "text"),
  lc_col("wiek_lata", "wiek_lata", digits = 1),
  lc_col("plec", "plec", "text"),
  lc_col("wielkosc", "wielkosc", "text"),
  lc_col("masa_kg", "masa_kg", digits = 1),
  lc_col("typ_rasy", "typ_rasy", "text"),
  lc_col("umaszczenie", "umaszczenie", "text"),
  lc_col("kastracja", "kastracja", "text"),
  lc_col("czip_przy_przyjeciu", "czip_przy_przyjeciu", "text"),
  lc_col("stan_zdrowia", "stan_zdrowia", "text"),
  lc_col("ocena_zachowania", "ocena_zachowania"),
  lc_col("akceptuje_psy", "akceptuje_psy", "text"),
  lc_col("akceptuje_koty", "akceptuje_koty", "text"),
  lc_col("liczba_zdjec", "liczba_zdjec"),
  lc_col("dlugosc_opisu_slow", "dlugosc_opisu_slow"),
  lc_col("wynik", "wynik", "text"),
  lc_col("dni_w_schronisku", "dni_w_schronisku"),
  lc_col("liczba_spacerow_wolontariuszy", "liczba_spacerow_wolontariuszy")
)

# Słownik zmiennych: rola w projekcie.
ch5_dictionary <- data.frame(
  grupa = c("Identyfikacja", "Przyjęcie", "Cechy psa", "Zdrowie i zachowanie",
            "Ogłoszenie i opieka", "Wynik pobytu"),
  kolumny = c(
    "id_psa, imie",
    "miesiac_przyjecia, powod_przyjecia, czip_przy_przyjeciu",
    "wiek_lata, plec, wielkosc, masa_kg, typ_rasy, umaszczenie, kastracja",
    "stan_zdrowia, ocena_zachowania, akceptuje_psy, akceptuje_koty",
    "liczba_zdjec, dlugosc_opisu_slow, liczba_spacerow_wolontariuszy",
    "wynik, dni_w_schronisku"
  ),
  opis = c(
    "Numer w rejestrze i imię nadane w schronisku.",
    "Miesiąc przyjęcia w 2023 roku, powód (znaleziony, oddany przez właściciela, interwencja), czy pies miał czip.",
    "Wiek oszacowany przez weterynarza, płeć, wielkość w trzech kategoriach, masa, typ rasy, umaszczenie, kastracja.",
    "Stan zdrowia przy przyjęciu, ocena zachowania przez behawiorystę (1–5), stosunek do innych psów i kotów.",
    "Liczba zdjęć i długość opisu w ogłoszeniu adopcyjnym, liczba spacerów z wolontariuszami.",
    "Jak zakończył się pobyt (adopcja, powrót do właściciela, nadal w schronisku 31 grudnia) i ile trwał."
  ),
  rola = c(
    "Sprawdzenie, czy każdy pies występuje raz.",
    "Zmienne kontrolne; powód przyjęcia odróżnia psy, które mają właściciela.",
    "Predyktory (H1–H4).",
    "Predyktory (H5) i zmienne kontrolne.",
    "Predyktory (H6); pytania o pracę schroniska.",
    "Zmienna zależna, po ustaleniu jej definicji."
  ),
  stringsAsFactors = FALSE
)

# Ilustracja: cztery psy, cztery znaczenia „dni w schronisku”.
ch5_outcome_rows <- data.frame(
  id_psa           = c("P0187", "P0344", "P0251", "P0298"),
  wynik            = c("adopcja", "powrót do właściciela", "w schronisku", "adopcja"),
  dni_w_schronisku = c(18, 3, 301, 142),
  co_oznacza       = c("czas do adopcji", "czas, po którym zgłosił się właściciel",
                       "czas do 31 grudnia; adopcja nastąpi później albo wcale", "czas do adopcji"),
  stringsAsFactors = FALSE
)

ch5_ui <- lecture_chapter(id = "ch5", num = "5", title = "Przykład A: adopcje w schronisku", content = tagList(
  lc_chapter_hero(
    kicker = "Rozdział 05 · Przykład A · Adopcje psów w schronisku",
    num    = "05",
    title  = "Słownik zmiennych i definicja zmiennej zależnej",
    lead   = "Zanim powstaną hipotezy, grupa porządkuje zmienne w słowniku
              i ustala, co dokładnie mierzy zmienna zależna. W rejestrze
              schroniska ta sama kolumna z liczbą dni oznacza co innego dla
              psa adoptowanego, odebranego przez właściciela i takiego, który
              wciąż czeka."
  ),

  lc_h2("ch5-sec-01", "Pomysł grupy i zbiór"),

  lc_p("Ten i następny przykład są wymyślone: zbiory, wartości i schronisko
    nie istnieją. Pokazują, jak może wyglądać pierwsza część projektu,
    a nie skąd wziąć dane. W waszym projekcie dane muszą pochodzić
    z prawdziwego, opisanego źródła."),

  lc_p("Dwie osoby z grupy są wolontariuszami w schronisku dla psów.
    Widzą, że niektóre psy znajdują dom po kilku dniach, a inne czekają
    miesiącami, i chcą sprawdzić, od czego to zależy. Schronisko udostępnia
    grupie zanonimizowany rejestr psów przyjętych w 2023 roku: około
    1200 wierszy i 21 kolumn."),

  figure_panel(
    label = "Ryc. 5.1",
    title = "Podgląd zbioru: wszystkie kolumny, kilka wierszy",
    lc_table(ch5_preview, cols = ch5_preview_cols, scroll = TRUE, sticky_first = TRUE,
             label = "Podgląd rejestru schroniska")
  ),

  lc_p("Jeden wiersz niesie dwadzieścia jeden informacji i każda z nich może
    się w projekcie przydać. Zanim grupa wybierze hipotezy, porządkuje
    kolumny w słowniku zmiennych i zapisuje, do czego każda grupa kolumn
    może posłużyć."),

  figure_panel(
    label = "Ryc. 5.2",
    title = "Słownik zmiennych i ich rola w projekcie",
    lc_table(
      ch5_dictionary,
      cols = list(
        lc_col("grupa", "Grupa", "row"),
        lc_col("kolumny", "Kolumny", "text"),
        lc_col("opis", "Co opisują", "text"),
        lc_col("rola", "Rola w projekcie", "text")
      ),
      narrow = "cards", prose = TRUE, label = "Słownik zmiennych"
    )
  ),

  lc_p("Zmienne, które nie trafią do żadnej hipotezy, nie są zbędne. Służą
    do opisu próby (ile psów, w jakim wieku, z jakich powodów przyjętych),
    jako zmienne kontrolne przy sprawdzaniu alternatywnych wyjaśnień i jako
    materiał na pytania, które pojawią się w trakcie analizy."),

  lc_h2("ch5-sec-02", "Co mierzy zmienna zależna"),

  lc_p("Robocze pytanie grupy brzmi: „od czego zależy, jak długo pies czeka
    na adopcję?”. Kolumna dni_w_schronisku wygląda na gotową zmienną
    zależną, ale jej znaczenie zależy od kolumny wynik."),

  figure_panel(
    label = "Ryc. 5.3",
    title = "Ta sama kolumna, różne znaczenia",
    lc_table(
      ch5_outcome_rows,
      cols = list(
        lc_col("id_psa", "id_psa", "row"),
        lc_col("wynik", "wynik", "text"),
        lc_col("dni_w_schronisku", "dni_w_schronisku"),
        lc_col("co_oznacza", "Co oznacza liczba dni", "text")
      ),
      label = "Znaczenie liczby dni w schronisku"
    )
  ),

  lc_p("Pies odebrany przez właściciela nie czekał na adopcję, tylko na to,
    aż ktoś go odnajdzie; to inne zjawisko. Pies, który 31 grudnia nadal
    jest w schronisku, będzie czekał dłużej, niż mówi tabela. Grupa
    ustala więc definicję: zmienną zależną jest czas do adopcji, liczony
    dla psów adoptowanych. Psy odebrane przez właścicieli opisuje osobno, a psy
    nadal czekające zostawia w zbiorze jako osobną kategorię wyniku."),

  lc_warn("Pułapka",
    "Psy, które pod koniec roku nadal są w schronisku, to często te, które
     najtrudniej znajdują dom. Jeśli grupa po prostu je pominie, średni
     czas do adopcji wyjdzie krótszy, a różnice między psami młodymi
     i starymi mniejsze, niż są naprawdę. To ograniczenie trzeba zapisać
     w karcie i uwzględnić w interpretacji."
  ),

  lc_p("Podobnej uwagi wymagają predyktory. Wiek psa w rejestrze jest
    oszacowany przez weterynarza, a ocena zachowania pochodzi od jednej
    osoby. Hipoteza mówi o tym, co zmienne naprawdę mierzą: o wieku
    oszacowanym przy przyjęciu i o ocenie behawiorysty, a nie
    o „charakterze psa”."),

  lc_h2("ch5-sec-03", "Karta projektu"),

  lc_p("Po ustaleniu definicji grupa wypełnia kartę. Przy kilku hipotezach
    pojawia się to samo alternatywne wyjaśnienie: wielkość i wiek psa.
    Duże psy są w schronisku częściej starsze, więc różnica między psami
    dużymi i małymi może być w części różnicą wieku."),

  figure_panel(
    label = "Ryc. 5.4",
    title = "Karta projektu: adopcje w schronisku",
    pg_karta(c(
      temat        = "Jakie cechy psa i jego ogłoszenia współwystępują z czasem oczekiwania na adopcję w schronisku.",
      zrodlo       = "Zanonimizowany rejestr schroniska za 2023 rok, udostępniony grupie przez schronisko (zbiór wymyślony na potrzeby wykładu); zgoda na wykorzystanie i data przekazania do wpisania.",
      jednostka    = "Pies przyjęty do schroniska w 2023 roku (ok. 1200 psów); czas do adopcji dla psów adoptowanych.",
      zmienne      = "Wszystkie 21 kolumn opisane w słowniku zmiennych (Ryc. 5.2). Zmienna zależna: czas do adopcji w dniach (ilościowa) i wynik pobytu (jakościowa, 3 kategorie). Predyktory: wiek, wielkość, umaszczenie, stan zdrowia, ocena zachowania, liczba zdjęć, długość opisu. Zmienne kontrolne: powód przyjęcia, miesiąc przyjęcia, wiek i wielkość. Opis próby: płeć, typ rasy, kastracja, czip.",
      pytania      = "1. Czy starsze psy czekają na adopcję dłużej? 2. Czy duże psy czekają dłużej niż małe, także przy podobnym wieku? 3. Czy psy o czarnym umaszczeniu czekają dłużej niż jasne? 4. Czy psy wymagające leczenia rzadziej znajdują dom do końca roku? 5. Czy wyższa ocena zachowania wiąże się z krótszym czekaniem? 6. Czy ogłoszenia z większą liczbą zdjęć i dłuższym opisem wiążą się z szybszą adopcją? 7. Czy psy oddane przez właścicieli różnią się czasem oczekiwania od znalezionych?",
      hipotezy     = "H1: starsze psy czekają na adopcję dłużej. H2: duże psy czekają dłużej niż małe w tej samej grupie wieku. H3: czas oczekiwania psów czarnych różni się od czasu psów jasnych. H4: psy wymagające leczenia częściej są nadal w schronisku 31 grudnia. H5: wyższa ocena zachowania współwystępuje z krótszym czekaniem. H6: więcej zdjęć w ogłoszeniu współwystępuje z krótszym czekaniem, także przy podobnym wieku i wielkości.",
      plan         = "H1, H5: wykres rozrzutu, korelacja Spearmana. H2, H3: wykresy pudełkowe, test Manna-Whitneya, porównania w grupach wieku. H4: tabela krzyżowa, test chi-kwadrat. H6: regresja z wiekiem i wielkością jako zmiennymi kontrolnymi. Pytanie 7: wykres pudełkowy według powodu przyjęcia.",
      ograniczenia = "Jedno schronisko i jeden rok; psy nadal czekające pod koniec roku nie mają pełnego czasu do adopcji; wiek szacowany; ocena zachowania od jednej osoby; liczba zdjęć mogła rosnąć, gdy pies czekał długo."
    ), label = "Karta projektu: adopcje w schronisku")
  ),

  lc_more("Dlaczego ostatnie ograniczenie dotyczy liczby zdjęć",
    lc_p("Związek może biec w obie strony. Ogłoszenie z wieloma zdjęciami
      może przyspieszać adopcję, ale też wolontariusze mogą dodawać zdjęcia
      psom, które czekają długo. Wtedy więcej zdjęć współwystępowałoby
      z dłuższym czekaniem, choć zdjęcia nie szkodzą. Dane z jednej chwili
      nie rozstrzygną, co było pierwsze; grupa zapisuje to w ograniczeniach
      i formułuje hipotezę ostrożnie.")
  ),

  lc_chapter_next("06", "Łączenie tabel, klucz i jednostka obserwacji",
    "Drugi przykład: projekt, w którym zbiór powstaje z dwóch tabel.",
    "ch6")
))
