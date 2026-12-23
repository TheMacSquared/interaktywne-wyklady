# ============================================================================
# PROJEKT O SCHRONISKU: dane i ryciny (zbiór wymyślony)
# ============================================================================

# Podgląd zbioru: wymyślony rejestr schroniska, 21 kolumn, kilka wierszy.
sch_preview <- data.frame(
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

sch_preview_cols <- list(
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
sch_dictionary <- data.frame(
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
sch_outcome_rows <- data.frame(
  id_psa           = c("P0187", "P0344", "P0251", "P0298"),
  wynik            = c("adopcja", "powrót do właściciela", "w schronisku", "adopcja"),
  dni_w_schronisku = c(18, 3, 301, 142),
  co_oznacza       = c("czas do adopcji", "czas, po którym zgłosił się właściciel",
                       "czas do 31 grudnia; adopcja nastąpi później albo wcale", "czas do adopcji"),
  stringsAsFactors = FALSE
)

sch_karta <- function() pg_karta(c(
      temat        = "Jakie cechy psa i jego ogłoszenia współwystępują z czasem oczekiwania na adopcję w schronisku.",
      zrodlo       = "Zanonimizowany rejestr schroniska za 2023 rok, udostępniony grupie przez schronisko (zbiór wymyślony na potrzeby wykładu); zgoda na wykorzystanie i data przekazania do wpisania.",
      jednostka    = "Pies przyjęty do schroniska w 2023 roku (ok. 1200 psów); czas do adopcji dla psów adoptowanych.",
      zmienne      = "Wszystkie 21 kolumn opisane w słowniku zmiennych zespołu. Zmienna zależna: czas do adopcji w dniach (ilościowa) i wynik pobytu (jakościowa, 3 kategorie). Predyktory: wiek, wielkość, umaszczenie, stan zdrowia, ocena zachowania, liczba zdjęć, długość opisu. Zmienne kontrolne: powód przyjęcia, miesiąc przyjęcia, wiek i wielkość. Opis próby: płeć, typ rasy, kastracja, czip.",
      pytania      = "1. Czy starsze psy czekają na adopcję dłużej? 2. Czy duże psy czekają dłużej niż małe, także przy podobnym wieku? 3. Czy psy o czarnym umaszczeniu czekają dłużej niż jasne? 4. Czy psy wymagające leczenia czekają na adopcję dłużej? 5. Czy wyższa ocena zachowania wiąże się z krótszym czekaniem? 6. Czy ogłoszenia z większą liczbą zdjęć i dłuższym opisem wiążą się z szybszą adopcją? 7. Czy psy oddane przez właścicieli różnią się czasem oczekiwania od znalezionych?",
      hipotezy     = "H1: starsze psy czekają na adopcję dłużej. H2: duże psy czekają dłużej niż małe w tej samej grupie wieku. H3: czas oczekiwania psów czarnych różni się od czasu psów jasnych. H4: psy wymagające leczenia czekają na adopcję dłużej niż psy zdrowe. H5: wyższa ocena zachowania współwystępuje z krótszym czekaniem. H6: więcej zdjęć w ogłoszeniu współwystępuje z krótszym czekaniem, także przy podobnym wieku i wielkości.",
      plan         = "H1, H5: związek dwóch zmiennych ilościowych (wiek, ocena zachowania i czas do adopcji), wykres rozrzutu. H2, H3: różnica między grupami psów (wielkość, umaszczenie) w tych samych grupach wieku, wykresy pudełkowe. H4: różnica w czasie do adopcji według stanu zdrowia, wykres pudełkowy. H6: związek liczby zdjęć z czasem do adopcji, osobno dla psów w podobnym wieku i o podobnej wielkości. Pytanie 7: różnica według powodu przyjęcia.",
      ograniczenia = "Jedno schronisko i jeden rok; wiek szacowany; ocena zachowania od jednej osoby; liczba zdjęć mogła rosnąć, gdy pies czekał długo."
), label = "Karta projektu: adopcje w schronisku")

sch_fig_preview <- function(label) figure_panel(label = label,
  title = "Rejestr schroniska, wszystkie kolumny i kilka wierszy",
  lc_table(sch_preview, cols = sch_preview_cols, scroll = TRUE, sticky_first = TRUE,
           label = "Podgląd rejestru schroniska")
)

sch_fig_dict <- function(label) figure_panel(label = label,
  title = "Zmienne w rejestrze i ich rola w projekcie",
  lc_table(sch_dictionary,
    cols = list(
      lc_col("grupa", "Grupa", "row"),
      lc_col("kolumny", "Kolumny", "text"),
      lc_col("opis", "Co opisują", "text"),
      lc_col("rola", "Rola w projekcie", "text")
    ),
    narrow = "cards", prose = TRUE, label = "Słownik zmiennych"
  )
)

sch_fig_outcome <- function(label) figure_panel(label = label,
  title = "Ta sama kolumna, różne znaczenia",
  lc_table(sch_outcome_rows,
    cols = list(
      lc_col("id_psa", "id_psa", "row"),
      lc_col("wynik", "wynik", "text"),
      lc_col("dni_w_schronisku", "dni_w_schronisku"),
      lc_col("co_oznacza", "Co oznacza liczba dni", "text")
    ),
    label = "Znaczenie liczby dni w schronisku"
  )
)

# --- Pomysł zespołu ----------------------------------------------------------------

# Prosty pies z boku; base = linia ziemi, h = wysokość.
.sch_dog <- function(x, base, h, cls = "") {
  w <- h * 1.05
  paste0(
    sprintf('<path class="sch-tail" d="M%.1f %.1fq%.1f %.1f %.1f %.1f"/>', x - w * 0.48, base - h * 0.60, -h * 0.16, -h * 0.06, -h * 0.14, -h * 0.28),
    paste(sprintf('<rect class="pgw-body %s" x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="%.1f"/>', cls,
      x + c(-0.44, -0.26, 0.14, 0.32) * w, base - h * 0.42, h * 0.11, h * 0.42, h * 0.05), collapse = ""),
    sprintf('<rect class="pgw-body %s" x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="%.1f"/>', cls, x - w * 0.5, base - h * 0.70, w, h * 0.38, h * 0.18),
    sprintf('<circle class="pgw-body %s" cx="%.1f" cy="%.1f" r="%.1f"/>', cls, x + w * 0.52, base - h * 0.78, h * 0.20),
    sprintf('<rect class="pgw-body %s" x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="%.1f"/>', cls, x + w * 0.58, base - h * 0.80, h * 0.27, h * 0.16, h * 0.07),
    sprintf('<ellipse class="sch-ear" cx="%.1f" cy="%.1f" rx="%.1f" ry="%.1f"/>', x + w * 0.42, base - h * 0.76, h * 0.07, h * 0.16),
    sprintf('<circle class="pgw-eye" cx="%.1f" cy="%.1f" r="%.1f"/>', x + w * 0.56, base - h * 0.83, h * 0.03)
  )
}

sch_fig_question <- function(label) figure_panel(label = label, width_mode = "text",
  title = "Pierwsze pytanie zespołu",
  .sv_wrap_w("Zespół patrzy na trzy psy różnej wielkości i pyta, dlaczego jedne czekają na dom dłużej",
    .sv_group(c(60, 88, 116)),
    '<rect class="pg-sv-bub" x="22" y="22" width="236" height="30" rx="15"/>',
    .sv_text(140, 42, "Dlaczego jedne czekają dłużej?"),
    .sch_dog(225, 132, 34), .sch_dog(305, 132, 48), .sch_dog(400, 132, 64, "is-hi"),
    .sv_text(228, 152, "9 dni"), .sv_text(309, 152, "18 dni"), .sv_text(405, 152, "96 dni"))
)

# --- Kłopot z danymi: znaczenie kolumny (wspólny dla obu układów) ---------------------

sch_problem <- function(k) tagList(
  lc_p("Zespół pyta, od czego zależy, jak długo pies czeka na adopcję.
    Kolumna dni_w_schronisku wygląda na gotową zmienną zależną, ale jej
    znaczenie zależy od kolumny wynik."),
  sch_fig_outcome(ryc(k))
)

sch_decision <- function() tagList(
  lc_p("Pies odebrany przez właściciela nie czekał na adopcję, tylko na to, aż
    ktoś go odnajdzie. Pies, który 31 grudnia nadal jest w schronisku, będzie
    czekał dłużej, niż mówi tabela. Zespół ustala więc definicję: zmienną
    zależną jest czas do adopcji, liczony dla psów adoptowanych. Psy odebrane
    przez właścicieli opisuje osobno, a psy nadal czekające zostawia
    w zbiorze jako osobną kategorię wyniku."),
  lc_p("Podobnej uwagi wymagają predyktory. Wiek psa oszacował weterynarz,
    a ocena zachowania pochodzi od jednej osoby. Hipoteza mówi o tym, co
    zmienne naprawdę mierzą, a nie o „charakterze psa”.")
)
