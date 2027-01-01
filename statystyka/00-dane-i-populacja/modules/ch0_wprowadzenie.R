# ============================================================================
# CHAPTER 0: Wprowadzenie — historia, pytanie, plan wykładu
# Rysunki i źródła faktów: modules/historia.R. Nazwy rozdziałów w planie są takie
# same jak ich tytuły; po zmianie tytułu popraw plan.
# ============================================================================

ch0_ui <- lecture_chapter(
  id = "ch-wprowadzenie", num = "00", title = "Wprowadzenie",
  content = tagList(

    lc_chapter_hero(
      kicker = "Rozdział 00 · Dane i populacja",
      num    = "00",
      title  = "Wprowadzenie",
      lead   = "Liczba odpowiedzi nie mówi, ile wart jest wynik. Najpierw trzeba
                wiedzieć, kogo zapytaliśmy i o kim chcemy coś powiedzieć."
    ),

    lc_p("Statystyka pozwala powiedzieć coś o wielu ludziach po zapytaniu niewielu.
      Zaczniemy od przypadku, w którym zapytano miliony i to nie wystarczyło."),

    h_digest,

    lc_p("Zadanie, od którego zaczynamy kurs, jest mniejsze, ale podobne. Chcemy
      wiedzieć, jaka część studentów wydziału zdała egzamin, a zapytać możemy
      tylko niektórych. Jeśli o wyborze osób decyduje losowanie, wynik będzie się
      wahał wokół prawdziwej wartości. Jeśli decyduje to, kogo łatwo spotkać albo
      komu chce się odpowiedzieć, nawet bardzo duża grupa da złą odpowiedź."),

    lc_h2("ch0-plan", "Plan wykładu"),

    lc_p("Pytanie o egzamin rozkłada się na pięć mniejszych. Każdy rozdział odpowiada
      na jedno z nich."),

    lc_map_table(
      questions = c(
        "Co opisuje jeden wiersz tabeli, a co jedna kolumna?",
        "O kim chcemy coś powiedzieć, a kogo zbadaliśmy?",
        "Czym liczba z próby różni się od prawdziwej?",
        "Czy taki wynik mógł wyjść przypadkiem?",
        "Kiedy opisujemy dane, a kiedy wnioskujemy o populacji?"),
      chapters = c(
        "Obserwacja i zmienna",
        "Populacja i próba",
        "Parametr i statystyka",
        "Wynik z próby a przypadek",
        "Statystyka opisowa i wnioskowanie statystyczne"),
      tools = c(
        "jednostka obserwacji, liczba obserwacji n",
        "losowanie próby",
        "zmienność próbkowa, obciążenie",
        "porównanie z wynikami zgadywania",
        "mapa całego kursu"),
      caption = "Pięć pytań o jeden egzamin"
    ),

    lc_p("Dwa ostatnie rozdziały dotyczą programu LOS-stat, którego używamy na zajęciach.
      Pokazują, jak dodać do danych nową zmienną, podzielić obserwacje na kategorie
      i wybrać ich część. Przydadzą się przy pierwszych ćwiczeniach na danych."),

    lc_h2("ch0-start", "Od czego zaczynamy"),

    lc_p("To pierwszy wykład, więc nie zakładamy żadnej wiedzy ze statystyki.
      Wystarczy umieć policzyć odsetek i średnią. Pojawi się za to kilka słów,
      które wrócą w każdym następnym wykładzie: obserwacja, zmienna, populacja,
      próba, parametr i statystyka."),

    lc_chapter_next(
      num       = "01",
      title     = "Obserwacja i zmienna",
      lead      = "co opisuje jeden wiersz tabeli, a co jedna kolumna",
      target_id = "ch-obserwacje"
    )
  )
)
