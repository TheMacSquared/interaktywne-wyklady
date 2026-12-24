# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Logika i zbiory", list(
  list(title  = "Zdania i spójniki",
       start  = "Regulamin zaliczenia: „kolokwium i projekt albo egzamin”. Kto zaliczył?",
       formal = "zdanie logiczne, koniunkcja, alternatywa, implikacja, równoważność",
       image  = "Scena: studenci i regulamin; potem tabela wartości"),
  list(title  = "Prawa rachunku zdań",
       start  = "„Nieprawda, że oddał projekt i zdał test”. Co z tego wiadomo?",
       formal = "tautologia, prawa De Morgana, zaprzeczenie implikacji",
       image  = "Piaskownica: dwa zdania, wspólna tabela wartości"),
  list(title  = "Zbiory i działania",
       start  = "Filtry w sklepie internetowym: „lub”, „i”, „bez”",
       formal = "suma, przecięcie, różnica, dopełnienie, prawa rachunku zbiorów",
       image  = "Piaskownica: diagram Venna z zaznaczanymi obszarami"),
  list(title  = "Funkcje zdaniowe i zbiory",
       start  = "Warunek z niewiadomą wybiera elementy, które go spełniają",
       formal = "funkcja zdaniowa, zbiór rozwiązań, spójnik a działanie na zbiorach; kwantyfikatory (dodatek, potrzebny do definicji granicy)",
       image  = "Pojęcie: oś liczbowa, warunek i jego zbiór")
))
