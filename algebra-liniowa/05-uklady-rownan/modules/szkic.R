# Szkic rozdziałów: sytuacja na start, formalizm, do którego prowadzi, i planowany obraz.
# Gotowy rozdział zastępuje wpis szkicu listą lecture_chapter() (wzorzec: algebra-liniowa/06).

.chapters <- lc_draft_chapters("Układy równań liniowych", list(
  list(title  = "Dwie proste",
       start  = "Dwa warunki naraz: jedno rozwiązanie, żadnego czy nieskończenie wiele?",
       formal = "układ równań, układ oznaczony, sprzeczny, nieoznaczony",
       image  = "Piaskownica: dwie proste"),
  list(title  = "Eliminacja Gaussa",
       start  = "Upraszczamy układ tak, żeby nie zmienić rozwiązań",
       formal = "macierz układu i rozszerzona, operacje na wierszach",
       image  = "Pojęcie: eliminacja krok po kroku"),
  list(title  = "Wektory i kombinacje liniowe",
       start  = "Czy z dwóch mieszanek da się zrobić trzecią?",
       formal = "wektor, kombinacja liniowa, liniowa niezależność",
       image  = "Piaskownica: składanie wektora z dwóch innych"),
  list(title  = "Rząd macierzy",
       start  = "Trzy równania, ale ile z nich mówi coś nowego?",
       formal = "rząd, metody obliczania: schodkowanie i minory",
       image  = "Przykłady: schodkowanie i liczba niezerowych wierszy"),
  list(title  = "Twierdzenie Kroneckera–Capellego",
       start  = "Kiedy wektor wyrazów wolnych leży w zasięgu kolumn?",
       formal = "rz A = rz [A|b], liczba parametrów",
       image  = "Galeria: trzy przypadki z rozdziału 1 opisane rzędem"),
  list(title  = "Fundamentalny układ rozwiązań",
       start  = "Rozwiązań jest nieskończenie wiele, ale wystarczy podać kilka",
       formal = "układ jednorodny, baza rozwiązań, rozwiązanie szczególne plus ogólne jednorodnego",
       image  = "Piaskownica: prosta rozwiązań i jej przesunięcie")
))
