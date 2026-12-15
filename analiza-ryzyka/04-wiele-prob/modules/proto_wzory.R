# PROTOTYPY ZAPISU WZORÓW (2026-12-15) — wzory (4.5) i (4.7) ------------------
# Warianty z analiza-ryzyka/R/proto_wzory_ogolne.R. (4.5): fragmenty n i p
# powtarzają się w dwóch miejscach; (4.7): jeden długi wzór z długimi opisami.

wzg_45 <- wzg_set(
  "E(X)=⟦1|n⟧⟦2|p⟧,\\qquad \\operatorname{Var}(X)=⟦1|n⟧⟦2|p⟧⟦3|(1-p)⟧",
  parts = list(
    list(name = "Liczba prób", short = "liczba niezależnych prób", color = "szalwia", brace = "prób",
         long = "Ile niezależnych prób wykonujemy, np. ile zaworów z partii kontrolujemy."),
    list(name = "Szansa sukcesu", short = "szansa sukcesu w jednej próbie", color = "terakota", brace = "sukces",
         long = "Prawdopodobieństwo sukcesu w pojedynczej próbie, np. że skontrolowany zawór okaże się niesprawny."),
    list(name = "Szansa porażki", short = "szansa porażki w jednej próbie", color = "indygo", brace = "porażka",
         long = "Prawdopodobieństwo porażki w pojedynczej próbie. Iloczyn p(1 − p) jest największy przy p = 0.5, więc rozrzut maleje, gdy p zbliża się do 0 albo do 1.")
  ),
  num = "4.5",
  title = "Ten sam fragment (n, p) występuje w dwóch miejscach; wyróżnienie obejmuje oba.")

wzg_47 <- wzg_set(
  "⟦1|P(\\text{przyjęcia}\\mid p)⟧=P(⟦2|X\\le c⟧)=\\sum_{k=0}^{c}⟦3|{n\\choose k}p^{k}(1-p)^{n-k}⟧",
  parts = list(
    list(name = "Szansa przyjęcia", short = "szansa decyzji „przyjmij” przy jakości p", color = "accent", brace = "szansa przyjęcia",
         long = "Prawdopodobieństwo, że plan przyjmie partię, w której udział niesprawnych zaworów wynosi p. To nie jest szansa trafnej decyzji."),
    list(name = "Reguła planu", short = "najwyżej c niesprawnych w próbce", color = "szalwia", brace = "reguła planu",
         long = "Partię przyjmujemy, gdy wśród n skontrolowanych zaworów jest najwyżej c niesprawnych (c to liczba akceptacji)."),
    list(name = "Składnik sumy", short = "dokładnie k niesprawnych wśród n (wzór 4.3)", color = "terakota", brace = "dokładnie k niesprawnych",
         long = "Prawdopodobieństwo, że w próbce n zaworów jest dokładnie k niesprawnych (wzór 4.3); sumujemy je dla k = 0, 1, …, c.")
  ),
  num = "4.7",
  title = "Jeden długi wzór z dłuższymi opisami. Obecny zapis ze strzałkami stoi powyżej.")
