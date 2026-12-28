library(data.table)
library(ggplot2)

income = fread("income.dat")
income = income[, -1]
colnames(income) = c("Wiek", "Wyksztalcenie", "Plec", "Zarobki", "Sektor")
income = income[, .(Wiek, 
                    Wyksztalcenie = ifelse(Wyksztalcenie == 1, "podstawowe", 
                                           ifelse(Wyksztalcenie == 2, "niepelne srednie", 
                                           ifelse(Wyksztalcenie == 3, "srednie", 
                                           ifelse(Wyksztalcenie == 4, "niepelne wyzsze", 
                                           ifelse(Wyksztalcenie == 5, "licencjat", "magisterium"))))
                                           ), 
                    Plec = ifelse(Plec == 1, "M", "K"), Zarobki, 
                    Sektor = ifelse(Sektor == 5, "prywatny", ifelse(Sektor == 6, "publiczny", "samozatrudnienie"))
                    )]
#a) podstawowe statystyki
# ujemne zarobki najpewniej oznaczaja ze dana osoba zarabia mniej niz placi rocznie podatkow
# srednie zarobki to okolo 38 tys dolarow
# polowa ludzi zarabia miedzy 17 tys a 46 tys rocznie
# 25% zarabia mniej niz 17 tys
# 25% zarabia wiecej niz 46 tys
# wiekszosc zarobkow koncentruje sie w w przedziale mniej wiecej od 0 do 100 
# ludzie o wysokich zarobkach(powyzesz trzeciego kwartyla) zarabiaja zazwyczaj od 100 tys do 300 tys rocznie
# zarobki wysokie (100 - 300 tys) sa rozlozone dosyc jednostajnie
# jest stosunkowo duzo ludzi zarabiajacych ponad 300 tys i ich rozklad jest plus minus jednostajny
# ale jest ich mniej niz ludzi zarabiajacych od 100 tys do 300 tys
# bardzo wysokich zarobkow jest mniej im wyzszych zarobki i ich rozklad jest niejednostajny
# najwyzszy slupek zawiera srednie zarobki i tutaj koncentruje sie najwieksza grupa ludzi

zarobki = income[, .(Sr = round(mean(Zarobki), 2), 
                     Q1 = round(quantile(Zarobki, 0.25), 2),
                     Mediana = round(quantile(Zarobki, 0.5), 2),
                     Q3 = round(quantile(Zarobki, 0.75), 2),
                     Wariacja = round(var(Zarobki), 2),
                     Odchylenie = round(sd(Zarobki), 2),
                     CV = round(var(Zarobki) / mean(Zarobki), 2)
                     )]
ggplot(income[, .(Zarobki = Zarobki / 1000)], 
       aes(x = Zarobki)) +
       geom_histogram(binwidth = 36, fill = "blue", color = "navy") +
       scale_x_continuous(breaks = seq(0, 500, 50)) +
       xlab("Zarobki w tys. dolarow") +
       ylab("Liczba osob")

ggplot(income[, .(Zarobki = Zarobki / 1000)], 
       aes(x = Zarobki)) +
  geom_boxplot(fill = "blue", color = "navy") +
  xlab("Zarobki w tys. dolarow") +
  ylab("Liczba osob")

#b)
# srednie zarobki rosna wraz z wyksztalceniem
# w kolumnie z przecietnymi zarobkami dominuje srednie, niepelne wyzsze wyksztalcenie, w mniejszym stopniu licencjat i inne wyzsze
# najnizsze zarobki maja zazwyczaj srednie, niepelne wyzsze wyksztalcenie(byc moze czesc to osoby studiujace majace tymczasowe prace lub staze)
# w mniejszym stopniu niepelne srednie oraz licencjackie
# niskie ilosci osob o niskim wyksztalceniu w kolumnie z niskimi zarobkami moga wynikac z malych ilosci osob o takim wyksztalceniu
# wsrod bogatych osob dominuja magistrzy
# magistrzy maja tez duza czesc ludzi pomiedzy mediana a trzecim kwartylem 
# roznice w najwyzszych a najnizszych zarobkach magistrow sa duze
# w przypadku ludzi z niskim wyksztalceniem(do sredniego wlacznie) jest niewiele ludzi o zarobach przekraczajacych 100 tys

zarobki_byWyksztalcenie = income[, .(Sr = round(mean(Zarobki), 2), 
                     Q1 = round(quantile(Zarobki, 0.25), 2),
                     Mediana = round(quantile(Zarobki, 0.5), 2),
                     Q3 = round(quantile(Zarobki, 0.75), 2),
                     Wariacja = round(var(Zarobki), 2),
                     Odchylenie = round(sd(Zarobki), 2),
                     CV = round(var(Zarobki) / mean(Zarobki), 2)
), by = Wyksztalcenie]

ggplot(income[, .(Zarobki = Zarobki / 1000, Wyksztalcenie)], 
       aes(x = Zarobki, fill = Wyksztalcenie)) +
  geom_histogram(binwidth = 36, color = "navy") +
  scale_x_continuous(breaks = seq(0, 500, 50)) +
  xlab("Zarobki w tys. dolarow") +
  ylab("Liczba osob")

ggplot(income[, .(Zarobki = Zarobki / 1000, Wyksztalcenie)], 
       aes(x = Zarobki, fill = Wyksztalcenie)) +
  geom_boxplot(color = "navy") +
  xlab("Zarobki w tys. dolarow") +
  ylab("Liczba osob")
#c) Kobiety zarabialy na ogol mniej w USA w 2000.
# Srednie zarobki kobiet oraz kwartyle byly o wiele nizsze niz te mezczyzn
# W dodatku wsrod najwyzszych zarobkow (powyzej 50 tys) dominuja mezczyzni, szczegolnie
# od zarobkow 125 tys wzwyz
# patrzac na boxplot widac tez ze pierwszy kwartyl mezczyzn pokrywa sie prawie z mediana kobiet
# czyli 75% mezczyzn zarabia wiecej niz 50% kobiet
# Dokladna analiza wymaga jednak dodadtkowych danych - kobiety zarabiaja mniej ale nalezy takze sprawdzic 
# na jakich stanowiskach pracuja mezczyzni i kobiety - byc moze kobieta na tym samym stanowisku zarabia mniej niz mezczyzna
# byc moze rzeczywiste liczby wygladaja inaczej jesli porownamy zarobki na tych samych stanowiskach 

zarobki_byPlec = income[, .(Sr = round(mean(Zarobki), 2), 
                                     Q1 = round(quantile(Zarobki, 0.25), 2),
                                     Mediana = round(quantile(Zarobki, 0.5), 2),
                                     Q3 = round(quantile(Zarobki, 0.75), 2),
                                     Wariacja = round(var(Zarobki), 2),
                                     Odchylenie = round(sd(Zarobki), 2),
                                     CV = round(var(Zarobki) / mean(Zarobki), 2)
), by = Plec]

ggplot(income[, .(Zarobki = Zarobki / 1000, Plec)], 
       aes(x = Zarobki, fill = Plec)) +
  geom_histogram(binwidth = 36, color = "navy") +
  scale_x_continuous(breaks = seq(0, 500, 50)) +
  xlab("Zarobki w tys. dolarow") +
  ylab("Liczba osob")

ggplot(income[, .(Zarobki = Zarobki / 1000, Plec)], 
       aes(x = Zarobki, fill = Plec)) +
  geom_boxplot(color = "navy") +
  xlab("Zarobki w tys. dolarow") +
  ylab("Liczba osob")

#d) 
# przecietny mieszkaniec usa zalezy od wieku i wyksztalcenia
# za przecietnego mieszkanca przyjmuje osobe w wieku 30 - 50 jako ze to jest najliczniejsza grupa (ponad polowa)
# dodatkowo za wyksztalcenie przecietnego mieszkacna przyjmuje srednie, niepelne wyzsze, licencjackie jako ze te dominuja w tej grupie

ggplot(income[, .(Wyksztalcenie, Wiek)], 
       aes(x = Wiek)) +
       geom_boxplot(color = "navy")
       xlab("Wiek") +
       ylab("Populacja")
       
byWyksztalcenie = income[Wiek <= 50 & Wiek >= 30, .(Liczba_osob = .N),by = Wyksztalcenie]
       
average = income[Wiek >= 30 & Wiek <= 50 & 
                   (Wyksztalcenie == "srednie" | Wyksztalcenie == "niepelne wyzsze" | Wyksztalcenie == "licencjat"), ]
mean( average[[4]] ) # zarobki przecietnego mieszkanca