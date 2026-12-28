library(data.table)
library(ggplot2)
library(xtable)

grades = fread("grades.TXT")
grades = grades[,-1]
colnames(grades) = c("SrOcen", "IQ", "Plec", "Psych")
#Zad1

#a)
# srednia ocena to B- lub B
# mediana prawie pokrywa sie ze srednia wiec mniej wiecej polowa uczniow ma 
# gorsza ocene niz B-, a polowa lepsza niz B
# odchylenie jest o 2 stopnie wiec oceny sa skoncentrowane glownie wokol sredniej
# ogolnie jest to dobry rozklad ocen - wiekszosc ma ocene okolo B moze troche gorsza, moze troche lepsza

# podobnie jest z ocena testu Psych oraz IQ - mediana prawie pokrywa sie ze srednia, 
# odchylenie jest stosunkowo male, kwartyle sa blisko mediany
# czyli wyniki koncentruja sie po srodku

SrOcen_data = grades[, .( srednia = round(mean(SrOcen), 2), 
                          q1 = round(quantile(SrOcen, c(0.25)), 2),
                          mediana = round(median(SrOcen), 2),
                          q2 = round(quantile(SrOcen, c(0.75)), 2),
                          wariancja = round(var(SrOcen), 2),
                          odchylenie = round(sd(SrOcen), 2),
                          CV = round(var(SrOcen) / mean(SrOcen), 2)
                          )]

IQ_data = grades[, .( srednia = round(mean(IQ), 2), 
                          q1 = round(quantile(IQ, c(0.25)), 2),
                          mediana = round(median(IQ), 2),
                          q2 = round(quantile(IQ, c(0.75)), 2),
                          wariancja = round(var(IQ), 2),
                          odchylenie = round(sd(IQ), 2),
                          CV = round(var(IQ) / mean(IQ), 2)
)]

Psych_data = grades[, .( srednia = round(mean(Psych), 2), 
                          q1 = round(quantile(Psych, c(0.25)), 2),
                          mediana = round(median(Psych), 2),
                          q2 = round(quantile(Psych, c(0.75)), 2),
                          wariancja = round(var(Psych), 2),
                          odchylenie = round(sd(Psych), 2),
                          CV = round(var(Psych) / mean(Psych), 2)
)]

#b)
ggplot(grades, 
       aes(x = SrOcen)) +
  geom_histogram(binwidth = 1, fill = "lightblue") +
  xlab("Srednia ocena") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = IQ)) +
  geom_histogram(binwidth = 5, fill = "lightblue") +
  xlab("IQ") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = Psych)) +
  geom_histogram(binwidth = 5, fill = "lightblue") +
  xlab("Wynik testu psychologicznego") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = SrOcen)) +
  geom_boxplot() +
  xlab("Srednia ocena") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = IQ)) +
  geom_boxplot() +
  xlab("IQ") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = Psych)) +
  geom_boxplot() +
  xlab("Wynik testu psychologicznego") +
  ylab("Liczba osob")

#c)
SrOcen_bygender = grades[, .( srednia = round(mean(SrOcen), 2), 
                          q1 = round(quantile(SrOcen, c(0.25)), 2),
                          mediana = round(median(SrOcen), 2),
                          q2 = round(quantile(SrOcen, c(0.75)), 2),
                          wariancja = round(var(SrOcen), 2),
                          odchylenie = round(sd(SrOcen), 2),
                          CV = round(var(SrOcen) / mean(SrOcen), 2)
), Plec]

IQ_bygender = grades[, .( srednia = round(mean(IQ), 2), 
                      q1 = round(quantile(IQ, c(0.25)), 2),
                      mediana = round(median(IQ), 2),
                      q2 = round(quantile(IQ, c(0.75)), 2),
                      wariancja = round(var(IQ), 2),
                      odchylenie = round(sd(IQ), 2),
                      CV = round(var(IQ) / mean(IQ), 2)
), Plec]

Psych_bygender = grades[, .( srednia = round(mean(Psych), 2), 
                         q1 = round(quantile(Psych, c(0.25)), 2),
                         mediana = round(median(Psych), 2),
                         q2 = round(quantile(Psych, c(0.75)), 2),
                         wariancja = round(var(Psych), 2),
                         odchylenie = round(sd(Psych), 2),
                         CV = round(var(Psych) / mean(Psych), 2)
),Plec]

ggplot(grades, 
       aes(x = SrOcen, fill = Plec)) +
  geom_histogram(binwidth = 2, color = "black") +
  xlab("Srednia ocena") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = IQ, fill = Plec)) +
  geom_histogram(binwidth = 5, color = "black") +
  xlab("IQ") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = Psych, fill = Plec)) +
  geom_histogram(binwidth = 5, color = "black") +
  xlab("Wynik testu psychologicznego") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = SrOcen, fill = Plec)) +
  geom_boxplot() +
  xlab("Srednia ocena") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = IQ, fill = Plec)) +
  geom_boxplot() +
  xlab("IQ") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = Psych, fill = Plec)) +
  geom_boxplot() +
  xlab("Wynik testu psychologicznego") +
  ylab("Liczba osob")

#d)
#za duzo klas = niskie slupki, wykres splaszczony
#za malo klas = wykres nic nie ilustruje nie widac rozlozenia danych
#dobra szerokoscia kolumn wydaje sie byc liczba blisko odchylenia standardowego, poniewaz jest to miara rozproszenia danych

ggplot(grades, 
       aes(x = IQ)) +
  geom_histogram(binwidth = 1, fill = "lightblue", color = "navy") +
  xlab("IQ") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = IQ)) +
  geom_histogram(binwidth = 5, fill = "lightblue", color = "navy") +
  xlab("IQ") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = IQ)) +
  geom_histogram(binwidth = 15, fill = "lightblue", color = "navy") +
  xlab("IQ") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = IQ)) +
  geom_histogram(binwidth = 30, fill = "lightblue", color = "navy") +
  xlab("IQ") +
  ylab("Liczba osob")

ggplot(grades, 
       aes(x = IQ)) +
  geom_histogram(binwidth = 60, fill = "lightblue", color = "navy") +
  xlab("IQ") +
  ylab("Liczba osob")







