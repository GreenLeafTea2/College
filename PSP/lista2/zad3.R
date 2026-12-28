library(ggplot2)
library(data.table)

set.seed(100)
graphics.off()

income = fread("income.dat")
income = income[,-1]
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
#Zad 3
#a) Ogólnie ludzi jest 55899. Porównajmy średnią zarobków dla prób rozmiarów rosnących rozmiarów
# Czerwona linia to średnia zaarobków z całej populacji, rozmiary prób startują od 100 osób i rosną co 100 do
# 55899 czyli wszystkich ludzi. Jak widać na wykresie w miarę zwiększania rozmiaru próby wartości średnich z prób
# są coraz bliżej próby rzeczywistej średniej średniej. 

mean_by_sample_size = rbindlist(lapply( seq(100, 55899, by = 100), 
                              FUN = function(sample_size)
                              {
                                sample = sample(income[, Zarobki], sample_size, replace = FALSE)
                                list(sample_size = sample_size, sample_mean = round(mean(sample), 3))
                              }
                                ))
ggplot(mean_by_sample_size, 
       aes(x = sample_size, y = sample_mean)) +
  geom_line() +
  geom_hline(yintercept = round(mean(income[, Zarobki]), 3), color = "red") + 
  xlab("rozmiar próby") + 
  ylab("średnia")

#b) Porównamy histogram zarboków całej populacji z histogramami prób rozmiarów 1k/10k/20k/30k/40k/50k/55899
# Ustawiamy histogram na pokazywanie gęstości zamiast liczebności ponieważ interesuje nas kształt wykresu.
# Widzimy że wykresy są bardzo podobne, powierzchownie prawie identyczne dla każdego rozmiaru próbki.

pop_by_sample_size = rbindlist(lapply( c(1000, 10000, 20000, 30000, 40000, 50000, 55899),
                             FUN = function(sample_size)
                             {
                               sample = sample(income[, Zarobki/1000], sample_size, replace = FALSE)
                               list(sample_size = sample_size, sample = sample)
                             }
))

ggplot(pop_by_sample_size, 
       aes(x = sample)) +
  geom_histogram(aes(y = after_stat(density)), fill = "blue", color = "navy") +
  facet_wrap(~sample_size)

#c) Teraz porównajmy różnice w średnich różnych próbek dla wybranych rozmiarów prób.
# Poniżej są informacje na temat prób rozmiaróœ 10k/20k/30k/40k/50k. Dla każdego rozmiaru sprawdzamy średnie 9 różnych próbek.
# Czerwona linia to średnia zarobków dla całej populacji, zielone linie to średnia +- odchylenie standardowe podzielone przez peirwiastek rozmiaru próbki.
# Z histogramów wyglądałoby na to że dla większych rozmiarów próbek wahanie danych(odchylenie std) jest mniejsze.
# Poza tym jak widac same wykresy są dosyć podobne, z największą kolumną zawierającą średnią całej populacji.
# Kolumny mają mniejsze wysokości im dalej od czerwonej linii i ich wysokości stosunkowo szybko spadają więc na ogół 
# średnie próbek są blisko średniej populacji.

means_by_sample_size = lapply( seq(10000, 50000, 10000), 
                               FUN = function(samples_size)
                               {
                                 samples_means = sapply(1:1000,
                                        FUN = function(samples_size)
                                          {
                                            one_sample = sample(income[, Zarobki], samples_size, replace = FALSE)
                                            round(mean(one_sample), 3)
                                          })
                                 list(samples_size = samples_size, samples_means = samples_means)
                               }
)
for (i in 1:5){
  samples_size = means_by_sample_size[[i]][[1]]
  print(
ggplot(rbindlist(means_by_sample_size[i]), 
       aes(x = samples_means)) +
  geom_histogram(fill = "cyan", color = "blue") + 
  geom_vline(xintercept = mean(income[, Zarobki]), color = "red", size = 1) + 
  geom_vline(xintercept = mean(income[, Zarobki]) + sd(income[, Zarobki])/sqrt(samples_size), color = "green", size = 0.5) + 
  geom_vline(xintercept = mean(income[, Zarobki]) - sd(income[, Zarobki])/sqrt(samples_size), color = "green", size = 0.5) + 
  facet_wrap(~samples_size)
)
}