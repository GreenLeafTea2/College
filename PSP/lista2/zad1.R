library(ggplot2)
library(data.table)

set.seed(400)
graphics.off()

#zad1
#a)


#rbind łączy elementy listy wierszami
means_by_sample = rbindlist(lapply( seq(5, 100, by = 5),
                         FUN = function(sample_size)
                           {
                             throw = sample(1:6, sample_size, replace = TRUE);
                             list(sample_size = sample_size, sample_mean = round(mean(throw), 3) )
                           }
                         ))
#b) Jak widzimy dla "dużej" liczby rzutów średnie są zazwyczaj blisko oczekiwanej wartości. 
# W tym przypadku począwszy od pewnej liczby rzutów pomiędzy 25 a 37, średnie mieszczą się pomiędzy 3,0 a 4,25 

ggplot(means_by_sample,
       aes(x = sample_size, y = sample_mean)) +
  geom_point() +
  geom_line() +
  geom_hline(yintercept = (1/6)*sum(1:6),
             color = "red") +
  xlab("sample size") +
  ylab("sample mean")

#c) Obserwujemy sytuację podobną do rzutów kostką. Dla wielu rzutów monetą, 
# średnia n 100- rzutów koncentruje się wokół wartości oczekiwanej(tutaj wynosi ona 50).
# Podobnie jak wczśniej średnie koncentrują się wokół wartości oczekiwanej począwszy od mniej więcej 25 powtórzeń 100 
# i w tym doświadczeniu nie różnią się o więcej niż 1,5 wartości.

coin_toss_by_sample_size = rbindlist(lapply( seq(5, 100, by = 5),
                                   FUN = function(sample_size)
                                   {
                                     throws = sapply(seq(sample_size), 
                                            FUN = function(i)
                                            {
                                              sum( sample(c("O", "R"), 100, replace = TRUE) == "O")
                                            }
                                              )
                                     list(sample_size = sample_size, sample_mean = round(mean(throws), 3))
                                   }
                                     ))

ggplot(coin_toss_by_sample_size, 
       aes(x = sample_size, y = sample_mean)) +
  geom_point() +
  geom_line() +
  geom_hline(yintercept = 50, 
             color = "red") + 
  xlab("sample size") + 
  ylab("sample mean")
