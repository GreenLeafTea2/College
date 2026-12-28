library(ggplot2)
library(data.table)

graphics.off()

set.seed(100)

#Zad 2
#a)
roll_exp_by_sample_size = lapply( c(5, 10, 50, 100),
                             FUN = function(sample_size)
                             {
                               sample = rexp(sample_size, rate = 2)
                               list(sample_size = sample_size, sample_mean = round(mean(sample), 3))
                             }
  )

#μn = E( (X1 + ... + Xn)/n ) = 1/n(EX1 + EX2 + ... + EXn) = 1/n(n*1/λ) = 1/λ = 1/2 = 0,5
#var(1/n(X1+X2+...+Xn)) = 1/n^2(var(X1 + ... + Xn)) = 1/n^2(var(X1) + ... + var(Xn)) = 1/n^2 * n * 1/4 = 1/4n

#b) Przeprowadzamy doświadczenie polegające na wylosowaniu z rozkładu jednostajnego 5/10/50/100 liczb i policzenia 
# ich średniej. Powtarzamy ten proces 200 razy dla każdej próby.
# Ostatecznie otrzymujemy 200 wartości średnich dla prób rozmiarów 5, 10, 50 ,100.
# Dla każdej średniej odejmujemy wartość oczekiwaną i dzielimy przez odchylenie std. Wyniki nanosimy na cztery histogramy i
# porównujemy do gęstości rozkładu normalnego. Widzimy że histogramy przybkliżają krzywą normalną.
# jest to zgodne z centralnym tw granicznym zgodnie z którym nasze obliczone wartości są zbieżne do rozkładu normalnego


two_hundred_exp_by_sample_size = rbindlist(lapply( c(5, 10, 50, 100), 
                                          FUN = function(sample_size)
                                          {
                                            res = NULL;
                                            for (i in 1:200)
                                            {
                                              sample = rexp(sample_size, rate = 2)
                                              res = c(res, round(mean(sample), 3))
                                            }
                                            res = (res - 0.5) / sqrt(0.25/sample_size)
                                            list(sample_size = sample_size,res = res)
                                          }
                                         ))

ggplot(two_hundred_exp_by_sample_size, 
       aes(x = res)) + 
  geom_histogram(aes(y = after_stat(density)), fill = "skyblue", color = "white") +
  stat_function(fun = dnorm, color = "red", size = 1.2) +
  facet_wrap(~sample_size, scales = "free_y") +
  xlab("wartości rozkładu") +
  ylab("gęstość")

#c) Ogólne obserwacje są tutaj podobne do b) z tą różnicą że tym razem widoczna jest dużo większa dokładność
# w przybliżeniu rozkładu normalnego dla większych n co ma sens ponieważ twierdzenie mówi o zbieganiu po n - 
# czasami n będzie musiałoby być duże aby wykresy były blisko, w tym wypadku wystarczy n >= 50
roll_poiss_by_sample_size = lapply( c(5, 10, 50, 100),
                                  FUN = function(sample_size)
                                  {
                                    sample = rpois(sample_size, lambda = 2)
                                    list(sample_size = sample_size, sample_mean = round(mean(sample), 3))
                                  }
)

#μn = E( (X1 + ... + Xn)/n ) = 1/n(EX1 + EX2 + ... + EXn) = 1/n(n*λ) = λ = 2 
#var(1/n(X1+X2+...+Xn)) = 1/n^2(var(X1 + ... + Xn)) = 1/n^2(var(X1) + ... + var(Xn)) = 1/n^2 * n * λ = 2/n

two_hundred_poiss_by_sample_size = rbindlist(lapply( c(5, 10, 50, 100), 
                                                     FUN = function(sample_size)
                                                     {
                                                       res = NULL;
                                                       for (i in 1:200)
                                                       {
                                                         sample = rpois(sample_size, lambda = 2)
                                                         res = c(res, round(mean(sample), 3))
                                                       }
                                                       res = (res - 2) / sqrt(2/sample_size)
                                                       list(sample_size = sample_size,res = res)
                                                     }
))

ggplot(two_hundred_poiss_by_sample_size, 
       aes(x = res)) + 
  geom_histogram(aes(y = after_stat(density)), fill = "skyblue", color = "white") +
  stat_function(fun = dnorm, color = "red", size = 1.2) +
  facet_wrap(~sample_size, scales = "free_y") +
  xlab("wartości rozkładu") +
  ylab("gęstość")
