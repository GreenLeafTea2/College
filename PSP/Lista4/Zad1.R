library(data.table)
library(ggplot2)

graphics.off()

sample_size = c(10,50,200)
theta = 0
sigma = c(1,2)
df = c(3,10,30)

#1) 
#rozkład normalny, wartość oczekiwana
test1 =
rbindlist(lapply(1:1000, FUN = function(rep) {
  rbindlist(lapply(sample_size, FUN = function(sample_size) {
    rbindlist(lapply(sigma, function(sigma) {
      sample = rnorm(sample_size, mean=0, sd=sigma)
      sample_var = var(sample)
      sample_mean = mean(sample)
      margin = qt(0.975, sample_size-1) * sqrt(sample_var) / sqrt(sample_size)
      ci_lower = sample_mean - margin
      ci_upper = sample_mean + margin
      coverage = ci_lower <= 0 && 0 <= ci_upper
      list(sample_size=sample_size, sd=sigma, ci_lower=ci_lower, ci_upper=ci_upper, coverage=coverage)
    }))
  }))
}))

#rozkład normalny, wariancja
test2 =
  rbindlist(lapply(1:1000, FUN = function(rep) {
    rbindlist(lapply(sample_size, FUN = function(sample_size) {
      rbindlist(lapply(sigma, function(sigma) {
        sample = rnorm(sample_size, mean=0, sd=sigma)
        sample_var = var(sample)
        ci_lower = (sample_size-1)*sample_var/qchisq(0.975, sample_size-1)
        ci_upper = (sample_size-1)*sample_var/qchisq(0.025, sample_size-1)
        coverage = ci_lower <= sigma^2 && sigma^2 <= ci_upper
        list(sample_size=sample_size, sd=sigma, ci_lower=ci_lower, ci_upper=ci_upper, coverage=coverage)
      }))
    }))
  }))

#2)
#rozkład studenta, wartość oczekiwana
test3 =
rbindlist(lapply(1:1000, function(rep) {
  rbindlist(lapply(sample_size, function(sample_size) {
    rbindlist(lapply(df, function(df) {
      sample = rt(sample_size, df)
      sample_mean = mean(sample)
      sample_var = var(sample)
      margin = qt(0.975, sample_size-1) * sqrt(sample_var) / sqrt(sample_size)
      ci_lower = sample_mean - margin
      ci_upper = sample_mean + margin
      coverage = ci_lower <= 0 && 0 <= ci_upper
      list(sample_size=sample_size, df=df, ci_lower=ci_lower, ci_upper=ci_upper, coverage=coverage)
    }))
  }))
}))

#rozkład studenta, wariancja
test4 =
  rbindlist(lapply(1:1000, FUN = function(rep) {
    rbindlist(lapply(sample_size, FUN = function(sample_size) {
      rbindlist(lapply(df, function(df) {
        sample = rt(sample_size, df)
        sample_var = var(sample)
        ci_lower = (sample_size-1)*sample_var/qchisq(0.975, sample_size-1)
        ci_upper = (sample_size-1)*sample_var/qchisq(0.025, sample_size-1)
        coverage = ci_lower <= df/(df-2) && df/(df-2) <= ci_upper
        list(sample_size=sample_size, df=df, ci_lower=ci_lower, ci_upper=ci_upper, coverage=coverage)
      }))
    }))
  }))


# prawdopodobieństwo pokrycia jest dobre dla rozkładów normalnych (95%)
# dla wariancji rozkładu studenta jest ono lepsze dla większych wartości próby, chodzi tu o to że średnia z próby
# jest dla dużych n prawie rozkładu normalnego

test1[, .(coverage = sum(coverage)/1000), by=.(sample_size, sd)]
test2[, .(coverage = sum(coverage)/1000), by=.(sample_size, sd)]
test3[, .(coverage = sum(coverage)/1000), by=.(sample_size, df)]
test4[, .(coverage = sum(coverage)/1000), by=.(sample_size, df)]


# mimo tego że prawdopodobieństwo pokrycia jest ogólnie dobre, im większa próba tym węższy (dokładniejszy) przedział
# oraz mniejszy rozrzut konstruowanych przedziałów, najprawdopodobniej wynikający z mniejszego rozrzutu danych dla
# dużych rozmiarów prób
# w przypadku wariancji prawy koniec przedziału ma większe wahanie danych przy małych rozmiarach próby
# być może jest to spowodowane asymetrią rozkładu chi kwadrat?

ggplot(test1, aes(x = factor(sample_size))) +
  geom_boxplot(aes(y = ci_lower), fill = "skyblue", alpha = 0.5) +
  geom_boxplot(aes(y = ci_upper), fill = "salmon", alpha = 0.5) +
  facet_wrap(~ sd)

ggplot(test2, aes(x = factor(sample_size))) +
  geom_boxplot(aes(y = ci_lower), fill = "skyblue", alpha = 0.5) +
  geom_boxplot(aes(y = ci_upper), fill = "salmon", alpha = 0.5) +
  facet_wrap(~ sd)

ggplot(test3, aes(x = factor(sample_size))) +
  geom_boxplot(aes(y = ci_lower), fill = "skyblue", alpha = 0.5) +
  geom_boxplot(aes(y = ci_upper), fill = "salmon", alpha = 0.5) +
  facet_wrap(~ df)

ggplot(test4, aes(x = factor(sample_size))) +
  geom_boxplot(aes(y = ci_lower), fill = "skyblue", alpha = 0.5) +
  geom_boxplot(aes(y = ci_upper), fill = "salmon", alpha = 0.5) +
  facet_wrap(~ df)

