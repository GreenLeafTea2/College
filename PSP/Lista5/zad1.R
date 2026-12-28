library(ggplot2)
library(data.table)

graphics.off()
set.seed(100)

sample_sizes = c(50)

alfa = 0.05

# H0: mean=0  H1: mean!=0
# brak podstaw do odrzucenia H0 - zgodne z oczekiwaniami
test = 
rbindlist(lapply(1:1000, FUN = function(n) {
  sample = rnorm(50, mean = 0, sd = 4)
  sample_sd = sd(sample)
  sample_mean = mean(sample)
  T_x = sqrt(50) * sample_mean/(sample_sd)
  p_value = 2*pt(-abs(T_x), df = 49)
  list(p_value = p_value, reject_H0 = p_value <= alfa)
}))

# rozkład p-wartości jest jednostajny
wykres1 =
ggplot(test) +
  geom_histogram(
    mapping = aes(x = p_value, y = after_stat(density)), 
    fill = "blue", 
    color = "skyblue") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
  labs(title = "Rozkład p-wartości w teście studenta", x = "p-wartość", y = "gęstość")
  theme_bw() + 
  labs()
wykres1

# prawdopodobieństwo błędu I stopnia wynosi alfa w przybliżeniu
rejection_estim = mean(test[,reject_H0])

p = (sum(test[,reject_H0]) + 2)/1004
margin = 2*sqrt(p*(1-p)/1004)
# przedział AC dla prawdopodobieństwa błędu I stopnia
rejection_ci = c(p - margin, p + margin)

# H0: mean=0  H1: mean!=0
# Nie odrzucamy H0 - niezgodne z oczekiwaniami
test2 = 
  rbindlist(lapply(1:1000, FUN = function(n) {
    sample = rnorm(50, mean = 0.3, sd = 4)
    sample_sd = sd(sample)
    sample_mean = mean(sample)
    T_x = sqrt(50) * sample_mean/(sample_sd)
    p_value = 2*pt(-abs(T_x), df = 49)
    list(p_value = p_value, reject_H0 = p_value <= alfa)
  }))



# rozkład podobny ale gęstszy w otoczeniu 0
wykres2 =
  ggplot(test2) +
  geom_histogram(
    mapping = aes(x = p_value, y = after_stat(density)), 
    fill = "blue", 
    color = "skyblue") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
  labs(title = "Rozkład p-wartości w teście studenta", x = "p-wartość", y = "gęstość")
theme_bw() + 
  labs()
wykres2

p = (sum(test2[,reject_H0]) + 2)/1004
margin = 2*sqrt(p*(1-p)/1004)
# przedział AC dla mocy testu
rejection_ci2 = c(p - margin, p + margin)

test2 = 
  rbindlist(lapply(1:1000, FUN = function(n) {
    sample = rnorm(50, mean = 0.3, sd = 4)
    sample_sd = sd(sample)
    sample_mean = mean(sample)
    T_x = sqrt(50) * sample_mean/(sample_sd)
    p_value = 2*pt(-abs(T_x), df = 49)
    list(p_value = p_value, reject_H0 = p_value <= alfa)
  }))

# H0: mean=0  H1: mean!=0
# Odrzucamy H0 - zgodne z oczekiwaniami
test3 = 
  rbindlist(lapply(1:1000, FUN = function(n) {
    sample = rnorm(50, mean = 1, sd = 4)
    sample_sd = sd(sample)
    sample_mean = mean(sample)
    T_x = sqrt(50) * sample_mean/(sample_sd)
    p_value = 2*pt(-abs(T_x), df = 49)
    list(p_value = p_value, reject_H0 = p_value <= alfa)
  }))

# rozkład istotnie różny, p-wartości bardzo małe
wykres3 =
  ggplot(test3) +
  geom_histogram(
    mapping = aes(x = p_value, y = after_stat(density)), 
    fill = "blue", 
    color = "skyblue") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
  labs(title = "Rozkład p-wartości w teście studenta", x = "p-wartość", y = "gęstość")
theme_bw() + 
  labs()
wykres3

p = (sum(test3[,reject_H0]) + 2)/1004
margin = 2*sqrt(p*(1-p)/1004)
# przedział AC dla mocy testu
rejection_ci3 = c(p - margin, p + margin)
