library(ggplot2)
library(data.table)

set.seed(1)

graphics.off()

#Zad1 - zrób boxploty dla estymatorów, unmieść i ch wartości oczekiwane na boxplotach i thetę, sigmę

w = function(i, n) {
  a = qnorm((i-1)/n, 0, 1)
  b = qnorm(i/n, 0, 1)
  dnorm(a, 0, 1) - dnorm(b, 0, 1)
}

bias_DT = function(DT, parameter) {
  lapply(
    lapply(DT, FUN = function(column) {
      expected_value = mean(column)
      expected_value - parameter
  }), 
    FUN = function(n) {
      round(n,2)
  })
}

var_DT = function(DT) {
  lapply(lapply(DT, var), FUN = function(n) {
    round(n,3)
  }) 
}

parameters = list(
  c(theta=1, sigma=1), 
  c(theta=4, sigma=1), 
  c(theta=1, sigma=2)
)

test = 
  rbindlist(lapply(1:10000, FUN = function(rep) { 
  rbindlist(lapply(parameters, FUN = function(parameters) {
    theta = parameters[1]
    sigma = parameters[2]
    
    sample = rnorm(50, theta, sigma)
    mean = mean(sample)
    median = median(sample)
    w = sample(seq(0.01, 1, by=0.01))   
    w = w/sum(w)
    weight = sum(sample*w)
    w = sapply(1:50, FUN = function(i)  { w(i, 50) })
    weight_rising = sum(sort(sample) * w)
    list(
      mean = mean,
      median = median,
      weighted_sum = weight,
      weighted_rising_sum = weight_rising,
      theta = theta,
      sigma = sigma
      )
  }))}))

bias = rbindlist(list(
  "N(1,1)" = bias_DT(test[seq(1,30000,by=3), 1:4], 1), 
  "N(4,1)" = bias_DT(test[seq(2,30000,by=3), 1:4], 4), 
  "N(1,2)" = bias_DT(test[seq(3,30000,by=3), 1:4], 1)
))
# var
var = rbindlist(list(
  "N(1,1)" = var_DT(test[seq(1,30000,by=3), 1:4]), 
  "N(4,1)" = var_DT(test[seq(2,30000,by=3), 1:4]), 
  "N(1,2)" = var_DT(test[seq(3,30000,by=3), 1:4])
))
# MSE
mse = bias**2 + var

rownames(var) = c("N(1,1)", "N(4,1)", "N(1,2)")
rownames(bias) = c("N(1,1)", "N(4,1)", "N(1,2)")
rownames(mse) = c("N(1,1)", "N(4,1)", "N(1,2)")

estim1 = melt(
  test[seq(1,30000,by=3), 1:4], 
  measure.vars = c("mean", "median", "weighted_sum", "weighted_rising_sum")
)
              
estim2 = melt(
  test[seq(2,30000,by=3), 1:4], 
  measure.vars = c("mean", "median", "weighted_sum", "weighted_rising_sum")
)

estim3 = melt(
  test[seq(3,30000,by=3), 1:4], 
  measure.vars = c("mean", "median", "weighted_sum", "weighted_rising_sum")
)

wykres1 = 
ggplot(estim1, aes(x = variable, y = value)) + 
  geom_boxplot() + 
  labs(title = "N(1,1)") + 
  geom_hline(yintercept = 1, color = "red")

wykres2 =
ggplot(estim2, aes(x = variable, y = value)) + 
  geom_boxplot() +
  labs(title = "N(4,1)")+ 
  geom_hline(yintercept = 4, color = "red")

wykres3 = 
ggplot(estim3, aes(x = variable, y = value)) + 
  geom_boxplot() +
  labs(title = "N(1,2)")+ 
  geom_hline(yintercept = 1, color = "red")

# Zad2
# Dodanie set.seed(1) umożliwia dostanie tych samych liczb pseudolosowych przy każdym uruchomieniu programu. 
# Jednym z zastosowań tego polecenia jest weryfikacja wyników - spotykając się z obcym kodem, lub udostępniając 
# swój kod możliwe jest zreplikowanie wyników celem zweryfikowania wyników.

# Zad5
# metoda Newtona lub stycznych