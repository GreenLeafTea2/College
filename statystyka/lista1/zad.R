library(ggplot2)
library(data.table)

set.seed(1)


#Zad1

w = function(i, theta, sigma, n) {
  a = qnorm((i-1)/n, theta, sigma)
  b = qnorm(i/n, theta, sigma)
  dnorm(a, theta, sigma) - dnorm(b, theta, sigma)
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
    w = 1:50/1275   #1+2+...+50 = 1275
    weight = sum(sample*w)
    w = sapply(1:50, FUN = function(i)  { w(i, theta, sigma, 50) })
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

# rownames(test) = c("N(1,1)", "N(4,1)", "N(1,2)")

# wartosc oczekiwana estymatorow (zastapiona srednia - estymatorem E)
E1 = lapply(
  lapply(test[seq(1,30000,by=3)], mean),
  FUN = function(x) {
    round(x,2)
  })
E2 = lapply(
  lapply(test[seq(2,30000,by=3)], mean),
  FUN = function(x) {
    round(x,2)
  })
E3 = lapply(
  lapply(test[seq(3,30000,by=3)], mean),
  FUN = function(x) {
    round(x,2)
  })

# bias
bias = list(E1,E2,E3)