library(ggplot2)
library(data.table)

graphics.off()

set.seed(1)

bias = function(vector, p) {
  expected_estim = mean(vector)
  expected_estim - p
}

MSE = function(vector, p) {
  mean( (vector - p)**2 )
}

parameters = c(0.5, 1, 2, 5)
sample_sizes = c(20, 50, 100) 
points = seq(0, 10, by = 1)

## mle dla poissona to zwykła średnia

test = 
  rbindlist(lapply(1:10000, FUN = function(rep) {  
    rbindlist(lapply(sample_sizes, FUN = function(n) {
      rbindlist(lapply(parameters, FUN = function(lambda) {
        sample = rpois(n, lambda)
        
        lambda_mle = mean(sample)
        
        mles = lapply(points, FUN = function(point) {
          round(dpois(point, lambda_mle), 2)
        })
        
        append(
        list(
          repetition = rep,
          n = n,
          lambda = lambda, 
          lambda_mle = lambda_mle),
        mles)
      }))
    }))
  }))

setnames(test, old = names(test)[5:15], new = as.character(seq(0, 10, by=1)) )

test_long = melt(test, id.vars = 2:4, measure.vars = 5:15)

a2 =
lapply(parameters, FUN = function(l) {
  
  theoretical = data.table(
    point = points,
    probability = dpois(points, l)
  )

ggplot(test_long[lambda == l]) +
  geom_boxplot(aes(x = factor(variable), y = value)) +
  geom_point(data = theoretical, aes(x = factor(point), y = probability), color = "red") +
  facet_wrap(~n, ncol = 1) +
  labs(
    title = paste0("MLE of P(X = k) where X ~ Poiss(", l, ") by sample size and k"),
    x = "value of k",
    y = "value") 
})

b2 = 
lapply(parameters, FUN = function(l) {
  bias_ = 
   rbindlist(lapply(points, FUN = function(p) {
    rbindlist(lapply(sample_sizes, FUN = function(size) {
      a = round(bias(test_long[lambda == l & variable == p & n == size, value], dpois(p, l)), 2)
      list(bias = a, n = size, k = p)
    }))
  }))
  
  ggplot(bias_) +
    geom_point(aes(x = factor(k), y = bias), color = "blue") +
    geom_line(aes(x = factor(k), y = bias, group = 1), color = "blue") +
    facet_wrap(~n, ncol = 1) +
    labs(
      title = paste0("Estimator bias of P(X = k) where X ~ Poiss(", l, ") by sample size and k"),
      x = "value of k", y = "value of bias") +
    ylim(y = c(-1,1))
})

c2 =
lapply(parameters, FUN = function(l) {
  var_ =
    rbindlist(lapply(points, FUN = function(p) {
      rbindlist(lapply(sample_sizes, FUN = function(size) {
        a = var(test_long[lambda == l & variable == p & n == size, value])
        list(var = a, n = size, k = p)
      }))
    }))

  ggplot(var_) +
    geom_point(aes(x = factor(k), y = var), color = "blue") +
    geom_line(aes(x = factor(k), y = var, group = 1), color = "blue") +
    facet_wrap(~n, ncol = 1) +
    labs(
      title = paste0("Estimator variance of P(X = k) where X ~ Poiss(", l, ") by sample size and k"),
      x = "value of k", y = "value of variance")
})

d2 =
lapply(parameters, FUN = function(l) {
  MSE_ = 
    rbindlist(lapply(points, FUN = function(p) {
      rbindlist(lapply(sample_sizes, FUN = function(size) {
        a = MSE(test_long[lambda == l & variable == p & n == size, value], dpois(p, l))
        list(MSE = a, n = size, k = p)
      }))
    }))
  
  ggplot(MSE_) +
    geom_point(aes(x = factor(k), y = MSE), color = "blue") +
    geom_line(aes(x = factor(k), y = MSE, group = 1), color = "blue") +
    facet_wrap(~n, ncol = 1) +
    labs(
      title = paste0("Estimator MSE of P(X = k) where X ~ Poiss(", l, ") by sample size and k"),
      x = "value of k", y = "value of MSE") +
    ylim(y = c(-1,1))
})

# MSE isnt equal to variance exactly but since the variance is close to 0 anyway, estimnated discrepancy could come
# from numerical diffrences
