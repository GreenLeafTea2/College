library(ggplot2)
library(data.table)
library(extraDistr)
# install.packages("extraDistr")


graphics.off()

set.seed(1)

bias = function(vector, p) {
  expected_estim = mean(vector)
  expected_estim - p
}

MSE = function(vector, p) {
  mean( (vector - p)**2 )
}

parameters = list(c(theta = 1, sigma = 1), c(theta = 4, sigma = 1), c(theta = 1, sigma = 2))
sample_sizes = c(20, 50, 100)

theta_3 = function(x, weights) { sum(x*weights) }
theta_4 = function(x) {
  n = length(x)
  x = sort(x)
  w = sapply(seq(1, n, by=1), FUN = function(i) {
    a = qnorm((i-1)/n)
    b = qnorm(i/n)
    dnorm(a) - dnorm(b)
  })
  sum(x*w)
}

test = 
rbindlist(lapply(1:10000, FUN = function(rep) {
  print(rep)
  rbindlist(lapply(parameters, FUN = function(p) {
    rbindlist(lapply(sample_sizes, FUN = function(n) {
      theta = p[1]
      sigma = p[2]
      x = rlaplace(n, theta, sigma)
      
      weights = sample(seq(0, 1, by = 0.01), n)
      weights = weights/sum(weights)
      
      a = round(mean(x), 2)
      b = round(median(x), 2)
      c = round(theta_3(x, weights), 2)
      d = round(theta_4(x), 2)
      
      list(
        theta = theta,
        sigma = sigma,
        n = n,
        theta_1 = a,
        theta_2 = b,
        theta_3 = c,
        theta_4 = d
      )
    }))
  }))
}))

test_long = melt(test, id.vars = c("theta", "sigma", "n"), measure.vars = 4:7 )

a5 =
lapply(parameters, FUN = function(p) {
  theta_ = p[1]
  sigma_ = p[2]
  
  ggplot(test_long[theta == theta_ & sigma == sigma_]) + 
    geom_boxplot(aes(x = factor(variable), y = value)) +
    facet_wrap(~n, ncol = 1) +
    labs(
      title = paste0("Estimators of theta from Laplace(", theta_, ", ", sigma_, ") by sample size"), 
      x = "estimator",
      y = "value of estimator") +
    geom_hline(yintercept = theta_, color = "red")
})

estim = 
rbindlist(lapply(parameters, FUN = function(p) {
  rbindlist(lapply(sample_sizes, FUN = function(size) {
    theta_ = p[1]
    sigma_ = p[2]
    
    a = round(bias(test[theta == theta_ & sigma == sigma_ & n == size, theta_1], theta_), 2)
    b = round(bias(test[theta == theta_ & sigma == sigma_ & n == size, theta_2], theta_), 2)
    c = round(bias(test[theta == theta_ & sigma == sigma_ & n == size, theta_3], theta_), 2)
    d = round(bias(test[theta == theta_ & sigma == sigma_ & n == size, theta_4], theta_), 2)
    
    a1 = round(var(test[theta == theta_ & sigma == sigma_ & n == size, theta_1]), 2)
    b1 = round(var(test[theta == theta_ & sigma == sigma_ & n == size, theta_2]), 2)
    c1 = round(var(test[theta == theta_ & sigma == sigma_ & n == size, theta_3]), 2)
    d1 = round(var(test[theta == theta_ & sigma == sigma_ & n == size, theta_4]), 2)
    
    a2 = round(MSE(test[theta == theta_ & sigma == sigma_ & n == size, theta_1], theta_), 2)
    b2 = round(MSE(test[theta == theta_ & sigma == sigma_ & n == size, theta_2], theta_), 2)
    c2 = round(MSE(test[theta == theta_ & sigma == sigma_ & n == size, theta_3], theta_), 2)
    d2 = round(MSE(test[theta == theta_ & sigma == sigma_ & n == size, theta_4], theta_), 2)
    
    list(
      theta = theta_,
      sigma = sigma_,
      n = size,
      bias_1 = a,
      var_1 = a1,
      MSE_1 = a2,
      bias_2 = b,
      var_2 = b1,
      MSE_2 = b2,
      bias_3 = c,
      var_3 = c1,
      MSE_3 = c2,
      bias_4 = d,
      var_4 = d1,
      MSE_4 = d2
    )
  }))
}))

estim_long = melt(estim, id.vars = 1:3, measure.vars = 4:15)
estim_long$miara <- sub("_.*", "", estim_long$variable)
estim_long$estymator <- sub(".*_", "", estim_long$variable)

b5 =
ggplot(
  estim_long[estim_long$miara == "bias", ],
  aes(x = n, y = value, color = estymator, group = estymator)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_grid(theta ~ sigma) +
  labs(
    title = "Obciążenie estymatorów",
    x = "Liczebność próby (n)",
    y = "Bias",
    color = "Estymator"
  ) +
  theme(legend.position = "bottom")

c5 =
ggplot(
  estim_long[estim_long$miara == "var", ],
  aes(x = n, y = value, color = estymator, group = estymator)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_grid(theta ~ sigma) +
  labs(
    title = "Wariancja estymatorów",
    x = "Liczebność próby (n)",
    y = "Wariancja",
    color = "Estymator"
  ) +
  theme(legend.position = "bottom")

d5 =
ggplot(
  estim_long[estim_long$miara == "MSE", ],
  aes(x = n, y = value, color = estymator, group = estymator)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_grid(theta ~ sigma) +
  labs(
    title = "MSE estymatorów",
    x = "Liczebność próby (n)",
    y = "MSE",
    color = "Estymator"
  ) +
  theme(legend.position = "bottom")
