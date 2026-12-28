library(ggplot2)
library(data.table)


graphics.off()

set.seed(1)

fisher = function(theta) {
  1/theta**2
}

mle = function(sample) {
  n = length(sample)
  -n/sum(log(sample))
}

sample_sizes = c(20, 50, 100)
parameters = c(0.5, 1, 2, 5)

test = 
  rbindlist(lapply(1:10000, FUN = function(rep) {
    rbindlist(lapply(sample_sizes, FUN = function(n) {
      rbindlist(lapply(parameters, FUN = function(theta) {
        sample = rbeta(n, theta, 1)
        
        theta_mle = mle(sample)
        theta_fisher = fisher(theta_mle)
        
        list(
          rep = rep, 
          n = n, 
          theta = theta,
          theta_mle = round(theta_mle, 2),
          fisher_mle = round(theta_fisher,2)
          )
      }))
    }))
  }))

fish = 
  rbindlist(lapply(parameters, FUN = function(param) {
    rbindlist(lapply(sample_sizes, FUN = function(size) {
      a = round(mean(test[n == size & theta == param]$fisher_mle), 2) 
      b = round(fisher(param))
      
      list(
        n = size, 
        theta = param, 
        fisher_info = a, 
        real_fisher = b)
    }))
  }))


# bardzo mało optymalne, na moim laptopie wykonywało się przez 3 minuty
test2 = 
rbindlist(lapply(1:10000, FUN = function(rep) {
  print(rep)
  rbindlist(lapply(parameters, FUN = function(t) {
    rbindlist(lapply(sample_sizes, FUN = function(size) {
      sample = rbeta(size, t, 1)
      
      theta_mle = round(mle(sample), 2)
      fisher_info = fish[theta == t & n == size, 3][[1]]
      
      y = round(sqrt(size * fisher_info) * (theta_mle - t) , 2)
      
      list(
        theta = t,
        n = size, 
        theta_mle = theta_mle, 
        y = y )
    }))
  }))
}))

# explain how the bins of the histograms are chosen
a4 = 
  ggplot(test2[, c("theta", "n", "y")]) +
    geom_histogram(aes(x = y, y = after_stat(density)), bins = nclass.Sturges(test2$y)) +
    facet_grid(rows = vars(theta), cols = vars(n)) +
    geom_function(fun = dnorm, color = "red") +
    labs(
      title = paste0("Distribution of Y for Beta(theta, 1) by sample size and theta"),
      x = "value of Y", 
      y = "density")
  
# explain how theoretical quantiles are calculated
b4 =
ggplot(test2) +
  stat_qq(aes(sample = test2[,y]), shape = 1, size = 1) +
  stat_qq_line(aes(sample = test2[,y]), color = "red") +
  facet_grid(rows = vars(theta), cols = vars(n)) +
  labs(title = "q-q plot for Y", x = "Theoretical quantiles", y = "Sample quantiles")

# the distribution of Y seems approximately normal although a large sample size used to calculate it is 
# needed(as well as the fisher info for a sufficently large sample size) 
# it should be noted that the very end of the right tail of Y deviates from the normal dist, 
# and is a bit larger
