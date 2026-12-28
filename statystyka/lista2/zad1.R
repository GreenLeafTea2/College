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

parameters = c(0.1, 0.3, 0.5, 0.7, 0.9)
sample_sizes = c(20, 50, 100) 

more_than_2_wins = function(p) {
  10*p**3*(1-p)**2 + 5*p**4*(1-p) + p**5
}

test = 
  rbindlist(lapply(1:10000, FUN = function(rep) {  
    rbindlist(lapply(sample_sizes, FUN = function(n) {
      rbindlist(lapply(parameters, FUN = function(p) {
        sample = rbinom(n, 5, p)
        
        mle_p = mean(sample)/5
        list(
          repetition = rep,
          mle = round(more_than_2_wins(mle_p),2),
          n = n,
          p = p)
      }))
    }))
  }))

# duża liczba odstających obserwacji pewnie spowodowana małą liczbą prób bernoulliego
# niska dokładność przy skrajnych wartościach p

# lapply(parameters, FUN = function(param) {
#   ggplot(test[p == param]) +
#     geom_boxplot(aes(x = factor(n), y = mle)) +
#     labs(
#       title = paste0("Mle of Bin(5, ", param, ") distribution by sample size" ),
#       x = "sample size",
#       y = "value of mle") +
#     geom_hline(yintercept = more_than_2_wins(param), color = "red")
# })

a =
ggplot(test) +
  geom_boxplot(aes(x = factor(n), y = mle)) +
  labs(
    title = paste0("Mle of Bin(5,p) distribution by sample size and p" ),
    x = "sample size",
    y = "value of mle") +
  geom_hline(
    data = 
      rbindlist(lapply(parameters, FUN = function(p) {
        list(
          p = p,
          "more_than_2_wins_value" = more_than_2_wins(p) )
      })), 
    aes(yintercept = more_than_2_wins_value), 
    color = "red" ) +
  facet_wrap(~p) 
  # geom_hline(yintercept = more_than_2_wins(param), color = "red") 

estim = 
rbindlist(lapply(parameters, FUN = function(param) {
  rbindlist(lapply(sample_sizes, FUN = function(sample_size) {
    
    help = more_than_2_wins(param)
    
    a = round(bias(test[p == param & n == sample_size, mle], help), 4)
    b = round(var(test[p == param & n == sample_size, mle]), 4)
    c = round(MSE(test[p == param & n == sample_size, mle], help), 4)
    
    list(
      p = param, 
      n = sample_size,
      bias = a,
      var = b,
      MSE = c
    )
  }))
}))

b = 
ggplot(estim) +
  geom_line(aes(x = factor(p), y = bias, group = 1, color = "Bias")) +
  geom_point(aes(x = factor(p), y = bias, color = "Bias")) +
  facet_wrap(~n) +
  geom_hline(yintercept = 0, color = "red") +
  scale_color_manual(
    name = "Estymator",
    values = c("Bias" = "blue")
  ) +
  labs(title = "Bias of the MLE estimator by sample size and value of p", x = "Parametr p", y = "Wartość")

c = 
ggplot(estim) +
  geom_line(aes(x = factor(p), y = var, group = 1, color = "Variance")) +
  geom_point(aes(x = factor(p), y = var, color = "Variance")) +
  facet_wrap(~n) +
  geom_hline(yintercept = 0, color = "red") +
  scale_color_manual(
    name = "Estymator",
    values = c("Variance" = "green")
  ) +
  labs(title = "Viariance of the MLE estimator by sample size and value of p", x = "Parametr p", y = "Wartość")
d =
ggplot(estim) +
  geom_line(aes(x = factor(p), y = MSE, group = 1, color = "MSE")) +
  geom_point(aes(x = factor(p), y = MSE, color = "MSE")) +
  facet_wrap(~n) +
  geom_hline(yintercept = 0, color = "red") +
  scale_color_manual(
    name = "Estymator",
    values = c("MSE" = "purple")
  ) +
  labs(title = "MSE of the MLE estimator by sample size and value of p", x = "Parametr p", y = "Wartość")
