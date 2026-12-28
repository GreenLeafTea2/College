library(ggplot2)
library(data.table)
library(dplyr)

set.seed(1)
graphics.off()

make_sample = function(dist_name, n, p) {
  switch(dist_name, 
         "normal" = rnorm(n, p[1], p[2]),
         "logis" = rlogis(n, p[1], p[2]),
         "cauchy" = rcauchy(n, p[1], p[2]), 
         "exp" = rexp(n, p), 
         "chisq" = rchisq(n, p))
  
}

# cauchy doesnt have a variance!! replacing with the scale parameter
dist_sd = function(dist_name, p) {
  switch(dist_name, 
         "normal" = p[2],
         "logis" = pi / sqrt(3) * p[2],
         "cauchy" = p[2],
         "exp" = 1/(p[1]),
         "chisq" = sqrt(2* p[1]) )
}

# cauchy doesnt have an expected value!! replacing with the position parameter
dist_expected_value = function(dist_name, p) {
  switch(dist_name, 
         "normal" = p[1],
         "logis" = p[1],
         "cauchy" = p[1],
         "exp" = 1/p[1],
         "chisq" = p[1] )
}


sample_sizes = c(20 ,50, 100)

# rozkłady symetryczne względem 0 zatem P(X>0) = 1/2
# proporcja czyli procent dodatnich obserwacji
# Zatem skoro X > 0 z prawd 1/2 to oczekiwana proporcja: dodatnie ~ Bin(n, 1/2), czyli E[dodatnie] / n = 1/2 
dist = list(
  normal = list(c(mu = 0, sigma = 1), c(mu = 0, sigma = 2), c(mu = 0, sigma = 3) ),
  logis = list(c(mu = 0, sigma = 1), c(mu = 0, sigma = 2), c(mu = 0, sigma = 3) ),
  cauchy = list(c(mu = 0, sigma = 1), c(mu = 0, sigma = 2), c(mu = 0, sigma = 3) ) )

# używamy klkasycznego Walda po spodziewamy się że estymowane prawd jest nieskrajne
test = 
  rbindlist(lapply(1:10000, FUN = function(rep) {
    rbindlist(lapply(names(dist), FUN = function(dist_name) {
      rbindlist(lapply(dist[[dist_name]], FUN = function(parameters) {
        rbindlist(lapply(sample_sizes, FUN = function(n) {
          x = make_sample(dist_name, n, parameters)
          
          x_ = mean(x > 0)
          help = qnorm(0.975) * sqrt(x_ * (1-x_) / n)
          positive_proportion = 1/2 # what part of all observations are positive
          CI_lower = round(x_ - help, 2)
          CI_upper = round(x_ + help, 2)
          
          covers = (CI_lower < positive_proportion) & (positive_proportion < CI_upper)
          
          list(
            rep = rep,
            distribution = dist_name, 
            p1 = parameters[1],
            p2 = parameters[2],
            n = n,
            covers = covers,
            CI_length = CI_upper - CI_lower, 
            positive_proportion = positive_proportion)
        }))  
      }))
    }))
  }))

coverage = as.data.table(
test[, c(2:6)] %>%
  group_by(distribution, p1, p2, n) %>% 
  summarise(
    prob = mean(covers),
    .groups = "drop"
  )
)

a =
lapply(names(dist), FUN = function(dist_name) {
  ggplot(coverage[distribution == dist_name]) +
    geom_line(aes(x = n, y = prob)) +
    labs(
      title = 
        paste(dist_name, "distribution"), 
      x = "sample size", 
      y = "probability") +
    geom_hline(yintercept = 0.95, color = "red") +
    scale_x_discrete(breaks = c("20", "50", "100")) +
    facet_wrap(~p1 + p2)
})

b =
lapply(names(dist), FUN = function(dist_name) {
  ggplot(test[distribution == dist_name]) +
    geom_boxplot(aes(x = factor(n), y = CI_length)) +
    labs(
      title = 
        paste(dist_name, "distribution"), 
      x = "sample size", 
      y = "length") +
    scale_x_discrete(breaks = c("20", "50", "100")) +
    facet_wrap(~p1 + p2)
})

wykres10_1 = wrap_plots(a)
wykres10_2 = wrap_plots(b)
# przedział jest asymptotyczny zatem prawd dąży do 0.95 po n