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

dist = list(
  normal = list(c(mu = 0, sigma = 1), c(mu = 0, sigma = 2), c(mu = 0, sigma = 3) ),
  logis = list(c(mu = 0, sigma = 1), c(mu = 0, sigma = 2), c(mu = 0, sigma = 3) ),
  cauchy = list(c(mu = 0, sigma = 1), c(mu = 0, sigma = 2), c(mu = 0, sigma = 3) ),
  exp = list(c(lambda = 1), c(lambda = 1/2), c(lambda = 1/3) ),
  chisq = list(c(v = 1), c(v = 2), c(v = 3)) )

test = 
  rbindlist(lapply(1:10000, FUN = function(rep) {
    rbindlist(lapply(names(dist), FUN = function(dist_name) {
      rbindlist(lapply(dist[[dist_name]], FUN = function(parameters) {
        rbindlist(lapply(sample_sizes, FUN = function(n) {
          x = make_sample(dist_name, n, parameters)
          
          EX = dist_expected_value(dist_name, parameters)
          sigma = sd(x)
          
          a = mean(x)
          b = qt(0.975, n-1) * sigma / sqrt(n)
          
          CI_lower = a-b
          CI_upper = a+b
          
          coverage = (a-b < EX) & (a+b > EX)
          CI_length = round(CI_upper - CI_lower, 2)
          list(
            rep = rep,
            distribution = dist_name, 
            p1 = parameters[1],
            p2 = parameters[2],
            n = n, 
            covers = coverage, 
            CI_length = CI_length)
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

wykres4_1 = wrap_plots(a)
wykres4_2 = wrap_plots(b)
