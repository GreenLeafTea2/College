library(ggplot2)
library(data.table)
library(dplyr)
library(patchwork)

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
          sigma = dist_sd(dist_name, parameters)
          
          a = mean(x)
          b = qnorm(0.975) * sigma / sqrt(n)
          
          CI_lower = a-b
          CI_upper = a+b
          
          coverage = (a-b < EX) & (a+b > EX)
          CI_length = CI_upper - CI_lower
          list(
            rep = rep,
            distribution = dist_name, 
            p1 = parameters[1],
            p2 = parameters[2],
            n = n, 
            covers = coverage, 
            CI_length = CI_length )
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
        paste(dist_name, " distribution"), 
      x = "sample size", 
      y = "probability") +
    scale_x_discrete(breaks = c("20", "50", "100")) +
    geom_hline(yintercept = 0.95, color = "red") +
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

wykres2_1 = wrap_plots(a)
wykres2_2 = wrap_plots(b)


# sample size doesnt make probability of coverage get closer to 0.95 in the general case
# nonetheless its generally close enough to 0.95
# for non-normal distributions we're relying on CLT which makes the mean-distribution more normal
# for bigger n which explains bigger deviations from 0.95 for n=20 in chisq, exp distributions
# it also suggests the slower convergence in distribution for these distributions
# cauchy works poorly as CLT doesnt apply in its case

