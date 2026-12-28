library(data.table)
library(ggplot2)
library(dplyr)
library(patchwork)

set.seed(1)
graphics.off()

sample_sizes = c(20, 50, 100)

dist = list(
  "normal" = list(
    c(mu1 = 0, sigma1 = 1, mu2 = 0, sigma2 = 1),
    c(mu1 = 0, sigma1 = 1, mu2 = 1, sigma2 = 1),
    c(mu1 = 0, sigma1 = 1, mu2 = 0, sigma2 = 2),
    c(mu1 = 0, sigma1 = 1, mu2 = 1, sigma2 = 2)
  ),
  "logis" = list(
    c(mu1 = 0, sigma1 = 1, mu2 = 0, sigma2 = 1),
    c(mu1 = 0, sigma1 = 1, mu2 = 1, sigma2 = 1),
    c(mu1 = 0, sigma1 = 1, mu2 = 0, sigma2 = 2),
    c(mu1 = 0, sigma1 = 1, mu2 = 1, sigma2 = 2)
  ),
  "cauchy" = list(
    c(mu1 = 0, sigma1 = 1, mu2 = 0, sigma2 = 1),
    c(mu1 = 0, sigma1 = 1, mu2 = 1, sigma2 = 1),
    c(mu1 = 0, sigma1 = 1, mu2 = 0, sigma2 = 2),
    c(mu1 = 0, sigma1 = 1, mu2 = 1, sigma2 = 2)
  )
)

make_sample = function(dist_name, n, p) {
  switch(dist_name, 
         "normal" = rnorm(n, p[1], p[2]),
         "logis" = rlogis(n, p[1], p[2]),
         "cauchy" = rcauchy(n, p[1], p[2]), 
         "exp" = rexp(n, p), 
         "chisq" = rchisq(n, p))
  
}

# cauchy doesnt have an expected value!! 
dist_expected_value = function(dist_name, p) {
  switch(dist_name, 
         "normal" = p[1],
         "logis" = p[1],
         "cauchy" = NA,
         "exp" = 1/p[1],
         "chisq" = p[1] )
}

# cauchy doesnt have a variance!! 
dist_sd = function(dist_name, p) {
  switch(dist_name, 
         "normal" = p[2],
         "logis" = pi / sqrt(3) * p[2],
         "cauchy" = NA,
         "exp" = 1/(p[1]),
         "chisq" = sqrt(2* p[1]) )
}

test = 
  rbindlist(lapply(1:10000, FUN = function(rep) {
    rbindlist(lapply(names(dist), FUN = function(dist_name) {
      rbindlist(lapply(dist[[dist_name]], FUN = function(params) {
        rbindlist(lapply(sample_sizes, FUN = function(n) {
          
          x = make_sample(dist_name, n, c(params[1], params[2]))
          y = make_sample(dist_name, n, c(params[3], params[4]))
          
          EX = dist_expected_value(dist_name, c(params[1], params[2]))
          EY = dist_expected_value(dist_name, c(params[3], params[4]))
          
          varX = dist_sd(dist_name, c(params[1], params[2]))^2
          varY = dist_sd(dist_name, c(params[3], params[4]))^2
          
          varX_estim = sum((x-mean(x))^2)/n
          varY_estim = sum((y-mean(y))^2)/n
          
          a = varX_estim/varY_estim
          b = varX/varY
          
          CI_lower = a/qf(0.975, n-1, n-1)
          CI_upper = a/qf(0.025, n-1, n-1)
          CI_length = CI_upper - CI_lower
          
          covers = (CI_lower <= b) & (b <= CI_upper)
          
          list(
            rep = rep,
            distribution = dist_name, 
            mu1 = params[1],
            sigma1 = params[2],
            mu2 = params[3],
            sigma2 = params[4],
            n = n, 
            covers = covers, 
            CI_length = CI_length
          )
          
        }))
      }))
    }))
  }))

covers = as.data.table(
  test[, 2:8] %>%
    group_by(distribution, mu1, sigma1, mu2, sigma2, n) %>%
    summarise(
      prob = mean(covers),
    )
)

# a =
#   lapply(names(dist)[names(dist) != "cauchy"], FUN = function(dist_name) {
#     ggplot(covers[distribution == dist_name]) +
#       geom_line(aes(x = n, y = prob, color = interaction(mu1, sigma1, mu2, sigma2))) +
#       geom_point(aes(x = n, y = prob, color = interaction(mu1, sigma1, mu2, sigma2))) +
#       labs(
#         title =
#           paste(dist_name, " distribution - empiric coverage"),
#         x = "sample size",
#         y = "probability") +
#       # scale_x_discrete(breaks = c(20, 50, 100)) +
#       geom_hline(yintercept = 0.95, color = "red") +
#       scale_color_manual(
#         name = "exact distribution",
#         values = c(
#           "purple", 
#           "blue",
#           "green",
#           "orange"
#         ),
#         labels = c(
#           "0.1.0.1" = paste0(dist_name,"(0,1)",  dist_name,"(0,1)"),
#           "0.1.1.1" = paste0(dist_name,"(0,1)",  dist_name,"(1,1)"),
#           "0.1.0.2" = paste0(dist_name,"(0,1)",  dist_name,"(0,2)"),
#           "0.1.1.2" = paste0(dist_name,"(0,1)",  dist_name,"(1,2)")
#         )
#       )
#   })

b =
  lapply(names(dist)[names(dist) != "cauchy"], FUN = function(dist_name) {
    ggplot(test[distribution == dist_name]) +
      geom_boxplot(aes(x=factor(n), y=CI_length)) +
      labs(
        title = 
          paste(dist_name, "distribution - CI length"), 
        x = "sample size", 
        y = "length") +
      facet_wrap(~mu1 + sigma1 + mu2 + sigma2, labeller = \(x) label_both(x, multi_line = TRUE, sep = ", ") )
  })

a =
  ggplot(covers[distribution != "cauchy"], aes(shape = distribution)) +
  geom_line(aes(x = n, y = prob, color = interaction(mu1, sigma1, mu2, sigma2))) +
  geom_point(aes(x = n, y = prob, color = interaction(mu1, sigma1, mu2, sigma2))) +
  labs(
    title = "empiric coverage by distribution",
    x = "sample size",
    y = "probability") +
  # scale_x_discrete(breaks = c(20, 50, 100)) +
  geom_hline(yintercept = 0.95, color = "red") +
  scale_color_manual(
    name = "distribution parameters",
    values = c(
      "purple", 
      "blue",
      "green",
      "orange"
    ),
    labels = c(
      "0.1.0.1" = paste0("(0,1)", "(0,1)"),
      "0.1.1.1" = paste0("(0,1)", "(1,1)"),
      "0.1.0.2" = paste0("(0,1)", "(0,2)"),
      "0.1.1.2" = paste0("(0,1)", "(1,2)")
    )
  )

