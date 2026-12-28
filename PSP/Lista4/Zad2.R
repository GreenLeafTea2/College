library(data.table)
library(ggplot2)

# Przedziały ufności: Walda, Agrestiego-Coula
# rozmiary próby: n = 20, 50, 100
# liczba powtórzeń: 1000

probs = c(5e-3, 1e-2, 5e-2, 1e-1, 2e-1, 3e-1, 4e-1, 5e-1)
sample_sizes = c(20, 50, 100)
num_repetitions = 1e3

get_wald_ci = function(sample) {
  wald_p_estim = mean(sample)
  se = qnorm(1 - 0.05/2) * sqrt(wald_p_estim * (1 - wald_p_estim) / length(sample)) 
  c(wald_p_estim - se, wald_p_estim + se)
}

get_ac_ci = function(sample) {
  ac_p_estim = (sum(sample) + 2) / (length(sample) + 4)
  se = qnorm(1 - 0.05/2) * sqrt(ac_p_estim * (1 - ac_p_estim) / (length(sample) + 4)) 
  c(ac_p_estim - se, ac_p_estim + se)
}

res_sim_study = rbindlist(lapply(probs, function(probability) {
  rbindlist(lapply(sample_sizes, function(sample_size) {
    rbindlist(lapply(seq_len(num_repetitions), function(rep_id) {
      ith_sample = rbinom(sample_size, 1, probability)
      wald_ci = get_wald_ci(ith_sample)
      ac_ci = get_ac_ci(ith_sample)
      
      list(success_prob = probability,
           sample_size = sample_size,
           iter = rep_id,
           method = c("Wald", "Agresti-Coul"),
           lower_ci = c(wald_ci[1], ac_ci[1]),
           upper_ci = c(wald_ci[2], ac_ci[2]))
    }))
  }))  
}))

coverages = res_sim_study[, .(empirical_coverage = mean(success_prob >= lower_ci & success_prob <= upper_ci),
                              ave_ci_width = mean(upper_ci - lower_ci)),
                          by = c("success_prob",
                                 "sample_size",
                                 "method")]
coverages

ggplot(coverages, 
       aes(x = sample_size, y = empirical_coverage,
           color = method, group = method)) +
  geom_hline(yintercept = 0.95) +
  geom_point() +
  geom_line() + 
  scale_color_discrete(palette = "viridis") +
  facet_grid(~success_prob) +
  theme_bw() +
  theme(legend.position = "bottom")
ggplot(coverages, 
       aes(x = reorder(as.character(sample_size), sample_size), y = empirical_coverage,
           color = method, group = method)) +
  geom_hline(yintercept = 0.95) +
  geom_point() +
  geom_line() + 
  scale_color_discrete(palette = "viridis") +
  facet_grid(~success_prob) +
  xlab("sample size") +
  ylab("empirical coverage") +
  theme_bw() +
  theme(legend.position = "bottom")

ggplot(coverages, 
       aes(x = sample_size, y = ave_ci_width,
           color = method, group = method)) +
  # geom_hline(yintercept = 0.95) +
  geom_point() +
  geom_line() + 
  scale_color_discrete(palette = "viridis") +
  facet_grid(~success_prob) +
  theme_bw() +
  theme(legend.position = "bottom")
