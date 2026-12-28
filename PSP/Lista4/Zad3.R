library(data.table)
library(ggplot2)


income = fread("income.dat")
colnames(income) = c("Id", "Wiek", "Wykształcenie", "Płeć", "Zarobki", "Sektor")
income = income[, .(Id, Wiek, Wykształcenie, Płeć = ifelse(Płeć == 1,"M","F"), Zarobki, Sektor)]

sr_zarobki = round(mean(income[,Zarobki]),2)
sd_zarobki = round(sd(income[,Zarobki]),2)

sample_sizes = c(50,100,200)

test =
rbindlist(lapply(1:1000, function(rep) {
  rbindlist(lapply(sample_sizes, function(sample_size) {
    sample = sample(income[,Zarobki], sample_size)
    sample_mean = mean(sample)
    margin = qt(0.975, sample_size-1) * sd(sample) / sqrt(sample_size)
    ci_lower = sample_mean - margin
    ci_upper = sample_mean + margin
    coverage = ci_lower <= sr_zarobki && sr_zarobki <= ci_upper
      
    list(sample_size = sample_size, sample_mean = sample_mean, ci_lower = ci_lower, ci_upper = ci_upper, coverage = coverage)
  }))
}))

test[, .(coverage_probability = mean(coverage)), by=sample_size]

curves = 
rbindlist(lapply(sample_sizes, function(sample_size) {
  x = seq(0,60000, 100)
  y = dnorm(x, mean=sr_zarobki, sd_zarobki / sqrt(sample_size) )
  list(sample_size=sample_size, x=x, y=y)
}))

ggplot(test, aes(x = sample_mean)) +
  geom_histogram(aes(y = after_stat(density)), fill = "skyblue") +
  geom_line(data = curves, aes(x = x, y = y), colour = "red") +
  facet_wrap(~sample_size)

# ggplot(test, aes(sample = sample_mean)) +
#   stat_qq() +
#   stat_qq_line() +
#   facet_wrap(~ sample_size)
  