library(ggplot2)

# obciążenie - tutaj estymator obciążenia czyli średnia próby z estymatorów
# analogicznie obciążenie wariancji - używamy wariancji próby żeby estymować obciążenie estymatora wariancji
# sprawdź czy MSE = var^2 + bias^2 (w zaokrągleniu)
# 12 boxplotów z linią theta
# spodziewamy się że theta ma mały wpływ na dokładność a wariancja większy

estimators_by_sample_type = function( sample_type ) # sample_type - wektor typu c(n, theta, sigma)
{
  n = sample_type[1]
  theta = sample_type[2]
  sigma = sample_type[3]
  
  sample = rnorm(n, theta, sigma)
  estimator1 = mean(sample)
  estimator2 = median(sample)
  estimator3 = ( quantile(sample, probs = 1/4) + quantile(sample, probs = 3/4) ) / 2
  estimator4 = ( min(sample) + max(sample) ) / 2
  round(c(estimator1, estimator2, estimator3, estimator4), 2)
}

sample_types = list(
  c(10, 0, 1), c(50, 0, 1), c(200, 0, 1),
  c(10, 0, 2), c(50, 0, 2), c(200, 0, 2),
  c(10, 4, 1), c(50, 4, 1), c(200, 4, 1),
  c(10, 4, 2), c(50, 4, 2), c(200, 4, 2)
)

experiment = function() 
{
  sapply(
  sample_types,
  FUN = function( sample_type )
  {
    estimators_by_sample_type( sample_type )
  })
}

firstexperiment1000 = replicate(1000, experiment() )

for(i in c(1,4,7,10))
{
  theta = as.character(sample_types[[i]][2])
  sigma = as.character(sample_types[[i]][3])
  
  plot = rbind(firstexperiment1000[,i,], firstexperiment1000[,i+1,], firstexperiment1000[,i+2,])
  
  boxplot(
    t(plot),
    main = paste0("Estymatory wartości oczekiwanej dla N(", theta, ",", sigma, "^2) i rozmiarze próby n"),
    names = rep(c("średnia próby", "mediana", "(Q1 + Q3)/2", "(min + max)/2"), 3),
    las = 2,
    col = rep(c("blue", "orange", "green", "purple"), 3)
  )
  
  subtitle_height = max(plot)
  text(x = c(2.5, 6.5, 10.5), y = rep(subtitle_height, 3), labels = c("n=10", "n=50", "n=200"))
  abline(a=sample_types[[i]][2], b=0, col="red")
}

# bias = E(estymator) - theta
# var = E(E(estymator) - estymator)^2
# MSE = E(estymator - theta)^2
# E(estymator) = w przybliżeniu średnia z 1000 estymatorów
# 
# theta = c(rep(0,6), rep(4,6))
# 
# bias_es1 = round(apply(firstexperiment1000[1,,] - theta, 1, mean),3)
# bias_es2 = round(apply(firstexperiment1000[2,,] - theta, 1, mean),3)
# bias_es3 = round(apply(firstexperiment1000[3,,] - theta, 1, mean),3)
# bias_es4 = round(apply(firstexperiment1000[4,,] - theta, 1, mean),3)
# 
# var_es1 = firstexperiment1000
# 
# MSE_es1 = round(apply((firstexperiment1000[1,,] - theta)^2, 1, mean),3)