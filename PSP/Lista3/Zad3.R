
estimators_by_sample_type = function( sample_type ) # sample_type - wektor typu c(n, theta, sigma)
{
  n = sample_type[1]
  theta = sample_type[2]
  sigma = sample_type[3]
  
  sample = rnorm(n, theta, sigma)
  estimator1 = sum( (sample - mean(sample))^2 ) / (n-1)
  estimator2 = sum( (sample - median(sample))^2 ) / (n-1)
  estimator3 =  median( (sample - mean(sample))^2 )
  round(c(estimator1, estimator2, estimator3), 2)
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

experiment1000 = replicate(1000, experiment() )

for(i in c(1,4,7,10))
{
  theta = as.character(sample_types[[i]][2])
  sigma = as.character(sample_types[[i]][3])
  
  plot = rbind(experiment1000[,i,], experiment1000[,i+1,], experiment1000[,i+2,])
  
  boxplot(
    t(plot),
    main = paste0("Estymatory wariancji dla N(", theta, ",", sigma, "^2) i rozmiarze próby n"),
    names = rep(c("estymator1", "estymator2", "estymator3"), 3),
    las = 2,
    col = rep(c("blue", "orange", "green"), 3)
  )
  
  subtitle_height = max(plot)
  text(x = c(2.5, 6.5, 10.5), y = rep(subtitle_height, 3), labels = c("n=10", "n=50", "n=200"))
  abline(a=sample_types[[i]][3]^2 , b=0, col="red")
}
