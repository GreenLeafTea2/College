# przez symtrię rozkładu normalnego mediana = wart. oczekiwana
# mediana jest odporna no odstające wartości w odróżnieniu od średniej
# próba rozmiaru 49 
# dodajemy 50 obserwację odstającą równą k 
# badamy różnicę w medianie próby a średniej próby
# 10 boxplotów w zależności od k dla każdego z estymatorów



experiment = function()
{
  sample = c(rnorm(49), 0)

  res = sapply(seq(10, 100, by=10), function(k){
    sample[50] = k
    c( mean = round(mean(sample), 3), median = round(median(sample), 3) )
  })
  
  colnames(res) = paste0(rep("k=", 10), sapply(seq(10, 100, by=10), toString))
  res
}

secondexperiment1000 = replicate(1000, experiment())

boxplot( t(secondexperiment1000[1, 1:10, ]), col = rainbow(10), main="Średnia próby")
abline(a=0, b=0, col="darkred", lwd=4)
boxplot( t(secondexperiment1000[2, 1:10, ]), col = rainbow(10), main="Mediana próby")
abline(a=0, b=0, col="darkred", lwd=4)

# Jak widzimy mediana jest tu o wiele dokładniejsza
# Jest tak ponieważ średnia jest o wiele mniej odporna na skrajne wartości
# wyniki tak jak tu będą takie zawsze wtedy gdy mamy małą próbę i mamy "pecha" - otrzymujemy jakąś ekstremalną wartość która zawyża średnią
# lub otrzymujemy pewną błędną wartość
# jednak jedna skrajna wartość nie zmienia wartości mediany, więc jest ona w tym przypadku dokładniejsza

bias_mean = round(apply(secondexperiment1000[1,1:10,], 1, mean) - 0,3)
bias_median = round(apply(secondexperiment1000[2,1:10,], 1, mean) - 0,3)

var_mean = round(apply((secondexperiment1000[1,1:10,] - bias_mean)^2, 1, mean),3)
var_median = round(apply((secondexperiment1000[2,1:10,] - bias_median)^2, 1, mean),3)

MSE_mean = round(apply( (secondexperiment1000[1,1:10,] - 0)^2, 1, mean),3)
MSE_median = round(apply( (secondexperiment1000[2,1:10,] - 0)^2, 1, mean),3)

check_mean = round(bias_mean^2 + var_mean - MSE_mean, 3)
check_median = round(bias_median^2 + var_median - MSE_median, 3)

df_mean = data.frame(
  k = seq(10,100,by=10),
  bias = bias_mean,
  variance = var_mean,
  MSE = MSE_mean,
  check = check_mean
)

df_median = data.frame(
  k = seq(10,100,by=10),
  bias = bias_median,
  variance = var_median,
  MSE = MSE_median,
  check = check_median
)