library(ggplot2)
library(data.table)
library(dplyr)

set.seed(1)
graphics.off()

# f to pochodna log-wiarogodności
# df to pochodna f

f = function(theta, sigma, x) {
  licznik = 2*(x-theta)
  mianownik = sigma**2 + (x-theta)**2
  x = licznik/mianownik
  sum(x)
} 

df = function(theta, sigma, x) {
  licznik = 2 * ((x-theta)**2 - sigma**2)
  mianownik = ((x-theta)**2 + sigma**2)**2
  x = licznik/mianownik
  sum(x)
}

Newton = function(x0, eps=0.0001, f, df) {
  x = x0
  for(i in 1:100000) {
    if(abs(df(x)) <= 1e-12) {
      stop("Derivative is too close to 0")
    }
    
    xNew = x - f(x)/df(x)
    if(abs(x - xNew) <= eps) return( c(xNew, i) )
    
    x = xNew
  }
  
  # print("error: method didnt converge")
  return(x)
}

mlecauchy=function(x,toler=.001){      #x is a vector here
  startvalue=median(x)
  n=length(x);
  thetahatcurr=startvalue;
  # Compute first deriviative of log likelihood
  firstderivll=2*sum((x-thetahatcurr)/(1+(x-thetahatcurr)^2))
  # Continue Newton’s method until the first derivative
  # of the likelihood is within toler of 0.001
  while(abs(firstderivll)>toler){
    # Compute second derivative of log likelihood
    secondderivll=2*sum(((x-thetahatcurr)^2-1)/(1+(x-thetahatcurr)^2)^2);
    # Newton’s method update of estimate of theta
    thetahatnew=thetahatcurr-firstderivll/secondderivll;
    thetahatcurr=thetahatnew;
    # Compute first derivative of log likelihood
    firstderivll=2*sum((x-thetahatcurr)/(1+(x-thetahatcurr)^2))
  }
  list(thetahat=thetahatcurr);
}

bias_DT = function(DT, parameter) {
  lapply(
    lapply(DT, FUN = function(column) {
      expected_value = mean(column)
      expected_value - parameter
    }), 
    FUN = function(n) {
      round(n,2)
    })
}

var_DT = function(DT) {
  lapply(lapply(DT, var), FUN = function(n) {
    round(n,3)
  }) 
}

MSE_DT = function(var, bias) {
  var + bias**2
}

sample_size = c(20, 50, 100)

parameters = list(
  c(theta=1, sigma=1), 
  c(theta=4, sigma=1), 
  c(theta=1, sigma=2)
)

# Zauważmy że mamy doczynienia z sytuacją regularną: gęstości są różne dla różnych thet, 
# a nośnik jest zawsze osią rzeczywistą (gęstość dodatnia dla dowolnej thety) 
# zatem estymator największej wiarogodności (MLE) jest zbieżny wględem prawd. do thety 



test = 
  rbindlist(lapply(1:10000, function(i) {  
    rbindlist(lapply(sample_size, FUN = function(n) {
      rbindlist(lapply(parameters, FUN = function(p) {
        theta = p[1]
        sigma = p[2]
        sample = rcauchy(n, theta, sigma)
        
        #starting_point = c(theta, theta-1, theta - 2)
        starting_point = theta
        
        mle = rbindlist(lapply(starting_point, FUN = function(start) {
          
          dl = function(t) {
            f(t, sigma, sample)
          }
          
          ddl = function(t) {
            df(t, sigma, sample)
          }
          
          help = round(Newton(start , f=dl, df=ddl), 3)
          list(
            MLE = help[1], 
            theta = theta,
            sigma = sigma,
            n = n, 
            starting_point = start, 
            reps = help[2])
        }))
      }))
    }))
  }))


estim_things = 
  rbindlist(lapply(sample_size, function(n) {
    rbindlist(lapply(parameters, function(p) {
      theta = p[1]
      sigma = p[2]
      is_right = test$theta == theta & test$sigma == sigma & test$n == n
      help = test[is_right ,1]
      bias = bias_DT(help, theta)
      var = var_DT(help) 
      MSE = lapply(1:length(var), function(i) {var[[i]] + bias[[i]]**2 })
      
      list(
        bias = unlist(bias), 
        var = unlist(var), 
        theta = theta, 
        sigma = sigma,
        MSE = unlist(MSE),
        n = n
      )
    }))
  }))

ggplot(
  test[test$theta==1 & test$sigma==1],
  aes(x = factor(n), y = MLE)) +
  geom_boxplot() +
  labs(title = "Logis(1,1)")

ggplot(
  test[test$theta==4 & test$sigma==1],
  aes(x = factor(n), y = MLE)) +
  geom_boxplot() + 
  labs(title = "Logis(4,1)")

ggplot(
  test[test$theta==1 & test$sigma==2],
  aes(x = factor(n), y = MLE)) +
  geom_boxplot() + 
  labs(title = "Logis(1,2)")

ggplot(
  estim_things[estim_things$theta==1 & estim_things$sigma==1], 
  aes(x = factor(n))) +
  geom_point(aes(y = var, shape="Wariancja"), size=4) +
  geom_point(aes(y = bias, shape="Obciążenie"), size=4) +
  geom_point(aes(y = MSE, shape="MSE"), size=4) +
  labs(title="Logis(1,1)", x = "Rozmiar próby", y = "Wartość parametru") + 
  scale_shape_manual(
    name = "Parametr",
    values = c("Wariancja"=4, "Obciążenie"=2, "MSE"=0))

ggplot(
  estim_things[estim_things$theta==4 & estim_things$sigma==1], 
  aes(x = factor(n))) +
  geom_point(aes(y = var, shape="Wariancja"), size=4) +
  geom_point(aes(y = bias, shape="Obciążenie"), size=4) +
  geom_point(aes(y = MSE, shape="MSE"), size=4) +
  labs(title="Logis(4,1)", x = "Rozmiar próby", y = "Wartość parametru") + 
  scale_shape_manual(
    name = "Parametr",
    values = c("Wariancja"=4, "Obciążenie"=2, "MSE"=0))

ggplot(
  estim_things[estim_things$theta==1 & estim_things$sigma==2], 
  aes(x = factor(n))) +
  geom_point(aes(y = var, shape="Wariancja"), size=4) +
  geom_point(aes(y = bias, shape="Obciążenie"), size=4) +
  geom_point(aes(y = MSE, shape="MSE"), size=4) +
  labs(title="Logis(1,2)", x = "Rozmiar próby", y = "Wartość parametru") + 
  scale_shape_manual(
    name = "Parametr",
    values = c("Wariancja"=4, "Obciążenie"=2, "MSE"=0))