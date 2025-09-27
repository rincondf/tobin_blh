library(SuppDists) # required for JohnsonSB, I'm too lazy to write the formula
library(ExtDist)

# this is the same method you tried

likfun.JSB2a <- function(a, b, delta, gamma, size1) {
  
  y <- dJohnsonSB_ab(dd, delta = delta, gamma = gamma, a = a, b = b) # this is parametrization with more explict link with location
                                                                      # epsilon = a, lambda = b - a
  -sum(dnbinom((CR*total.CR), mu = y, size = size1, log = TRUE))
}

MLE.JSB2a <- mle2(likfun.JSB2a, 
                  start = list(a = min(gen1.data$dd) - 1, b = max(gen1.data$dd) + 1, delta = 1.5, gamma = 0.4, size1 = 1.3), 
                  data = list(dd = gen1.data$dd, CR = gen1.data$CR, total.CR = gen1.data$total.CR),
                  method = "Nelder-Mead") # Partially works... no hessian, no error terms

summary(MLE.JSB2a)


# this is an unsuccessful aptempt to truncate location parameters

MLE.JSB2a1 <- mle2(likfun.JSB2a, 
                   start = list(a = min(gen1.data$dd) - 1, b = max(gen1.data$dd) + 1, delta = 1.5, gamma = 0.4, size1 = 1.3), 
                   data = list(dd = gen1.data$dd, CR = gen1.data$CR, total.CR = gen1.data$total.CR),
                   lower = list(gamma = -Inf, 
                                delta = 0, 
                                a = -Inf, 
                                b = max(gen1.data$dd),
                                size1 = 0), 
                   upper = list(gamma = Inf, 
                                delta = Inf, 
                                a = min(gen1.data$dd), 
                                b = Inf,
                                size1 = Inf),
                   method = "L-BFGS-B")   # DOES NOT WORK :(


### SCALING OF THE MODEL TO POPULATION DYNAMICS


gen1.JSB.pop <- function(t, L) {
  M = 1 # factor used to scale to a total population size. In this case, it is 1
  (pJohnsonSB(t, gamma = coef(MLE.JSB2a)[4], 
              delta = coef(MLE.JSB2a)[3], 
              lambda = coef(MLE.JSB2a)[2] - coef(MLE.JSB2a)[1], 
              xi = MLE.JSB$par[1]) - pJohnsonSB(t - L + 1, gamma = coef(MLE.JSB2a)[4], 
                                                delta = coef(MLE.JSB2a)[3], 
                                                lambda = coef(MLE.JSB2a)[2] - coef(MLE.JSB2a)[1], 
                                                xi = MLE.JSB$par[1])) * M
}



plot(sticky.data.gen1.2022$dd, (sticky.data.gen1.2022$CR/sum(sticky.data.gen1.2022$CR)), xlab = 'Degree day', ylab = 'Leafhoppers/trap', pch = 1)
points(sticky.data.gen1.2023$dd, (sticky.data.gen1.2023$CR/sum(sticky.data.gen1.2023$CR)), pch = 1, col = 'red')
points(sticky.data.gen1.2024$dd, (sticky.data.gen1.2024$CR/sum(sticky.data.gen1.2024$CR)), pch = 1, col = 'blue')
text(x = 250, y = 0.95, labels = 'A. Generation 1', adj = c(0,0))
legend('bottomright', legend = c('2022', '2023', '2024'), pch = 1, col = c('black', 'red', 'blue'))
points(dd,gen1.JSB.pop(dd, L = 20),type = 'l')

# had to use an unrealisticly small L (20). I'd try using site-specific denominators for the data points.