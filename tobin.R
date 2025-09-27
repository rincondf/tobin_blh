library(bbmle)

##X-disease phenology model fitting

##Using base temperature of 58F from beet leafhopper (D'Auria et al. 2016, doi: 10.1093/ee/nvw046)
sticky.data.full <- read.csv('Combined 22, 23 and 24 sticky data.csv', header = T)
sticky.data <- subset(sticky.data.full, !is.na(Collected)&!is.na(sticky.data.full$CR))


##Just use sites with higher counts
sticky.data <- subset(sticky.data, Site == 'OB1'|Site == 'LR'|Site == 'SMO'|Site == 'ROZ'|Site == 'DOR'|Site == 'CRO'|Site == '5E'|Site == 'TFREC'|Site == 'MCD')


temp.data <- read.csv('Combined 2022 through 2024 weather vertical.csv', header = T)
temp.data$Temp.Date <- as.Date(temp.data$Temp.Date, '%m/%d/%y')
str(temp.data)
View(temp.data)
#temp.data$Time <- as.POSIXct(temp.data$Time, format = "%H:%M:%S")
temp.base <- 45


##Calculate scaled and scaled cumulative counts
sticky.data$Placed <- as.Date(sticky.data$Placed, '%m/%d/%y')
sticky.data$Collected <- as.Date(sticky.data$Collected, '%m/%d/%y')
sticky.data$Date <- as.Date((sticky.data$Collected-sticky.data$Placed)/2 + sticky.data$Placed)
sticky.data$Duration <- sticky.data$Collected-sticky.data$Placed
sticky.data$CRperday <- sticky.data$CR/as.numeric(sticky.data$Duration)

##Just use dates with short intervals
sticky.data <- subset(sticky.data, Duration < 10)


##Assign stations
site.list <- unique(temp.data$Station)

sticky.data$Station <- rep(NA, length(sticky.data[,1]))

for(i in 1: length(sticky.data$Site)){
  if(sticky.data$Site[i] == 'OB1'){sticky.data$Station[i] <- paste("Benton.City")} 
  if(sticky.data$Site[i] == 'TFREC'){sticky.data$Station[i] <- paste("Cashmere")} 
  if(sticky.data$Site[i] == 'MCD'){sticky.data$Station[i] <- paste("Peshastin")} 
  if(sticky.data$Site[i] == 'GRAY'){sticky.data$Station[i] <- paste("Ringold")} 
  if(sticky.data$Site[i] == 'HAY'){sticky.data$Station[i] <- paste("Pasco.NW")} 
  if(sticky.data$Site[i] == 'LR'){sticky.data$Station[i] <- paste("Wapato")}
  if(sticky.data$Site[i] == 'SMO'){sticky.data$Station[i] <- paste("Granger")}
  if(sticky.data$Site[i] == 'ROZ'){sticky.data$Station[i] <- paste('Roza')} 
  if(sticky.data$Site[i] == 'DOR'){sticky.data$Station[i] <- paste('Royal.City.E')}
  if(sticky.data$Site[i] == 'CRO'){sticky.data$Station[i] <- paste('Sunrise')}
  if(sticky.data$Site[i] == '5E'){sticky.data$Station[i] <- paste('Sunrise')} 
  if(sticky.data$Site[i] == 'Idiots'){sticky.data$Station[i] <- paste('Pine.Grove')}
  if(sticky.data$Site[i] == 'Roots'){sticky.data$Station[i] <- paste('Pine.Grove')} 
  if(sticky.data$Site[i] == 'MCAREC'){sticky.data$Station[i] <- paste('Hood.River')}
}




sticky.data$scaled.CR <- rep(NA,length(sticky.data$CR))
sticky.data$cumulative.CR <- rep(NA,length(sticky.data$CR))
sticky.data$total.CR <- rep(NA,length(sticky.data$CR))

for(i in 1:length(sticky.data$scaled.CR)){
  sticky.data$scaled.CR[i]<- sticky.data$CRperday[i]/sum(subset(sticky.data, sticky.data$Site==sticky.data$Site[i])$CRperday)
  sticky.data$total.CR[i]<- sum(subset(sticky.data, sticky.data$Site==sticky.data$Site[i])$CRperday)
}

sticky.data$dd <- rep(NA,length(sticky.data[,1]))

#Calculating degree days-note: warning about NA's is okay (they're the negative values), since the summation removes them
for(i in 1:length(sticky.data$dd)){
  sticky.data$dd[i] <- sum((sqrt((temp.data$Temperature[which(temp.data$Year == sticky.data$Year[i]&temp.data$Station == sticky.data$Station[i]&temp.data$Temp.Date<sticky.data$Date[i])]-temp.base)/24))^2, na.rm = T)
}
summary(sticky.data$dd)






sticky.data.dd <- sticky.data



par(mfrow=c(2,2), cex=1, mai = c(1.2,1.2,0.1,0.1))
plot(subset(sticky.data.dd,Year == 2022)$dd, subset(sticky.data.dd,Year == 2022)$CRperday, xlab = 'Degree day', ylab = 'Scaled leafhoppers/trap/day', ylim = c(0,15), pch = 1, xlim = c(0,5000))
text(x = 250, y = 0.95*15, labels = 'A. 2022', adj = c(0,0))

plot(subset(sticky.data.dd,Year == 2023)$dd, subset(sticky.data.dd,Year == 2023)$CRperday, xlab = 'Degree day', ylab = 'Scaled leafhoppers/trap/day', ylim = c(0,5), pch = 1, xlim = c(0,5000))
text(x = 250, y = 0.95*5, labels = 'B. 2023', adj = c(0,0))
plot(subset(sticky.data.dd,Year == 2024)$dd, subset(sticky.data.dd,Year == 2024)$CRperday, xlab = 'Degree day', ylab = 'Scaled leafhoppers/trap/day', pch = 1, xlim = c(0,5000), ylim = c(0,10))
text(x = 250, y = 0.95*10, labels = 'C. 2024', adj = c(0,0))


plot(subset(sticky.data.dd, Year==2022)$Date, subset(sticky.data.dd, Year==2022)$dd, xlab = 'Date', ylab = 'Degree days', pch = 1)
points((subset(sticky.data.dd, Year==2023)$Date-365), subset(sticky.data.dd, Year==2023)$dd, pch = 1, col = 'red')
points((subset(sticky.data.dd, Year==2024)$Date-2*365), subset(sticky.data.dd, Year==2024)$dd, pch = 1, col = 'blue')
text(x = 250, y = 0.95, labels = 'D. Degree days', adj = c(0,0))
legend('bottomright', legend = c('2022', '2023', '2024'), pch = 1, col = c('black', 'red', 'blue'))



#####################################################################################
#########################Splitting up generations by dd (estimated)##################
#####################################################################################

time1=1600
time2=3700

View(sticky.data.dd)
sticky.data.dd$cumulative.gen <- rep(NA, length(sticky.data$CR))
sticky.data.gen1.2022 <- subset(sticky.data.dd, dd < time1 & Year == 2022)
sticky.data.gen2.2022 <- subset(sticky.data.dd, dd > time1 & dd < time2 & Year == 2022)
sticky.data.gen3.2022 <- subset(sticky.data.dd, dd > time2 & Year == 2022)

sticky.data.gen1.2023 <- subset(sticky.data.dd, dd < time1 & Year == 2023)
sticky.data.gen2.2023 <- subset(sticky.data.dd, dd > time1 & dd < time2 & Year == 2023)
sticky.data.gen3.2023 <- subset(sticky.data.dd, dd > time2 & Year == 2023)

sticky.data.gen1.2024 <- subset(sticky.data.dd, dd < time1 & Year == 2024)
sticky.data.gen2.2024 <- subset(sticky.data.dd, dd > time1 & dd < time2 & Year == 2024)
sticky.data.gen3.2024 <- subset(sticky.data.dd, dd > time2 & Year == 2024)

##2022
##Calculate gen 1 cumulative C. reductus
for(i in 1:length(sticky.data.gen1.2022[,1])){
  sticky.data.gen1.2022$cumulative.gen[i] <- (sticky.data.gen1.2022$CR[i]+sum(subset(sticky.data.gen1.2022,dd < dd[i])$CR))/sum(sticky.data.gen1.2022$CR)
}

##Calculate gen 2 cumulative C. reductus
for(i in 1:length(sticky.data.gen2.2022[,1])){
  sticky.data.gen2.2022$cumulative.gen[i] <- (sticky.data.gen2.2022$CR[i]+sum(subset(sticky.data.gen2.2022,dd < dd[i])$CR))/sum(sticky.data.gen2.2022$CR)
}

##Calculate gen 3 cumulative C. reductus
for(i in 1:length(sticky.data.gen3.2022[,1])){
  sticky.data.gen3.2022$cumulative.gen[i] <- (sticky.data.gen3.2022$CR[i]+sum(subset(sticky.data.gen3.2022,dd < dd[i])$CR))/sum(sticky.data.gen3.2022$CR)
}

##2023
##Calculate gen 1 cumulative C. reductus
for(i in 1:length(sticky.data.gen1.2023[,1])){
  sticky.data.gen1.2023$cumulative.gen[i] <- (sticky.data.gen1.2023$CR[i]+sum(subset(sticky.data.gen1.2023,dd < dd[i])$CR))/sum(sticky.data.gen1.2023$CR)
}

##Calculate gen 2 cumulative C. reductus
for(i in 1:length(sticky.data.gen2.2023[,1])){
  sticky.data.gen2.2023$cumulative.gen[i] <- (sticky.data.gen2.2023$CR[i]+sum(subset(sticky.data.gen2.2023,dd < dd[i])$CR))/sum(sticky.data.gen2.2023$CR)
}

##Calculate gen 3 cumulative C. reductus
for(i in 1:length(sticky.data.gen3.2023[,1])){
  sticky.data.gen3.2023$cumulative.gen[i] <- (sticky.data.gen3.2023$CR[i]+sum(subset(sticky.data.gen3.2023,dd < dd[i])$CR))/sum(sticky.data.gen3.2023$CR)
}

##2024
##Calculate gen 1 cumulative C. reductus
for(i in 1:length(sticky.data.gen1.2024[,1])){
  sticky.data.gen1.2024$cumulative.gen[i] <- (sticky.data.gen1.2024$CR[i]+sum(subset(sticky.data.gen1.2024,dd < dd[i])$CR))/sum(sticky.data.gen1.2024$CR)
}

##Calculate gen 2 cumulative C. reductus
for(i in 1:length(sticky.data.gen2.2024[,1])){
  sticky.data.gen2.2024$cumulative.gen[i] <- (sticky.data.gen2.2024$CR[i]+sum(subset(sticky.data.gen2.2024,dd < dd[i])$CR))/sum(sticky.data.gen2.2024$CR)
}

##Calculate gen 3 cumulative C. reductus
for(i in 1:length(sticky.data.gen3.2024[,1])){
  sticky.data.gen3.2024$cumulative.gen[i] <- (sticky.data.gen3.2024$CR[i]+sum(subset(sticky.data.gen3.2024,dd < dd[i])$CR))/sum(sticky.data.gen3.2024$CR)
}




par(mfrow=c(2,2), cex=1, mai = c(1.2,1.2,0.1,0.1))
plot(sticky.data.gen1.2022$dd, sticky.data.gen1.2022$cumulative.gen, xlab = 'Degree day', ylab = 'Cumulative leafhoppers/trap/day', pch = 1)
points(sticky.data.gen1.2023$dd, sticky.data.gen1.2023$cumulative.gen, pch = 1, col = 'red')
points(sticky.data.gen1.2024$dd, sticky.data.gen1.2024$cumulative.gen, pch = 1, col = 'blue')
text(x = 250, y = 0.95, labels = 'A. Generation 1', adj = c(0,0))
legend('bottomright', legend = c('2022', '2023', '2024'), pch = 1, col = c('black', 'red', 'blue'))

plot(sticky.data.gen2.2022$dd, sticky.data.gen2.2022$cumulative.gen, xlab = 'Degree day', ylab = 'Cumulative leafhoppers/trap/day', pch = 1)
points(sticky.data.gen2.2023$dd, sticky.data.gen2.2023$cumulative.gen, pch = 1, col = 'red')
points(sticky.data.gen2.2024$dd, sticky.data.gen2.2024$cumulative.gen, pch = 1, col = 'blue')
text(x = 2000, y = 0.95, labels = 'B. Generation 2', adj = c(0,0))
legend('bottomright', legend = c('2022', '2023', '2024'), pch = 1, col = c('black', 'red', 'blue'))

plot(sticky.data.gen3.2022$dd, sticky.data.gen3.2022$cumulative.gen, xlab = 'Degree day', ylab = 'Cumulative leafhoppers/trap/day', pch = 1)
points(sticky.data.gen3.2023$dd, sticky.data.gen3.2023$cumulative.gen, pch = 1, col = 'red')
points(sticky.data.gen3.2024$dd, sticky.data.gen3.2024$cumulative.gen, pch = 1, col = 'blue')
text(x = 3600, y = 0.95, labels = 'C. Generation 3', adj = c(0,0))
legend('bottomright', legend = c('2022', '2023', '2024'), pch = 1, col = c('black', 'red', 'blue'))


plot(subset(sticky.data.dd, Year==2022)$Date, subset(sticky.data.dd, Year==2022)$dd, xlab = 'Date', ylab = 'Degree days', pch = 1)
points((subset(sticky.data.dd, Year==2023)$Date-365), subset(sticky.data.dd, Year==2023)$dd, pch = 1, col = 'red')
points((subset(sticky.data.dd, Year==2024)$Date-2*365), subset(sticky.data.dd, Year==2024)$dd, pch = 1, col = 'blue')
text(x = 250, y = 0.95, labels = 'D. Degree days', adj = c(0,0))
legend('bottomright', legend = c('2022', '2023', '2024'), pch = 1, col = c('black', 'red', 'blue'))

abline(a=time1, b = 0)
abline(a=time2, b = 0)




gen1.data <- data.frame(Year = c(sticky.data.gen1.2022$Year,sticky.data.gen1.2023$Year,sticky.data.gen1.2024$Year), dd = c(sticky.data.gen1.2022$dd,sticky.data.gen1.2023$dd,sticky.data.gen1.2024$dd), CR.cum = c(sticky.data.gen1.2022$cumulative.gen,sticky.data.gen1.2023$cumulative.gen,sticky.data.gen1.2024$cumulative.gen),CR = c(sticky.data.gen1.2022$CR,sticky.data.gen1.2023$CR,sticky.data.gen1.2024$CR))
gen1.data$total.CR <- rep(NA, length(gen1.data[,1]))
gen1.data$total.CR[which(gen1.data$Year==2022)] <- sum(gen1.data$CR[which(gen1.data$Year==2022)])
gen1.data$total.CR[which(gen1.data$Year==2023)] <- sum(gen1.data$CR[which(gen1.data$Year==2023)])
gen1.data$total.CR[which(gen1.data$Year==2024)] <- sum(gen1.data$CR[which(gen1.data$Year==2024)])
View(gen1.data)

##########################################################################################
############################MODEL FITTING#################################################
##########################################################################################


likfun.JSB <- function(p, dd = gen1.data$dd, CR = gen1.data$CR, total.CR = gen1.data$total.CR) { 
  
  epsilon <- p[1]
  lambda <- p[2]
  delta <- p[3]
  gamma <- p[4]
  size1 <- p[5]
  
  
  dd.data <- data.frame(dd = dd, CR = CR)
  
  
  z = (dd-epsilon)/lambda
  y = delta/(lambda*sqrt(2*pi)*z*(1-z))*exp(-0.5*(gamma+delta*log(z/(1-z)))^2)
  
  
  NLL <- -sum(dnbinom(CR*total.CR,mu=y,size = size1, log = TRUE))
  return(NLL)
} 


MLE.JSB <- optim(p=c(140, 2000, 1.5, 0.4, 2), fn=likfun.JSB, method=c('Nelder-Mead'))
MLE.JSB


library(emdbook)


likfun.JSB2 <- function(epsilon, lambda, delta, gamma, size1) {
  z = (dd - epsilon)/lambda
  y = delta/(lambda * sqrt(2 * pi) * z * (1-z)) * exp(-0.5 * (gamma + delta * log(z / (1 - z)))^2)
  
  -sum(dnbinom(CR*total.CR,mu=y,size = size1, log = TRUE))
}

MLE.JSB2 <- mle2(likfun.JSB2, 
                 start = list(epsilon = 140, lambda = 2000, delta = 1.5, gamma = 0.4, size1 = 2), 
                 data = list(dd = gen1.data$dd, CR = gen1.data$CR, total.CR = gen1.data$total.CR),
                 method= "Nelder-Mead")


summary(MLE.JSB2)

plot(profile(MLE.JSB2))


likfun.JSB2a <- function(a, b, delta, gamma, size1) {
  
  y <- dJohnsonSB_ab(dd, delta = delta, gamma = gamma, a = a, b = b)
  
  if(any(is.na(y))) y[which(is.na(y))] <- 0.0000001
  
  -sum(dnbinom((CR*total.CR), mu = y, size = size1, log = TRUE))
}

MLE.JSB2a <- mle2(likfun.JSB2a, 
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
                 method = "L-BFGS-B")


summary(MLE.JSB2a)


dJohnsonSB(gen1.data$dd, delta = 1.37, gamma = 0.43, lambda = 2004, xi = 140)

dnbinom(gen1.data$CR*gen1.data$total.CR, mu = dJohnsonSB(1589, delta = 1.37, gamma = 0.43, lambda = 900, xi = 40), size = 1.2, log = TRUE)





dd <- 200:1600
#p=c(200, 1000, 1.5, 0.4, 0.05)
#p=c(494.8, 825.6, 1.4682, 0.3968, 0.05)
epsilon <- MLE.JSB$par[1]
lambda <- MLE.JSB$par[2]
delta <- MLE.JSB$par[3]
gamma <- MLE.JSB$par[4]
size1 <- MLE.JSB$par[5]

z = (dd-epsilon)/lambda
y = (delta/(lambda*sqrt(2*pi)*z*(1-z)))*exp(-0.5*(gamma+delta*log(z/(1-z)))^2)
cy = cumsum(y)
#plot(dd,y, type = 'l')
#plot(dd,cumsum(y), type = 'l')
#summary(z)
#summary(y)
#plot(dd,log(z/(1-z)))

plot(sticky.data.gen1.2022$dd, sticky.data.gen1.2022$cumulative.gen, xlab = 'Degree day', ylab = 'Cumulative leafhoppers/trap/day', pch = 1)
points(sticky.data.gen1.2023$dd, sticky.data.gen1.2023$cumulative.gen, pch = 1, col = 'red')
points(sticky.data.gen1.2024$dd, sticky.data.gen1.2024$cumulative.gen, pch = 1, col = 'blue')
text(x = 250, y = 0.95, labels = 'A. Generation 1', adj = c(0,0))
legend('bottomright', legend = c('2022', '2023', '2024'), pch = 1, col = c('black', 'red', 'blue'))

points(dd,cumsum(y),type = 'l')



plot(sticky.data.gen1.2022$dd, (sticky.data.gen1.2022$CR/sum(sticky.data.gen1.2022$CR)), xlab = 'Degree day', ylab = 'Leafhoppers/trap', pch = 1)
points(sticky.data.gen1.2023$dd, (sticky.data.gen1.2023$CR/sum(sticky.data.gen1.2023$CR)), pch = 1, col = 'red')
points(sticky.data.gen1.2024$dd, (sticky.data.gen1.2024$CR/sum(sticky.data.gen1.2024$CR)), pch = 1, col = 'blue')
text(x = 250, y = 0.95, labels = 'A. Generation 1', adj = c(0,0))
legend('bottomright', legend = c('2022', '2023', '2024'), pch = 1, col = c('black', 'red', 'blue'))
points(dd,y,type = 'l')



gen1.JSB <- function(t, L) {
  M = 1
  (pJohnsonSB(t, gamma = MLE.JSB$par[4], 
              delta = MLE.JSB$par[3], 
              lambda = MLE.JSB$par[2], 
              xi = MLE.JSB$par[1]) - pJohnsonSB(t - L + 1, gamma = MLE.JSB$par[4], 
                                                delta = MLE.JSB$par[3], 
                                                lambda = MLE.JSB$par[2], 
                                                xi = MLE.JSB$par[1])) * M
}


plot(sticky.data.gen1.2022$dd, (sticky.data.gen1.2022$CR/sum(sticky.data.gen1.2022$CR)), xlab = 'Degree day', ylab = 'Leafhoppers/trap', pch = 1)
points(sticky.data.gen1.2023$dd, (sticky.data.gen1.2023$CR/sum(sticky.data.gen1.2023$CR)), pch = 1, col = 'red')
points(sticky.data.gen1.2024$dd, (sticky.data.gen1.2024$CR/sum(sticky.data.gen1.2024$CR)), pch = 1, col = 'blue')
text(x = 250, y = 0.95, labels = 'A. Generation 1', adj = c(0,0))
legend('bottomright', legend = c('2022', '2023', '2024'), pch = 1, col = c('black', 'red', 'blue'))
points(dd,gen1.JSB(dd, 30),type = 'l')






