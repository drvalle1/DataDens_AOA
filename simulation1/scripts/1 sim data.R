rm(list=ls())
library('mgcv')
library('ranger')
library('e1071')
library('GPfit')
set.seed(1)

#simulate predictor variable and mean
n=2000
x=seq(from=4,to=4*pi,length.out=n)
media=sin(x)

#simulate and visualize response variable
y=rnorm(n,media,sd=0.2)
plot(x,y)
abline(v=c(5,9.5),col='red')

#eliminate interpolation area
dat=data.frame(x=x,y=y)
cond=dat$x>5 & dat$x<9.5
dat1=dat[!cond,]
plot(y~x,data=dat1)

#eliminate extrapolation area
cond=dat1$x>10.5
dat2=dat1[!cond,]; dim(dat2)
plot(y~x,data=dat,xlim=c(4,4*pi),col='grey',ylim=c(-2,1.5))
points(y~x,data=dat2)
abline(v=c(5,9.5,10.5),col='red')

#fit GAM
mod2=gam(y~s(x),data=dat2)
pred2=predict(mod2,newdata=dat)
lines(dat$x,pred2,col='orange',lwd=2)

#fit RF
mod3=ranger(y~x,data=dat2)
pred3=predict(mod3,data=dat)$predictions
lines(dat$x,pred3,col='blue',lwd=2)

#fit SVM
mod4=svm(y~x,data=dat2,kernel='radial')
pred4=predict(mod4,newdata=dat)
lines(dat$x,pred4,col='brown',lwd=2)

#standardize x
max.x=max(dat2$x)
dat2$x.rango=dat2$x/max.x
dat$x.rango=dat$x/max.x

#fit GP
mod5=GP_fit(dat2$x.rango,dat2$y)
pred5=predict(mod5,dat$x.rango)#matrix(dat$x.rango,nrow=nrow(dat),ncol=1))
lines(dat$x,pred5$Y_hat,col='green',lwd=2)

#store results in a single data frame
dat$pred.gam=pred2
dat$pred.rf=pred3
dat$pred.svm=pred4
dat$pred.gp=pred5$Y_hat

#export results
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results tables')
write.csv(dat,'1 sim data.csv',row.names=F)
