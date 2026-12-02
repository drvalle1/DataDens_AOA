rm(list=ls())
library(colorspace)
set.seed(1)
pink1=lighten('pink',amount=0.8)

#get data
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results tables')
dat=read.csv('1 sim data.csv')

#thresholds for interpolation and extrapolation areas
thresh=c(5,9.5,10.5)
cond=dat$x<thresh[1] | (dat$x>thresh[2] & dat$x<thresh[3])
dat1=dat[cond,]

#create model structure uncertainty graph
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results plots')
png('2 sim data plot.png',width=700,height=500)
par(mar=c(4,4,1,1))
plot(y~x,data=dat,xlim=c(4,4*pi),col='grey',ylim=c(-2,1.5),
     cex.lab=3,cex.axis=2)
polygon(c(rep(thresh[1],2),rep(thresh[2],2)),
        c(-3,2,2,-3),col=pink1,border=NA)
polygon(c(rep(thresh[3],2),rep(20,2)),
        c(-3,2,2,-3),col=pink1,border=NA)
points(y~x,data=dat,col='grey')
points(y~x,data=dat1)
abline(v=thresh,col='red',lty=2)

#show model results
lines(pred.gam~x,data=dat,col='orange',lwd=2) #GAM
lines(pred.rf~x,data=dat,col='cyan',lwd=2) #RF
lines(pred.svm~x,data=dat,col='blue',lwd=2) #SVM
lines(pred.gp~x,data=dat,col='brown',lwd=2) #GP

#add text
text(x=5,y=1.5,label='Interpolation',col='red',cex=1.5,pos=4)
text(x=10.5,y=1.5,label='Extrapolation',col='red',cex=1.5,pos=4)
text(x=8.3,y=1.2*max(dat$pred.gam),label='GAM',col='orange',cex=2)
text(x=7.3,y=1*min(dat$pred.rf),label='RF',col='cyan',cex=2)
text(x=8.7,y=1.6*max(dat$pred.gp),label='GP',col='brown',cex=2)
text(x=9.0,y=-0.2,label='SVM',col='blue',cex=2)

dev.off()
