rm(list=ls())
set.seed(1)
library(colorspace)
pink1=lighten('pink',amount=0.8)

#get data
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results tables')
dat=read.csv('1 sim data.csv')

#thresholds for interpolation and extrapolation areas
thresh=c(5,9.5,10.5)
cond=dat$x<thresh[1] | (dat$x>thresh[2] & dat$x<thresh[3])
dat1=dat[cond,]

#create data plot
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results plots')
png('3 data orig plot.png',width=700,height=500)
par(mar=c(4,4,4,1))
plot(y~x,data=dat,xlim=c(4,4*pi),col='grey',ylim=c(-2,1.5),
     cex.lab=3,cex.axis=2,cex.main=3,main='Data',xlab='',ylab='')
abline(v=thresh,col='red',lty=2)
polygon(c(rep(thresh[1],2),rep(thresh[2],2)),
        c(-3,2,2,-3),col=pink1,border=NA)
polygon(c(rep(thresh[3],2),rep(20,2)),
        c(-3,2,2,-3),col=pink1,border=NA)
points(y~x,data=dat,col='grey')
points(y~x,data=dat1)

#add text
text(x=5,y=1.5,label='Interpolation',col='red',cex=1.5,pos=4)
text(x=10.5,y=1.5,label='Extrapolation',col='red',cex=1.5,pos=4)

dev.off()
