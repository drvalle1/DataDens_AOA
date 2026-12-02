rm(list=ls())
library('ranger')
library(colorspace)
set.seed(1)
pink1=lighten('pink',amount=0.8)

#get data
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results tables')
dat.train=read.csv('4 data sim train.csv')
dat.pred=read.csv('4 data sim pred.csv')
ntrain=nrow(dat.train)
  
#fit quantile random forest
mod=ranger(y~x,data=dat.train,quantreg=T)
  
#calculate 80% interval width
z=predict(mod,data=dat.pred,type='quantiles')$predictions
dat.pred$qrf.interv=z[,'quantile= 0.9']-z[,'quantile= 0.1']

#create graph
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results plots')
png('5 QRF graph.png',width=700,height=500)
par(mar=c(4,4,4,1))
plot(qrf.interv~x,data=dat.pred,type='l',
     cex.lab=3,cex.axis=2,xlim=c(4,4*pi),
     ylab='',cex.main=3,main='QRF (80% interval width)',xlab='')

#add lines and text
thresh=c(5,9.5,10.5)
polygon(c(rep(thresh[1],2),rep(thresh[2],2)),
        c(-3,2,2,-3),col=pink1,border=NA)
polygon(c(rep(thresh[3],2),rep(20,2)),
        c(-3,2,2,-3),col=pink1,border=NA)
lines(qrf.interv~x,data=dat.pred)
abline(v=thresh,col='red',lty=2)
text(x=5,y=1.2,label='Interpolation',col='red',cex=1.5,pos=4)
text(x=10.5,y=1.2,label='Extrapolation',col='red',cex=1.5,pos=4)
dev.off()

#export prediction data
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results tables')
write.csv(dat.pred,'5 QRF pred data.csv',row.names=F)