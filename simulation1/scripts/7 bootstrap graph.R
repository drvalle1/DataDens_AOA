rm(list=ls())
library(colorspace)
set.seed(1)
pink1=lighten('pink',amount=0.8)

#get results
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results tables')
pred=read.csv('6 bootstrap results.csv')

#create plot
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results plots')
png('7 bootstrap graph.png',width=700,height=500)
par(mar=c(4,4,4,1))
plot(boot.width~x,data=pred,type='l',
     cex.lab=3,cex.axis=2,xlim=c(4,4*pi),
     ylab='',cex.main=3,main='Bootstrap (80% interval width)',xlab='')

#add lines and text
thresh=c(5,9.5,10.5)
polygon(c(rep(thresh[1],2),rep(thresh[2],2)),
        c(-3,2,2,-3),col=pink1,border=NA)
polygon(c(rep(thresh[3],2),rep(20,2)),
        c(-3,2,2,-3),col=pink1,border=NA)
lines(boot.width~x,data=pred)
abline(v=thresh,col='red',lty=2)
text(x=5,y=0.8,label='Interpolation',col='red',cex=1.5,pos=4)
text(x=10.5,y=0.8,label='Extrapolation',col='red',cex=1.5,pos=4)
dev.off()
