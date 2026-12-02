rm(list=ls())
library('ranger')
set.seed(1)

#get data
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results tables')
dat=read.csv('1 sim data.csv')

#thresholds for interpolation and extrapolation areas
thresh=c(5,9.5,10.5)
cond=dat$x<thresh[1] | (dat$x>thresh[2] & dat$x<thresh[3])
dat.train=dat[cond,]

#create prediction data
n=2000
x=seq(from=4,to=4*pi,length.out=n)
dat.pred=data.frame(x=x)

#export results
write.csv(dat.train,'4 data sim train.csv',row.names=F)
write.csv(dat.pred,'4 data sim pred.csv',row.names=F)