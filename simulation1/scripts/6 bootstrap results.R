rm(list=ls())
library('ranger')
library('ggplot2')
set.seed(10)

#get data
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results tables')
dat.train=read.csv('4 data sim train.csv')
dat.pred=read.csv('4 data sim pred.csv')
  
#some settings
ntrain=nrow(dat.train)
npred=nrow(dat.pred)
nboot=1000
  
#make bootstrap
z=matrix(NA,npred,nboot)
for (i in 1:nboot){
  print(i)
  ind=sample(1:ntrain,size=ntrain,replace=T)
  dat.train2=dat.train[ind,]
  mod=ranger(y~x,data=dat.train2)
  tmp=predict(mod,data=dat.pred)$predictions
  z[,i]=tmp
}
  
#summarize bootstrap results by calculating the 80% interval width
z1=apply(z,1,quantile,c(0.1,0.9))
dat.pred$boot.width=z1[2,]-z1[1,]
  
#export results
write.csv(dat.pred,'6 bootstrap results.csv',row.names=F)