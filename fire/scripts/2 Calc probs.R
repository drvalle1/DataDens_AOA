rm(list=ls())
library('ggplot2')
library('ranger')
set.seed(1)

#get data
setwd('/Volumes/drvalle/DataDens_AOA/fire/data')
dat=read.csv('TAN m99b.csv')

#visualize strata
ggplot()+
  geom_tile(data=dat,aes(x=xnew,y=ynew,fill=strata))

#basic settings
nomes.scenarios=c('no unb_1x forest',
                  'no ag','no g1x','no exclusion')
n.scenario=length(nomes.scenarios)
covs=paste0('SR_B',2:7) #name of predictor variables

#fit models for each scenario
fim=numeric()
for (j in 1:n.scenario){
  print(j)

  #get data
  setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
  dat=read.csv(paste0('1 sim data ',nomes.scenarios[j],'.csv'))

  #look at data for each scenario
  print(nomes.scenarios[j])
  print(table(dat[,c('train','strata')]))
  
  #only keep what I will need
  dat.tmp=dat[,c('train',covs)]

  #fit model and make predictions
  mod.prob=ranger(train~.,data=dat.tmp)
  dat.tmp$prob=predict(mod.prob,data=dat.tmp)$predictions
  dat.tmp$tipo=nomes.scenarios[j]
  
  #get coordinates, train, strata
  dat.tmp$xnew=dat$xnew
  dat.tmp$ynew=dat$ynew
  dat.tmp$train=dat$train
  dat.tmp$strata=dat$strata
  
  #store results
  fim=rbind(fim,dat.tmp)
}

#export results
fim1=fim[,c('prob','tipo','xnew','ynew','train','strata')]
setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
write.csv(fim1,'2 Calc probs.csv',row.names=F)