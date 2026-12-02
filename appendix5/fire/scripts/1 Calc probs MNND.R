rm(list=ls())
library('ggplot2')
library('RANN')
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

#names of predictor variables
covs=paste0('SR_B',2:7)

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
  
  #separate datasets
  table(dat$train)
  cond=dat$train==1
  dat.train=dat[cond,covs]
  dat.valid=dat[!cond,covs]
  
  #calculate MNND metric
  res=nn2(data=dat.train,query=dat.valid,k=1)
  dat.valid$nndist=as.vector(res$nn.dists)
  dat.valid$tipo=nomes.scenarios[j]
  
  #get coordinates, train, strata
  dat.valid$xnew=dat$xnew[!cond]
  dat.valid$ynew=dat$ynew[!cond]
  dat.valid$strata=dat$strata[!cond]
  
  #store results
  fim=rbind(fim,dat.valid)
}

#export results
fim1=fim[,c('nndist','tipo','xnew','ynew','strata')]
setwd('/Volumes/drvalle/DataDens_AOA/appendix5/fire/results tables')
write.csv(fim1,'1 Calc probs MNND.csv',row.names=F)