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
ncov=length(covs)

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

  #calculate stuff for mahalanobis distance and
  #whiten the predictor variables
  R=chol(var(dat.train))
  Wt <- backsolve(R, diag(ncov))
  dat.train.w=data.matrix(dat.train)%*%Wt
  dat.valid.w=data.matrix(dat.valid)%*%Wt
  
  #calculate MNND Mahal. metric
  res=nn2(data=dat.train.w,query=dat.valid.w,k=1)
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
write.csv(fim1,'3 Calc probs MNND maha.csv',row.names=F)