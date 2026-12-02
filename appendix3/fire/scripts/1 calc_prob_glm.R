rm(list=ls())
set.seed(1)

#get data
setwd('/Volumes/drvalle/DataDens_AOA/fire/data')
dat=read.csv('TAN m99b.csv')
nobs=nrow(dat)
table(dat$strata)

#visualize strata
ggplot()+
  geom_tile(data=dat,aes(x=xnew,y=ynew,fill=strata))

#basic settings
nomes.scenarios=c('no unb_1x forest',
                  'no ag','no g1x','no exclusion')
n.scenario=length(nomes.scenarios)
covs=paste0('SR_B',2:7)

#fit models for each scenario
fim=numeric()
for (i in 1:n.scenario){
  print(i)
  
  #get data
  setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
  dat=read.csv(paste0('1 sim data ',nomes.scenarios[i],'.csv'))
  
  #look at data for each scenario
  print(nomes.scenarios[i])
  print(table(dat[,c('train','strata')]))
  
  #just keep relevant variables
  dat.tmp=dat[,c('train',covs)]
  
  #ensure response is factor
  dat.tmp$train=as.factor(dat.tmp$train)  
  
  #standardize covariates
  dat.tmp[,covs]=scale(dat.tmp[,covs])
  
  #fit model and make predictions
  mod.prob=glm(train~.,data=dat.tmp,family=binomial(link='logit'))
  dat.tmp$prob=predict(mod.prob,data=dat.tmp,type='response')
  dat.tmp$tipo=nomes.scenarios[i]
  
  #get coordinates, train, strata
  dat.tmp$xnew=dat$xnew
  dat.tmp$ynew=dat$ynew
  dat.tmp$train=dat$train
  dat.tmp$strata=dat$strata
  
  #store results
  fim=rbind(fim,dat.tmp)
}

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix3/fire/results tables')
write.csv(fim,'1 calc_prob_glm.csv',row.names=F)
