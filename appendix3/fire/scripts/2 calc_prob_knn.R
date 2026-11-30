rm(list=ls())
library('caret')
library('doParallel')
set.seed(1)

#set up parallel stuff
cores <- 13#parallel::detectCores() # Detect number of cores
cl <- makeCluster(cores - 1) # Create cluster (usually cores - 1)
registerDoParallel(cl) # Register for foreach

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
train_control = trainControl(method='cv',number=10)
grid <- expand.grid(k = seq(from=5,to=100,by=5))

for (i in 1:n.scenario){
  #get data
  setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
  dat=read.csv(paste0('1 sim data ',nomes.scenarios[i],'.csv'))
  
  #look at data for each scenario
  print(nomes.scenarios[i])
  print(table(dat[,c('train','strata')]))
  
  #calculate weights
  dat.tmp=dat[,c('train',covs)]
  dat.tmp$train=as.factor(dat.tmp$train)
  
  #standardize covariates
  dat.tmp[,covs]=scale(dat.tmp[,covs])
  #apply(fim[,nomes],2,mean)
  #apply(fim[,nomes],2,sd)
  
  #fit model
  knn.pred=train(train~SR_B2+SR_B3+SR_B4+SR_B5+SR_B6+SR_B7,
                 data=dat.tmp,
                 method='knn',
                 trControl=train_control, 
                 tuneGrid = grid)
  print(c(i,nomes.scenarios[i],knn.pred$bestTune))

  #fit model and make predictions
  dat.tmp$prob <- predict(knn.pred,newdata=dat.tmp,type='prob')[,'1']
  dat.tmp$tipo=nomes.scenarios[i]
  
  #get coordinates, train, strata
  dat.tmp$xnew=dat$xnew
  dat.tmp$ynew=dat$ynew
  dat.tmp$train=dat$train
  dat.tmp$strata=dat$strata
  
  #store results
  fim=rbind(fim,dat.tmp)
}
stopCluster(cl)
registerDoSEQ()

#k:
#no unb_1x forest: 100
#no ag: 100
#no g1x: 100
#no exclusion: 100

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix3/fire/results tables')
write.csv(fim,'2 calc_prob_knn.csv',row.names=F)
