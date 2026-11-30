rm(list=ls())
library('caret')
library('ranger')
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
train_control <- trainControl(
  method = "cv",
  number = 10
)
#grid <- expand.grid(
#  mtry = seq(from=2,to=10,by=2),      # limit here
#  splitrule = 'gini',
#  min.node.size=c(1,5,10,15,20))

for (i in 1:n.scenario){
  #get data
  setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
  dat=read.csv(paste0('1 sim data ',nomes.scenarios[i],'.csv'))
  
  #look at data for each scenario
  print(nomes.scenarios[i])
  print(table(dat[,c('train','strata')]))
  
  #calculate weights
  dat.tmp=dat[,c('train',covs)]

  #standardize covariates
  dat.tmp[,covs]=scale(dat.tmp[,covs])
  #apply(fim[,nomes],2,mean)
  #apply(fim[,nomes],2,sd)
  
  #fit model
  rf_model <- train(
    train~SR_B2+SR_B3+SR_B4+SR_B5+SR_B6+SR_B7,
    data = dat.tmp,
    method = "ranger",
    trControl = train_control,
    tuneLength=10
  )
  
  print(c(nomes.scenarios[i],rf_model$bestTune))
  
  #get predictions
  dat.tmp$prob <- predict(rf_model,newdata=dat.tmp)
  dat.tmp$tipo=nomes.scenarios[i]
  dat.tmp$strata=dat$strata
  #hist(dat.valid$prob)
  
  #store results
  fim=rbind(fim,dat.tmp)
}
stopCluster(cl)
registerDoSEQ()

#mtry,splitrule,min.node.size:
#no unb_1x forest: 2,extratrees,5
#no ag:            2,extratrees,5
#no g1x:           2,extratrees,5
#no exclusion:     2,extratrees,5

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix3/fire/results tables')
write.csv(fim,'4 calc_prob_rf.csv',row.names=F)
