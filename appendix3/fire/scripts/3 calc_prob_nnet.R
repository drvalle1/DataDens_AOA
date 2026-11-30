rm(list=ls())
library('caret')
library('nnet')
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
  number = 10,
  classProbs = TRUE
)

grid <- expand.grid(
  size = seq(from=1,to=12,by=3),      # limit here
  decay = c(0, 0.01, 0.1)
)

for (i in 1:n.scenario){
  #get data
  setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
  dat=read.csv(paste0('1 sim data ',nomes.scenarios[i],'.csv'))
  
  #look at data for each scenario
  print(nomes.scenarios[i])
  print(table(dat[,c('train','strata')]))
  
  #calculate weights
  dat.tmp=dat[,c('train',covs)]
  dat.tmp$train=ifelse(dat.tmp$train==1,'x1','x0')

  #standardize covariates
  dat.tmp[,covs]=scale(dat.tmp[,covs])
  #apply(fim[,nomes],2,mean)
  #apply(fim[,nomes],2,sd)
  
  #fit model
  nn_model <- train(
    train~SR_B2+SR_B3+SR_B4+SR_B5+SR_B6+SR_B7,
    data = dat.tmp,
    method = "nnet",
    trControl = train_control,
    tuneGrid = grid,
    trace = FALSE,
    maxit=100
  )
  
  print(c(nomes.scenarios[i],nn_model$bestTune))
  
  #get predictions
  dat.tmp$prob <- predict(nn_model,newdata=dat.tmp,type='prob')[,'x1']
  #hist(dat.tmp$prob)
  #boxplot(prob~classe,data=dat.tmp,las=2,main=nomes.scenarios[i])
  
  #store results
  dat.tmp$tipo=nomes.scenarios[i]
  dat.tmp$strata=dat$strata
  fim=rbind(fim,dat.tmp)
}
#size,decay:
#no unb_1x forest: 4 , 0.01
#no ag:            1 , 0.1
#no g1x:           1 , 0.1
#no exclusion:     1 , 0.1
stopCluster(cl)
registerDoSEQ()

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix3/fire/results tables')
write.csv(fim,'3 calc_prob_nnet.csv',row.names=F)

