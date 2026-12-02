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
setwd('/Volumes/drvalle/DataDens_AOA/LULC/data')
dat=read.csv('mapbiomas edited2.csv')
nobs=nrow(dat)
table(dat$classe)

#show spatial distribution of these data
plot(LAT~LON,data=dat)

#loop over classes
table(dat$classe)
lulc=c('natural.other','pasture','water')
nlulc=length(lulc)

fim1=numeric()
train_control <- trainControl(
  method = "cv",
  number = 10
)

for (i in 1:nlulc){
  #split training (without target LULC class)
  ind=which(dat$classe!=lulc[i])
  ind1=sample(ind,size=2000)
  dat.train=dat[ind1,] #2,000 observations
  nrow(dat.train)
  dat.train$train=1
  
  #everything else becomes validation/prediction data
  dat.valid=dat[-ind1,]
  dat.valid$train=0
  nrow(dat.valid)
  
  #combine datasets
  fim=rbind(dat.valid,dat.train)

  #standardize covariates
  nomes=c('SR_B2','SR_B3','SR_B4','SR_B5','SR_B6','SR_B7')
  fim[,nomes]=scale(fim[,nomes])

  #fit model
  rf_model <- train(
    train~SR_B2+SR_B3+SR_B4+SR_B5+SR_B6+SR_B7,
    data = fim,
    method = "ranger",
    trControl = train_control,
    tuneLength=10
  )
  
  print(c(lulc[i],rf_model$bestTune))
  
  #get predictions
  dat.valid$prob <- predict(rf_model,newdata=dat.valid)

  #store results
  tmp=dat.valid
  tmp$scenario=paste0('no ',lulc[i])
  fim1=rbind(fim1,tmp)
}
stopCluster(cl)
registerDoSEQ()

#Best mtry,splitrule,min.node.size settings:
#natural other: 4,gini,5
#pasture:       2,gini,5
#water:         4,gini,20

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix3/LULC/results tables')
write.csv(fim1,'4 calc_prob_rf.csv',row.names=F)
