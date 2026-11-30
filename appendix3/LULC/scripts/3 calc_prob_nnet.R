rm(list=ls())
library('caret')
#library('nnet')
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
  number = 10,
  classProbs = TRUE
)

grid <- expand.grid(
  size = seq(from=1,to=12,by=3),      # limit here
  decay = c(0, 0.01, 0.1)
)

for (i in 1:nlulc){
  #split training (without target LULC class)
  ind=which(dat$classe!=lulc[i])
  ind1=sample(ind,size=2000)
  dat.train=dat[ind1,] #2,000 observations
  nrow(dat.train)
  dat.train$train='x1'
  
  #everything else becomes validation data
  dat.valid=dat[-ind1,]
  dat.valid$train='x0'
  nrow(dat.valid)
  
  #calculate ratio
  fim=rbind(dat.valid,dat.train)
  fim$train=as.factor(fim$train)
  
  #standardize covariates
  nomes=c('SR_B2','SR_B3','SR_B4','SR_B5','SR_B6','SR_B7')
  fim[,nomes]=scale(fim[,nomes])
  #apply(fim[,nomes],2,mean)
  #apply(fim[,nomes],2,sd)
  
  #fit model
  nn_model <- train(
    train~SR_B2+SR_B3+SR_B4+SR_B5+SR_B6+SR_B7,
    data = fim,
    method = "nnet",
    trControl = train_control,
    tuneGrid = grid,
    trace = FALSE,
    maxit=100
  )
  
  print(c(lulc[i],nn_model$bestTune))
  
  #get predictions
  dat.valid$prob <- predict(nn_model,newdata=dat.valid,type='prob')[,'x1']
  #hist(dat.valid$prob)
  boxplot(prob~classe,data=dat.valid,las=2,main=lulc[i])
  
  #store results
  tmp=dat.valid
  tmp$scenario=paste0('no ',lulc[i])
  fim1=rbind(fim1,tmp)
}
#size,decay:
#natural other: 7 , 0.1
#pasture:       1 , 0.01
#water:         1 , 0.01
stopCluster(cl)
registerDoSEQ()

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix3/LULC/results tables')
write.csv(fim1,'3 calc_prob_nnet.csv',row.names=F)

