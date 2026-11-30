rm(list=ls(all=TRUE)) 
set.seed(1)
library('ranger')
library('ggplot2')

#get data
setwd('/Volumes/drvalle/DataDens_AOA/LULC/data')
dat=read.csv('mapbiomas edited2.csv')
nobs=nrow(dat)
table(dat$classe)

#show spatial distribution of these data
plot(LAT~LON,data=dat)

lulc=c('all','natural.other','water','pasture')
nlulc=length(lulc)

for (i in 1:nlulc){
  if (lulc[i]=='all'){
    ind1=sample(1:nrow(dat),size=2000)
  }
  if (lulc[i]!='all'){
    #split training (without target lulc class) and validation data
    ind=which(dat$classe!=lulc[i])
    ind1=sample(ind,size=2000)
  }
  dat.valid=dat[-ind1,]
  dat.valid$train=0
  nrow(dat.valid)
  dat.train=dat[ind1,] #2,000 observations
  nrow(dat.train)
  dat.train$train=1
  
  #calculate ratio
  fim=rbind(dat.valid,dat.train)
  ratio=mean(fim$train); ratio #0.4602
  print(ratio)
  
  #fit model
  mod=ranger(train~SR_B2+SR_B3+SR_B4+SR_B5+SR_B6+SR_B7,data=fim)
  dat.valid$prob=predict(mod,data=dat.valid)$predictions
  
  #export results
  setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
  nome1=paste0('1 classif no ',lulc[i],'.csv')
  if (lulc[i]=='all') nome1=gsub('no ','',nome1)
  write.csv(dat.valid,nome1,row.names=F)
}
