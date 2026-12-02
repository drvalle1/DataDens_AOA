rm(list=ls())
set.seed(1)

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
for (i in 1:nlulc){
  #split training (without target LULC class)
  ind=which(dat$classe!=lulc[i])
  ind1=sample(ind,size=2000)
  dat.train=dat[ind1,] #2,000 observations
  nrow(dat.train)
  dat.train$train=1
  
  #everything else becomes validation data
  dat.valid=dat[-ind1,]
  dat.valid$train=0
  nrow(dat.valid)
  
  #combine training and validation data
  fim=rbind(dat.valid,dat.train)

  #fit model
  mod=glm(train~SR_B2+SR_B3+SR_B4+SR_B5+SR_B6+SR_B7,data=fim,
          family=binomial(link='logit'))
  dat.valid$prob=as.numeric(predict(mod,newdata=dat.valid,type='response'))
  
  #store results
  tmp=dat.valid
  tmp$scenario=paste0('no ',lulc[i])
  fim1=rbind(fim1,tmp)
}

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix3/LULC/results tables')
write.csv(fim1,'1 calc_prob_glm.csv',row.names=F)
