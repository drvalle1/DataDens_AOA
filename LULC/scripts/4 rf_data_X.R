rm(list=ls(all=TRUE)) 
set.seed(1)
library('ranger')
library('ggplot2')
library('terra')

#get data
setwd('/Volumes/drvalle/DataDens_AOA/LULC/data')
dat=read.csv('mapbiomas edited2.csv')
nobs=nrow(dat)
table(dat$classe)

#show spatial distribution of these data
plot(LAT~LON,data=dat)

#get prediction data
df <- read.csv('sample_points_GEE.csv')
df$train=0

#get coordinates for prediction data
coord=read.csv('sample_points.csv')
df$LAT=coord$latitude
df$LON=coord$longitude

#do analysis for each scenario
table(dat$classe)
classes=c('all','natural.other','pasture','water')
classes1=gsub('\\.','_',classes)
nclasses=length(classes)
for (i in 1:nclasses){
  #split training without target LULC and validation data
  if (classes[i]=='all'){
    ind1=sample(1:nrow(dat),size=2000)
  }
  if (classes[i]!='all'){
    ind=which(dat$classe!=classes[i])
    ind1=sample(ind,size=2000)
  }
  dat.train=dat[ind1,] #2,000 observations
  nrow(dat.train)
  dat.train$train=1
  table(dat.train$classe)

  #just keep the information that I will need
  nomes=c('LON','LAT',"SR_B2","SR_B3","SR_B4","SR_B5","SR_B6","SR_B7",'train')
  fim=rbind(dat.train[,nomes],df[,nomes])

  #export data for RF in GEE
  setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
  nome=paste0('4 rf_data_no_',classes1[i],'.csv')
  if (classes1[i]=='all') nome=gsub('no_','',nome)
  write.csv(fim,nome,row.names=F)
}
