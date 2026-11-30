rm(list=ls(all=TRUE)) 
set.seed(1)
library('ranger')
library('ggplot2')
library('terra')

#get data
setwd('/Volumes/drvalle/DataDens_AOA/LULC/data')
dat.train=read.csv('mapbiomas edited2.csv')
nobs=nrow(dat.train)
table(dat.train$classe)

#show spatial distribution of these data
plot(LAT~LON,data=dat.train)

#get training data and train LULC model
dat.train$classe=as.factor(dat.train$classe)
mod.lulc=ranger(classe~SR_B2+SR_B3+SR_B4+SR_B5+SR_B6+SR_B7,
                data=dat.train,probability=TRUE)

#get prediction data
ras1=terra::rast('GEE_landsat8.tif')
df <- as.data.frame(ras1, xy = TRUE)

#combine datasets
pred = predict(mod.lulc,data=df)
pred1=pred$predictions

#calculate main class
func=function(x){
  ind=which(x==max(x))
  if (length(ind)>1) ind=sample(ind,size=1)
  names(x)[ind]
}
pred2=unlist(apply(pred1,1,func))

#store these results
table(pred2)
df$pred=pred2
df1=cbind(df,pred1)

#export results
setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
write.csv(df1[,c('x','y','pred','forest','natural.other','pasture','water')],
          '3 pred all.csv',row.names=F)