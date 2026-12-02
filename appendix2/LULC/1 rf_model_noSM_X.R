rm(list=ls(all=TRUE)) 
set.seed(1)
library('ranger')
library('terra')

#get prediction data
setwd('/Volumes/drvalle/DataDens_AOA/LULC/data')
ras1=terra::rast('GEE_landsat8.tif')
pred.data <- as.data.frame(ras1, xy = TRUE)

#change names of columns
ind=which(colnames(pred.data)=='x')
colnames(pred.data)[ind]='LON'
ind=which(colnames(pred.data)=='y')
colnames(pred.data)[ind]='LAT'

#lulc classes
lulc=c('all','natural_other','pasture','water')
nlulc=length(lulc)

#names of predictor variables
nomes.cov=paste0('SR_B',2:7)
for (i in 1:nlulc){
  print(i)
  #get data
  if (lulc[i]=='all'){
    nome=paste0('4 rf_data_',lulc[i],'.csv')
  }
  if (lulc[i]!='all'){
    nome=paste0('4 rf_data_no_',lulc[i],'.csv')    
  }
  setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
  dat=read.csv(nome)

  #fit model
  dat1=dat[,c('train',nomes.cov)]
  mod1=ranger(train~.,data=dat1)
  
  #make predictions
  pred.data$pred.prob1=predict(mod1,data=pred.data)$predictions
  
  #export results
  nome=paste0('1 rf_model_noSM_',lulc[i],'.csv')
  if (lulc[i]=='all') nome=gsub('no_','',nome)
  setwd('/Volumes/drvalle/DataDens_AOA/appendix2/LULC')
  write.csv(pred.data[,c('LAT','LON','pred.prob1')],
            nome,row.names=F)  
}

