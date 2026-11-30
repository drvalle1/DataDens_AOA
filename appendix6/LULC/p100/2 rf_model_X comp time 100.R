rm(list=ls(all=TRUE)) 
set.seed(1)
library('ranger')
library('terra')
library('tictoc')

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
sample.size=10^(2:6)
nsample.size=length(sample.size)

#covariate info
nomes.cov=paste0('SR_B',2:7)
ncov=length(nomes.cov)

#create random matrix for additional covariates
xmat.rnd=matrix(rnorm(nrow(pred.data)*(100-ncov)),nrow(pred.data),100-ncov)
colnames(xmat.rnd)=paste0('SR_RND',1:(100-ncov))

setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
fim=numeric()
for (i in 1:nlulc){
  print(i)
  #get data
  if (lulc[i]=='all'){
    nome=paste0('4 rf_data_',lulc[i],'.csv')
  }
  if (lulc[i]!='all'){
    nome=paste0('4 rf_data_no_',lulc[i],'.csv')    
  }
  dat=read.csv(nome)

  #fit model 1
  dat1=cbind(dat[,c('train',nomes.cov)],xmat.rnd[1:nrow(dat),])
  mod1=ranger(train~.,data=dat1)
  
  res=data.frame(sample.size=sample.size,time=NA)
  for (j in 1:nsample.size){
    ind=sample(1:nrow(pred.data),size=sample.size[j],replace=T)
    pred.data1=cbind(pred.data[ind,],xmat.rnd[ind,])

    #make predictions for model 1
    tic()
    pred.data1$pred.prob1=predict(mod1,data=pred.data1)$predictions
    tmp=toc(quiet=T)
    res$time[j]=tmp$toc-tmp$tic #results in seconds
  }

  #store results  
  res$lulc=lulc[i]
  fim=rbind(fim,res)
}
fim

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix6/LULC/p100')
write.csv(fim,'2 rf_model_X comp time 100.csv',row.names=F)
