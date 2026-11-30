rm(list=ls(all=TRUE)) 
set.seed(1)
library('ranger')
library('terra')
library('tictoc')
library('RANN')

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

setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
nomes.cov=paste0('SR_B',2:7)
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
  dat.train1=dat[,c('train',nomes.cov)]
  cond=dat.train1$train==1
  dat.train2=dat.train1[cond,]
  
  res=data.frame(sample.size=sample.size,time=NA)
  for (j in 1:nsample.size){
    ind=sample(1:nrow(pred.data),size=sample.size[j],replace=T)
    pred.data1=pred.data[ind,]
    
    #calculate distances
    tic()
    nn_result=nn2(data=dat.train2[,nomes.cov],
                  query=pred.data1[,nomes.cov],k=1)
    dist1=as.vector(nn_result$nn.dists)
#    length(dist1)
#    dim(pred.data1)
    tmp=toc(quiet=T)
    res$time[j]=tmp$toc-tmp$tic #results in seconds
  }
  
  #store results  
  res$lulc=lulc[i]
  fim=rbind(fim,res)
}

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix6/LULC/p6')
write.csv(fim,'3 MNND comp time.csv',row.names=F)
