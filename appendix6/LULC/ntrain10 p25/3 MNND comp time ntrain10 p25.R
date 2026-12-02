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

#get covariate info
nomes.cov=paste0('SR_B',2:7)
ncov=length(nomes.cov)

#create random matrix for additional covariates
xmat.rnd=matrix(rnorm(nrow(pred.data)*(25-ncov)),nrow(pred.data),25-ncov)
colnames(xmat.rnd)=paste0('SR_RND',1:(25-ncov))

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
  
  #prepare training data
  cond=dat$train==1
  tmp=dat[cond,]
  
  #increase training data by 10x
  dat1=rbind(tmp,tmp,tmp,tmp,
             tmp,tmp,tmp,tmp,
             tmp,tmp)
  dat2=cbind(dat1[,nomes.cov],xmat.rnd[1:nrow(dat1),])

  #evaluate time for prediction datasets of different sizes
  res=data.frame(sample.size=sample.size,time=NA)
  for (j in 1:nsample.size){
    ind=sample(1:nrow(pred.data),size=sample.size[j],replace=T)
    pred.data1=cbind(pred.data[ind,nomes.cov],xmat.rnd[ind,])

    #calculate distances
    tic()
    nn_result=nn2(data=dat2,query=pred.data1,k=1)
    dist1=as.vector(nn_result$nn.dists)
    tmp=toc(quiet=T)
    res$time[j]=tmp$toc-tmp$tic #results in seconds
  }
  
  #store results  
  res$lulc=lulc[i]
  fim=rbind(fim,res)
}

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix6/LULC/ntrain10 p25')
write.csv(fim,'3 MNND comp time ntrain10 p25.csv',row.names=F)
