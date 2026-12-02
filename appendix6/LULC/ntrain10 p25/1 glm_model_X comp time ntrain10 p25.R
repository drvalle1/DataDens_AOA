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
  dat1=dat[,c('train',nomes.cov)]
  cond=dat1$train==1
  tmp=dat1[cond,]
  
  #increase training data by 10 fold
  dat.train=rbind(tmp,tmp,tmp,tmp,
                  tmp,tmp,tmp,tmp,
                  tmp,tmp)
  dat.not.train=dat1[!cond,]
  
  #combine data and fit model
  dat1=rbind(dat.train,dat.not.train)
  dat2=cbind(dat1,xmat.rnd[1:nrow(dat1),])
  mod1=glm(train~.,data=dat2)
  
  #evaluate time for prediction datasets of different sizes
  res=data.frame(sample.size=sample.size,time=NA)
  for (j in 1:nsample.size){
    ind=sample(1:nrow(pred.data),size=sample.size[j],replace=T)
    pred.data1=cbind(pred.data[ind,nomes.cov],xmat.rnd[ind,])

    #make predictions and time results
    tic()
    pred.data1$pred.prob1=predict(mod1,newdata=pred.data1)
    tmp=toc(quiet=T)
    res$time[j]=tmp$toc-tmp$tic #results in seconds
  }

  #store results  
  res$lulc=lulc[i]
  fim=rbind(fim,res)
}

#export results
setwd('/Volumes/drvalle/DataDens_AOA/appendix6/LULC/ntrain10 p25')
write.csv(fim,'1 glm_model_X comp time ntrain10 p25.csv',row.names=F)
