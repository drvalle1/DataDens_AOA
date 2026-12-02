rm(list=ls())
set.seed(15)

setwd('/Volumes/drvalle/DataDens_AOA/simulation2/results tables')
nobs=1000
npar=seq(from=10,to=50,by=20)
for (j in 1:length(npar)){
  #create design matrices
  xmat.train=matrix(rnorm(nobs*npar[j]),nobs,npar[j])
  xmat.pred=matrix(rnorm(nobs*npar[j]),nobs,npar[j])

  #change 2 observations in xmat.pred to be outliers
  xmat.pred[1:2,]=0
  xmat.pred[1:2,npar[j]]=5

  #add training column
  xmat.train1=cbind(xmat.train,1)
  xmat.pred1=cbind(xmat.pred,0)
  colnames(xmat.train1)=colnames(xmat.pred1)=c(paste0('cov',1:npar[j]),'train')
  
  #output data
  fim=rbind(xmat.train1,xmat.pred1)
  nome=paste0('1 sim dat',npar[j],'.csv')
  write.csv(fim,nome,row.names=F)
}



