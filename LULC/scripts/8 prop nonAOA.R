rm(list=ls(all=TRUE)) 
set.seed(1)
library('ggplot2')

#get lulc classes
lulc=c('all','natural.other','water','pasture')
nlulc=length(lulc)

fim=data.frame(lulc=lulc,prop=NA)
for (i in 2:nlulc){
  #import results
  setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
  nome1=paste0('1 classif no ',lulc[i],'.csv')
  if (lulc[i]=='all') nome1=gsub('no ','',nome1)
  dat=read.csv(nome1)

  #threshold
  thresh=0.4602
  thresh1=0.3*0.4602

  #proportion of observations that
  #a. belong to the removed class
  #b. were classified as non-AOA 
  cond=dat$classe==lulc[i]
  ntot=sum(cond)
  cond=dat$classe==lulc[i] & dat$prob<thresh1
  nAOA=sum(cond)
  fim$prop[i]=nAOA/ntot
}
fim

#export results
setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
write.csv(fim,'8 prop nonAOA.csv',row.names=F)