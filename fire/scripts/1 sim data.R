rm(list=ls())
library('ggplot2')
library('ranger')
set.seed(1)

#basic settings
n.sample=180

#get data
setwd('/Volumes/drvalle/DataDens_AOA/fire/data')
dat=read.csv('TAN m99b.csv')
nobs=nrow(dat); nobs
dat$id=1:nobs

#get info strata
strata=unique(dat$strata); strata

#visualize strata
ggplot()+
  geom_tile(data=dat,aes(x=xnew,y=ynew,fill=strata))

#create scenarios
scenarios=list()
#undisturbed forest and 1x burned forest are kind of similar
scenarios[[1]]=c('ag','>1x') #no unb_1x forest
scenarios[[2]]=c('forest','1x','>1x') #no ag
scenarios[[3]]=c('ag','forest','1x') #no >1x
scenarios[[4]]=c('ag','forest','1x','>1x') #all
nscenario=length(scenarios)
nomes.scenarios=c('no unb_1x forest','no ag',
                  'no g1x','no exclusion')

#run simulations
setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
for (j in 1:nscenario){
  #select n.sample random locations within each strata
  strata1=scenarios[[j]]
  nstrata=length(strata1)
  ind1=numeric()
  for (k in 1:nstrata){
    cond=dat$strata==strata1[k]
    tmp=dat[cond,]
    ind=sample(1:nrow(tmp),size=n.sample/nstrata)
    ind1=c(ind1,tmp$id[ind])
  }
  dat1=dat
  dat1$train=0
  dat1$train[ind1]=1
  print(c(j,table(dat1$train)))
  
  #export results
  nome=paste0('1 sim data ',nomes.scenarios[j],'.csv')
  ind=which(colnames(dat1)%in%c('id'))
  print(unique(dat1$strata[dat1$train==1]))
  write.csv(dat1[,-ind],nome,row.names=F)
}

#all simulated datasets have
#180 training observations
#4586-180 prediction data

#therefore, threshold is:
mean(dat1$train) #0.03924989
180/4586
