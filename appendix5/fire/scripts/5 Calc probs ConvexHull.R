rm(list=ls())
library('ggplot2')
library('grDevices')
library('sp')
set.seed(1)

#get data
setwd('/Volumes/drvalle/DataDens_AOA/fire/data')
dat=read.csv('TAN m99b.csv')

#visualize strata
ggplot()+
  geom_tile(data=dat,aes(x=xnew,y=ynew,fill=strata))

#basic settings
nomes.scenarios=c('no unb_1x forest',
                  'no ag','no g1x','no exclusion')
n.scenario=length(nomes.scenarios)

#names of predictor variables
covs=paste0('SR_B',2:7)
ncovs=length(covs)

#fit models for each scenario
fim1=numeric()
for (j in 1:n.scenario){
  print(j)

  #get data
  setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
  dat=read.csv(paste0('1 sim data ',nomes.scenarios[j],'.csv'))
  
  #look at data for each scenario
  print(nomes.scenarios[j])
  print(table(dat[,c('train','strata')]))
  
  #separate datasets
  table(dat$train)
  cond=dat$train==1
  dat.train=dat[cond,covs]
  dat.valid=dat[!cond,covs]
  
  #create convex hull metric
  fim=numeric()
  for (m in 1:(ncovs-1)){
    for (n in (m+1):ncovs){
      hull=chull(dat.train[,m],dat.train[,n])
      hull.closed=c(hull,hull[1])
      hull.closed1=dat.train[hull.closed,]
      #plot(dat.train[,m],dat.train[,n])
      #lines(hull.closed1,col='red')
      test=point.in.polygon(
        point.x=dat.valid[,m],
        point.y=dat.valid[,n],
        pol.x=hull.closed1[,m],
        pol.y=hull.closed1[,n]
      )
      fim=cbind(fim,test>0) #true if inside
    }
  }
  #summarize by calculating mean of convex hull membership
  dat.valid$outside=1-apply(fim,1,mean)
  dat.valid$tipo=nomes.scenarios[j]
  
  #get coordinates, train, strata
  dat.valid$xnew=dat$xnew[!cond]
  dat.valid$ynew=dat$ynew[!cond]
  dat.valid$strata=dat$strata[!cond]
  
  #store results
  fim1=rbind(fim1,dat.valid)
}

#export results
fim2=fim1[,c('outside','tipo','xnew','ynew','strata')]
setwd('/Volumes/drvalle/DataDens_AOA/appendix5/fire/results tables')
write.csv(fim2,'5 Calc probs ConvexHull.csv',row.names=F)