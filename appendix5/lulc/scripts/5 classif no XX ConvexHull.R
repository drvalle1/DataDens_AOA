rm(list=ls(all=TRUE)) 
set.seed(1)
library('grDevices')
library('ggplot2')

#get data
setwd('/Volumes/drvalle/DataDens_AOA/LULC/data')
dat=read.csv('mapbiomas edited2.csv')
nobs=nrow(dat)
table(dat$classe)

#show spatial distribution of these data
plot(LAT~LON,data=dat)

lulc=c('all','natural.other','water','pasture')
nlulc=length(lulc)
nomes.cov=c('SR_B2','SR_B3','SR_B4','SR_B5','SR_B6','SR_B7')
ncovs=length(nomes.cov)

for (i in 1:nlulc){
  if (lulc[i]=='all'){
    #split training and validation data
    ind1=sample(1:nrow(dat),size=2000)
  }
  if (lulc[i]!='all'){
    #split training (without target lulc class) and validation data
    ind=which(dat$classe!=lulc[i])
    ind1=sample(ind,size=2000)
  }
  dat.valid=dat[-ind1,nomes.cov]
  dat.valid$train=0
  nrow(dat.valid)
  dat.train=dat[ind1,nomes.cov] #2,000 observations
  nrow(dat.train)
  dat.train$train=1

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
  #summarize by calculating average of convex hull membership variable
  dat.valid$outside=1-apply(fim,1,mean)
  dat.valid$classe=dat$classe[-ind1]
    
  #export results
  setwd('/Volumes/drvalle/DataDens_AOA/appendix5/lulc/results tables')
  nome1=paste0('5 classif no ',lulc[i],' ConvexHull.csv')
  if (lulc[i]=='all') nome1=gsub('no ','',nome1)
  write.csv(dat.valid,nome1,row.names=F)
}
