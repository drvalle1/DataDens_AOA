rm(list=ls(all=TRUE)) 
set.seed(1)

#get data
setwd('/Volumes/drvalle/DataDens_AOA/LULC/data')
dat=read.csv('mapbiomas edited2.csv')
nobs=nrow(dat)
table(dat$classe)

#scale data
nomes.features=paste0('SR_B',2:7)
features=scale(dat[,nomes.features])
features1=data.frame(features)
apply(features1,2,mean)
apply(features1,2,sd)
features1$classe=dat$classe

#run PCA and keep first two scores
ind=which(colnames(features1)=='classe')
pca_result=prcomp(features1[,-ind], scale = TRUE)
summary(pca_result) #first 2 components 93%
features1$PC1=pca_result$x[,'PC1']
features1$PC2=pca_result$x[,'PC2']
features1$PC3=pca_result$x[,'PC3']

#subset data
uni.classe=c('natural.other','pasture','water')
nclasse=length(uni.classe)

#make graphs
setwd('/Volumes/drvalle/DataDens_AOA/appendix1')
png('1 PCA.png',width=1000,height=800)
par(mfcol=c(2,3),mar=c(4,2,2,2),oma=c(4,4,1,1))
for (i in 1:nclasse){
  #create data without target class and only with target class
  ind=which(features1$classe==uni.classe[i])
  others=features1[-ind,]
  target=features1[ind,]
  
  #plot results for pc1 and pc2
  plot(PC2~PC1,data=features1,col='transparent',cex.axis=2,xlab='')#,
       #main=uni.classe[i])
  points(PC2~PC1,data=others,col='grey',pch=19,cex=2)
  points(PC2~PC1,data=target,col='red',cex=2)
  
  #plot results for pc1 and pc2
  plot(PC3~PC2,data=features1,col='transparent',cex.axis=2,xlab='')#,
       #main=uni.classe[i])
  points(PC3~PC2,data=others,col='grey',pch=19,cex=2)
  points(PC3~PC2,data=target,col='red',cex=2)
}
dev.off()
