rm(list=ls())

#get useful functions
setwd('/Volumes/drvalle/DataDens_AOA/scripts aux')
source('auc_calc.R')

#get data
setwd('/Volumes/drvalle/DataDens_AOA/appendix5/fire/results tables')
dat2=read.csv('5 Calc probs ConvexHull.csv')

#get names
nomes=unique(dat2$tipo)
#remove no exclusion
ind=which(nomes=='no exclusion')
nomes=nomes[-ind]

fim=data.frame()
for (i in 1:length(nomes)){
  cond=dat2$tipo==nomes[i]
  pred=dat2[cond,]
  pred$outlier=0

  #define true outlier class  
  if (nomes[i]=='no unb_1x forest'){
    cond=pred$strata%in%c('1x','forest')
    pred$outlier[cond]=1      
  }
  if (nomes[i]=='no ag'){
    cond=pred$strata=='ag'
    pred$outlier[cond]=1      
  }
  if (nomes[i]=='no g1x'){
    cond=pred$strata=='>1x'
    pred$outlier[cond]=1      
  }
  
  #calculate sensitivity (true positive rate) and specificity (1-false positive rate)
  pred$criterion=pred$outside
  res=sens_spec(pred)
  res=rbind(c(1,0),res)
  
  #visualize ROC
  plot(x=1-res[,2],y=res[,1],type='l',
       xlab='FPR',ylab='TPR',cex.axis=2,cex.lab=2,
       main=nomes[i])  
  
  #calculate AUC
  auc1=auc(sens=res[,'sens'],
           fpr=1-res[,'spec'])
  res1=c(auc1,nomes[i])

  #store results
  fim=rbind(fim,res1)
}
fim

#export results
colnames(fim)=c('auc','scenario')
setwd('/Volumes/drvalle/DataDens_AOA/appendix5/fire/results tables')
write.csv(fim,'6 auc ConvexHull.csv',row.names=F)