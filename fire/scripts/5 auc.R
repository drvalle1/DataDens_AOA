rm(list=ls())
library('ranger')

#get auxiliary functions
setwd('/Volumes/drvalle/DataDens_AOA/scripts aux')
source('auc_calc.R')

#get data
setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
dat2=read.csv('2 Calc probs.csv')

#get names
nomes=unique(dat2$tipo)
#remove no exclusion scenario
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
  
  #spatially smooth probabilities
  mod=ranger(prob~xnew+ynew,data=pred)
  pred$prob=predict(mod,data=pred)$predictions
  
  #calculate sensitivity (aka true positive rate) and specificity (1-false positive rate)
  pred$criterion=1-pred$prob
  res=sens_spec(pred)
  res=rbind(c(1,0),res)
  
  #plot ROC
  setwd('/Volumes/drvalle/DataDens_AOA/fire/results plots')
  png(paste0('5 ',nomes[i],'.png'),width=700,height=500)
  par(mar=c(4,5,2,1))
  plot(x=1-res[,2],y=res[,1],main='',type='l',
       xlab='FPR',ylab='TPR',cex.axis=2,cex.lab=2)  
  dev.off()
  
  #calculate AUC
  auc1=auc(sens=res[,'sens'],fpr=1-res[,'spec'])
  fim=rbind(fim,c(auc1,nomes[i]))
}
colnames(fim)=c('auc','scenario')
fim

#export results
setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
write.csv(fim,'5 auc.csv',row.names=F)