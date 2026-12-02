rm(list=ls())

#get useful functions
setwd('/Volumes/drvalle/DataDens_AOA/scripts aux')
source('auc_calc.R')

#get names
tmp=c('no natural.other','no pasture','no water')
nomes=paste0('classif ',tmp)

fim=data.frame()
for (i in 1:length(nomes)){
  #get data
  setwd('/Volumes/drvalle/DataDens_AOA/appendix5/lulc/results tables')
  nome.arq=paste0('5 ',nomes[i],' ConvexHull.csv')
  pred=read.csv(nome.arq)
  pred$outlier=0

  #define true outlier class  
  if (tmp[i]=='no natural.other'){
    cond=pred$classe=='natural.other'
    pred$outlier[cond]=1      
  }
  if (tmp[i]=='no pasture'){
    cond=pred$classe=='pasture'
    pred$outlier[cond]=1      
  }
  if (tmp[i]=='no water'){
    cond=pred$classe=='water'
    pred$outlier[cond]=1      
  }
  
  #calculate sensitivity (true positive rate) and specificity (1-false positive rate)
  pred$criterion=pred$outside
  res=sens_spec(pred)
  res=rbind(c(1,0),res)

  #visualize ROC
  plot(x=1-res[,2],y=res[,1],main=nomes[i],type='l',
       xlab='FPR',ylab='TPR',cex.axis=2,cex.lab=2,
       xlim=c(0,1),ylim=c(0,1))  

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
setwd('/Volumes/drvalle/DataDens_AOA/appendix5/lulc/results tables')
write.csv(fim,'6 auc ConvexHull.csv',row.names=F)