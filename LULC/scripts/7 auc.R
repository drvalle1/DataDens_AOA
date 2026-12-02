rm(list=ls())

#get useful functions
setwd('/Volumes/drvalle/DataDens_AOA/scripts aux')
source('auc_calc.R')

#get names
tmp=c('no natural.other','no pasture','no water')
nomes=paste0('1 classif ',tmp)

fim=data.frame()
for (i in 1:length(nomes)){
  #get data
  setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
  nome.arq=paste0(nomes[i],'.csv')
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
  pred$criterion=1-pred$prob
  res=sens_spec(pred)
  res=rbind(c(1,0),res)
  
  #visualize ROC
  setwd('/Volumes/drvalle/DataDens_AOA/LULC/results plots')
  png(paste0('7 ',tmp[i],'.png'),width=700,height=500)
  par(mar=c(4,5,2,1))
  plot(x=1-res[,2],y=res[,1],main='',type='l',
       xlab='FPR',ylab='TPR',cex.axis=2,cex.lab=2)  
  dev.off()
  
  #calculate AUC
  auc1=auc(sens=res[,'sens'],
           fpr=1-res[,'spec'])
  res1=c(auc1,tmp[i])

  #store results
  fim=rbind(fim,res1)
}
colnames(fim)=c('auc','scenario')

#export results
setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
write.csv(fim,'7 auc.csv',row.names=F)