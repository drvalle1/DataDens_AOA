rm(list=ls())

#get useful functions
setwd('/Volumes/drvalle/DataDens_AOA/scripts aux')
source('auc_calc.R')

#get names of methods
nomes.met=c('glm','knn','nnet','rf')

fim=data.frame()
for (i in 1:length(nomes.met)){
  #get data
  setwd('/Volumes/drvalle/DataDens_AOA/appendix3/LULC/results tables')
  nome.arq=paste0(i, ' calc_prob_',nomes.met[i],'.csv')
  pred=read.csv(nome.arq)
  pred$outlier=0

  #get scenarios
  uni.scenario=unique(pred$scenario)
  nscenario=length(uni.scenario)
  for (j in 1:nscenario){
    print(c(nomes.met[i],uni.scenario[j]))
    cond=pred$scenario==uni.scenario[j]
    pred1=pred[cond,]

    #define true outlier class  
    if (uni.scenario[j]=='no natural.other'){
      cond=pred1$classe=='natural.other'
      pred1$outlier[cond]=1      
    }
    if (uni.scenario[j]=='no pasture'){
      cond=pred1$classe=='pasture'
      pred1$outlier[cond]=1      
    }
    if (uni.scenario[j]=='no water'){
      cond=pred1$classe=='water'
      pred1$outlier[cond]=1      
    }
    
    #calculate sensitivity (true positive rate) and specificity (1-false positive rate)
    pred1$criterion=1-pred1$prob
    res=sens_spec(pred1)
    res=rbind(c(1,0),res)
    
    #visualize ROC
    plot(x=1-res[,2],y=res[,1],main='',type='l',
         xlab='FPR',ylab='TPR',cex.axis=2,cex.lab=2)  

    #calculate AUC
    auc1=auc(sens=res[,'sens'],
             fpr=1-res[,'spec'])
    res1=c(auc1,nomes.met[i],uni.scenario[j])
    
    #store results
    fim=rbind(fim,res1)
  }
}

#export results
colnames(fim)=c('auc','method','scenario')
setwd('/Volumes/drvalle/DataDens_AOA/appendix3/LULC/results tables')
write.csv(fim,'5 auc.csv',row.names=F)
