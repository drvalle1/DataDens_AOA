rm(list=ls())
library('ggplot2')
set.seed(10)

#get auxiliary functions
setwd('/Volumes/drvalle/DataDens_AOA/scripts aux')
source('auc_calc.R')

#get data
setwd('/Volumes/drvalle/DataDens_AOA/simulation1/results tables')
pred=read.csv('10 data density pred data.csv')
pred$outlier=0
  
#define true outlier class  
cond=(pred$x > 5 & pred$x < 9.5) | pred$x>10.5
pred$outlier[cond]=1      

#calculate sensitivity (true positive rate) and specificity (1-false positive rate)
pred$criterion=1-pred$prob
res=sens_spec(pred)
res=rbind(c(1,0),res)

#visualize ROC
tmp=1-res[,'spec']
plot(tmp,res[,'sens'],type='l')

#calculate AUC
auc1=auc(sens=res[,'sens'],
         fpr=1-res[,'spec'])
auc1

