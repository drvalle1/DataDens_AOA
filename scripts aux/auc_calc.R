#this function calculates the sensitivity (true positive rate) and
#specificity (1-false positive rate) for 10,000 different
#threshold values
sens_spec=function(pred){
  rango=range(pred$criterion)
  criterion.potential=seq(rango[1],rango[2],length.out=10000)
  res=matrix(NA,10000,2)
  for (j in 1:10000){
    #estimated outlier status
    cond=pred$criterion > criterion.potential[j]
    pred$out.estim=ifelse(cond,1,0)
    
    #sensitivity (true positive rate)
    cond1=pred$out.estim==1 & pred$outlier==1
    cond2=pred$outlier==1
    sens=sum(cond1)/sum(cond2)
    
    #specificity (1-false positive rate)
    cond1=pred$out.estim==0 & pred$outlier==0
    cond2=pred$outlier==0
    spec=sum(cond1)/sum(cond2)
    
    #store results
    res[j,]=c(sens,spec)
  }
  colnames(res)=c('sens','spec')
  res
}
#----------------------------------
#this function calculates AUC based on the following vectors:
#a. sensitivity (true positive rate); and
#b. fpr=1-specificity (stands for false positive rate)
auc=function(sens,fpr){
  p1=(sens[-1]+sens[-length(sens)])/2
  p2=abs(fpr[-1]-fpr[-length(fpr)])
  sum(p1*p2)
}