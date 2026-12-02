rm(list=ls())
library(ranger)
library('ggplot2')
library(hrbrthemes)
set.seed(10)

#basic settings
setwd('/Volumes/drvalle/DataDens_AOA/simulation2/results tables')
npar=seq(from=10,to=50,by=20)
plot.fim=list()
for (j in 1:length(npar)){
  #get data
  nome=paste0('1 sim dat',npar[j],'.csv')
  dat=read.csv(nome)
  
  #fit model
  mod=ranger(train~.,data=dat)
  dat$prob=predict(mod,data=dat)$predictions
  
  #plot results
  rango=range(dat$prob)
  train=dat[dat$train==1,]
  pred=dat[dat$train==0,]
  print(range(pred$prob))
  plot1 <- ggplot() +
    geom_histogram(data=pred[-c(1:2),], #without two outliers
                   aes(x=prob),binwidth=0.01, 
                   fill="#69b3a2", color="#e9ecef", alpha=0.9) +
    theme_ipsum() +
    ggtitle(npar[j])+
    xlim(c(0,0.35))+
    ylab('')+xlab('')+
    #show 2 outliers
    geom_vline(xintercept = pred$prob[1:2], linetype="solid", 
               color = "red")+
    theme(panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      axis.text.x = element_text(size = 25),
      axis.text.y = element_text(size = 25))

  #store results
  plot.fim[[j]]=plot1
}
plot.fim[[1]]
plot.fim[[2]]
plot.fim[[3]]

#export graphs
setwd('/Volumes/drvalle/DataDens_AOA/simulation2/results plots')
for (j in 1:length(plot.fim)){
  nome=paste0('3 data density',npar[j],'.png')
  ggsave(plot=plot.fim[[j]],
         filename=nome,width=7,height=7)
}
