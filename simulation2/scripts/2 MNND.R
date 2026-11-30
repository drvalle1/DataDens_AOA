rm(list=ls())
library('ggplot2')
library('RANN')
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
  xmat.train=dat[dat$train==1,paste0('cov',1:npar[j])]
  xmat.pred=dat[dat$train==0,paste0('cov',1:npar[j])]

  #get dissimilarity metric for pred data
  res=nn2(data=xmat.train,query=xmat.pred,k=1)  
  di.pred=as.vector(res$nn.dists)
  plot(1:50,di.pred[1:50],main=npar[j])
  abline(v=1,col='red')
  
  #plot results
  rango=range(di.pred)
  print(rango)
  di.pred1=data.frame(di.pred=di.pred[-c(1:2)])  
  plot1 <- ggplot() +
    geom_histogram(data=di.pred1,
                   aes(x=di.pred),binwidth=0.1, 
                   fill="#69b3a2", color="#e9ecef", alpha=0.9) +
    theme_ipsum() +
    ggtitle(npar[j])+
    ylab('')+xlab('')+
    geom_vline(xintercept = di.pred[1:2], linetype="solid", 
               color = "red")+
    theme(
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      axis.text.x = element_text(size = 25),
      axis.text.y = element_text(size = 25)
    )
  
  #store results
  plot.fim[[j]]=plot1
}
plot.fim[[1]]
plot.fim[[2]]
plot.fim[[3]]

#export graphs
setwd('/Volumes/drvalle/DataDens_AOA/simulation2/results plots')
for (j in 1:length(plot.fim)){
  nome=paste0('2 MNND ',npar[j],'.png')
  ggsave(plot=plot.fim[[j]],
         filename=nome,width=7,height=7)
}
