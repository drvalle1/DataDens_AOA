rm(list=ls())
library('ggplot2')

#get data
setwd('/Volumes/drvalle/DataDens_AOA/appendix3/LULC/results tables')
dat=read.csv('5 auc.csv')

#create graph
plot1=ggplot(data=dat,aes(x=scenario,y=auc,fill=method))+
  geom_bar(position = "dodge", stat = "identity")+
  labs(fill='Method')+
  theme(axis.title = element_text(size = 14),
        axis.text = element_text(size = 14),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 16),
        plot.title = element_text(hjust = 0.5, face = "bold",size=20))+
  xlab('Scenario')+
  ylab('AUC')+
  ggtitle('LULC case study')
plot1

#export graph
setwd('/Volumes/drvalle/DataDens_AOA/appendix3/LULC/results plots')
ggsave('6 auc summary graph.png',plot=plot1,width=10,height=7)

#what is the best method for each scenario?
z=aggregate(auc~scenario,data=dat,max)
colnames(z)[ncol(z)]='max.auc'
dat1=merge(dat,z,all=T); dim(dat); dim(dat1)
cond=dat1$auc==dat1$max.auc
dat2=dat1[cond,]
dat2

#scenario           metodo
#no natural.other    nnet
#no pasture          glm
#no water            glm