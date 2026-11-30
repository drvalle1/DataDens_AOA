rm(list=ls())
library('ggplot2')

#get data
setwd('U:/DataDens_AOA/appendix6/LULC/ntrain10 p25')
#setwd('/Volumes/drvalle/DataDens_AOA/appendix6/LULC/ntrain10 p25')
mnnd=read.csv('3 MNND comp time ntrain10 p25.csv')
mnnd$approach='MNND'
rf1=read.csv('2 rf_model_X comp time ntrain10 p25.csv')
rf1$approach='RF'
glm1=read.csv('1 glm_model_X comp time ntrain10 p25.csv')
glm1$approach='GLM'

#combine data
fim=rbind(mnnd,rf1,glm1)

#to avoid log(0)
cond=fim$time<0.001
fim$time[cond]=0.001
fim$sample.size=as.factor(fim$sample.size)

#create graph
plot1=ggplot()+
  geom_boxplot(width=0.7,data=fim,
               position=position_dodge(width=0.1),
               aes(x=sample.size,y=log(time),
                   color=approach,fill=approach))+
  xlab('')+ylab('')+ggtitle('')+
  ylim(c(-7,8.4))+
  annotate('text',x=0.5,y=7.5,label='p=25',hjust = 0)+
  annotate('text',x=0.5,y=6.5,label='ntrain=20000',hjust = 0 )
plot1

#export graph
setwd('U:/DataDens_AOA/appendix6/LULC/ntrain10 p25')
#setwd('/Volumes/drvalle/DataDens_AOA/appendix6/LULC/ntrain10 p25')
ggsave('4 computer time plot ntrain10 p25.png',plot=plot1,
       width=10,height=7,units='cm')
