rm(list=ls())
library('ggplot2')

#get data
setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
dat=read.csv('2 Calc probs.csv')

#fix strata name
cond=dat$strata=='forest'; dat$strata[cond]='u. forest'
cond=dat$strata=='ag'; dat$strata[cond]='crops'

#just show results for prediction data
cond=dat$train==0
dat1=dat[cond,]

#scenarios
scenarios=sort(unique(dat1$tipo))
nscenarios=length(scenarios)

thresh=0.1*180/4586
for (i in 1:nscenarios){
  cond=dat1$tipo==scenarios[i]
  tmp=dat1[cond,]
  
  #create plot  
  plot1=ggplot()+
    geom_boxplot(data=tmp,aes(x=strata,y=prob),outliers=F)+
    xlab('')+
    ylab('')+
    guides(fill=guide_legend(title="Water"))+
    #  geom_hline(yintercept=thresh, linetype="dashed", color = "black")+
    geom_hline(yintercept=thresh, linetype="dashed", color = "red")+
    #ggtitle('No water')+
    ylim(c(0,0.21))+
    theme(axis.text = element_text(size = 14))
  plot1
  
  #export graph
  setwd('/Volumes/drvalle/DataDens_AOA/fire/results plots')
  nome1=paste0('3 vis boxplot ',scenarios[i],'.png')
  ggsave(plot=plot1,filename=nome1,width=4,height=4)
}

