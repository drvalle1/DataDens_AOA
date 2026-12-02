rm(list=ls(all=TRUE)) 
set.seed(1)
library('ggplot2')

#get lulc classes
lulc=c('all','natural.other','water','pasture')
nlulc=length(lulc)

for (i in 1:nlulc){
  #import results
  setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
  nome1=paste0('1 classif no ',lulc[i],'.csv')
  if (lulc[i]=='all') nome1=gsub('no ','',nome1)
  no1=read.csv(nome1)

  #combine and replace 'natural.other' by 'nat.(other)'
  fim=no1
  cond=fim$classe=='natural.other'
  fim$classe[cond]='nat.(other)'

  #threshold
  ratio=0.4602
  thresh1=0.3*ratio
  
  #show results
  plot1=ggplot()+
    geom_boxplot(data=fim,aes(x=classe,y=prob))+
    xlab('')+
    ylab('')+
    guides(fill=guide_legend(title=lulc[i]))+
    geom_hline(yintercept=thresh1, linetype="dashed", color = "red")+
    theme(axis.text = element_text(size = 14))+
    ylim(c(0,0.5))
  plot1

  #export graph
  setwd('/Volumes/drvalle/DataDens_AOA/LULC/results plots')
  nome1=paste0('2 plot classif no ',lulc[i],'.png')
  if (lulc[i]=='all') nome1=gsub('no ','',nome1)
  ggsave(plot=plot1,filename=nome1,width=4,height=4)  
}



