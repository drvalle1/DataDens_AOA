rm(list=ls(all=TRUE)) 
set.seed(1)
library('ggplot2')
library('ranger')

#get predictions
setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
pred=read.csv('3 pred all.csv')

#change names of columns
ind=which(colnames(pred)=='x')
colnames(pred)[ind]='LON'
ind=which(colnames(pred)=='y')
colnames(pred)[ind]='LAT'

#LULC
lulc=c('all','pasture','water','natural_other')
nlulc=length(lulc)

#possible beta values for threshold
betas=c(0.1,0.2,0.3,0.4)
nbetas=length(betas)

for(j in 1:nbetas){
  for (i in 1:nlulc){
    print(i)
    
    #get data
    setwd('/Volumes/drvalle/DataDens_AOA/LULC/results tables')
    nome=paste0('5 rf_model_no_',lulc[i],'.csv')
    if (lulc[i]=='all') nome=gsub('no_','',nome)
    out1=read.csv(nome)
    
    #define threshold and create binary variable
    thresh=0.09091*betas[j] 
    out1$binary=out1$pred.prob2>thresh
    mean(out1$binary) #95%
    
    #combine these datasets
    fim=merge(pred[,c('LON','LAT','pred')],out1,all=T); dim(pred); dim(fim)
    aggregate(!binary~pred,data=fim,mean)
    
    #change binary from FALSE to non-AOA
    cond=fim$binary=='FALSE'
    fim$pred[cond]='non-AOA'
    
    #define colors
    sort(unique(fim$pred))
    custom_colors <- c('non-AOA'='red',
                       "forest" = "darkgreen", 
                       "natural.other" = "brown",
                       'pasture'='yellow',
                       "water" = "blue")
    
    #create graph of predictions + outlier
    setwd('/Volumes/drvalle/DataDens_AOA/appendix4/LULC')
    plot1=ggplot()+
      geom_tile(data=fim,aes(x=LON,y=LAT,fill=pred))+
      scale_fill_manual(values = custom_colors)+
      xlab('')+ylab('')+
      theme(legend.position = "none")
    plot1
    
    #export graph
    nome1=paste0('1 plot_no_',lulc[i],' ',round(betas[j]*10,0),'.png')
    if (lulc[i]=='all') nome1=gsub('no_','',nome1)
    ggsave(plot=plot1,filename=nome1,width=8,height=4)
  }
}
