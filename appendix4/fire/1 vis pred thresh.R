rm(list=ls())
library('ggplot2')
library('ggnewscale')
library('sf')
library('ranger')
set.seed(1)

#import shapefiles
setwd('/Volumes/drvalle/DataDens_AOA/fire/data')
plots1=sf::read_sf('Polygon_A_B_C_D.shp')
rio1=sf::read_sf('rio_tanguro_dissp.shp')

#project these data
#EPSG: 31982: UTM 22S, SIRGAS 2000
#World Geodetic System 1984, used in GPS - EPSG:4326
plots2=st_transform(plots1,crs=31982)
rio2=st_transform(rio1,crs=31982)

#get text for graph
coord.text=read.csv('coord text.csv')
cond=coord.text$tipo=='Agric.'
coord.text$tipo[cond]='Crops'

#get data with predicted chm
dat.chm=read.csv('TAN m99b.csv')

#get data with predicted probability
setwd('/Volumes/drvalle/DataDens_AOA/fire/results tables')
dat2=read.csv('2 Calc probs.csv')

#subset only outliers
betas=c(0.1,0.2,0.3,0.4)
nbetas=length(betas)

for (j in 1:nbetas){
  thresh=betas[j]*180/4586
  # cond=dat2$prob<thresh
  # dat.out=dat2[cond,]
  # dat.out$out=as.factor(1)
  
  #scenarios
  scenarios=sort(unique(dat2$tipo))
  nscenarios=length(scenarios)
  
  #range of response variable
  rango=range(dat.chm$chm)
  for (i in 1:nscenarios){
    #subset data
    cond=dat2$tipo==scenarios[i]
    dat.out1=dat2[cond,]
    
    #smooth probabilities
    mod=ranger(prob~xnew+ynew,data=dat.out1)
    dat.out1$prob.sm=predict(mod,data=dat.out1)$predictions
    #plot(prob.sm~prob,data=dat.out1)
    dat.out1$out=dat.out1$prob.sm<thresh
    #dat.out1$out=dat.out1$prob<thresh
    cond=dat.out1$out==1
    dat.out2=dat.out1[cond,]
    dat.out2$out=as.factor(1)
    
    #create graph  
    plot1=ggplot()+
      geom_tile(data=dat.chm,aes(x=xnew,y=ynew,fill=chm))+
      scale_fill_gradient2(low = "blue", mid = "cyan",high='darkgreen',
                           limits=c(0,rango[2]))+
      new_scale_fill() + # Reset fill scale for the next layer
      geom_tile(data=dat.out2,aes(x=xnew,y=ynew,fill=out))+
      scale_fill_manual(name = "out", values = c("1" = "red"))+
      geom_sf(data=plots2,colour='black',fill=NA,linewidth=2) +
      guides(fill="none")+
      xlab('') + ylab('') +
      geom_text(data=coord.text,aes(x=x,y=y),
                label=coord.text$tipo,
                size=10, fontface = "bold")+
      theme(legend.position = "none")
    
    #save figure
    setwd('/Volumes/drvalle/DataDens_AOA/appendix4/fire')
    nome1=paste0('1 vis pred ',scenarios[i],' ',round(betas[j]*10,0),'.png')
    ggsave(nome1,plot1,width=10,height=7)
  }
}

