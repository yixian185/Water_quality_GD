setwd('/Users/liyixian1990/Desktop/test2') 
aquatic<- read.csv('ashe2.csv', sep = ',')
names(aquatic) <- c('Paper_No', 'He', 'ISO','SolarR')
library(mgcv)
library(gratia)
fit1<-gam(He~s(ISO)+s(SolarR),data=aquatic,method='REML')
summary(fit1)
#plot(fit1)
draw(fit1,residuals=T)#10x5
vis.gam(fit1,plot.type='persp',theta=30,color='topo')

fit2<-gam(He~s(ISO,SolarR,k=67),data=aquatic,method='REML')
vis.gam(fit2,plot.type='contour',color='topo',nCol=100)
vis.gam(fit2,plot.type='persp',theta=30,ticktype="detailed",se=0,color='topo',nCol=100)
draw(fit2, contour=T, n=100)

#fit3<-gam(He~ti(ISO)+ti(MDR)+ti(ISO,MDR),family=poisson(),data=aquatic)
#draw(fit3)

library(mgcViz)
fit2<-getViz(fit2)
a<-plot(sm(fit2, 1))
a+l_fitRaster()+l_fitContour(colour='#E18727FF',linetype=2,size=0.7)+
  l_points(shape=19,size=3,alpha=0.5,color='#FDAF91FF')+
  theme_classic()

plotRGL(sm(fit2, 1), fix = c("z" = 0), residuals = TRUE)

