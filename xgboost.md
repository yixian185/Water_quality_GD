setwd('')
library(shapviz)
library(ggplot2)
library(xgboost)

set.seed(1234)
dt<-read.csv("ashe10.csv",header = T,row.names=1)
dt2<-data.frame(scale(dt))

x<-dt2[,1:10]
y<-dt2[,11]

dtrain <- xgb.DMatrix(data.matrix(x), label =y)

fit <- xgb.train(
  params = list(learning_rate = 0.1, objective = "reg:squarederror"),
  data = dtrain,
  nrounds = 50L
)


#X_small <- x[sample(nrow(x), 500L), ]
X_small <- x[sample(nrow(x),750L),]
shp <- shapviz(fit, X_pred = data.matrix(X_small), X = X_small)

sv_importance(shp,kind='beeswarm',viridis_args = list(begin=1,end=0,option='viridis'))+
  theme_bw()
sv_importance(shp)
#sv_dependence(shp2, c("TP","WT"), interactions = TRUE)


library(ggplot2)
library(viridis)
draw=function(colorname, title="", n=100){
  if(title==""){
    title=paste0(colorname, ", n=", n)
  }
  cols=do.call(colorname, list(n, alpha = 1, begin = 0, end = 1, direction = -1) )
  barplot( rep(1, length(cols)), col=cols, 
           border=NA, yaxt='n', space=0, main=title)
}
par(mfrow=c(8,2), mar=c(0,0,1.5,0) )
for(i in c("viridis", "magma", "inferno", "plasma", 
           "cividis", "rocket", "mako", "turbo")){
  print(i)
  draw(i, n=10)
  draw(i, n=100)
}


dev.off()


