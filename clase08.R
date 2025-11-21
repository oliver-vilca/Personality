#https://stats.oarc.ucla.edu/r/dae/ordinal-logistic-regression/
library(ggplot2)
library(png)
library(grid)
require(foreign)
require(MASS)

rm(list=ls()) # borrar objetos
Idioma <- 1 # 1 for English, 2 for spanish
MyPlot <- 0

if(Idioma == 1) {
  Labtx <- "Psicoticism"
  Labty <- "Neuroticism"
} else {
  Labtx <- "Psicoticismo"
  Labty <- "Neuroticismo"
}

file2<-paste("Valores1",".csv",sep="")
mydata0 <- read.csv(file2,header = TRUE,stringsAsFactors = FALSE,sep=",")

x  <- mydata0$PSICOTICISMO
y  <- mydata0$NEUROCITISMO
#y  <- factor(mydata0$NEUROCITISMO)
yr <- factor(mydata0$NEUROCITISMORECO)


#Correlación del modelo:
r<-cor.test(x,y,method="s",alternative="g");r
#r$estimate^2;
r$p.value
#rmse( y,x )
#mae( y,x )

m <- polr(yr ~ x, Hess = TRUE, method = "logistic")
#summary(m);
(ctable <- coef(summary(m)));
## calculate and store p values
p <- 2*pnorm(abs(ctable[, "t value"]), lower.tail = FALSE)
(ctable <- cbind(ctable, "p value" = p))
exp(coef(m))


m7 <- data.frame(x,y,yr)
MyColor="blue"
MyFig <- ggplot()+
  geom_point(data=m7,aes(x=x,y=y),colour='blue',fill="blue",size=2,shape=21)+
  scale_colour_manual("Legend",values=c(MyColor,"darkgrey"), #"blue","brown",'black'
                      labels = expression( paste('Artificial neural network model'), paste("Observed Data (dataset)") ))+
  scale_y_continuous(name=Labty) + 
  scale_x_continuous(name=Labtx) +
  theme_bw()+
  theme(axis.line = element_line(linewidth=1,colour="black"),
        axis.text = element_text(size=12,colour="black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        plot.title = element_text(size=10), #, face = "bold"
        legend.key.width=unit(1.5,"cm"),
        legend.position.inside = c(0.77, 0.4), #predicted
        legend.box = "horizontal",
        legend.background = element_rect(linetype="solid",colour="black"),
        legend.title=element_text(size=12),
        legend.text=element_text(size=12)
  ) +
  guides(color = guide_legend(override.aes = list(linetype = c("solid","solid")))) #"solid","dashed","dotted"

MyFig

if (MyPlot == 1 ) {
  zPais<-paste("z",".jpg",sep="")
  ggsave(MyFig,filename=zPais,device="jpg",height=17,width=17,units="cm");
}

