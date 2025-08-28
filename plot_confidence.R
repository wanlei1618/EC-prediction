library(ggplot2)
library(reshape2)
library(RColorBrewer)
library(pROC)
library(gplots)
library(readxl)
library(dplyr)
library(caret)
library(tidyverse)
setwd("D:/子宫内膜癌")
cols1 <- brewer.pal(5, "Set1")
df=readxl::read_excel("Yuhou_prediction_0.4_sample1.xlsx",col_names=TRUE)
cm=confusionMatrix(factor(df$prediction),factor(df$answer))
cm_d <- as.data.frame(cm$table) # extract the confusion matrix values as data.frame
cm_st <-data.frame(cm$overall) # confusion matrix statistics as data.frame
cm_st$cm.overall <- round(cm_st$cm.overall,2) # round the values
cm_d$diag <- cm_d$Prediction == cm_d$Reference # Get the Diagonal
cm_d$ndiag <- cm_d$Prediction != cm_d$Reference # Off Diagonal
#cm_d$Freq=cm_d$Freq/rep(colSums(cm$table),4)
#cm_d$Freq=round(cm_d$Freq,1)
#cm_d[cm_d == 0] <- NA # Replace 0 with NA for white tiles
#cm_d$Reference <-  reverse.levels(cm_d$Reference) # diagonal starts at top left
#cm_d$ref_freq <- cm_d$Freq * ifelse(is.na(cm_d$diag),-1,1)
plt1 <-  ggplot(data = cm_d, aes(x = Prediction , y =  Reference))+
  scale_x_discrete(position = "top") +scale_y_discrete(position='left',limits=rev(levels(cm_d$Reference)))+
  geom_point(data=cm_d, aes(color=factor(c(1,2,3,NA,2,1,2,3,NA,2,1,2,4,NA,2,1)),size=log(Freq+1)),alpha=1) +
  scale_color_manual(values=c('1'=cols1[1],'2'=cols1[2],'3'=cols1[3],'4'=cols1[4])) +
  geom_text(aes(label = Freq, size = log(Freq+1)), color = 'black',size=3)+
  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        legend.position = "none",
        panel.border = element_blank(),
        plot.background = element_blank(),
        axis.line = element_blank(),
  )
plot(plt1)
ggsave("Yuhou_CM_0.4_sample1.pdf",width=4,height=4,dpi=400)


setcolor <- function(res){
  colorvec <- c("palegreen3")
  for (l in 1:nrow(res)-1){
    colorvec <- c(colorvec,rep("gray",nrow(res)),"palegreen3")
  }
  return(colorvec)
}
gg_color_hue <- function(n) {
  hues = seq(15, 375, length = n + 1)
  hcl(h = hues, l = 65, c = 100)[1:n]
}
rowMax <- function(x, na.rm=TRUE) {
  apply(x, 1, max, na.rm=na.rm)
}
cols1 <- c("#00693E",'#006AD0','#FECC51','#F92301','#F92301')
cols2<-c("#515A81","#C8CAD8","#7D3E1E","#4C4C02")
cols3 <- c("#999999","#E69F00","#56B4E9")
cols4 <- c('#193154','#A50406')

df_merge=readxl::read_excel("Yuhou_confidence.xlsx",col_names=TRUE)
df_merge=df_merge[order(factor(df_merge$figo)),]
height <- df_merge$R0*log2(df_merge$R0) + df_merge$R1*log2(df_merge$R1) + df_merge$R2*log2(df_merge$R2)+df_merge$R3*log2(df_merge$R3)
df_merge$R0 <- df_merge$R0 * (log2(4) - height)
df_merge$R1 <- df_merge$R1 * (log2(4) - height)
df_merge$R2 <- df_merge$R2 * (log2(4) - height)
df_merge$R3 <- df_merge$R3 * (log2(4) - height)
df_merge$confidence <- log2(4) - height
df_merge$max_confidence <- rowMax(df_merge[,c("R0","R1","R2","R3")])
df_merge$Yuhou <- as.factor(df_merge$Yuhou)

data <- melt(as.matrix(df_merge[,c('R0','R1','R2','R3')]))
data$Var1 <- factor(data$Var1,levels=rownames(df_merge))
p <- ggplot(df_merge)+
  geom_line(aes(x=(1:nrow(df_merge)),y=R0),colour=cols1[1])+
  geom_line(aes(x=(1:nrow(df_merge)),y=R1),colour=cols1[2])+
  geom_line(aes(x=(1:nrow(df_merge)),y=R2),colour=cols1[3])+
  geom_line(aes(x=(1:nrow(df_merge)),y=R3),colour=cols1[4])+
  geom_point(aes(x=(1:nrow(df_merge)),y=R0),shape=16,alpha=0.7,colour=cols1[1])+
  geom_point(aes(x=(1:nrow(df_merge)),y=R1),shape=16,alpha=0.7,colour=cols1[2])+
  geom_point(aes(x=(1:nrow(df_merge)),y=R2),shape=16,alpha=0.7,colour=cols1[3])+
  geom_point(aes(x=(1:nrow(df_merge)),y=R3),shape=16,alpha=0.7,colour=cols1[3])+
  scale_x_continuous(expand=c(0,0))+scale_y_continuous(expand=c(0,0))+
  theme(
    panel.background = element_rect(fill = "white", colour="black"),
    panel.grid.major=element_blank(),
    panel.grid.minor=element_blank(),
    axis.text.x = element_blank())+ylab(NULL)+xlab(NULL)+guides(color=guide_legend)
plot(p)
ggsave("Yuhou_rf_confidence.pdf",width=10,height=1,dpi=400)

data_Yuhou <- melt(as.matrix(df_merge[,"Yuhou",drop=FALSE]))
data_Yuhou$Var1 <- factor(data_Yuhou$Var1,levels=rownames(df_merge))
p <- ggplot(data_Yuhou) +
  geom_tile(aes(x=1:nrow(df_merge),y=1,fill=as.factor(value)))+
  scale_fill_manual(values=cols1) + theme_bw()+scale_x_continuous(expand=c(0,0))+scale_y_continuous(expand=c(0,0))+
  theme( panel.grid.major=element_blank(),axis.ticks=element_blank(),
         panel.grid.minor=element_blank(),
         legend.direction ="horizontal",legend.position='bottom',
         axis.text.x = element_blank())+ylab(NULL)+xlab(NULL)
plot(p)
ggsave(file = 'Yuhou_rf_yuhou.pdf',plot=p,width=10,height=1,dpi=400)

data_FIGO <- melt(as.matrix(df_merge[,"figo",drop=FALSE]))
data_FIGO$Var1 <- factor(data_FIGO$Var1,levels=rownames(df_merge))
p <- ggplot(data_FIGO) +
  geom_tile(aes(x=1:nrow(df_merge),y=1,fill=as.factor(value)))+
  scale_fill_manual(values=cols2) + theme_bw()+scale_x_continuous(expand=c(0,0))+scale_y_continuous(expand=c(0,0))+
  theme( panel.grid.major=element_blank(),axis.ticks=element_blank(),
         legend.direction ="horizontal",legend.position='bottom',
         axis.text.x = element_blank())+ylab(NULL)+xlab(NULL)
plot(p)
ggsave(file = 'Yuhou_rf_figo.pdf',plot=p,width=10,height=1,dpi=400)

data_grade <- melt(as.matrix(df_merge[,"grade",drop=FALSE]))
data_grade$Var1 <- factor(data_grade$Var1,levels=rownames(df_merge))
data_grade$value <- factor(data_grade$value,levels=c("低","中","高"))
p <- ggplot(data_grade) +
  geom_tile(aes(x=1:nrow(df_merge),y=1,fill=as.factor(value)))+
  scale_fill_manual(values = cols3) + theme_bw()+scale_x_continuous(expand=c(0,0))+scale_y_continuous(expand=c(0,0))+
  theme(axis.text.x = element_blank(),
        legend.direction ="horizontal",legend.position='bottom',legend.title=element_text(size=10,hjust=0.5),
        panel.grid.major=element_blank(),
        panel.grid.minor=element_blank())+ylab(NULL)+xlab(NULL)
plot(p)
ggsave(file = 'Yuhou_rf_grade.pdf',plot=p)

data_Mayo <- melt(as.matrix(df_merge[,"Mayo",drop=FALSE]))
data_Mayo$Var1 <- factor(data_Mayo$Var1,levels=rownames(df_merge))
data_Mayo$value<-factor(data_Mayo$value,levels=c('0','1'))
#pdf <- "ovary_residual_cancer_test_prediction_rf_residual_cancer.pdf"
p <- ggplot(data_Mayo) +
  geom_tile(aes(x=1:nrow(df_merge),y=1,fill=as.factor(value),color='black'))+
  scale_fill_manual(values = cols4) + theme_bw()+scale_x_continuous(expand=c(0,0))+scale_y_continuous(expand=c(0,0))+
  theme(axis.text.x = element_blank(),
        legend.direction ="horizontal",legend.position='bottom',legend.title=element_text(size=10,hjust=0.5),
        panel.grid.minor =element_blank())+ylab(NULL)+xlab(NULL)
plot(p)
ggsave(file = 'Yuhou_rf_Mayo.pdf',plot=p)

