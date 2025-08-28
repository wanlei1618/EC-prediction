library(ggplot2)
library(reshape2)
library(RColorBrewer)
library(dplyr)
library(readxl)
setwd("/home/shpc_06/EC")

#mycols <- c("#3E3A39","#EB6100","#E60012","#E4007F","#601986","#036EB8","#2EA7E0","#009944")
# mycols <- c("#3E3A39",brewer.pal(7,"Paired"))

###良恶性####
mycols <- c("#3E3A39",brewer.pal(3,"Dark2"))

df_top=read_xlsx('variance_importance_atypical_vs_cancer.xlsx')%>%as.data.frame()
rownames(df_top)=df_top[,1]
df_top=df_top[,-1]
Var2=rownames(df_top)
Var1=colnames(df_top)

ggplot(melt(t(df_top)),aes(x=Var2,y=value,fill=Var1))+
geom_bar(position="dodge",stat="identity") +
  scale_fill_manual(values=mycols)+
  ylab("Relative variance importance(%)")+
  theme(
    panel.background = element_rect(fill = "white", colour="black"),
    panel.grid.major=element_blank(),
    axis.text.x = element_text(angle = 90, hjust = 1),axis.title.x=element_blank(),
    panel.grid.minor=element_blank(),
    legend.title=element_blank(),legend.position=c(0.8,0.8),legend.direction='horizontal'
  )
ggsave("EC_importance.pdf",width=10,height=3)

mycols <- c(brewer.pal(8,'Set1'),rep("#3E3A39",28))
df_top=read_xlsx('RF_feature_importance.xlsx')%>%as.data.frame()
rownames(df_top)=df_top[,1]
df_top=df_top[,-1]
Median=matrixStats::rowMedians(as.matrix(df_top))
df_top=df_top[head(rev(order(Median)),36),]
Var2=rownames(df_top)
Var1=colnames(df_top)
df_top=data.frame(y0=apply(df_top,1,function(x){min(x)}),y25=apply(df_top,1,function(x){quantile(x,0.25)}),
                  y50=apply(df_top,1,function(x){median(x)}),y75=apply(df_top,1,function(x){quantile(x,0.75)}),
                  y100=apply(df_top,1,function(x){max(x)}))
ggplot(df_top,aes(fill=mycols))+
  geom_boxplot(position="dodge",stat="identity",aes(x=rownames(df_top),ymin=y0,lower = y25, middle = y50, upper =y75, ymax = y100) )+
  ylab("Relative variance importance")+scale_color_manual(values=mycols)+
  theme(
    panel.background = element_rect(fill = "white", colour="black"),
    panel.grid.major=element_blank(),
    axis.text.x = element_text(angle = 90, hjust = 1),axis.title.x=element_blank(),
    panel.grid.minor=element_blank()
    #legend.title=element_blank(),legend.position=c(0.8,0.8),legend.direction='horizontal'
  )+scale_x_discrete(limits=Var2)+guides(fill=FALSE)
ggsave("EC_RF_importance.pdf",width=10,height=3)

###分期###
mycols <- c(brewer.pal(8,'Set1'),rep("#3E3A39",28))
df_top=read_xlsx('RF_figo_feature_importance.xlsx')%>%as.data.frame()
rownames(df_top)=df_top[,1]
df_top=df_top[,-1]
Median=matrixStats::rowMedians(as.matrix(df_top))
df_top=df_top[head(rev(order(Median)),36),]
Var2=rownames(df_top)
Var1=colnames(df_top)
df_top=data.frame(y0=apply(df_top,1,function(x){min(x)}),y25=apply(df_top,1,function(x){quantile(x,0.25)}),
                  y50=apply(df_top,1,function(x){median(x)}),y75=apply(df_top,1,function(x){quantile(x,0.75)}),
                  y100=apply(df_top,1,function(x){max(x)}))
ggplot(df_top,aes(fill=mycols))+
  geom_boxplot(position="dodge",stat="identity",aes(x=rownames(df_top),ymin=y0,lower = y25, middle = y50, upper =y75, ymax = y100) )+
  ylab("Relative variance importance(%)")+scale_color_manual(values=mycols)+
  theme(
    panel.background = element_rect(fill = "white", colour="black"),
    panel.grid.major=element_blank(),
    axis.text.x = element_text(angle = 90, hjust = 1),axis.title.x=element_blank(),
    panel.grid.minor=element_blank()
    #legend.title=element_blank(),legend.position=c(0.8,0.8),legend.direction='horizontal'
  )+scale_x_discrete(limits=Var2)+guides(fill=FALSE)
ggsave("EC_RF_figo_importance.pdf",width=10,height=3)

###淋巴结###
mycols <- c(brewer.pal(8,'Set1'),rep("#3E3A39",28))
df_top=read_xlsx('LN_feature_importance.xlsx')%>%as.data.frame()
rownames(df_top)=df_top[,1]
df_top=df_top[,-1]
Median=matrixStats::rowMedians(as.matrix(df_top))
df_top=df_top[head(rev(order(Median)),36),]
Var2=rownames(df_top)
Var1=colnames(df_top)
df_top=data.frame(y0=apply(df_top,1,function(x){min(x)}),y25=apply(df_top,1,function(x){quantile(x,0.25)}),
           y50=apply(df_top,1,function(x){median(x)}),y75=apply(df_top,1,function(x){quantile(x,0.75)}),
           y100=apply(df_top,1,function(x){max(x)}))

ggplot(df_top,aes(fill=mycols))+
  geom_boxplot(position="dodge",stat="identity",aes(x=rownames(df_top),ymin=y0,lower = y25, middle = y50, upper =y75, ymax = y100) )+
  ylab("Relative variance importance(%)")+scale_color_manual(values=mycols)+
  theme(
    panel.background = element_rect(fill = "white", colour="black"),
    panel.grid.major=element_blank(),
    axis.text.x = element_text(angle = 90, hjust = 1),axis.title.x=element_blank(),
    panel.grid.minor=element_blank()
    #legend.title=element_blank(),legend.position=c(0.8,0.8),legend.direction='horizontal'
  )+scale_x_discrete(limits=Var2)+guides(fill=FALSE)
ggsave("EC_LN_importance.pdf",width=10,height=3)



###梅奥###
mycols <- c(brewer.pal(8,'Set1'),rep("#3E3A39",28))
df_top=read_xlsx('Mayo_feature_importance.xlsx')%>%as.data.frame()
rownames(df_top)=df_top[,1]
df_top=df_top[,-1]
Median=matrixStats::rowMedians(as.matrix(df_top))
df_top=df_top[head(rev(order(Median)),36),]
Var2=rownames(df_top)
Var1=colnames(df_top)
df_top=data.frame(y0=apply(df_top,1,function(x){min(x)}),y25=apply(df_top,1,function(x){quantile(x,0.25)}),
                  y50=apply(df_top,1,function(x){median(x)}),y75=apply(df_top,1,function(x){quantile(x,0.75)}),
                  y100=apply(df_top,1,function(x){max(x)}))

ggplot(df_top,aes(fill=mycols))+
  geom_boxplot(position="dodge",stat="identity",aes(x=rownames(df_top),ymin=y0,lower = y25, middle = y50, upper =y75, ymax = y100) )+
  ylab("Relative variance importance(%)")+scale_color_manual(values=mycols)+
  theme(
    panel.background = element_rect(fill = "white", colour="black"),
    panel.grid.major=element_blank(),
    axis.text.x = element_text(angle = 90, hjust = 1),axis.title.x=element_blank(),
    panel.grid.minor=element_blank()
    #legend.title=element_blank(),legend.position=c(0.8,0.8),legend.direction='horizontal'
  )+scale_x_discrete(limits=Var2)+guides(fill=FALSE)

ggsave("EC_Mayo_importance.pdf",width=10,height=3)


###预后1###
mycols <- c(brewer.pal(8,'Set1'),rep("#3E3A39",28))
df_top=read_xlsx('Yuhou_feature_importance.xlsx')%>%as.data.frame()
rownames(df_top)=df_top[,1]
df_top=df_top[,-1]
Median=matrixStats::rowMedians(as.matrix(df_top))
df_top=df_top[head(rev(order(Median)),36),]
Var2=rownames(df_top)
Var1=colnames(df_top)
df_top=data.frame(y0=apply(df_top,1,function(x){min(x)}),y25=apply(df_top,1,function(x){quantile(x,0.25)}),
                  y50=apply(df_top,1,function(x){median(x)}),y75=apply(df_top,1,function(x){quantile(x,0.75)}),
                  y100=apply(df_top,1,function(x){max(x)}))
ggplot(df_top,aes(fill=mycols))+
  geom_boxplot(position="dodge",stat="identity",aes(x=rownames(df_top),ymin=y0,lower = y25, middle = y50, upper =y75, ymax = y100) )+
  ylab("Relative variance importance(%)")+scale_color_manual(values=mycols)+
  theme(
    panel.background = element_rect(fill = "white", colour="black"),
    panel.grid.major=element_blank(),
    axis.text.x = element_text(angle = 90, hjust = 1),axis.title.x=element_blank(),
    panel.grid.minor=element_blank()
    #legend.title=element_blank(),legend.position=c(0.8,0.8),legend.direction='horizontal'
  )+scale_x_discrete(limits=Var2)+guides(fill=FALSE)
ggsave("EC_Yuhou_importance.pdf",width=10,height=3)

###预后2###
mycols <- c("#C7243A","#3261AB","#EDAD0B","#009250")
df_top=read_xlsx('Yuhou_feature_importance.xlsx')%>%as.data.frame()
rownames(df_top)=df_top[,1]
df_top=df_top[,-1]
colnames(df_top)=c('low','median','high')
df_top=df_top[rev(order(df_top$low)),]
Var2=rownames(df_top)
Var1=colnames(df_top)

ggplot(melt(t(df_top)),aes(x=Var2,y=value,fill=Var1))+
  geom_bar(position="dodge",stat="identity") +
  scale_fill_manual(values=mycols[1:3])+
  ylab("Relative variance importance(%)")+
  theme(
    panel.background = element_rect(fill = "white", colour="black"),
    panel.grid.major=element_blank(),
    axis.text.x = element_text(angle = 90, hjust = 1),axis.title.x=element_blank(),
    panel.grid.minor=element_blank(),
    legend.title=element_blank(),legend.position=c(0.8,0.8),legend.direction='horizontal'
  )

ggsave("Yuhou_EC_importance.pdf",width=10,height=3)


##选哪几个因子好？
library(corrplot)
library(RColorBrewer)
df_factor=read.csv("df_factor_selected_2.csv")
cor.res=cor(df_factor,method='spearman')
pdf("EC_correlation.pdf",width=5,height = 4,useDingbats = FALSE)
corrplot(cor.res,type='upper',order='hclust',col=rev(brewer.pal(n=6,name='RdYlBu')),tl.col='black')
dev.off()

'argon2:$argon2id$v=19$m=10240,t=10,p=8$3+X0take5vDikYwfXUhZmg$3uwVUe9JojrwrPSQj5CtJBV2oZau5bRh63NikEhqG3w'