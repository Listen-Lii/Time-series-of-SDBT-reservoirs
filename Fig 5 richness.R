library(vegan)
library(ggplot2)
library(tidyverse)
library(eoffice)
library(patchwork)
plot_theme = theme(panel.background=element_blank(),
                   panel.grid=element_blank(),
                   axis.line.x=element_line(size=.5, colour="black"),
                   axis.line.y=element_line(size=.5, colour="black"),
                   axis.ticks=element_line(color="black"),
                   axis.text=element_text(color="black", size=10),
                   legend.position="right",
                   legend.background=element_blank(),
                   legend.key=element_blank(),
                   legend.text= element_text(size=16),
                   text=element_text(family="sans", size=16)
)

##input 16S
otu = read.table(file = "zOTU.16S.resample70459.txt",sep="\t",row.names = 1,header=T,check.names=F)
g = read.table(file = "group.16S.txt",sep="\t",header=T)

# or input 18S
otu = read.table(file = "zOTU.18S.resample29051.txt",sep="\t",row.names = 1,header=T,check.names=F)
g = read.table(file = "group.18S.txt",sep="\t",header=T)

# start
sample = colnames(otu)
richness = specnumber(t(otu))

r = data.frame(sample = sample,richness = richness)
mat = match(sample,g$sample.name)
data = cbind(r,g[mat,-1])

data2 = data %>% group_by(reservoir,time) %>%
  summarise(mean=mean(richness),sd = sd(richness)) 
data2$reservoir = factor(data2$reservoir,levels = c("SD","BT"))
data2$time = as.character(data2$time) 

# blom time
sd.bloom.time = c("1005","1006","1007","1008","1009","1010","1011","1410","1501","1504","1507","1510","1804","1807","1810","1901","1907","1910","2004","2007","2010","2107")
bt.bloom.time = c("1005","1007","1008","1009","1010","1011","1012","1210","1410","1507","1510","1810","1901","1904","1907","2004","2007","2010","2110")

sd.Type = ifelse(data2[data2$reservoir=="SD",]$time%in%sd.bloom.time,"Bloom","No-bloom")
bt.Type = ifelse(data2[data2$reservoir=="BT",]$time%in%bt.bloom.time,"Bloom","No-bloom")


data2$Type = c(bt.Type,sd.Type)


p1 = ggplot(data = data2,aes(x=time,y=mean))+
  geom_point(aes(color=Type),size=2,alpha=.6) + 
  geom_errorbar(aes(ymin=mean-sd,ymax=mean+sd),width=.3,size=.1)+
  geom_line(group=1,size = 0.4,color = "grey",alpha=0.6)+
  scale_color_manual(values = c("#009966","#D2691E"))+
  scale_fill_manual(values = c("#009966","#D2691E"))+
  labs(x = "Time point",y = "Richness",title = title)+
  theme_bw()+plot_theme+
  theme(axis.text.x = element_text(vjust = 0.5,angle=90))+
  facet_grid(reservoir ~ .) 
p1

getwd()
ggsave("richness.pdf",plot = p3,width = 240,height = 80,units = "mm")