
library(vegan)
library(ggplot2)
library(tidyverse)
library(patchwork)
library(stringr)
library(readxl)
plot_theme = theme(plot.title = element_text(hjust = 0,size = 10),
                   axis.text = element_text(size = 10,color="black"),axis.title = element_text(size = 10,color="black"),
                   legend.text = element_text(size = 10,color="black"),legend.title = element_text(size = 10,color="black"),
                   axis.text.x = element_text(angle = 0, hjust = 0))+
  theme(axis.ticks = element_line(size = 0.3))+ 
  theme(axis.ticks.length = unit(0.3,"lines"))+  
  theme(panel.grid=element_blank())+ 
  theme(legend.position="right")


# 拉式尖头藻.生物量-----
bt.bio = read_excel("SDBT Phytoplankton 2012-2022 Final.xlsx",sheet = 'Biomass.BT reservoir')
sd.bio = read_excel("SDBT Phytoplankton 2012-2022 Final.xlsx",sheet = 'Biomass.SD reservoir')
g = read.table(file = "group.16S.txt",sep="\t",header=T)

bt.bio = bt.bio[-1,]
sd.bio = sd.bio[-1,]

bt.bio = as.data.frame(
  cbind(bt.bio[,c(1:3)],apply(bt.bio[,-c(1:3)],2,as.numeric)))
sd.bio = as.data.frame(
  cbind(sd.bio[,c(1:3)],apply(sd.bio[,-c(1:3)],2,as.numeric)))

bt.bio = bt.bio[na.omit(match(g$sample.name,bt.bio$`Sample name`)),]
g.bt = g[na.omit(match(bt.bio$`Sample name`,g$sample.name)),]

sd.bio = sd.bio[na.omit(match(g$sample.name,sd.bio$`Sample name`)),]
g.sd = g[na.omit(match(sd.bio$`Sample name`,g$sample.name)),]


bt.bio = cbind(bt.bio,g.bt)
sd.bio = cbind(sd.bio,g.sd)
colnames(sd.bio)

sd.bio.m = sd.bio %>% select(1:3,name,`Raphidiopsis raciborskii`) %>% 
  mutate(g = str_extract(sd.bio$name,"\\d*")) 
bt.bio.m = bt.bio %>% select(1:3,name,`Raphidiopsis raciborskii`) %>%
  mutate(g = str_extract(bt.bio$name,"\\d*")) 

sd.bio.c = sd.bio %>% select(1:3,name,`Raphidiopsis raciborskii`) %>% 
  mutate(g = str_extract(sd.bio$name,"\\d*")) %>% 
  mutate(Ra = log10(as.numeric(`Raphidiopsis raciborskii`)+1)) %>%
  group_by(g) %>% summarise(mean=mean(Ra),sd = sd(Ra))
bt.bio.c = bt.bio %>% select(1:3,name,`Raphidiopsis raciborskii`) %>%
  mutate(g = str_extract(bt.bio$name,"\\d*")) %>% 
  mutate(Ra = log10(as.numeric(`Raphidiopsis raciborskii`)+1)) %>%
  group_by(g) %>% summarise(mean=mean(Ra),sd = sd(Ra))
colnames(bt.bio)

sd.sum = rowSums(sd.bio[,-c(1:3,253:268)])
bt.sum = rowSums(bt.bio[,-c(1:3,269:284)])
sd.bio.p = sd.bio.m %>% mutate(per = 100*`Raphidiopsis raciborskii`/sd.sum) %>% 
  group_by(g) %>% summarise(mean=mean(per),sd = sd(per))
bt.bio.p = bt.bio.m %>% mutate(per = 100*`Raphidiopsis raciborskii`/bt.sum) %>% 
  group_by(g) %>% summarise(mean=mean(per),sd = sd(per))

sd.bio.c$g = as.character(sd.bio.c$g) 
bt.bio.c$g = as.character(bt.bio.c$g) 
sd.bio.p$g = as.character(sd.bio.p$g) 
bt.bio.p$g = as.character(bt.bio.p$g) 

# bloom tme
sd.bloom.time = c("1005","1006","1007","1008","1009","1010","1011","1410","1501","1504","1507","1510","1804","1807","1810","1901","1907","1910","2004","2007","2010","2107")
bt.bloom.time = c("1005","1007","1008","1009","1010","1011","1012","1210","1410","1507","1510","1810","1901","1904","1907","2004","2007","2010","2110")

sd.bio.c$Type = ifelse(sd.bio.c$g%in%sd.bloom.time,"Bloom","No-bloom")
bt.bio.c$Type = ifelse(bt.bio.c$g%in%bt.bloom.time,"Bloom","No-bloom")
sd.bio.p$Type = ifelse(sd.bio.p$g%in%sd.bloom.time,"Bloom","No-bloom")
bt.bio.p$Type = ifelse(bt.bio.p$g%in%bt.bloom.time,"Bloom","No-bloom")

sd.bio.c$reservoir = "SD";bt.bio.c$reservoir="BT"
sd.bio.p$reservoir = "SD";bt.bio.p$reservoir="BT"

#### R.raciborskii biomass

data2 = bind_rows(sd.bio.c,bt.bio.c)
data2$time = data2$g
data2$reservoir = factor(data2$reservoir,levels = c("SD","BT"))
data2$time = as.character(data2$time)

c = ggplot(data = data2,aes(x=time,y=mean,color=Type))+
  geom_point(size=3,alpha=.6) + 
  scale_color_manual(values = c("#009966","#D2691E"))+
  scale_fill_manual(values = c("#009966","#D2691E"))+
  geom_errorbar(aes(ymin=mean-sd,ymax=mean+sd),width=.3,size=.1,color="black",alpha=.7)+
  labs(x = "Time point",y = "Log Raphidiopsis raciborskii biomass (mg/L)")+
  theme_bw()+plot_theme+
  theme(axis.text.x = element_text(vjust = 0.5,angle=90))+
  facet_grid(reservoir ~ .) 
c
getwd()
ggsave("R.biomass.pdf",plot = c,width = 230,height = 120,units = "mm")


#### R.raciborskii abundance

data2 = bind_rows(sd.bio.p,bt.bio.p)
data2$time = data2$g
data2$reservoir = factor(data2$reservoir,levels = c("SD","BT"))
data2$time = as.character(data2$time)

per = ggplot(data = data2,aes(x=time,y=mean,color=Type))+
  geom_point(size=3,alpha=.6) + 
  scale_color_manual(values = c("#009966","#D2691E"))+
  scale_fill_manual(values = c("#009966","#D2691E"))+
  geom_errorbar(aes(ymin=mean-sd,ymax=mean+sd),width=.3,size=.1,color="black",alpha=.7)+
  labs(x = "Time point",y = "Raphidiopsis raciborskii biomass (%)")+
  theme_bw()+plot_theme+
  theme(axis.text.x = element_text(vjust = 0.5,angle=90))+
  facet_grid(reservoir ~ .) 
per
getwd()
ggsave("R.abundance.pdf",plot = per,width = 230,height = 120,units = "mm")
