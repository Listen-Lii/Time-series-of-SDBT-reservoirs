# we use the term “bloom” for conditions when cyanobacteria are >50% (dominance) of total algal biomass and cyanobacterial biomass is >10mg/L. 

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

#
bt.bio = read_excel("SDBT Phytoplankton 2012-2022 Final.xlsx",sheet = 'Biomass.BT reservoir')
sd.bio = read_excel("SDBT Phytoplankton 2012-2022 Final.xlsx",sheet = 'Biomass.SD reservoir')
g = read.table(file = "group.16S.txt",sep="\t",header=T)

colnames(bt.bio) = bt.bio[1,];bt.bio = bt.bio[-1,]
colnames(sd.bio) = sd.bio[1,];sd.bio = sd.bio[-1,]


bt.bio = bt.bio[na.omit(match(g$sample.name,bt.bio$`Sample name`)),]
g.bt = g[na.omit(match(bt.bio$`Sample name`,g$sample.name)),]

sd.bio = sd.bio[na.omit(match(g$sample.name,sd.bio$`Sample name`)),]
g.sd = g[na.omit(match(sd.bio$`Sample name`,g$sample.name)),]


name = unique(colnames(bt.bio))[-c(1:3)]
bt.out = bt.bio[,1:3]
for(i in 1:length(name)){ 
  a = as.data.frame(bt.bio[,colnames(bt.bio)%in%name[i]])
  b = rowSums(as.data.frame(apply(a,2,as.numeric)))
  bt.out = cbind(bt.out,b)
}
colnames(bt.out)[4:11] = name

name = unique(colnames(sd.bio))[-c(1:3)]
sd.out = sd.bio[,1:3]
for(i in 1:length(name)){ 
  a = as.data.frame(sd.bio[,colnames(sd.bio)%in%name[i]])
  b = rowSums(as.data.frame(apply(a,2,as.numeric)))
  sd.out = cbind(sd.out,b)
}
colnames(sd.out)[4:11] = name

bt.out$sum = rowSums(bt.out[,4:11])
sd.out$sum = rowSums(sd.out[,4:11])

bt.out = cbind(bt.out,g.bt)
sd.out = cbind(sd.out,g.sd)

bt.bio = as_tibble(bt.out)
sd.bio = as_tibble(sd.out)



# 1. biomass > 10 mg/L 
bt.d = bt.bio %>% mutate(Cyanophyta = log10(Cyanophyta+1)) %>% 
  group_by(time) %>%
  summarise(mean=mean(Cyanophyta),sd = sd(Cyanophyta)) %>% mutate(reservoir="BT")
    
sd.d = sd.bio %>% mutate(Cyanophyta = log10(Cyanophyta+1)) %>% 
  group_by(time) %>% 
  summarise(mean=mean(Cyanophyta),sd = sd(Cyanophyta)) %>% mutate(reservoir="SD")

data = bind_rows(bt.d,sd.d)
data$reservoir = factor(data$reservoir,levels = c("SD","BT"))
data$time = as.character(data$time)
data$Type = ifelse(data$mean>=1,"Bloom","No-bloom")

p1 = ggplot(data = data,aes(x=time,y=mean,color=Type))+
  geom_point(size=3,alpha=.6) + 
  scale_color_manual(values = c("#009966","#D2691E"))+
  scale_fill_manual(values = c("#009966","#D2691E"))+
  geom_errorbar(aes(ymin=mean-sd,ymax=mean+sd),width=.3,size=.1,color="black",alpha=.7)+
  geom_hline(aes(yintercept=1),linetype=5)+
  annotate("text",x= "2207",y=1.3,label="Bloom",size=5)+
  labs(x = "Time point",y = "Log Cyanobacteria (mg/L)")+
  theme_bw()+plot_theme+
  theme(axis.text.x = element_text(vjust = 0.5,angle=90))+
  facet_grid(reservoir ~ .) 
p1

getwd()
ggsave("biomass.pdf",plot = p1,width = 230,height = 120,units = "mm")


# 2. Biomass abundance > 50% 
bt.abun = bt.bio$Cyanophyta/bt.bio$sum
sd.abun = sd.bio$Cyanophyta/sd.bio$sum

bt.abun = bt.bio %>% mutate(abun = 100*bt.bio$Cyanophyta/bt.bio$sum) %>% 
  select(name,reservoir,time,abun) %>% 
  group_by(time) %>%
  summarise(mean=mean(abun),sd = sd(abun)) %>% mutate(reservoir="BT")

sd.abun = sd.bio %>% mutate(abun = 100*sd.bio$Cyanophyta/sd.bio$sum) %>% 
  select(name,reservoir,time,abun) %>% 
  group_by(time) %>%
  summarise(mean=mean(abun),sd = sd(abun)) %>% mutate(reservoir="SD")


data2 = bind_rows(bt.abun,sd.abun)
data2$reservoir = factor(data2$reservoir,levels = c("SD","BT"))
data2$time = as.character(data2$time)
data2$Type = ifelse(data2$mean>=50,"Bloom","No-bloom")

p2 = ggplot(data = data2,aes(x=time,y=mean,color=Type))+
  geom_point(size=3,alpha=.6) + 
  scale_color_manual(values = c("#009966","#D2691E"))+
  scale_fill_manual(values = c("#009966","#D2691E"))+
  geom_errorbar(aes(ymin=mean-sd,ymax=mean+sd),width=.3,size=.1,color="black",alpha=.7)+
  geom_hline(aes(yintercept=50),linetype=5)+
  annotate("text",x= "2207",y=60,label="Bloom",size=5)+
  labs(x = "Time point",y = "Cyanobacteria biomass (%)")+
  theme_bw()+plot_theme+
  theme(axis.text.x = element_text(vjust = 0.5,angle=90))+
  facet_grid(reservoir ~ .) 
p2

getwd()
ggsave("abundance.pdf",plot = p2,width = 230,height = 120,units = "mm")