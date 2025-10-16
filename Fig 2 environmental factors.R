
library(vegan)
library(ggplot2)
library(tidyverse)
library(eoffice)
library(patchwork)
library(ggsignif)
plot_theme = theme(plot.title = element_text(hjust = 0,size = 10),
                   axis.text = element_text(size = 10,color="black"),axis.title = element_text(size = 10,color="black"),
                   legend.text = element_text(size = 10,color="black"),legend.title = element_text(size = 10,color="black"),
                   axis.text.x = element_text(angle = 0, hjust = 0))+
  theme(axis.ticks = element_line(size = 0.2))+  
  theme(axis.ticks.length = unit(0.2,"lines"))+  
  theme(panel.grid=element_blank())+  
  theme(legend.position="right")

bt.e = read.table(file = "../final data/env.BT.factor.txt",sep="\t",header=T,row.names=1,check.names = F)
sd.e = read.table(file = "../final data/env.SD.factor.txt",sep="\t",header=T,row.names=1,check.names = F)
water = read.table(file = "../final data/env.SD.BT.water.txt",sep="\t",header=T,check.names = F)

bt.e$reservoir = "BT"
sd.e$reservoir = "SD"

p = list()
for (i in 7:38){ 
  bt.i = bt.e %>% as_tibble %>% select(time,reservoir,i) %>% pivot_longer(-c(time,reservoir),names_to = "factor", values_to = "value", values_drop_na = F)
  sd.i = sd.e %>% as_tibble %>% select(time,reservoir,i) %>% pivot_longer(-c(time,reservoir),names_to = "factor", values_to = "value", values_drop_na = F)
  all.i = rbind(bt.i,sd.i)
  
  all.i$time = as.character(all.i$time)
  all.i$reservoir = factor(all.i$reservoir,levels = c("SD","BT"))
  p[[i]] = ggplot(data = all.i,aes(x=time,y=value,color=reservoir))+
    stat_summary(aes(group=reservoir,color=reservoir),fun = mean,geom = "point",size = 0.8,alpha=.7)+
    stat_summary(aes(group=reservoir,color=reservoir),fun = mean,geom = "smooth",size = 0.4,alpha=.7)+
    geom_smooth(aes(x=time,y=value,fill=reservoir,color = reservoir),
                method='loess',size=0.4,alpha=.7)+
    scale_color_manual(values = c("#D2691E","#009966"))+
    scale_fill_manual(values = c("#D2691E","#009966"))+
    labs(x = "Time point",y = all.i$factor[1])+
    theme_bw()+plot_theme+
    theme(axis.text.x = element_text(color="black",size=10))+
    theme(axis.text.x = element_text(vjust = 0.5,angle=90))
}


bt = bt.e %>% select(time,`Transparency (cm)`,`Total phosphorus (mg/L)`,
                     `Chl-a-Total (μg/L)`) %>%
          mutate(`Total phosphorus (ug/L)` = `Total phosphorus (mg/L)` * 100,
           `Transparency (m)` = `Transparency (cm)`/100) %>% 
          select(-`Transparency (cm)`,-`Total phosphorus (mg/L)`)

sd = sd.e %>% select(time,`Transparency (cm)`,`Total phosphorus (mg/L)`,
                     `Chl-a-Total (μg/L)`) %>%
  mutate(`Total phosphorus (ug/L)` = `Total phosphorus (mg/L)` * 100,
         `Transparency (m)` = `Transparency (cm)`/100) %>% 
  select(-`Transparency (cm)`,-`Total phosphorus (mg/L)`)

bt2 = bt %>% transmute(time,
                       `TSI(Trans)` = 60 - 14.41 * log(`Transparency (m)`),
                       `TSI(TP)` = 14.42 * log(`Total phosphorus (ug/L)`) + 4.15,
                       `TSI(Chl.2)` = 9.81 * log(`Chl-a-Total (μg/L)`) + 30.6,
                       TSIc.2 = 0.54 * `TSI(Chl.2)` + 0.297 * `TSI(Trans)` + 0.163 * `TSI(TP)`) 

sd2 = sd %>% transmute(time,
                       `TSI(Trans)` = 60 - 14.41 * log(`Transparency (m)`),
                       `TSI(TP)` = 14.42 * log(`Total phosphorus (ug/L)`) + 4.15,
                       `TSI(Chl.2)` = 9.81 * log(`Chl-a-Total (μg/L)`) + 30.6, 
                       TSIc.2 = 0.54 * `TSI(Chl.2)` + 0.297 * `TSI(Trans)` + 0.163 * `TSI(TP)`) 

bt5 = bt2 %>% select(time,TSIc.2) %>% mutate(reservoir = "BT")
sd5 = sd2 %>% select(time,TSIc.2) %>% mutate(reservoir = "SD")

all = rbind(bt5,sd5) %>% group_by(reservoir,time) %>%
      summarise(mean = mean(TSIc.2),sd = sd(TSIc.2))

all$time = as.character(all$time)
all$reservoir = factor(all$reservoir,levels = c("SD","BT"))

  all.p = ggplot(data = all,aes(x=time,y=mean,color=reservoir))+
    stat_summary(aes(group=reservoir,color=reservoir),fun = mean,geom = "point",size = 0.8,alpha=.7)+
    stat_summary(aes(group=reservoir,color=reservoir),fun = mean,geom = "smooth",size = 0.4,alpha=.7)+
    geom_smooth(aes(x=time,y=mean,fill=reservoir,color = reservoir),
                method='loess',size=0.4,alpha=.7)+
    scale_color_manual(values = c("#D2691E","#009966"))+
    scale_fill_manual(values = c("#D2691E","#009966"))+
    geom_hline(aes(yintercept=30),linetype=2,size=0.2)+
    geom_hline(aes(yintercept=40),linetype=2,size=0.2)+
    geom_hline(aes(yintercept=50),linetype=2,size=0.2)+
    geom_hline(aes(yintercept=60),linetype=2,size=0.2)+
    labs(x = "Time point",y = "TSI")+
    theme_bw()+plot_theme+
    theme(axis.text.x = element_text(color="black",size=10))+
    theme(axis.text.x = element_text(vjust = 0.5,angle=90))
all.p 


pp = 
  (p[[7]] | p[[8]] | p[[9]] ) / 
  (p[[10]] | p[[15]] |p[[11]] ) /   
  (p[[14]] | p[[19]] |p[[20]] ) /  
  (p[[23]] | p[[24]] | p[[25]]) /
  (p[[29]] | all.p )  +plot_layout(guides = 'collect') &
      theme(legend.position='bottom') 

ggsave("env.factor.pdf",plot = pp,width = 200,height = 250,units = "mm")

