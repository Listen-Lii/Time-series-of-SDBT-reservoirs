
library(vegan)
library(ggplot2)
library(tidyverse)

plot_theme = theme(plot.title = element_text(hjust = 0,size = 20),
                   axis.text = element_text(size = 20,color="black"),axis.title = element_text(size = 25,color="black"),
                   legend.text = element_text(size = 20,color="black"),legend.title = element_text(size = 20,color="black"),
                   axis.text.x = element_text(angle = 0, hjust = 0))+
  theme(axis.ticks = element_line(linewidth = 0.5))+  
  theme(axis.ticks.length = unit(0.8,"lines"))+  
  theme(panel.grid=element_blank())+  
  theme(legend.position="right")


##input 16S
otu <- read.table(file = "zOTU.16S.txt",sep="\t",header=T,row.names = 1)

##or input 18S
otu <- read.table(file = "zOTU.18S.txt",sep="\t",header=T,row.names = 1)

# start
rare_read <- function(otu,step,method="richness"){
  x = t(otu)
  read = max(rowSums(x))
  all.alpha = c()
  for (i in seq(0,read,step)){  
    rare.otu = rrarefy(x,i)  
    rare.alpha <- rowSums(rare.otu > 0)
    all.alpha <- rbind(all.alpha,rare.alpha)
    if(i%%10000==0) print(i)
  }
  all.alpha <-  as.data.frame(all.alpha)
  all.alpha$id <- seq(0,read,step)
  rare.alpha <<- all.alpha
}
rare = rare_read(otu,5000)

data = rare %>% 
      pivot_longer(-id,names_to = "sample", values_to = "Richness", values_drop_na = T) 

data2 = c()
u = unique(data$sample)
for(i in 1:348){ #   16s 342   18s  348
  r = data[data$sample==u[i],]
  rr = r[!duplicated(r[,2:3]),]
  a = tail(rr,1)[3] 
  b = head(tail(rr, n=2), n=1)[3] 
  if (a<b) {rr = rr[1:(nrow(rr)-1),]}
  a = tail(rr,1)[3] 
  b = head(tail(rr, n=2), n=1)[3] 
  if (a<b) {rr = rr[1:(nrow(rr)-1),]}
  a = tail(rr,1)[3] 
  b = head(tail(rr, n=2), n=1)[3] 
  if (a<b) {rr = rr[1:(nrow(rr)-1),]}
  
  data2 = rbind(data2,rr)
}
data2

library(ggalt)
p = ggplot(data = data2,aes(x=id,y=Richness,group=sample))+
  geom_xspline(size=0.5,alpha=.7,spline_shape = 1,color="tomato3") +
    plot_theme+theme_bw()
p


getwd()
ggsave("rarefaction.pdf",plot = p,
            width = 200,height = 100,units = "mm",limitsize = FALSE)

