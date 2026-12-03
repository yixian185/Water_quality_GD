setwd('')
library(tidyverse)
library(patchwork)
library(ggsci)
library(ggtree)
#library(ggmap)
he <- read.csv("he.csv",row.names=1)
I<-read.csv("gi.csv",row.names=1)
ho<-read.csv("ho.csv",row.names=1)
ppl<-read.csv("ppl.csv",row.names=1)

world_map <- map_data("world")
#confine<-c(left = -180, bottom =-80, right =180, top =80)
#worldmap2<- get_stadiamap(confine, zoom =2, maptype = "stamen_terrain")

p_map <- ggplot() +
  geom_map(dat = world_map, map = world_map,
           aes(map_id = region),
           colour = "NA", fill = "grey90", size = 0.2) +
  geom_point(data = he,
             aes(x = Longitude, y = Latitude, color = IUCN_Category3,size=He,alpha=0.5))+
  #geom_point(data = aquaticplants,
  #aes(x = Longitude, y = Latitude, color = IUCN_Category),
  #size=2)+
  #scale_color_aaas(guide = guide_legend(title = NULL, override.aes = list(size = 3))) +
  #scale_color_manual(values=c('#631879FF','#008280FF'))+
  scale_color_manual(values=c('#7AA6DCFF','#EE4C97FF'))+
  scale_x_continuous(breaks = seq(-180, 180, 90), position = "top") + 
  scale_y_continuous(breaks = seq(-23.5, 90, 23.5), position = "right") + 
  labs(x = NULL, y = NULL) +
  coord_cartesian(xlim = c(-180, 180), ylim = c(-90, 90), expand = FALSE) +
  theme_minimal(base_family = "Arial") +
  theme(panel.grid = element_blank(),
        axis.ticks = element_line(),
        axis.ticks.length = unit(4, "pt"),
        legend.position = c(0, 0),
        legend.justification = c(0, 0),
        legend.key.size = unit(10, "pt"))
p_map


p13up<-ggplot(he, aes(x =Longitude, y =He,color = IUCN_Category3)) +
  geom_point()+
  geom_smooth(method = "loess",fill = "#B09C85FF", alpha=0.5,color='#20854EFF') +
  scale_color_manual(values=c('#7AA6DCFF','#EE4C97FF'))+
  theme_classic()+
  theme(legend.position = 'none')
p13up


p14right<-ggplot(he, aes(x = Latitude, y = He,color = IUCN_Category3)) +
  geom_point()+
  geom_smooth(method = "loess",fill = "#B09C85FF", alpha=0.5,color='#20854EFF') +
  scale_color_manual(values=c('#7AA6DCFF','#EE4C97FF'))+
  coord_flip(expand = FALSE, clip = "off")+
  theme_classic()+
  theme(legend.position = 'none')
p14right


comb_map1314 <- p13up+ plot_spacer()+ p_map + p14right +
  plot_layout(
    ncol = 2,
    heights = c(1, 4),
    widths = c(5, 1)
  )
comb_map1314

dev.off()
###########no use
p_up2 <- he |>
  ggplot(aes(x =Longitude,y=He,color = IUCN_Category3)) +
  geom_point() +
  geom_smooth(method = "loess") +
  #cale_color_aaas()+
  scale_color_manual(values=c('#42B540FF','#925E9FFF'))+
  #scale_color_manual(values=c('#631879FF','#008280FF'))+
  #scale_x_continuous(breaks = seq(-180, 180, 90)) + 
  labs() +
  coord_cartesian(xlim = c(-180, 180), expand = FALSE, clip = "off") + 
  theme_minimal(base_family = "Arial") +
  theme(panel.grid = element_blank(),
        axis.text = element_blank(),
        axis.ticks.x = element_line(color = "black"),
        axis.ticks.y=element_line(color='black'),
        axis.ticks.length = unit(4, "pt"),
        legend.key.size = unit(100, "pt"),
        legend.position = "none")+
  theme_classic()+
  theme(legend.position = 'none')
p_up2


p_right2 <-he |>
  ggplot(aes(x =Latitude,y=He,color = IUCN_Category3)) +
  geom_point() +
  geom_smooth(method = "loess") +
  #cale_color_aaas()+
  scale_color_manual(values=c('#42B540FF','#925E9FFF'))+
  #scale_color_manual(values=c('#631879FF','#008280FF'))+
  #scale_x_continuous(breaks = seq(-180, 180, 90)) + 
  labs() +
  coord_cartesian(ylim = c(0, 1), expand = FALSE, clip = "off") + 
  coord_flip(xlim= c(-90, 90))+#rotate
  #coord_flip()+
  theme_minimal(base_family = "Arial") +
  theme(panel.grid = element_blank(),
        axis.text = element_blank(),
        axis.ticks.x = element_line(color = "black"),
        axis.ticks.y=element_line(color='black'),
        axis.ticks.length = unit(4, "pt"),
        legend.key.size = unit(100, "pt"),
        legend.position = "none")+
  theme_classic()+
  theme(legend.position = 'none')
p_right2

comb_map <- p_up2 + plot_spacer()+ p_map +p_right2+
  plot_layout(
    ncol = 2,
    heights = c(1, 4),
    widths = c(5, 1)
  )
comb_map