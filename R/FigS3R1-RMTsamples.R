
library(SOmap)
library(here)
library(ggplot2)
library(ggrepel)
library(dplyr)
library(ggpubr)
library(sf)
library(ggnewscale)
library(ggiraph)

#load the data
track=read.csv("~/Documents/repos/tempo/massiveSwarm/pos_filt.csv")

#load net data
dat_dir=here::here('biomass/biomass_data/')
net_meta=readRDS(paste0(dat_dir,'/net_meta_too.rds'))


p0=SOmap::SOmap(bathy_legend = F,graticules=F,border=T,trim=-60,land=T)
p0$projection

#plot(bath)
p1= SOmap::SOgg(p0) #
p1=plot(p1) + scale_fill_gradient(low=grey(0.4),high='white',guide='none',na.value="transparent") #plot map

area58_4_2=SOmap_data$CCAMLR_statistical_areas[which(SOmap_data$CCAMLR_statistical_areas$Name=="Division 58.4.2"),]


area58_4_2_geog=SOproj(area58_4_2,target='+proj=longlat +datum=WGS84 +no_defs')
entire_svy_e=extent(55,81,-74,-61)
entire_svy_e=extent(55,90,-74,-60)

#this is the survey area for the survey 'sector' of  58.4.2:
area58_4_2_svy_geog=raster::crop(x=area58_4_2_geog,entire_svy_e)

area58_4_2_svy_map=SOproj(area58_4_2_svy_geog,target=p0$projection)

#project the ship track:
track_map=SOproj(x=track$lon,y=track$lat,target=p0$projection)
as.data.frame(track_map)->track_map
#project super swarm point
sswarm_pt=data.frame(lon=79.8333,lat=-63)
sswarm_pt=SOproj(x=sswarm_pt$lon,y=sswarm_pt$lat,target=p0$projection)
sswarm_pt=as.data.frame(sswarm_pt)

blon2=c(54,54,85,85)
blat2=c(-59.5,-68.25,-68.25,-59.5)
svy_map=SOmap_auto(x=blon2,y=blat2,input_points = F,input_lines=F)
bath=svy_map$bathy[[1]]$plotargs$x
bath[bath>0]=NA
svy_map$bathy[[1]]$plotargs$x=bath
svy_map$bathy[[1]]$plotargs$zlim=c(-5300,0)
svy_map$bathy[[1]]$plotargs$breaks=seq(-5300,100,length.out=
                                         length(svy_map$bathy[[1]]$plotargs$col)+1)
amap2_base=NA
amap2_base=SOgg(svy_map) 
amap2_proj=amap2_base$projection
amap2_base= plot(amap2_base) +   theme(legend.position="none") 

Kerg_lab='Southern\n Kerguelen Plateau'
Kerg_lab_proj=SOproj(x=82,y=-61,target=amap2_base$projection)
Kerg_lab_proj=as.data.frame(Kerg_lab_proj)
amap2_base<-amap2_base+#geom_point(data=Kerg_lab_proj, aes(x=x, y=y), color='black', size=3) +
  geom_text(data=Kerg_lab_proj, aes(x=x, y=y,label=Kerg_lab), 
            nudge_y=1e5, size=4, color='black',
            family = "Times New Roman",
            hjust  = 0.5,
            vjust  = 0.5) + NULL

amap3=amap2_base + theme(legend.position="bottom") + 
  scale_fill_gradient(name='Depth (m)',low=grey(0.4),high='white',na.value = 'white',breaks=c(-5000,-2500,0))

track_proj=SOproj(track,target=amap2_base$projection)
track_proj=as.data.frame(track_proj)

amap4<-amap3 + geom_path(data=track_proj, aes(x=x, y=y), col=grey(0.25), linewidth=0.5) 

#project super swarm point
sswarm_pt=data.frame(lon=79.8333,lat=-63)
sswarm_pt=SOproj(x=sswarm_pt$lon,y=sswarm_pt$lat,target=amap2_base$projection)
sswarm_pt=as.data.frame(sswarm_pt)

amap5<-amap4 + geom_point(data=sswarm_pt, aes(x=x, y=y), fill="yellow", size=6,pch=21,col='black')

net_proj=SOproj(data.frame(net_meta$lon,net_meta$lat),
                target=amap2_base$projection)
net_proj=as.data.frame(net_proj)

#three closest nets to super-swarm:
ind<-order(geosphere::distHaversine(p1=cbind(net_meta$lon,net_meta$lat),
                                    p2=cbind(79.8333,-63)))[1:3]


amap6<-amap5 + geom_point(data=net_proj, aes(x=x, y=y),col='black')


amap7 <- amap6 + geom_point(data=net_proj[ind,], aes(x=x, y=y),col='purple')

print(amap7)

ggsave(here::here('massiveSwarm','FigS3-RMTR0.png'),width=866/72,height=523/72)
ggsave(here::here('massiveSwarm','FigS3-RMTR0.tif'),width=866/72,height=523/72)

