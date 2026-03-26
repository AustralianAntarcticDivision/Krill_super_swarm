#Map (Fig. 1)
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
dir_dat=#YOUR DATA DIRECTORY HERE
track=read.csv(paste0(dir_dat,"pos_filt.csv"))


p0=SOmap::SOmap(bathy_legend = F,graticules=F,border=T,trim=-60,land=T)

p1= SOmap::SOgg(p0) 
p1=plot(p1) + scale_fill_gradient(low=grey(0.4),high='white',guide='none',na.value="transparent") #plot map

area58_4_2=SOmap_data$CCAMLR_statistical_areas[which(SOmap_data$CCAMLR_statistical_areas$Name=="Division 58.4.2"),]


area58_4_2_geog=SOproj(area58_4_2,target='+proj=longlat +datum=WGS84 +no_defs')
entire_svy_e=extent(55,81,-74,-61)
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
#project labels
large_scale_map =plot(p1) +   geom_polygon(data=area58_4_2_svy_map, aes(x=long, y=lat, group=group), 
                                           fill=1, col='grey', alpha=0.1, linetype=1) + 
  geom_path(data=track_map, aes(x=x, y=y), col="black", linewidth=0.5) + 
  geom_point(data=sswarm_pt, aes(x=x, y=y), fill="yellow", size=4,pch=21,col='black') + NULL


print(large_scale_map)


#now the survey area map:
blon2=c(54,54,80,80)
blat2=c(-61.25,-68.25,-68.25,-61.25)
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

#whale sightings
whales=readRDS(paste0(dir_dat,'TEMPO_whales_sightings_on_transect.rds'))
##re-project track map:
track_too=track[track$lon<81,]
track_map_too=SOproj(x=track_too$lon,y=track_too$lat,target=amap2_base$projection)
as.data.frame(track_map_too)->track_map_too

nascs_proj <- readRDS(paste0(dir_dat,'nascs_proj.rds'))

nasc_Qs=c(-1,0,1,quantile(nascs_proj$data,prob=c(0.85,0.975,0.995)),
           max(nascs_proj$data)+1)
legendLab=levels(cut(nascs_proj$data,
                     nasc_Qs,right=T,dig.lab=4))
legendLab[1]='0'

legendCol=viridisLite::viridis(max(nascs_proj$cex,na.rm = T))
legendCex=min(nascs_proj$cex):max(nascs_proj$cex)

# Function to round each number within an interval string
round_interval <- function(interval) {
  # Extract numbers using regular expressions
  nums <- as.numeric(unlist(regmatches(interval, gregexpr("-?\\d+\\.?\\d*", interval))))
  # Round each number to 0 decimal places
  rounded_nums <- round(nums, 0)
  # Reconstruct the interval with rounded numbers
  sprintf("(%d,%d]", rounded_nums[1], rounded_nums[2])
}

# Apply the function to each interval
legendLab <- sapply(legendLab, round_interval)
legendLab[1]='0'
print(amap2_base) + geom_point(data=nascs_proj, aes(x=x, y=y, size=cex),color=nascs_proj$cols) + NULL

amap3_areal=amap2_base + theme(legend.position="bottom") + 
  scale_fill_gradient(name='Depth (m)',low=grey(0.4),high='white',na.value = 'white',breaks=c(-5000,-2500,0)) + 
  geom_point(data=nascs_proj, aes(x=x, y=y, col=cex, size=cex), alpha=0.5)+ 

    scale_color_viridis_c(guide = guide_legend(), name=expression(paste('Krill\nBiomass density (gm', ""^-2,')')), label=legendLab)+
  scale_size_continuous(limits=c(1, 6), name=expression(paste('Krill\nBiomass density (gm', ""^-2,')')), label=legendLab)+ 
  theme(legend.key=element_blank()) 
print(amap3_areal)

#transform super-swarm postion
sswarm_pt=data.frame(lon=79.8333,lat=-63)

sswarm_proj=SOproj(x=sswarm_pt$lon,y=sswarm_pt$lat,target=amap2_proj)
sswarm_proj=as.data.frame(sswarm_proj)

amap4=amap3_areal  +  geom_point(data=sswarm_proj, aes(x=x, y=y), fill="#FDE725", 
                                 colour='black',pch=21,size=7) + 
  guides(color = guide_legend(nrow = 2))+NULL
amap5=amap4+ new_scale_colour() +new_scale_fill() + geom_point(data=whales, aes(x=x, y=y,fill=group),
                                             size=3,alpha=1,pch=21,colour='black') + 
  scale_fill_manual(name='Sighting ID',values=c('#FF7F0E','#17BECF'))  +guides(fill = guide_legend(nrow = 2))+
  geom_point(data=sswarm_proj, aes(x=x, y=y), fill="#FDE725", 
             colour='black',pch=21,size=6)
amap6 = print(amap5)  + guides(color = guide_legend(nrow = 2)) + 
  
  geom_path(data=track_map_too, aes(x=x, y=y), col="black", linewidth=0.5,alpha=0.5) + 
  theme(text=element_text(size=22)) + theme(legend.title=element_text(size=15),
                                            legend.text=element_text(size=12),
                                            legend.key.width = unit(1.5, "cm")) + NULL

amap5=amap5+ theme(
  axis.text = element_text(size = 9),  # Increase size for both axes
  legend.text = element_text(size =10),  # Increase size for legend
  legend.title = element_text(size = 12)  # Increase size for legend title
)
print(amap5)       