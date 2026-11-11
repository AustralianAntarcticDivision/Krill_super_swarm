
library(SOmap)
library(here)
library(ggplot2)
library(ggrepel)
library(dplyr)
library(ggpubr)
library(sf)
library(ggnewscale)
library(ggiraph)

#constants
display_C<-0.348  #Cox et al. (2022)
#load the data
track=read.csv("~/Documents/repos/tempo/massiveSwarm/pos_filt.csv")


p0=SOmap::SOmap(bathy_legend = F,graticules=F,border=T,trim=-60,land=T)
p0$projection
#bath=p0$bathy[[1]]$plotargs$x
#bath[bath>0]=NA
#p0$bathy[[1]]$plotargs$x=bath
#p0$bathy[[1]]$plotargs$zlim=c(-8000,0)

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
#project labels
large_scale_map =plot(p1) +   geom_polygon(data=area58_4_2_svy_map, aes(x=long, y=lat, group=group), 
                                           fill=1, col='grey', alpha=0.1, linetype=1) + 
  geom_path(data=track_map, aes(x=x, y=y), col="black", linewidth=0.5) +  
  geom_point(data=sswarm_pt, aes(x=x, y=y), fill="yellow", size=4,pch=21,col='black') + NULL


print(large_scale_map)


#now the survey area map:
#blon2=c(54,54,80,80)
#blat2=c(-61.25,-68.25,-68.25,-61.25)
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

 #get the acoustic data
#nasc=readRDS("~/Documents/repos/tempo/biomass/biomass_data/TEMPO_krill_density_for_biomass.rds")

#whale sightings
whales=read.csv("massiveSwarm/TEMPO_whales_sightings_all.csv")
head(whales)
#combine sightsings into two groups
whales$group=NA
ind=which(whales$common.names %in% c('Humpback whale','Like humpback wha'))
whales$group[ind]="Humpback whale"
ind=which(whales$common.names %in% c('Unid large baleen','Unid large whale'))
whales$group[ind]="Large Baleen whale"
whales=whales[!is.na(whales$group),]
#remove non-positions
ind=which(is.na(whales$whales.lat) | is.na(whales$whales.long))
whales=whales[-ind,]
#trim whales seen past 81E
whales=whales[whales$whales.long<81,]
whales_proj=SOproj(x=whales$whales.long,y=whales$whales.lat,target=amap2_base$projection)
whales_proj=as.data.frame(whales_proj)
whales_proj$lat=whales$whales.lat
whales_proj$lon=whales$whales.long
whales_proj$group=whales$group
whales_proj$BestNumber=whales$BestNumber
whales_proj$col='#E1BE6A'
whales_proj$col[whales_proj$group=='Humpback whale']='#40B0A6'
whales_proj$ID=1:nrow(whales_proj)
whales_proj$group=factor(whales_proj$group,levels=c('Humpback whale','Large Baleen whale'))
whales_proj$pch1=3
whales_proj$pch1[whales_proj$group=='Large Baleen whale']=4

whale_IDs=c(1:48,67,95:156,269:273,309:317)#317)
whales_proj_trim=whales_proj[-whale_IDs,]

readr::write_rds(whales_proj,"massiveSwarm/TEMPO_whales_sightings_on_transect.rds")
##end whale proc
##reproject track map:
track_too=track[track$lon<81,]
track_map_too=SOproj(x=track_too$lon,y=track_too$lat,target=amap2_base$projection)
as.data.frame(track_map_too)->track_map_too

nasc=readRDS("biomass/biomass_data/TEMPO_krill_density_extra_5_6.rds")
#nasc=readRDS("~/Documents/repos/tempo-krill-comparisons/data/acoustic-figs/TEMPO_krill_density_extra_5_6.rds")

#add in nascs from krill box:
nasc_kb=read.csv("biomass/biomass_data/boxR1.csv")
nasc_kb <- nasc_kb %>% select('Lon_S','Lat_S','NASC')
nasc_kb$NASC[nasc_kb$NASC<0]=0
nasc_kb$areal_biomassden_gWWm2_wtLen_wtDev=nasc_kb$NASC*display_C
names(nasc_kb)=c('Lon_M','Lat_M','NASC','areal_biomassden_gWWm2_wtLen_wtDev')
nasc=rbind.data.frame(nasc[,c('Lon_M','Lat_M','NASC','areal_biomassden_gWWm2_wtLen_wtDev')],nasc_kb)
nascs_proj=SOproj(x=nasc$Lon_M,y=nasc$Lat_M,target=amap2_base$projection)
nascs_proj=as.data.frame(nascs_proj)
nascs_proj$data=nasc$areal_biomassden_gWWm2_wtLen_wtDev
nascs_proj$pch=sqrt(nasc$areal_biomassden_gWWm2_wtLen_wtDev/pi)
nasc_Qs=c(-1,0,1,quantile(nasc$areal_biomassden_gWWm2_wtLen_wtDev,prob=c(0.85,0.975,0.995)),
          max(nasc$areal_biomassden_gWWm2_wtLen_wtDev)+1)
nascs_proj$cex=cut(nasc$areal_biomassden_gWWm2_wtLen_wtDev,
               nasc_Qs,labels=F,right=T)
nascs_proj$cols=viridisLite::viridis(max(nascs_proj$cex,na.rm = T))[nascs_proj$cex]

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
## Figure 6 
#nascs2 <- readRDS(here::here("biomass/Figures/fig_6.rds"))
#nasc_Qs=c(-1,0,1,quantile(nascs_proj$data,prob=c(0.85,0.975,0.995)),max(nascs_proj$data)+1)
#col6=viridis::viridis(6)
#nascs_proj$col=col6[nascs_proj$cex]
#legendLab=levels(cut(nascs_proj$data,round(nasc_Qs,0),right=T))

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

amap5=amap4+ new_scale_colour() +new_scale_fill() + 
  geom_point(data=whales_proj_trim,
             aes(x=x, y=y, colour=group, shape=pch1),
             size=2, alpha=1, stroke=1) +
  scale_shape_identity() +
  scale_colour_manual(name='Sighting ID',values=c('#FF7F0E','red')) +
  guides(colour = guide_legend(nrow = 2, override.aes = list(shape = c(3, 4)))) +
  geom_point(data=sswarm_proj, aes(x=x, y=y), fill="#FDE725", 
             colour='black',pch=21,size=6)
amap5=amap5+ theme(
  axis.text = element_text(size = 9),  # Increase size for both axes
  legend.text = element_text(size =10),  # Increase size for legend
  legend.title = element_text(size = 12),  # Increase size for legend title
  legend.title.position = "left"
)
print(amap5)       

amap6 = print(amap5)  + guides(color = guide_legend(nrow = 2)) + 
  
  geom_path(data=track_map_too, aes(x=x, y=y), col="black", linewidth=0.5,alpha=0.5) + 
  #geom_point(data=sswarm_proj, aes(x=x, y=y), col="#FDE725", size=2) + 
  theme(text=element_text(size=22)) + theme(legend.title=element_text(size=15),
                                            legend.text=element_text(size=12),
                                            legend.key.width = unit(1.5, "cm")) + NULL



#interactive map to ID off acoustic effort whales
#pinteractive=amap6+geom_point_interactive(data=whales_proj_trim,aes(x=x,y=y,tooltip = ID))

#girafe(ggobj = pinteractive)
#now combine the maps for publication
#make a blank plot:
df <- data.frame() #empty df
blankp=ggplot(df) + geom_point() + xlim(0, 10) + ylim(0, 100) + theme_minimal() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks.y=element_blank()) #blank plot

#combine plots:
large_scale_map_transp= large_scale_map + 
  theme(
  axis.title = element_blank(), #remove axis titles
  axis.text = element_blank(), #remove axis tick labels
  panel.background = element_rect(fill='transparent'), #transparent panel bg
  plot.background = element_rect(fill='transparent', color=NA), #transparent plot bg
  panel.grid.major = element_blank(), #remove major gridlines
  panel.grid.minor = element_blank(), #remove minor gridlines
  legend.background = element_rect(fill='transparent'), #transparent legend bg
  legend.box.background = element_rect(fill='transparent')) #transparent legend panel
  

filledp=blankp+annotation_custom(ggplotGrob(amap5),
                                 xmin = -0.5, ymin = 0,
                                 xmax = 10) + 
  annotation_custom(ggplotGrob(large_scale_map_transp),
                    xmin = -0.9, ymin = 14,
                    xmax = 3.9,ymax=55)
print(filledp)


#ggsave(here::here('massiveSwarm','Fig1SuperSwarmR6.png'),width=866/50,height=523/50)
ggsave(here::here('massiveSwarm','Fig1SuperSwarmR8.png'),width=866/72,height=523/72)
ggsave(here::here('massiveSwarm','Fig1SuperSwarmR8.tif'),width=866/72,height=523/72)

# the last bit is to zoom in on the super swarm area:
#we'll use a different projection for this:
#crs_grid=readr::read_rds('d:\\TEMPO-2021\\superSwarmWhale\\CRS_grid.rds')
crs_grid=readr::read_rds("~/Documents/TEMPO/megaSwarm/CRS_grid.rds")
#project the whale sighting points
pt=cbind(whales$whales.long,whales$whales.lat) %>%
  as.data.frame %>% sf::st_as_sf(coords=c(1,2)) %>% sf::st_set_crs(4326) %>%
  sf::st_transform(crs=crs_grid) %>% sf::st_coordinates()
whales$X=pt[,'X']
whales$Y=pt[,'Y']
rm(pt)
#project the vessel gps positions
pt=cbind(track_too$lon,track_too$lat) %>%
  as.data.frame %>% sf::st_as_sf(coords=c(1,2)) %>% sf::st_set_crs(4326) %>%
  sf::st_transform(crs=crs_grid) %>% sf::st_coordinates()
track_too$X=pt[,'X']
track_too$Y=pt[,'Y']
rm(pt)
#may project the krill integration interval positions:
pt=cbind(nasc$Lon_M,nasc$Lat_M) %>%
  as.data.frame %>% sf::st_as_sf(coords=c(1,2)) %>% sf::st_set_crs(4326) %>%
  sf::st_transform(crs=crs_grid) %>% sf::st_coordinates()
nasc$X=pt[,'X']
nasc$Y=pt[,'Y']
rm(pt)
#now plot the zoomed in map:
zoom_map=ggplot() + theme(legend.position="bottom") +
  geom_point(data=nasc, aes(x=X, y=Y, col=cex, size=cex), alpha=0.5)+
  
  scale_color_viridis_c(guide = guide_legend(), name=expression(paste('Biomass density (gm', ""^-2,')')), label=legendLab)+
  scale_size_continuous(limits=c(1, 6), name=expression(paste('Biomass density (gm', ""^-2,')')), label=legendLab)+ 
  scale_fill_viridis_c(guide = guide_legend(), name=expression(paste('Biomass density (gm', ""^-2,')')), label=legendLab)+
  theme(legend.key=element_blank()) + NULL

zoom_map =print(zoom_map) + new_scale_colour() +new_scale_fill() + new_scale('size')+ 
  geom_point(data=whales, aes(x=X, y=Y,color=group,size=BestNumber),alpha=0.6) + 
  scale_color_discrete(name='Sighting ID') +  labs(size='Group size')+ 
  guides(size=guide_legend(nrow=2, byrow=TRUE),colour=guide_legend(nrow=2, byrow=TRUE))  +
  geom_path(data=track_too,aes(x=X,y=Y),linewidth=0.5,alpha=0.5) +   
  xlab('Relative x-coordinate, m') + ylab('Relative y-coordinate, m') +
  coord_cartesian(xlim=c(-1e4,1e4),ylim=c(-1e4,1e4)) + theme_bw() + NULL
print(zoom_map)  

#now add this to the main fig.:

filledp2=filledp +  annotation_custom(ggplotGrob(zoom_map),
                    xmin = 6.9, ymin = 14,
                    xmax = 9.9,ymax=55)
print(filledp2)


#ggsave(here::here('massiveSwarm','Fig1SuperSwarm.png'),width=866/50,height=523/50)

  