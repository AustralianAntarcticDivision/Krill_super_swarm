library(SOmap)
library(fields)
library(viridisLite)
library(parallel)
library(dplyr)
library(sf)
library(plot3Drgl)
library("RColorBrewer")
library(deldir)
library(alphahull)
library(igraph)
library(matlib)
library(here)
library(ggplot2)
library(ggnewscale)
library(ggpattern)
library(htmlwidgets)
library(ggrepel)
################################

source("ashape2polyFunction.R") #NB Written by Cecina Babich Morrow
#https://github.com/babichmorrowc/hull2spatial.git
source("decimal2minute.R")

#wd='/home/martin/Documents/repos/tempo/'
wd_dat= #YOUR DATA DIRECTORY HERE 
  
################################
###DISPLAY AND CALCULATE BIOMASS
#READ IN DATA
##EK80
ek80_sv=readr::read_rds(paste0(wd_dat,"ek80R1_PROC.rds"))

nrow(ek80_sv)
ek80_sv_tri=ek80_sv
#####################################
x_min=(-6000)
x_max=5000
y_max=3000
z_max=170
#####################################
ek80_sv_tri= ek80_sv_tri %>% filter(X>x_min & X<x_max & Y < y_max & z< z_max)
head(ek80_sv_tri)
summary(ek80_sv_tri)
with(ek80_sv_tri,plot3Drgl::scatter3Drgl(x=X,
                                     y=Y,
                                     z=-z,
                                     colvar=Sv,col=viridisLite::viridis(n=30,alpha = 0.1),
                                     xlab=' X-coordinate, m',
                                     zlab='Depth, m',
                                     ylab='Y-coordinate, m',
                                     clab='120 kHz Sv, dB',
                                     cex=1,
                                     bty='g',
                                     ticktype='detailed',
                                     xlim=c(-6000,6000),
                                     ylim=c(-2000,2500)))#,add=TRUE))
ek80_sv_tri$surface=0


###Display ME70 -- 3D view
me70_meta=readr::read_rds(paste0(wd_dat,'me70-73dBThresR1_PROC_META.rds'))

me70_meta$surface=0

me70_sv=readr::read_rds(paste0(wd_dat,'me70-73dBThresR1_PROC_XYZ.rds'))

colV_me70=scales::alpha(RColorBrewer::brewer.pal(n = 9, name = 'Spectral'),0.4)#'Blues'),0.4)#0.2

me70_sv2=me70_sv
nrow(me70_sv2)
me70_sv2=me70_sv2[seq(1,nrow(me70_sv2),50),] #thinning
me70_sv2= me70_sv2 %>% filter(X_beam>x_min & X_beam<x_max & Y_beam < y_max & z< z_max)
head(me70_sv2)
with(me70_sv2,plot3Drgl::scatter3Drgl(x=X_beam,
                                      y=Y_beam,
                                      z=-z,
                                      colvar=Sv,col=colV_me70,#viridis(30),
                                      colkey=FALSE,
                                      #xlab='Relative X-coordinate, m',
                                      #zlab='Depth, m',
                                      #ylab='Relative Y-coordinate, m',
                                      #clab='Sv, dB',
                                      add=TRUE,
                                      cex=0.5))



#sh90 data
sh90_all_html=readRDS(paste0(wd_dat,"combined_thinned_SH90.rds"))
sh90_grey_vec=rev(scales::alpha(grey(seq(0.05,0.95,length.out=30)),0.1))

sh90_all_html=sh90_all_html %>% filter(X_abs<x_max & Y_abs < y_max & z< z_max &
                                         X_abs>x_min)

#remove sh90 noise:
sh90_noise_x_min=1800
sh90_noise_y_min=500
sh90_all_html=sh90_all_html %>% filter(!(X_abs>sh90_noise_x_min & Y_abs > sh90_noise_y_min))




with(sh90_all_html,plot3Drgl::scatter3Drgl(x=X_abs,y=Y_abs,z=-z,add=T,colkey=FALSE,pch=19,cex=0.5,col,
                                           colvar=Sv,col=sh90_grey_vec))


grid3d(c('x','y+','z'))
aspect3d('iso')

##GPS ship track
gps_trim=readr::read_csv(paste0(wd_dat,"gps_trim.csv"))#.gps.csv"))
head(gps)

with(gps_trim,lines3d(x=X,y=Y,z=surface,col='black',lty=3))

##volume sampled:
area_sampled=72544 #m**2
line_length_sampled=sum(sqrt(diff(gps_trim$X)^2+diff(gps_trim$Y)^2))
line_length_sampled * area_sampled #m**3

##save html scene:
#htmlwidgets::saveWidget(rglwidget(), 'whale_and_super_swarmR1iso.html')

#ALPHAHULL:
pt_bound_ahull_sh90<-readRDS(paste0(wd_dat,'pt_bound_ahull_sh90.rds'))
with(pt_bound_ahull_sh90,lines3d(x=x,y=y,z=surface,col='darkseagreen',lty=3))


#plan area of swarm from SH90 data using the polygon of the ahull:
swarm_area_sh90=geometry::polyarea(pt_bound_ahull_sh90$x,
                                   pt_bound_ahull_sh90$y)
swarm_area_sh90/1e6 #km**2 8.032707 km**2

#points(poly_ahull$X,poly_ahull$Y,type='o',col='blue')

#Calculate mean swarm height:
#heights from me70 and ek80:
me70_ht=sapply(split(me70_sv$z,me70_sv$Ping_nbr),function(x) max(x)-min(x))
summary(me70_ht)
ek80_ht=sapply(split(ek80_sv$z,ek80_sv$Ping_nbr),function(x) max(x)-min(x))
summary(ek80_ht)
mean_ht=mean(c(ek80_ht,me70_ht)) 
mean_ht #57.04 m
#summary stats for height:
nbr_ping_resample=20
htV=c(ek80_ht,me70_ht)
mean_ht_v=sapply(split(htV, ceiling(seq_along(htV) / nbr_ping_resample)),mean)
sd(mean_ht_v)/mean(mean_ht_v) #Cv
quantile(mean_ht_v,c(0.025,0.975)) #CI

#acoustic density to biomass density:
ek80_sv_mean=10*log10(mean(10**(ek80_sv$Sv/10)))
ek80_sv_mean #-49.55266 #dB re 1 m**-1
vol_den_g=1e3*(10**((ek80_sv_mean-( -39.82))/10)) #g/m^3
#NB TS (dB re 1 kg wetmass krill from Cox et al 2022)
vol_den_g #g/m^3
areal_den_g=mean_ht * vol_den_g #units g/m2
#m       * g /m**-3  = m *g /m**-3 * m = g/m**2
# l * m / l*l*l = m/l*l = m/l^2 = g/m^2
areal_den_g #6066.162 g/m^-2

#volumetric density summary stats:
vol_den_V=1000*(10**((ek80_sv$Sv-(-39.82))/10))
sd(vol_den_V)/mean(vol_den_V) #Cv
quantile(vol_den_V,c(0.025,0.975)) #CI

#KRILL BIOMASS ESTIMATE IN SUPER-SWARM
#biomass and its bounds are calculated using various estimates pf swarm plan surface area
#lower-bound (calculated from the sh90 surface area alone):
swarm_area_sh90 * areal_den_g /1e6 # =48727.7 tonnes 

#centre estimate - chull around sh90:
chull_sh90_coords<-readRDS(paste0(wd_dat,'chull_sh90_coords.rds'))
with(chull_sh90_coords,lines3d(x=x,y=y,z=surface,col='pink',lty=3))

chull_sh90_area=geometry::polyarea(chull_sh90_coords$x,
                                   chull_sh90_coords$y)
chull_sh90_area/1e6 #km**2 #18.6 km**2

b_centre=chull_sh90_area * areal_den_g /1e6 # =112828.6tonnes
#percentage of total area biomass:
100*(b_centre/(6.48*10**6))
#check:
chull_sh90_area * mean_ht * vol_den_g /1e6

#maximum super-swarm biomass estimate:
chull_sh90_me70_coords<-readRDS(paste0(wd_dat,"chull_sh90_me70_coords.rds"))
#sh90_me70_coords=data.frame(X_abs=c(sh90_all_html$X_abs,me70_sv2$X_beam),
#                            Y_abs=c(sh90_all_html$Y_abs,me70_sv2$Y_beam))
#chull_sh90_me70_ind=chull(x=sh90_me70_coords$X_abs,
#                          y=sh90_me70_coords$Y_abs)

#chull_sh90_me70_coords=sh90_me70_coords[chull_sh90_me70_ind,]
#chull_sh90_me70_coords$surface=0
#saveRDS(chull_sh90_me70_coords,"~/Documents/TEMPO/megaSwarm/chull_sh90_me70_coords.rds")

chull_sh90_me70_area=geometry::polyarea(chull_sh90_me70_coords$X_abs,
                                   chull_sh90_me70_coords$Y_abs)
chull_sh90_me70_area/1e6 #km**2 24.88674# km**2

chull_sh90_me70_area * areal_den_g /1e6 # =150967 tonnes 
with(chull_sh90_me70_coords,lines3d(x=X_abs,y=Y_abs,z=surface,col='purple',lty=3))

##ALL THE 3D plotting stuff in one spot:
with(ek80_sv_tri,plot3Drgl::scatter3Drgl(x=X,
                                         y=Y,
                                         z=-z,
                                         colvar=Sv,col=viridisLite::viridis(n=30,alpha = 0.1),
                                         xlab=' X-coordinate, m',
                                         zlab='Depth, m',
                                         ylab='Y-coordinate, m',
                                         clab='120 kHz Sv, dB',
                                         cex=1,
                                         bty='g',
                                         ticktype='detailed',
                                         #xlim=c(-8000,8000),
                                         #ylim=c(-4000,2500)))
                                         xlim=c(-6000,6000),
                                         ylim=c(-2000,2500)))#,add=TRUE))

with(me70_sv2,plot3Drgl::scatter3Drgl(x=X_beam,
                                      y=Y_beam,
                                      z=-z,
                                      colvar=Sv,col=colV_me70,#viridis(30),
                                      colkey=FALSE,
                                      #xlab='Relative X-coordinate, m',
                                      #zlab='Depth, m',
                                      #ylab='Relative Y-coordinate, m',
                                      #clab='Sv, dB',
                                      add=TRUE,
                                      cex=0.5))

with(sh90_all_html,plot3Drgl::scatter3Drgl(x=X_abs,y=Y_abs,z=-z,add=T,colkey=FALSE,pch=19,cex=0.5,col,
                                           colvar=Sv,col=sh90_grey_vec))
grid3d(c('x','y+','z'))
aspect3d('iso')
##GPS ship track
with(gps_trim,lines3d(x=X,y=Y,z=surface,col='black',lty=3))
#boundaries:
pt_bound_ahull_sh90_l=pt_bound_ahull_sh90
pt_bound_ahull_sh90_l=rbind.data.frame(pt_bound_ahull_sh90_l,
                                       pt_bound_ahull_sh90_l[1,])
chull_sh90_coords_l=chull_sh90_coords
chull_sh90_coords_l=rbind.data.frame(chull_sh90_coords_l,
                                     chull_sh90_coords_l[1,])
chull_sh90_me70_coords_l=chull_sh90_me70_coords
chull_sh90_me70_coords_l=rbind.data.frame(chull_sh90_me70_coords_l,
                                          chull_sh90_me70_coords_l[1,])
with(pt_bound_ahull_sh90_l,lines3d(x=x,y=y,z=surface,col='darkseagreen',lty=3))

with(chull_sh90_coords_l,lines3d(x=x,y=y,z=surface,col='pink',lty=3))

with(chull_sh90_me70_coords_l,lines3d(x=X_abs,y=Y_abs,z=surface,col='purple',lty=3,lwd=3))

#htmlwidgets::saveWidget(rglwidget(), 
#                        file = "3d_super_swarm_plot.html")
################################################################################
#Figure 4
circle_cart=function(r) {
  theta=seq(0,2*pi,length.out=100)
  x=r*cos(theta)
  y=r*sin(theta)
  return(data.frame(X=x,Y=y))
}
sample_circ <- circle_cart(2000)
sample_circ[,1] <- sample_circ[,1] -1900
sample_circ[,2] <- sample_circ[,2] +200

fig2b=ggplot() + 
  geom_point(data=sh90_all_html,aes(x=X_abs,y=Y_abs,col=Sv),alpha=0.2)+#,col='darkseagreen') + 
  scale_color_gradientn(colors = c("gray", "white")) +
  ggnewscale::new_scale_color() +
  geom_point(data=me70_sv2,aes(x=X_beam,y=Y_beam,colour = Sv))+#,col='gold') +
  scale_color_gradientn(colours=colV_me70) +
  ggnewscale::new_scale_color() +
  geom_point(data=ek80_sv_tri,aes(x=X,y=Y,colour=Sv),alpha=1) +
  scale_color_viridis_c()+ 
  ggnewscale::new_scale_color() +
  geom_path(data=gps_trim,aes(x=X,y=Y),col='black',linewidth=0.5) +
  #geom_path(data=chull_sh90_coords_cen,aes(x=x,y=y),col='black',lty=3) +
  #geom_path(data=chull_sh90_coords_l,aes(x=x,y=y),col='pink',lty=3) +
  #geom_path(data=chull_sh90_me70_coords_l,aes(x=X_abs,y=Y_abs),col='purple',lty=1,linewidth =5) +
  geom_path(data=sample_circ,aes(x=X,y=Y),col='orange',lty=1,linewidth =0.5) +
  theme_bw() + theme(legend.position = "none") + xlab('Easting, m') + 
    ylab('Northing, m') + coord_cartesian() +
  geom_polygon_pattern(data=sample_circ,#coords_buffer_cen,
    aes(x=X,y=Y),
    fill = NA,             
    pattern = "stripe",
    pattern_alpha=0.1,
    pattern_angle = 45,             
    pattern_density = 0.1,          
    pattern_fill='orange',
    color = "orange",
    linewidth = 0.4) +
  ggnewscale::new_scale_color() + 
  theme(text = element_text(size = 20)) + 
  coord_equal()+ NULL



whales <- read.csv(paste0(wd_dat,'whales_close.csv'))
crs_grid<-readRDS(paste0(wd_dat,'CRS_grid.rds'))

 fig2b1= fig2b+  geom_point(data=whales,aes(x=X,y=Y,size=count*2,fill=type),
             alpha=0.95,colour='black',pch=21) + 
   scale_fill_manual(name='Sighting ID',values=c('#FF7F0E','#17BECF')) +
   scale_size_continuous(name="Size of sales", range=c(2, 14)) +
   NULL
print(fig2b1)    

ticks=data.frame(x=c(-6000,-6000,6000,6000),y=c(-2500,3000,-2500,3000))

pt_ticks=cbind(ticks$x,ticks$y) %>%
  as.data.frame %>% sf::st_as_sf(coords=c(1,2)) %>% sf::st_set_crs(crs_grid) %>%
  sf::st_transform(crs=4326) %>% sf::st_coordinates()
display_lat=decimal_to_deg_min(pt_ticks[,'Y'], "latitude")
display_lon=decimal_to_deg_min(pt_ticks[,'X'], "longitude")

tick_text=data.frame(x=c(-6000,-6000,6000,6000,-6000,-6000, 6000,6000),
                     y=c(-2500,-2500,-2500,-2500,3000,3000,3000,3000),
                     label=c(display_lat[1],display_lon[1],display_lat[3],
                             display_lon[3],display_lat[2],display_lon[2],
                             display_lat[4],display_lon[4]),
                     hj=c(-0.2,-0.2,1.2,-0.15,-0.15,1.15,1.2,1.15),
                     vj=c(+0.6,0.5,0.6,0.5,0.5,0.5,0.5,0.5),
                     angle=c(0,90,0,90,0,90,0,90))


fig2b2=fig2b1 + geom_point(data=ticks,aes(x=x,y=y),shape=3,size=4) +
  geom_text(data=tick_text,aes(x=x,y=y,label=label,hjust=hj,
                               vjust=vj,angle=angle),size=4)


fig2b2 + ggrepel::geom_label_repel(data=whales,aes(x=X,y=Y,label=count),
                                  size=3.5,box.padding=0.5,point.padding=0.5,
                                  segment.color='black',segment.size=0.5,
                                  segment.linetype='solid',
                                  segment.alpha=0.5,force=1)
#ggsave("swarmPlanR6.png",width=866/40,height=523/40,units='cm')
#ggsave("swarmPlanR6.tif",width=866/50,
#       height=523/50,dpi=300)

#### SUP INFO FIGURE for swarm plan view area:
#Figure S2:
figS2=ggplot() + 
  geom_point(data=sh90_all_html,aes(x=X_abs,y=Y_abs,col=Sv),alpha=0.2)+#,col='darkseagreen') + 
  scale_color_gradientn(colors = c("gray", "white")) +
  ggnewscale::new_scale_color() +
  geom_point(data=me70_sv2,aes(x=X_beam,y=Y_beam,colour = Sv))+#,col='gold') +
  scale_color_gradientn(colours=colV_me70) +
  ggnewscale::new_scale_color() +
  geom_point(data=ek80_sv_tri,aes(x=X,y=Y,colour=Sv),alpha=1) +
  scale_color_viridis_c()+ 
  ggnewscale::new_scale_color() +
  
  geom_path(data=gps_trim,aes(x=X,y=Y),col='black',linewidth=0.3) +
  geom_path(data=pt_bound_ahull_sh90_l,aes(x=x,y=y),col='darkseagreen',lty=1,linewidth = 1.2) +
  geom_path(data=chull_sh90_coords_l,aes(x=x,y=y),col='black',lty=3,linewidth=0.7) +
  geom_path(data=chull_sh90_me70_coords_l,aes(x=X_abs,y=Y_abs),col='purple',lty=2,linewidth=1.3) +
  #geom_path(data=coords_buffer,aes(x=X,y=Y),col='orange',lty=3) +
  theme_bw() + theme(legend.position = "none") + xlab('Easting, m') + 
  ylab('Northing, m') + coord_cartesian() +
  theme(text = element_text(size = 20)) + NULL
print(figS2)    
#ggsave("FigS2swarmPlanR3.png",width=866/40,height=523/40,units='cm')
#ggsave("FigS2swarmPlanR3.tif",width=866/50,height=523/50,dpi=300)


