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
library(scales)
################################

source("massiveSwarm/ashape2polyFunction.R")
source("massiveSwarm/decimal2minute.R")

wd='/home/martin/Documents/repos/tempo/'
#wd_dat='/home/martin/Documents/TEMPO/megaSwarm/'
wd_dat="~/Documents/AAD/SuperSwarmData/"

#source('C:\\Users\\marti\\OneDrive\\Documents\\repos\\tempo\\massiveSwarm\\ashape2polyFunction.R') #ashape2poly
source(paste0(wd,"massiveSwarm/ashape2polyFunction.R")) #ashape2poly

################################
###DISPLAY AND CALCULATE BIOMASS
#READ IN DATA
##EK80
#ek80_sv=readr::read_rds("d:\\TEMPO-2021\\superSwarmWhale\\ek80R1_PROC.rds")
ek80_sv=readr::read_rds(paste0(wd_dat,"ek80R1_PROC.rds"))

nrow(ek80_sv)
ek80_sv_tri=ek80_sv
#####################################
x_min=(-6000)#(-4000)#(-4500)#(-6000)
x_max=5000
y_max=3000
z_max=170
#####################################
ek80_sv_tri= ek80_sv_tri %>% filter(X>x_min & X<x_max & Y < y_max & z< z_max)
head(ek80_sv_tri)
summary(ek80_sv_tri)
#X11(width=10, height=10)


#with(ek80_sv_tri,plot3D::scatter3D(x=X,
#                                         y=Y,
#                                         z=-z,
#                                         colvar=Sv,col=viridisLite::viridis(n=30,alpha = 0.1),
#                                         xlab=' X-coordinate, m',
#                                         zlab='Depth, m',
#                                         ylab='Y-coordinate, m',
#                                         clab='120 kHz Sv, dB',
#                                         cex=1,
#                                         bty='g',
#                                         ticktype='detailed',plot=T))#,add=TRUE))
#plotrgl()#new = TRUE)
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
#head(ek80_sv_tri)
ek80_sv_tri$surface=0


###Display ME70 -- 3D view
#inputME70file='d:\\TEMPO-2021\\superSwarmWhale\\me70-73dBThresR1.sv.mb.csv'

#me70_meta=readr::read_rds(paste0(gsub('.sv.mb.csv','',inputME70file),'_PROC_META.rds'))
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
#file_loc='d:\\TEMPO-2021\\superSwarmWhale\\sh90all.sv.mb.csv'
sh90_all=readr::read_rds(paste0(wd_dat,'sh90_all_20210309.rds'))
#sh90meta_all=readr::read_rds(paste0(wd_dat,'sh90_meta_20210309.rds'))

#sh90_all_html=readRDS("~/Documents/TEMPO/megaSwarm/combined_thinned_SH90.rds")
sh90_all_html=readRDS(paste0(wd_dat,"combined_thinned_SH90.rds"))

#sh90_all=readr::read_rds('d:\\TEMPO-2021\\sh90_all_20210309.rds')
#iind=1:nrow(sh90_all)#seq(1,nrow(sh90_all),1000)
#sh90_all_html=sh90_all[iind,]
#sh90meta_all_html=sh90meta_all[iind,]


sh90_grey_vec=rev(scales::alpha(grey(seq(0.05,0.95,length.out=30)),0.1))

sh90_all_html=sh90_all_html %>% filter(X_abs<x_max & Y_abs < y_max & z< z_max &
                                         X_abs>x_min)

#remove sh90 noise:
#sh90_all_html_store=sh90_all_html
#sh90_all_html=sh90_all_html_store
sh90_noise_x_min=1800
sh90_noise_y_min=500
sh90_all_html=sh90_all_html %>% filter(!(X_abs>sh90_noise_x_min & Y_abs > sh90_noise_y_min))




with(sh90_all_html,plot3Drgl::scatter3Drgl(x=X_abs,y=Y_abs,z=-z,add=T,colkey=FALSE,pch=19,cex=0.5,col,
                                           colvar=Sv,col=sh90_grey_vec))

#sh90 positions to  check
#sh90_pos=readRDS("~/Documents/TEMPO/megaSwarm/SH90_metaALL.rds")
#sh90_pos=sh90_pos %>% filter(X_abs<x_max & Y_abs < y_max & z< z_max &
 #                                        X_abs>x_min)
#sh90_pos$surface=0
#with(sh90_pos,lines3d(x=X,y=Y,z=surface,col='black',lty=3))

grid3d(c('x','y+','z'))
aspect3d('iso')

##GPS ship track
#gps=readr::read_csv('d:\\TEMPO-2021\\superSwarmWhale\\gps.gps.csv')
#gps=readr::read_csv("~/Documents/TEMPO/megaSwarm/gps.gps.csv")
gps=readr::read_csv(here::here('massiveSwarm','gps.gps.csv'))

head(gps)
#transform to local grid:
#crs_grid=readr::read_rds('d:\\TEMPO-2021\\superSwarmWhale\\CRS_grid.rds')
#crs_grid=readr::read_rds("~/Documents/TEMPO/megaSwarm/CRS_grid.rds")
crs_grid=readr::read_rds(paste0(wd_dat,"CRS_grid.rds"))

#coordinate transformations:

pt=cbind(gps$Longitude,gps$Latitude) %>%
  as.data.frame %>% sf::st_as_sf(coords=c(1,2)) %>% sf::st_set_crs(4326) %>%
  sf::st_transform(crs=crs_grid) %>% sf::st_coordinates()

gps$X=pt[,'X']
gps$Y=pt[,'Y']

gps_trim=gps
gps_trim= gps %>% filter(X<x_max & Y < y_max & X>x_min)
gps_trim$surface=0
saveRDS(gps_trim,"~/Documents/TEMPO/megaSwarm/gps_trim.rds")
with(gps_trim,lines3d(x=X,y=Y,z=surface,col='black',lty=3))
#with(sh90_pos,lines3d(x=X,y=Y,z=surface,color='green',lty=1,lwd=10))

##volume sampled:
area_sampled=72544 #m**2
line_length_sampled=sum(sqrt(diff(gps_trim$X)^2+diff(gps_trim$Y)^2))
line_length_sampled * area_sampled #m**3

##save html scene:
#htmlwidgets::saveWidget(rglwidget(), 'D:\\TEMPO-2021\\whale_and_super_swarmR1iso.html')


##area covered by sh90
#thinning - otherwise ahull fails:
#ind_sh90=seq(1,nrow(sh90_all),1000)
#sh90_thinned=sh90_all[ind_sh90,]
#with(sh90_thinned,plot(X_abs,Y_abs,col='darkseagreen'))

#### ADD THE ME70 DATA TO THE SH90 DATA FOR ALPHAHULL FITTING:
#f1=function(x){
#  min_coords=x[which.min(x$cross_track),c('X_beam','Y_beam')]
#  max_coords=x[which.max(x$cross_track),c('X_beam','Y_beam')]
#  out=rbind.data.frame(min_coords,max_coords)
#  names(out)=c('X_abs','Y_abs')
#  return(out)
#}
#me70_coords=lapply(split(me70_sv2,me70_sv2$Ping_nbr),f1)
#me70_coords=do.call('rbind.data.frame',me70_coords)
#dim(me70_coords)
#sh90andme70_pos=rbind.data.frame(sh90_all_html[,c('X_abs','Y_abs')],
#                                 me70_coords)
#dim(sh90andme70_pos)
#sh90andme70_posd =sh90andme70_pos %>% distinct() 

sh90andme70_posd =sh90_all_html

pt_ahull_sh90=with(sh90andme70_posd,alphahull::ashape(x=X_abs,y=Y_abs,alpha=100))

alphapoly_1 <- ashape2poly(pt_ahull_sh90)

pt_bound_ahull_sh90=data.frame(x=sh90andme70_posd$X_abs[alphapoly_1],
                             y=sh90andme70_posd$Y_abs[alphapoly_1],
                             surface=0)
saveRDS(pt_bound_ahull_sh90,"~/Documents/TEMPO/megaSwarm/pt_bound_ahull_sh90.rds")

with(pt_bound_ahull_sh90,lines3d(x=x,y=y,z=surface,col='darkseagreen',lty=3))


#plot(pt_bound_ahull_sh90$x,pt_bound_ahull_sh90$y)

#plot(pt_ahull_sh90,col='purple',add=T,wpoints=F)
#points(sh90_thinned$X_abs[pt_ahull_sh90$alpha.extremes],
#       sh90_thinned$Y_abs[pt_ahull_sh90$alpha.extremes],col='red')
#points(sh90_thinned$X_abs,sh90_thinned$Y_abs,col='darkseagreen',add=TRUE)

#orders the ahull points:
#alphapoly_1 <- ashape2poly(pt_ahull_sh90)
#poly_ahull_sh90=data.frame(X=sh90_thinned$X_abs[alphapoly_1],
#                           Y=sh90_thinned$Y_abs[alphapoly_1])

#with(gps_trim,lines(X,Y,pch=19,cex=0.5))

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
#


#acoustic density to biomass density:
ek80_sv_mean=10*log10(mean(10**(ek80_sv$Sv/10)))
ek80_sv_mean #-49.55266 #dB re 1 m**-1
vol_den_g=1e3*(10**((ek80_sv_mean-( -39.82))/10)) #g/m^3
vol_den_g #g/m^3
areal_den_g=mean_ht * vol_den_g #units g/m2
#m       * g /m**-3  = m *g /m**-3 * m = g/m**2
# l * m / l*l*l = m/l*l = m/l^2 = g/m^2
areal_den_g #6066.162 g/m^-2

#volumetric density summary stats:
vol_den_V=1000*(10**((ek80_sv$Sv-(-39.82))/10))
sd(vol_den_V)/mean(vol_den_V) #Cv
quantile(vol_den_V,c(0.025,0.975)) #CI
#############################################
#biomass:
#biomass and its bounds are calculated using various estimates pf swarm plan surface area
#lower-bound (calculated from the sh90 surface area alone):
swarm_area_sh90 * areal_den_g /1e6 # =48727.7 tonnes 

#centre estimate - chull around sh90:
chull_sh90_ind=chull(x=sh90_all_html$X_abs,y=sh90_all_html$Y_abs)
#chull_sh90_ind=chull(x=sh90_all$X_abs,y=sh90_all$Y_abs)

chull_sh90_coords=data.frame(x=sh90_all_html$X_abs[chull_sh90_ind],
                             y=sh90_all_html$Y_abs[chull_sh90_ind])
chull_sh90_coords$surface=0
with(chull_sh90_coords,lines3d(x=x,y=y,z=surface,col='pink',lty=3))
saveRDS(chull_sh90_coords,"~/Documents/TEMPO/megaSwarm/chull_sh90_coords.rds")


chull_sh90_area=geometry::polyarea(chull_sh90_coords$x,
                                   chull_sh90_coords$y)
chull_sh90_area/1e6 #km**2 #18.6 km**2

b_centre=chull_sh90_area * areal_den_g /1e6 # =112828.6tonnes
#percentage of total area biomass:
100*(b_centre/(6.48*10**6))
#check:
chull_sh90_area * mean_ht * vol_den_g /1e6
#maximum estimate
sh90_me70_coords=data.frame(X_abs=c(sh90_all_html$X_abs,me70_sv2$X_beam),
                            Y_abs=c(sh90_all_html$Y_abs,me70_sv2$Y_beam))
chull_sh90_me70_ind=chull(x=sh90_me70_coords$X_abs,
                          y=sh90_me70_coords$Y_abs)

chull_sh90_me70_coords=sh90_me70_coords[chull_sh90_me70_ind,]
chull_sh90_me70_coords$surface=0
saveRDS(chull_sh90_me70_coords,"~/Documents/TEMPO/megaSwarm/chull_sh90_me70_coords.rds")

chull_sh90_me70_area=geometry::polyarea(chull_sh90_me70_coords$X_abs,
                                   chull_sh90_me70_coords$Y_abs)
chull_sh90_me70_area/1e6 #km**2 24.88674# km**2

chull_sh90_me70_area * areal_den_g /1e6 # =150967 tonnes 
with(chull_sh90_me70_coords,lines3d(x=X_abs,y=Y_abs,z=surface,col='purple',lty=3))

###move all the 3d plotting stuff here:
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

htmlwidgets::saveWidget(rglwidget(), 
                        file = "/home/martin/Documents/AAD/massiveSwarm/3d_super_swarm_plot.html")
################################################################################
circle_cart=function(r) {
  theta=seq(0,2*pi,length.out=100)
  x=r*cos(theta)
  y=r*sin(theta)
  return(data.frame(X=x,Y=y))
}
sample_circ <- circle_cart(3000)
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
  geom_path(data=chull_sh90_coords_cen,aes(x=x,y=y),col='black',lty=3) +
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
  theme(text = element_text(size = 20),
        axis.title = element_text(size = 18)) + 
  coord_equal()+ NULL

whales <- read.csv(here::here('massiveSwarm','whales_closeR1.csv'))

 fig2b1= fig2b+  geom_point(data=whales,aes(x=X,y=Y,size=BestNumber*2,fill=type),
             alpha=0.95,colour='black',pch=21) + 
   scale_fill_manual(name='Sighting ID',values=c('#FF7F0E','#17BECF')) +
   scale_size_continuous(name="Size of sales", range=c(2, 14)) +
   NULL
print(fig2b1)    

#ticks=data.frame(x=c(-8000,-8000,6000,6000),y=c(-4000,4000,-4000,4000))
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

whales$labels<-whales$BestNumber
whales$labels<-paste(whales$labels,c('(5 to 7)','(2 to 2)','(30 to 50)','(1 to 1)'))

fig2b2 + ggrepel::geom_label_repel(data=whales,aes(x=X,y=Y,label=labels),
                                  size=3.5,box.padding=0.5,point.padding=0.5,
                                  segment.color='black',segment.size=0.5,
                                  segment.linetype='solid',
                                  segment.alpha=0.5,force=1,
                                  min.segment.length = 0)
ggsave("/home/martin/Documents/AAD/massiveSwarm/Fig4-swarmPlanPUB.png",width=866/40,height=523/40,units='cm',dpi=300)
ggsave("/home/martin/Documents/AAD/massiveSwarm/Fig4-swarmPlanPUB.tif",width=9,
       height=6,dpi=300)

#### FIGURE for swarm area:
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
  # geom_polygon_pattern(data=coords_buffer,
  #                      aes(x=X,y=Y),
  #                      fill = NA,             
  #                      pattern = "stripe",
  #                      pattern_alpha=0.1,
  #                      pattern_angle = 45,             
  #                      pattern_density = 0.1,          
  #                      pattern_colour = NA,
  #                      pattern_fill='orange',
  #                      color = "orange",
  #                      linewidth = 0.1) +
  # ggnewscale::new_scale_color() + 
  theme(text = element_text(size = 20)) + NULL
#figS2_1= figS2+  geom_point(data=whales,aes(x=X,y=Y,size=BestNumber*2,fill=type),
#                           alpha=0.95,colour='black',pch=21) + 
 # scale_size_continuous(name="Size of sales", range=c(2, 14)) +
  #NULL
print(figS2)    
ggsave("/home/martin/Documents/AAD/massiveSwarm/FigS2swarmPlanR3.png",width=866/40,height=523/40,units='cm')
ggsave("/home/martin/Documents/AAD/massiveSwarm/FigS2swarmPlanR3.tif",width=866/50,
       height=523/50,dpi=300)


################################################################################

## CREATE A BUFFER ZONE +2KM FROM LARGEST BOUNDARY
# Create sf object from the local grid (set no CRS or arbitrary CRS)
#polygon_sf <- st_as_sf(chull_sh90_me70_coords, coords = c("X_abs", "Y_abs"), crs = NA)  # No CRS or local CRS

# Create a polygon if the points form a boundary
polygon_geom <- st_polygon(list(as.matrix(chull_sh90_me70_coords_l[, c("X_abs", "Y_abs")])))
polygon_sf <- st_sfc(polygon_geom)

# Apply a buffer of 2 units (since no CRS, units are in the same as your x, y)
polygon_buffer <- st_buffer(polygon_sf, dist = 2000,endCapStyle='SQUARE',,
                            joinStyle='BEVEL')  # This will buffer in the same units as the local grid
coords_buffer=data.frame(st_coordinates(polygon_buffer)[,c('X','Y')])
coords_buffer$surface=0
with(coords_buffer,lines3d(x=X,y=Y,z=surface,col='orange',lty=3))
#area:
buffer_area=geometry::polyarea(coords_buffer$X,
                                        coords_buffer$Y)
buffer_area/1e6 #km**2 84.65032 km**2

## CREATE A BUFFER ZONE +2KM FROM MEDIUM BOUNDARY
# Create sf object from the local grid (set no CRS or arbitrary CRS)
chull_sh90_coords_cen=rbind(chull_sh90_coords[, c("x", "y")],
                            chull_sh90_coords[1, c("x", "y")])
polygon_geom_cen <- st_polygon(list(as.matrix(chull_sh90_coords_cen[, c("x", "y")])))
polygon_sf_cen <- st_sfc(polygon_geom_cen)

polygon_buffer_cen <- st_buffer(polygon_sf_cen, dist = 2000,endCapStyle='SQUARE',,
                            joinStyle='BEVEL')  # This will buffer in the same units as the local grid
coords_buffer_cen=data.frame(st_coordinates(polygon_buffer_cen)[,c('X','Y')])
coords_buffer_cen$surface=0

buffer_area=geometry::polyarea(coords_buffer$X,
                                        coords_buffer$Y)



################################################################################
#check boundaries
plot(pt_bound_ahull_sh90_l$x,pt_bound_ahull_sh90_l$y,col='darkseagreen',
     xlim=c(-9000,9000),ylim=c(-5000,5500))
lines(pt_bound_ahull_sh90_l$x,pt_bound_ahull_sh90_l$y,col='darkseagreen')
points(chull_sh90_coords_l$x,chull_sh90_coords_l$y,col='pink')
lines(chull_sh90_coords_l$x,chull_sh90_coords_l$y,col='pink')
points(chull_sh90_me70_coords_l$X_abs,chull_sh90_me70_coords_l$Y_abs,col='purple')
lines(chull_sh90_me70_coords_l$X_abs,chull_sh90_me70_coords_l$Y_abs,col='purple')
lines(x=coords_buffer$X,y=coords_buffer$Y,col='orange',lty=3)

################################################################################

# #add boundary to plot:
# #smallest
# poly_ahull_sh90$surface=0
# with(poly_ahull_sh90,lines3d(x=X,y=Y,z=surface,col='pink',lty=3))
# 
# #middle
# chull_sh90_coords2=rbind.data.frame(chull_sh90_coords,chull_sh90_coords[1,])
# with(chull_sh90_coords2,lines3d(x=x,y=y,z=surface,col='purple',lty=3))
# 
# #biggest:
# chull_sh90_me70_coords2=rbind.data.frame(chull_sh90_me70_coords,
#                                          chull_sh90_me70_coords[1,])
# with(chull_sh90_me70_coords2,lines3d(x=X_abs,y=Y_abs,z=surface,col='orange',lty=3))


############################################################################
#add in the whales
#whales=readr::read_csv('d:\\TEMPO-2021\\superSwarmWhale\\TEMPO_whales_sightings_all.csv')
whales=readr::read_csv("massiveSwarm/TEMPO_whales_sightings_all.csv")
head(whales)
table(whales$common.names)
whales=whales[which(whales$common.names %in% c('Humpback whale','Like humpback wha','Fin whale','Like fin whale')),]
whales$type='Humpback whale'
whales$type[whales$common.names %in% c('Fin whale','Like fin whale')]='Large Baleen whale'
table(whales$type)
whales$type_col='red'
whales$type_col[whales$type=='Large Baleen whale']='gold'
whales=whales[!is.na(whales$whales.lat),] 
summary(whales)
sapply(split(whales$BestNumber,whales$type),sum)
#crs_grid=readr::read_rds('d:\\TEMPO-2021\\superSwarmWhale\\CRS_grid.rds')
#whales=readr::read_rds("massiveSwarm/TEMPO_whales_sightings_on_transect.rds")

pt=cbind(whales$whales.long,whales$whales.lat) %>%
  as.data.frame %>% sf::st_as_sf(coords=c(1,2)) %>% sf::st_set_crs(4326) %>%
  sf::st_transform(crs=crs_grid) %>% sf::st_coordinates()

whales$X=pt[,'X']
whales$Y=pt[,'Y']


##find the whales inside the buffer zone:
indicator=point.in.polygon(point.x=whales$X,
                 point.y=whales$Y,
                 pol.x=coords_buffer$X,
                 pol.y=coords_buffer$Y)
#whales= whales %>% filter(X>x_min & X<x_max & Y < y_max & Y > (-2000))
all_whales=whales
whales=whales[which(indicator==1),]
whales$surface=0
whales$type=factor(whales$type,levels=c('Humpback whale','Large Baleen whale'))
whales<-whales[whales$Time>'2021-03-09 00:00:00',]
write.csv(whales,here::here('massiveSwarm','whales_closeR1.csv'),
          row.names = F)
#number of whales:
100*(sum(whales$BestNumber)/sum(all_whales$BestNumber))
nrow(whales)/nrow(all_whales)
for(i in 1:nrow(whales))
  with(whales[i,],
     matlib::circle3d(center=c(X,Y,surface), 
                      radius=50+10*BestNumber, segments = 100, fill = TRUE, col=type_col,add=TRUE))


#############################################################################

#the centre estimate uses an ahull fitted to the sh90 and the me70 positions:
#ME70 points outside the sh90 ahull (we do this for ahull fitting speed):

ind_me70=sp::point.in.polygon(point.x=me70_sv$X_beam,
                          point.y=me70_sv$Y_beam,
                          pol.x=poly_ahull_sh90$X,
                          pol.y=poly_ahull_sh90$Y)
#table(ind_me70)
me70_outside=me70_sv[ind_me70==0,]
#thinning (for ahull fitting speed)
me70_outside=me70_outside[seq(1,nrow(me70_outside),1),]
nrow(me70_outside)
#fit ahull to the sh90 and me70 data:
pt_chull_me70=with(me70_outside,chull(x=X_beam,y=Y_beam))

plot(me70_outside$X_beam[pt_chull_me70],me70_outside$Y_beam[pt_chull_me70])

alphapoly_2 <- ashape2poly(pt_ahull_me70)
poly_ahull_sh90=data.frame(X=sh90_thinned$X_abs[alphapoly_1],
                           Y=sh90_thinned$Y_abs[alphapoly_1])





chull_sh90andme70=sh90andme70_pos[pt_chull_sh90,]
chull_sh90andme70$surface=0

chull_sh90andme70_plot=rbind.data.frame(chull_sh90andme70,
                                        chull_sh90andme70[1,])
with(chull_sh90andme70_plot,lines3d(x=x,y=y,z=surface,col='purple',lty=2))

poly_ahull_sh90$surface=0
with(poly_ahull_sh90,lines3d(x=X,y=Y,z=surface,col='pink'))


#with(chull_sh90andme70_plot,surface3d(x=x,y=y,z=surface,
#                                    col=scales::alpha('purple',0.4),
#                                    lty=2))
area_chull=geometry::polyarea(poly_ahull_sh90$X,poly_ahull_sh90$Y)
area_chull*areal_den_g /1e6 #119283.4

indicator=point.in.polygon(point.x=me70_sv2$X_beam,
                 point.y=me70_sv2$Y_beam,
                 pol.x=poly_ahull_sh90$X,
                 pol.y=poly_ahull_sh90$Y)
osME70=me70_sv2[which(indicator==0),]
with(osME70,points(X_beam,Y_beam,col='pink',cex=0.8,pch=19))


#############################################
area_ratio=swarm_area_sh90/swarm_area

area_ratio*swarm_vol * vol_den_g /(1e6) #tonnes

summary(sh90_all)


#lines3d(x=me70_meta$X,
#        y=me70_meta$Y,
#        z=me70_meta$surface,col='purple')
#bty='g',
#ticktype='detailed'))

#this removes points outside the swath:
swath_half_width=(45*pi)/180
me70centre=me70_sv
me70centre$beam=atan(me70centre$cross_track/me70centre$z)
me70centre=me70centre[which(me70centre$beam>=(-swath_half_width) & me70centre$beam<=swath_half_width),]

#maximum depth in a beam:
f_me70=function(x){
  tmp=lapply(split(x,x$beam),function(y) y[which.max(y$z),])
  return(do.call('rbind.data.frame',tmp))
}
#f_me70 applied to all beams:
me70_max=do.call('rbind.data.frame',lapply(split(me70centre,me70centre$Ping_nbr),f_me70))
dim(me70_max)
head(me70_max)

sampV=seq(1,nrow(me70_max),6)

# Triangulate it in x and y

del <- with(me70_max[sampV,],deldir(x=X_beam, 
                                    y=Y_beam, 
                                    z = -z))

triangs <- do.call(rbind, triang.list(del))

#get ek80 data for triangulation
#head(ek80_sv)
ek80_max=do.call('rbind.data.frame',lapply(split(ek80_sv,ek80_sv$Ping_nbr),function(x) x[which.max(x$z),]))
head(ek80_max)
del2 <- deldir(x=c(me70_max$X_beam[sampV],ek80_max$X), 
               y=c(me70_max$Y_beam[sampV],ek80_max$Y), 
               z = -c(me70_max$z[sampV],ek80_max$z))

triangs2 <- do.call(rbind, triang.list(del2))


plot3Drgl::triangle3Drgl(tri=as.matrix(triangs2[,2:4]),
                         add=TRUE,
                         col = "gray",
                         alpha=0.2)
#mean max. depth:
summary(triangs2$z)

####min depth
#ME70:
f_me70_min=function(x){
  tmp=lapply(split(x,x$beam),function(y) y[which.min(y$z),])
  return(do.call('rbind.data.frame',tmp))
}
me70_min=do.call('rbind.data.frame',lapply(split(me70centre,me70centre$Ping_nbr),f_me70_min))
dim(me70_min)
ek80_min=do.call('rbind.data.frame',lapply(split(ek80_sv,ek80_sv$Ping_nbr),function(x) x[which.min(x$z),]))
head(ek80_min)

sampV_min=seq(1,nrow(me70_min),2)

del2_min <- deldir(x=c(me70_min$X_beam[sampV_min],ek80_min$X), 
                   y=c(me70_min$Y_beam[sampV_min],ek80_min$Y), 
                   z = -c(me70_min$z[sampV_min],ek80_min$z))

triangs2_min <- do.call(rbind, triang.list(del2_min))


plot3Drgl::triangle3Drgl(tri=as.matrix(triangs2_min[,2:4]),
                         add=TRUE,
                         col = "purple",
                         alpha=0.2)

#mean min. depth:
summary(triangs2_min$z)

#average thickness:

thickness_mean=abs(mean(triangs2$z) - mean(triangs2_min$z))

#outline of swarm
plot(me70_sv$X_beam,me70_sv$Y_beam)
points(ek80_sv$X,ek80_sv$Y,col='purple')

me70samp=seq(1,nrow(me70_sv),20)
length(me70samp)
all_pt=data.frame(X=c(me70_sv$X_beam[me70samp],ek80_sv$X),
                  Y=c(me70_sv$Y_beam[me70samp],ek80_sv$Y))
nrow(all_pt)

all_pt <- all_pt %>% distinct()
nrow(all_pt)
ids=with(all_pt,chull(x=X,y=Y))

plot(all_pt, pch = 19, col = "darkseagreen")
with(all_pt,points(X[ids],Y[ids],col='purple',pch=19))
with(all_pt,lines(X[ids],Y[ids],col='purple'))

plot(all_pt, pch = 19, col = "darkseagreen")
pt_ahull=with(all_pt,alphahull::ashape(x=X,y=Y,alpha=100))
plot(pt_ahull,col='purple',add=T,wpoints=F)
points(all_pt[pt_ahull$alpha.extremes,],col='red')
poly_ahull=all_pt[pt_ahull$alpha.extremes,]

#check the NASC 
  106*80/250

###################
#super-swarm length:
hull_ids <- with(sh90_all_html, chull(X_abs, Y_abs))
sh90_boundary <- sh90_all_html[hull_ids, c("X_abs", "Y_abs", "Latitude", "Longitude", "filename")]

with(sh90_all_html, plot(X_abs, Y_abs, pch = 19, cex = 0.2, col = "darkseagreen"))
with(sh90_boundary, points(X_abs, Y_abs, col = "purple", pch = 19))

max(with(sh90_boundary,dist(cbind(X_abs,Y_abs))))

     