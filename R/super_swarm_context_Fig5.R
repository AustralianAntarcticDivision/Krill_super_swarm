#super_swarm_context
library(viridisLite)
library(viridis)
library(ggplot2)
library(ggExtra)

super_swarm_length <- sqrt((4500+2800)**2+(2100+2700)**2) #8,737 m
super_swarm_density <- 106 #units: gm^-3 
super_swarm_dat=data.frame(ln_len=log(super_swarm_length),
                            ln_den=log(super_swarm_density))
#load main survey swarms data:
sw_tempo_df=readRDS('TEMPOswarms.rds')

p3=ggplot(data=sw_tempo_df, aes(x=ln_len, y=ln_den )) + theme_bw()+ 
  stat_density_2d(aes(fill = after_stat(level)), geom = "polygon", colour="white",alpha=0.5) +
  scale_fill_viridis() +
    geom_point(size=1,alpha=0.2) + #xlim(x_lim) + ylim(y_lim) +
  scale_x_continuous(breaks = waiver(),labels = ~ sprintf("%.0f", exp(.x))) +
  scale_y_continuous(breaks = waiver(),labels = ~ sprintf("%.0f", exp(.x))) +
  labs(
    x = "Swarm length, m",
    y = bquote("Volumetric biomass density, gm"^-3)) + 

  geom_hline(yintercept=super_swarm_dat$ln_den,linetype=2) +
  geom_vline(xintercept=super_swarm_dat$ln_len,linetype=2) +
  theme(
    legend.position='none',
    panel.background = element_rect(fill = 'white', 
    colour = 'black')) + 
  geom_point(x=super_swarm_dat$ln_len,y=super_swarm_dat$ln_den) +
  annotate(geom='curve',x=7,y=3.6,xend=super_swarm_dat$ln_len-0.03,
           yend=super_swarm_dat$ln_den-0.03,
           curvature=0.3,arrow=arrow(length=unit(5,'mm'))) +
  geom_label(x=6.59,y=3.6,label='Super-swarm') + NULL


#print(p3)
#marginal plots
p4 <- ggExtra::ggMarginal(p3, 
                    type = "histogram", 
                    fill = "blue", 
                    size = 5,
                    bins=50,
                    color='black',
                    alpha=0.5,
                    groupColour = F,
                    groupFill = F,
                    ) 
print(p4)

