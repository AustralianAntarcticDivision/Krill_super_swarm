# Krill superswarm
# code from Sven Gastauer
library(plotly)
library(htmlwidgets)
library(dplyr)

dd= #YOUR DATA DIRECTORY HERE
x_range=c(-6000,5000)#(-4000)#(-4500)#(-6000)
y_max=3000
z_max=170
z_exag = 3

sv_range=c(-70,-50)

gps = readRDS(paste0(dd, "gps_trim.rds"))%>%
  filter(between(X,x_range[1],x_range[2]),
         Y <= y_max)


xyratio=diff(range(gps$X))/diff(range(gps$Y))

ek = readRDS(paste0(dd, "ek80R1_PROC.rds"))%>%
  filter(between(X,x_range[1],x_range[2]),
         Y <= y_max,
         z <= z_max)
sh = readRDS(paste0(dd, "combined_thinned_SH90.rds"))%>%
  filter(between(X_abs,x_range[1],x_range[2]),
         Y_abs <= y_max,
         z <= z_max)

me = readRDS(paste0(dd, "me70-73dBThresR1_PROC_XYZ.rds"))%>%
  filter(row_number() %% 50 == 1)%>% #thinning
  filter(between(X_beam,x_range[1],x_range[2]),
         Y_beam <= y_max,
         z <= z_max)

memeta = readRDS(paste0(dd, "me70-73dBThresR1_PROC_META.rds"))

custom_greyscale <- list(
  list(0, "#FFFFFF"),  # White
  list(1, "#A9A9A9")) # Dark Grey
#  list(1, "#000000")   # Black


fig = plot_ly()%>%
  #ADD SH90
  add_markers(data=sh,
              name="SH90",
              x=~X_abs,y=~Y_abs, z=~z,
              hovertemplate = ~paste0(
                'Easting: ', round(X_abs,2)," m",
                '\nNorthing: ', round(Y_abs,2)," m",
                '\nDepth: ', round(z,2)," m",
                '\nSv: ', round(Sv,2), " dB"),
              type = 'scatter3d', mode = 'markers',
              marker = list(color = ~ Sv,
                            size=2,
                            colorscale=custom_greyscale,
                            colorbar=list(
                              orientation="h",
                              x=0.72,
                              len=0.3,
                              y=-0.1,
                              title='SH90'
                            ),
                            showscale = TRUE,
                            cmin=min(sv_range),
                            cmax=max(sv_range)))%>%
  #ADD EK60
  add_markers(data=ek,
              x=~X,y=~Y, z=~z, 
              name="EK80",
              marker = list(color = ~ Sv,
                            size=2,
                            colorscale='Viridis',
                            colorbar=list(
                              orientation="h",
                              x=0.42,
                              len=0.3,
                              y=-0.1,
                              title='EK80'),
                            showscale = TRUE,
                            cmin=min(sv_range),
                            cmax=max(sv_range)),
              hovertemplate = ~paste0(
                'Easting: ', round(X,2)," m",
                '\nNorthing: ', round(Y,2)," m",
                '\nDepth: ', round(z,2)," m",
                '\nSv: ', round(Sv,2), " dB")
              )%>%
  #ADD ME70
  add_markers(data=me,
              x=~X_beam,y=~Y_beam, z=~z, 
              name="ME70",
              hovertemplate = ~paste0(
                'Easting: ', round(X_beam,2)," m",
                '\nNorthing: ', round(Y_beam,2)," m",
                '\nDepth: ', round(z,2)," m",
                '\nSv: ', round(Sv,2), " dB"),
              marker = list(color = ~ Sv,
                            size=2,
                            colorscale = "Hot",
                            colorbar=list(
                              orientation="h",
                              x=0.12,
                              len=0.3,
                              y=-0.1,
                              title='ME70'),
                            showscale = TRUE,
                            cmin=min(sv_range),
                            cmax=max(sv_range)))%>%
  #ADD GPS
  add_markers(data=gps,
              x=~X,y=~Y, z=0, 
              name="GPS Track",
              marker = list(color = 'black',
                            size=2))%>%
  #LAYOUT PLOT
  layout(scene = list(yaxis=list(title = "Northing"), 
                      xaxis=list(title = "Easting (m)"), 
                      zaxis=list(autorange = "reversed",
                                 title="Depth (m)"),
                      aspectmode='manual',
                      # set your manual fixed aspect ratio
                      aspectratio = list(x=xyratio*z_exag, y=1*z_exag, z=1)),
                      legend = list(x = 0, y = 0.99, 
                                    orientation="h", itemsizing='constant'))

fig
#saveWidget(partial_bundle(fig), paste0(dd,"SuperSwarmR2.html"), selfcontained = TRUE)


