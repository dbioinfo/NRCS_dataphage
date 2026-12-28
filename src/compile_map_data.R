library(tigris)
library(terra)
library(ggnewscale)
library(sf)

#palettes to draw from, feel free to change or add your own
crust_pal_coarse <<- c("Light Cyanobacteria Crust"="#7FE067",
                       "Dark Cyanobacteria Crust"='#54B06C',
                       "Cyanolichen Crust" ='#80D0B2',
                       "Chlorolichen Crust"='#F8A582',
                       "Moss Crust"="#D0B280",
                       "Biofilm"="#EECE4D")
crust_pal_fine <<- c("LCC"="#7FE067",
                     "DCC"='#54B06C',
                     "COLLE2" ='#80D0B2',
                     "CLAV"='#F8A582',
                     "TAM"="#EECE4D",
                     "SAM"="#D0B280")
quadpal <<- c(Protists_Biomass="#F88299",
              Bacteria_Biomass="#F8E082",
              Fungal_Biomass="#D0AC80",
              Undifferentiated_Biomass="#949494")
octpal <<- c("#F88299","#9F851E","#EECE4D","#F8E082","#FFF4C6", "#D0AC80","#9C7D54","#949494")
desert_pal <<- c(CHI="#A479A5", MO="#7CB1C0",SON="#EE953C")
substrate_pal <<- c(GR='#65D1FD',GYP="#F8C900")
state_pal <<- c(NM = "#A479A5", CA = "#EECE4D", NV = "#EE953C", AZ = "#F88299")

#state outlines
states <- states(cb = TRUE) 
ca_geom <- states[states$NAME == "California", ]
nv_geom <- states[states$NAME == "Nevada", ]
az_geom <- states[states$NAME == "Arizona", ]
nm_geom <- states[states$NAME == "New Mexico", ]
ut_geom <- states[states$NAME == "Utah", ]
co_geom <- states[states$NAME == "Colorado",]
tx_geom <- states[states$NAME == "Texas",]

#elevation
coords <- data.frame(x = c(-117,-117,-103,-103),
                     y= c( 31,38, 31, 38))
coords.sf <- st_as_sf(coords, coords = c("x", "y"), crs = 4326)
elev.ras <- elevatr::get_elev_raster(coords.sf, z = 5) #downloads data 
elev <- rasterToPoints( elev.ras) 
colnames(elev)[3] <- 'Elevation'
edat <- as.data.frame(elev)

#other layers
aidat <- st_read("../moss_microbiome/data/moss_micro_meta.gpkg", layer = "Aridity Index")
ai_legend_df <- unique(st_drop_geometry(aidat)[, c("color", "description")])
ai_legend_df <- ai_legend_df %>% 
  mutate(color = factor(color, 
                        levels = c("#C0C0C0C0","#FCFFB3C0","#FED15DC0","#FF933FC0","#FF2429C0" ))) %>% 
  arrange(color)

state_list <- c("ca_geom"=ca_geom, "nv_geom"=nv_geom,"az_geom"=az_geom,
                "nm_geom"=nm_geom,"ut_geom"=ut_geom,
                "co_geom"=co_geom, "tx_geom"= tx_geom)
out <- list("Elevation"=edat,"AridityIndex"=aidat, "AILegend"=ai_legend_df, "States"=state_list)
saveRDS(out, file = "../dataphage/data/map_background.rds")


'
  geom_raster(data=edat, aes(y = y, x = x, fill = Elevation))  +
  scale_fill_gradientn(colours = c("#919AB2","tan","#EFD273","#7BBA49","darkgreen"),
limits = c(0,4000),
values = c(0,1e-2,.1,.45,1),
oob=scales::squish, name="Elevation (m)")+
'

'
geom_sf(data=aidat, aes(fill = color))  +
scale_fill_identity(name = "Aridity Index",
                      guide = "legend", 
                      breaks = unique(ai_legend_df$color),
                      labels = setNames(ai_legend_df$description,ai_legend_df$color))+
'

#base plot no leg
igg <- ggplot()+
  geom_sf(data=aidat, aes(fill = color))  +
  scale_fill_identity(name = "Aridity Index",
                      guide = "legend", 
                      breaks = unique(ai_legend_df$color),
                      labels = setNames(ai_legend_df$description,ai_legend_df$color))+
  geom_sf(data = ca_geom, aes(), alpha = 0, colour = "black", linewidth = 0.6) +
  geom_sf(data = nv_geom, aes(), alpha = 0, colour = "black", linewidth = 0.6) +
  geom_sf(data = az_geom, aes(), alpha = 0, colour = "black", linewidth = 0.6) +
  geom_sf(data = nm_geom, aes(), alpha = 0, colour = "black", linewidth = 0.6) +
  geom_sf(data = ut_geom, aes(), alpha = 0, colour = "black", linewidth = 0.6) +
  geom_sf(data = co_geom, aes(), alpha = 0, colour = "black", linewidth = 0.6) +
  geom_sf(data = tx_geom, aes(), alpha = 0, colour = "black", linewidth = 0.6) + 
  #geom_point(data=freqdata, aes(x=longitude, y=latitude))+
  coord_sf(ylim = c(32, 38),
             xlim = c(-117, -103), crs = 4326)+
  theme_minimal()+labs(x="",y="")+
  guides(
    fill = guide_legend(override.aes = list(shape = 21, colour = "black")),
    shape = guide_legend(override.aes = list(fill = desert_pal[2:3], colour = "black"))
  )+
  theme(panel.grid.major = element_line(linetype = 2, 
                                  linewidth = 0.5,
                                  colour = 'lightblue'),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = "lightblue"))+
  theme_void()+
  theme(plot.margin = margin(0, 0, 0, 0),
        panel.background = element_rect(fill = "lightblue"),
        legend.position = "none")
igg
ggsave('figs/AI_map_bg.png',igg,width = 11,height=5.75,units = 'in')

lgg <- cowplot::get_legend(igg+theme(legend.position='right'))
ggsave("figs/AI_map_lg.png", ggpubr::as_ggplot(lgg))





#tidyverse only version
ebg <- png::readPNG("figs/AI_map_bg.png")
ggplot(freqdata, mapping= aes(x = longitude,y=latitude))+
  coord_cartesian(xlim = c(-117,-103),
                  ylim = c(32,38),expand = F)+
  annotation_raster(ebg, xmin = -117.75, xmax = -102.25,
                    ymin = 31.75, ymax = 38.25)+
  geom_point()
