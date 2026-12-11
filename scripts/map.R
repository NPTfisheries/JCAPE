#Map of study area 

library(tidyverse)
library(sf)
library(ggspatial)
library(nhdplusTools)
library(tigris)
library(cowplot)
library(PITcleanr)

map_theme <- theme(panel.background = element_rect(fill = "white", color = "white"), 
                    panel.grid.major = element_blank(), 
                    panel.grid.minor = element_blank(), 
                    panel.border = element_rect(color = "black"), 
                    plot.background = element_rect(fill = "white"), 
                    axis.line = element_line(color = "black", linewidth = 0.5), 
                    axis.ticks = element_line(color = "black", linewidth = 0.25), 
                    axis.minor.ticks.length = rel(0.75),
                    axis.text = element_text(size = 8, color = "black"), 
                    axis.title = element_text(size = 10, color = "black"), 
                    text = element_text(size = 12), 
                    plot.title = element_text(size = 12), 
                    axis.text.x = element_text(margin = margin(t = 10)),
                    axis.text.y = element_text(margin = margin(r = 5)), 
                    plot.margin = unit(c(5, 8, 5, 5), "mm"), 
                    legend.text = element_text(size = 12), 
                    legend.background = element_rect(fill = "white", color = "white"),
                    legend.key = element_rect(fill = "white", color = "white"),
                    axis.ticks.length = unit(0.3, "cm"), 
                    strip.background = element_rect(fill = "grey", color = "black"), 
                    panel.spacing = unit(3, "mm"))

options(tigris_use_cache = TRUE)

pops <- load("spatial_data/SR_pops.rda")
huc4 <- read_sf(dsn = "spatial_data/WBDHU4.shp", layer = "WBDHU4", crs = 4326)
nsi <- read_sf(dsn = "spatial_data/Flowline_PN17_NSI.shp", layer = "Flowline_PN17_NSI", crs = 4326)

mf_sf_sal <- spsm_pop %>%
  filter(MPG %in% c("Middle Fork Salmon River", "South Fork Salmon River"))

nosa <- read.csv("data/NOSA_from_CAX_102726.csv")
streams <- unique(nosa$waterbody)
control_streams <- streams[-1]

snakebound <- huc4 %>%
  filter(name %in% c("Lower Snake", "Upper Snake", "Middle Snake")) %>%
  st_union

lower_snake <- huc4 %>%
  filter(name %in% c("Lower Snake"))

snake_bbox <- sf::st_bbox(lower_snake)
snake_buffer <- snake_bbox %>%
  # convert to sf 
  sf::st_as_sfc() |>
  sf::st_buffer(
    endCapStyle = "SQUARE",
    dist = 24000, # distance in meters
  )


middle_snake <- huc4 %>%
  filter(name %in% c("Middle Snake"))

upper_snake <- huc4 %>%
  filter(name %in% c("Upper Snake"))

#this is slow
#snakeflow <- get_nhdplus(AOI = lower_snake, 
                         #realization = "flowline")

#saveRDS(snakeflow, file = "spatial_data/snake_river_flowline_NHD.RDS")

#NHD flowline for full snake watershed for inset map
# middle_snakeflow <- get_nhdplus(AOI = middle_snake, 
#                               realization = "flowline")

#saveRDS(middle_snakeflow, file = "spatial_data/middle_snake_river_flowline_NDS.RDS")
#saveRDS(upper_snakeflow, file = "spatial_data/upper_snake_river_flowline_NHD.RDS")



# upper_snakeflow <- get_nhdplus(AOI = upper_snake, 
#                                realization = "flowline")

upper_snakeflow <- readRDS("spatial_data/upper_snake_river_flowline_NHD.RDS")
middle_snakeflow <- readRDS("spatial_data/middle_snake_river_flowline_NDS.RDS")

snakeflow <- readRDS("spatial_data/snake_river_flowline_NHD.RDS")

snakeflow_filt <- snakeflow %>%
  filter(streamorde > 2)

middle_snakeflow_filt <- middle_snakeflow %>%
  filter(streamorde > 2)

snakeflow_filt <- st_union(snakeflow_filt, middle_snakeflow_filt)

spsm_flowline <- st_intersection(snakeflow_filt, spsm_pop)

snakeflow_filt <- snakeflow_filt %>%
  mutate(treatment = if_else(gnis_name == "Johnson Creek", "treatment", 
                             if_else(gnis_name %in% control_streams, "control", NA)))

#study_area_flowline <- st_intersection(snakeflow_filt, mf_sf_sal)

#study_area_boundary <- st_union(mf_sf_sal)

study_streams <- snakeflow_filt %>%
  filter(!is.na(treatment))

study_streams <- study_streams %>% 
  filter(gnis_id != 377476) %>%
  filter(gnis_id != 391603)

river_labels <- study_streams  %>%
  group_by(gnis_name) %>%
  summarise(geometry = sf::st_union(geometry)) %>%
  mutate(label_point = sf::st_point_on_surface(geometry))

sf::st_geometry(river_labels) <- "label_point"

#coords for JC screw trap
johtrp <- queryMRRMeta() %>% 
  filter(siteCode == "JOHTRP") %>%
  select(siteCode, name, latitude, longitude) %>%
  st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326,
    remove = TRUE
  )  

jc_weir <- as.data.frame(matrix(c("Johnson Creek Weir", 44.90, -115.49), nrow =1))
colnames(jc_weir) <- c("site", "latitude", "longitude")
jc_weir <- jc_weir %>%
  st_as_sf(coords = c("longitude", "latitude"), 
           crs = 4326, remove = T)


main_map <- snakeflow_filt %>%
  filter(streamorde > 2) %>%
  ggplot() + 
  #geom_sf(aes(linewidth = streamorde), color = "#6B98D0") + #flowlines for lower snake
  geom_sf(aes(linewidth = streamorde), color = "grey") + #flowlines for lower snake
  #geom_sf(data = spsm_pop, alpha = 0.25) + 
  geom_sf(data = middle_snakeflow_filt %>% filter(streamorde == 8), color = "grey", linewidth = 1.1) + #add snake river upstream
  geom_sf(data = study_streams, aes(color = treatment), linewidth = 1.5) + #focal streams
  geom_sf(data = lower_snake, fill = NA, color = "black", linewidth = 0.5) + #watershed boundary
  #geom_sf(data = johtrp, fill = "grey", color = "black", size = 3, shape = 21) +
  geom_sf(data = jc_weir, fill = "#fde725", color = "black", size = 3, shape = 21) + #point for weir
  #geom_sf_label(data = johtrp, aes(label = name), size = 2.5) +
  geom_sf_label(data = jc_weir, aes(label = site), size = 2.5) +
  #geom_sf(data = spsm_pop, fill = NA, color = "grey") + 
  coord_sf(xlim = c(-118, -114.4), ylim = c(44.25, 46)) + 
  scale_linewidth(range = c(0.5, 1.1)) + 
  scale_color_manual(values = c("#5ec962", "#3b528b"), name = "Treatment", labels = c("Control", "Treatment")) + 
  map_theme + 
  guides(linewidth = "none") +
  theme(legend.position = "inside",
        legend.position.inside = c(0.1, 0.27), 
        axis.title = element_blank()) + 
  geom_sf_label(data = river_labels, aes(label = gnis_name), 
    size = 2.5, 
    color = "black") +
  #geom_rect(aes(xmin = -115, xmax = -113.5, ymin = 44, ymax = 44.3), fill = "white", color = NA) +
  #geom_rect(aes(xmin = -114.1, xmax = -113.5, ymin = 44, ymax = 44.6), fill = "white", color = NA) +
  annotation_scale(location = "bl", text_cex = 0.9, style = "ticks") + 
  annotation_north_arrow(location = "bl", pad_y = unit(10, "mm"), 
                         style = north_arrow_orienteering(), 
                         width = unit(10, "mm"), height = unit(10, "mm")) 

#inset map

upper_snakeflow_filt <- upper_snakeflow %>%
  filter(streamorde > 5) %>%
  filter(gnis_name != "Big Lost River") %>%
  filter(gnis_name != "Dry Channel Big Lost River")

# Define the main map's extent (note xlim must be ordered min -> max)
main_bbox <- st_bbox(c(xmin = -118, xmax = -114.4, ymin = 44.25, ymax = 46),
                     crs = st_crs(4326))
main_box_sf <- st_as_sfc(main_bbox)

# States layer: ID, WA, OR (plus MT, NV, UT, WY for context if you like)
states_all <- states(cb = TRUE, progress_bar = FALSE) %>%
  st_transform(st_crs(lower_snake))

focal_states <- states_all %>%
  filter(STUSPS %in% c("ID", "WA", "OR"))

# Match the study-area box to the CRS of your data
main_box_sf <- st_transform(main_box_sf, st_crs(lower_snake))

inset_map <- ggplot() +
  geom_sf(data = focal_states, fill = "grey90", color = "black", linewidth = 0.3) +
  geom_sf(data = subset(snakeflow, streamorde > 5), fill = NA, color = "black", linewidth = 0.4) +
  geom_sf(data = upper_snakeflow_filt, fill = NA, color = "black", linewidth = 0.4) + 
  geom_sf(data = subset(middle_snakeflow, streamorde > 5), fill = NA, color = "black", linewidth = 0.4) + 
  #geom_sf(data = study_area_boundary, fill = NA, color = "black", linewidth = 0.25) +
  geom_sf(data = main_box_sf, fill = NA, color = "red3", linewidth = 0.8) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = "black", linewidth = 0.6))

inset_map <- ggplot() +
  geom_sf(data = focal_states, fill = "grey90", color = "black", linewidth = 0.3) +
  #geom_sf(data = subset(snakeflow, streamorde > 5), fill = NA, color = "black", linewidth = 0.4) +
  #geom_sf(data = upper_snakeflow_filt, fill = NA, color = "black", linewidth = 0.4) + 
  #geom_sf(data = subset(middle_snakeflow, streamorde > 5), fill = NA, color = "black", linewidth = 0.4) + 
  geom_sf(data = lower_snake, fill = "darkgrey", color = "black", linewidth = 0.25) +
  geom_sf(data = main_box_sf, fill = NA, color = "red3", linewidth = 0.8) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = "black", linewidth = 0.6))

full_map <- ggdraw() +
  draw_plot(main_map) +
  draw_plot(inset_map, x = 0.37, y = 0.093, width = 0.23, height = 0.23)

#ggexport(full_map, filename = "figures/jc_map.svg", res = 300, width = 3000, height = 2500)
ggsave("figures/jc_map_v2.svg", full_map, device = "svg", width = 9, height = 6)
