library(tidyverse)
library(sf)
library(rnaturalearth)
library(ggrepel)
library(patchwork)

# setwd("Documents/ucl_git/stihiru/")

hits <- read_csv("data/hits_gazetteer.csv")

country_n <- hits %>% 
  count(iso, name = "n_hits")

map_df <- ne_countries(scale = "medium", returnclass = "sf") %>% 
  select(iso = iso_a2_eh, name, label_x, label_y) %>% 
  # attach hits
  left_join(country_n, by = "iso")

country_labels <- map_df %>% 
  st_drop_geometry() %>%
  # drop countries for which we don't have hits
  filter(!is.na(n_hits),
         between(label_x, -20, 110), between(label_y, 34, 71)) %>% 
  filter(n_hits > 5)

# to use same viridis inferno scale on both maps
# one colour scale for both maps, with fixed limits so colours mean the same
fill_scale <- scale_fill_viridis_c(trans = "log10", na.value = "grey40",
                                   name = "Hits", option = "inferno",
                                   limits = c(1, max(country_n$n_hits)))
# water fill
water <- theme(panel.background = element_rect(fill = "#D6E8F5", colour = NA))



map_europe <- map_df %>% ggplot() + 
  geom_sf(aes(fill = n_hits), colour = "white", linewidth = 0.1) + 
  geom_text_repel(data = country_labels,
                  aes(label_x, label_y, label = name),
                  size = 3.3, 
                  point.size = NA, 
                  force = 0.3,
                  box.padding = 0.03, 
                  max.overlaps = Inf,
                  min.segment.length = 0.4, 
                  segment.size = 0.2,
                  bg.color = "white", bg.r = 0.12) + # bg around text
  # frame around the area shown in the small map
  annotate("rect", xmin = 20.5, xmax = 28.7, ymin = 53.7, ymax = 59.9,
           fill = NA, colour = "white", linewidth = 0.4) +
  fill_scale +
  coord_sf(xlim = c(-7, 100), ylim = c(34, 71)) +
  theme_void() + water +
  theme(legend.position = "bottom")

map_europe

### baltics 

city_n <- hits %>% 
  mutate(base_id = str_remove(place_id, "^adj_")) %>% 
  filter(str_starts(base_id, "gn_")) %>% 
  group_by(base_id) %>% 
  summarise(en_name = first(en_name), iso = first(iso),
            lat = first(lat), lon = first(lon), n_hits = n())

baltic_cities <-city_n %>% filter(iso %in% c("EE", "LV", "LT"))
baltic_cities %>% arrange(desc(n_hits))

map_baltics <- ggplot(map_df) + 
  geom_sf(aes(fill = n_hits), colour = "white", linewidth = 0.3) +
  geom_text(data = country_labels %>% filter(iso %in% c("LV", "EE", "LT")),
            aes(label_x, label_y, label = name),
            nudge_y = 0.15, # move the country names up
            size = 4.7, 
            colour = "white", 
            fontface = "bold") +
  geom_point(data = baltic_cities, aes(lon, lat, size = n_hits),
             shape = 21, fill = "black", 
             colour = "white", 
             alpha = 0.65) +
  geom_text_repel(data = baltic_cities, aes(lon, lat, label = en_name),
                  size = 3.5, 
                  min.segment.length = 0.2,
                  bg.color = "white", bg.r = 0.12) +
  scale_size_area(max_size = 8, name = "City hits") +
  fill_scale +
  guides(fill = "none") + # take legend from the big map
  coord_sf(xlim = c(20.5, 28.7), ylim = c(53.7, 59.9)) +
  theme_void() + water +
  theme(panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
        legend.position = "bottom",
        legend.title = element_text(size = 7), legend.text = element_text(size = 6))

map_baltics


p_baltic_small <- plot_spacer() / map_baltics / plot_spacer() + 
  plot_layout(heights = c(1, 4, 1))

map_europe + p_baltic_small + 
  plot_layout(widths = c(3.2, 1), 
              guides = "collect") & theme(legend.position = "bottom")


ggsave("plots/map.png", width = 11, height = 5.5, dpi = 300)
