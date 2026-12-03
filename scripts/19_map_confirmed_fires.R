# 19_map_confirmed_fires.R — static map of the confirmed recent fire perimeters
#
# Input:  output/fire_boundaries_confirmed.geojson (from 11_export_boundaries.R)
#         Joshua tree range (Esque) and park boundaries in data/
#         (Death Valley: NPS boundary service, saved to data/fire_boundaries/DeathValley)
#         data/states/cb_2023_us_state_20m.shp (US Census state boundaries)
# Output: output/fire_boundaries_confirmed_map.png

source(here::here("scripts", "00_utils.R"))
library(ggplot2)
library(ggrepel)

fires <- st_read(here("output", "fire_boundaries_confirmed.geojson"), quiet = TRUE) %>%
  filter(fire_type == "recent") %>%
  st_transform(CRS_UTM) %>%
  mutate(name = paste0(str_to_title(fire_name), " ", year))

# Joshua tree range: western (YUBR) and eastern (YUJA) presence cells
read_range <- function(sp) {
  st_read(here("data", "Esque_distribution", paste0(sp, "_Presence_Cells"),
               paste0(sp, "_Presence_Cells.shp")), quiet = TRUE) %>%
    st_transform(CRS_UTM) %>% st_union() %>% st_make_valid() %>%
    st_simplify(dTolerance = 1000)
}
jt_range <- st_sf(range = c("Western Joshua tree", "Eastern Joshua tree"),
                  geometry = c(read_range("YUBR"), read_range("YUJA")))

parks <- bind_rows(
  st_read(here("data", "fire_boundaries", "JoshuaTree", "Joshua_Tree_National_Park.shp"),
          quiet = TRUE) %>% st_transform(CRS_UTM) %>% transmute(park = "Joshua Tree NP"),
  st_read(here("data", "fire_boundaries", "Mojave", "Mojave_National_Preserve.shp"),
          quiet = TRUE) %>% st_transform(CRS_UTM) %>% transmute(park = "Mojave NPres"),
  st_read(here("data", "fire_boundaries", "DeathValley", "death_valley_np.geojson"),
          quiet = TRUE) %>% st_transform(CRS_UTM) %>% transmute(park = "Death Valley NP"))

# Park names, placed by hand in open parts of each park (away from fire labels)
park_lab <- tibble(park = c("Joshua Tree NP", "Mojave\nNational Preserve", "Death Valley NP"),
                   lon = c(-115.62, -115.45, -116.95), lat = c(33.72, 34.82, 36.5)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = CRS_WGS) %>% st_transform(CRS_UTM)
park_lab <- bind_cols(st_drop_geometry(park_lab),
                      x = st_coordinates(park_lab)[, 1], y = st_coordinates(park_lab)[, 2])

# State borders, cropped to the map area (Joshua tree range + parks)
area <- st_bbox(st_union(st_union(jt_range), st_union(parks)))
states <- st_read(here("data", "states", "cb_2023_us_state_20m.shp"), quiet = TRUE) %>%
  filter(STUSPS %in% c("CA", "NV", "AZ", "UT")) %>%
  st_transform(CRS_UTM)
state_lab <- tibble(label = c("CALIFORNIA", "NEVADA", "ARIZONA"),
                    lon = c(-118.3, -115.6, -113.7), lat = c(36.6, 37.8, 35.6)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = CRS_WGS) %>% st_transform(CRS_UTM)
state_lab <- bind_cols(st_drop_geometry(state_lab),
                       x = st_coordinates(state_lab)[, 1], y = st_coordinates(state_lab)[, 2])

# Many fires are too small to see at this scale: mark each with a point too
centres <- st_point_on_surface(st_make_valid(fires))
xy <- st_coordinates(centres)
centres <- bind_cols(st_drop_geometry(centres), x = xy[, 1], y = xy[, 2])

p <- ggplot() +
  geom_sf(data = states, fill = "#FFFCF7", color = "#8f8d86", linewidth = 0.5) +
  geom_text(data = state_lab, aes(x, y, label = label), size = 3.6, color = "#8f8d86") +
  geom_sf(data = jt_range, aes(fill = range), color = NA, alpha = 0.3) +
  scale_fill_manual(values = c("Western Joshua tree" = "#2E7D32",
                               "Eastern Joshua tree" = "#1565C0"), name = NULL) +
  geom_sf(data = parks, fill = NA, color = "#55534d", linetype = "dashed", linewidth = 0.4) +
  geom_sf(data = fires, color = "#A3452F", fill = "#A3452F", alpha = 0.6, linewidth = 0.3) +
  geom_text(data = park_lab, aes(x, y, label = park), size = 3.4, color = "#55534d",
            fontface = "italic", lineheight = 0.9) +
  geom_point(data = centres, aes(x, y), color = "#A3452F", size = 2) +
  geom_text_repel(data = centres, aes(x, y, label = name), size = 3.3,
                  min.segment.length = 0, max.overlaps = Inf, seed = 1) +
  coord_sf(crs = CRS_UTM, datum = CRS_WGS, expand = FALSE,
           xlim = area[c("xmin", "xmax")] + c(-20000, 20000),
           ylim = area[c("ymin", "ymax")] + c(-20000, 20000)) +
  labs(x = NULL, y = NULL,
       caption = paste("Fire perimeters: CAL FIRE FRAP; Coles Flat from MTBS.",
                       "Joshua tree range: Esque et al.",
                       "Dashed: National Park Service boundaries.")) +
  theme_bw(base_size = 13) +
  # Transparent outside the land, so the map sits on any slide colour
  # Legend inside the map (empty corner), on the land colour, so the
  # semi-transparent range colours match the map
  theme(legend.position = "inside", legend.position.inside = c(0.985, 0.015),
        legend.justification = c(1, 0), legend.direction = "vertical",
        panel.grid = element_line(color = "#00000014"),
        panel.background = element_rect(fill = "transparent", color = NA),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.background = element_rect(fill = "#FFFCF7", color = "#8f8d86", linewidth = 0.3),
        legend.key = element_rect(fill = "transparent", color = NA))
p

ggsave(here("output", "fire_boundaries_confirmed_map.png"), p,
       width = 9, height = 8, dpi = 300, bg = "transparent")
