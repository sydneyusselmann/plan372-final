
############################################################
#PLAN 372 FINAL PROJECT - HOUSTON TRANSIT DESERT ANALYSIS
#SYDNEY USSELMANN
############################################################

#packages: --------------
library(tidyverse)
library(sf)
library(tidycensus)
library(ggplot2)
library(ggspatial)
library(lehdr)
library(tigris)
#----------------------------
#GTFS data from Houston METRO; unzipped
gtfs_path <- "/Users/sydneyusselmann/Desktop/plan372-exercises/FinalProjectData"  
  
stops <- read_csv(file.path(gtfs_path, "stops.txt"))
routes <- read_csv(file.path(gtfs_path, "routes.txt"))
trips <- read_csv(file.path(gtfs_path, "trips.txt"))
stop_times <- read_csv(file.path(gtfs_path, "stop_times.txt"))
shapes <- read_csv(file.path(gtfs_path, "shapes.txt"))
calendar <- read_csv(file.path(gtfs_path, "calendar.txt"))
calendar_dates <- read_csv(file.path(gtfs_path, "calendar_dates.txt"))


#load acs demographic data ----------
#harris county (Houston) API; State FIPS: 48 (Texas); County FIPS: 201 (Harris County)
# 2022 is the end of the 5-year ACS estimate 
#5-year estimate used because sample size too small for 1 year

harris_acs <- get_acs(
  geography = "tract",
  state = "48",
  county = "201",
  variables = c(
    zero_vehicle_hh = "B08201_002",
    poverty_rate = "B17001_002",
    pop_65_plus = "B01001_020",
    transit_commute = "B08301_010",
    total_pop = "B01003_001",
    total_hh = "B08201_001",
    total_workers = "B08302_001"),
  year = 2022,
  geometry = TRUE) %>%
  st_transform(crs = 32615) 
  
#pivot from long to wide format so each tract is one row
harris_acs <- harris_acs %>%
  select(GEOID, NAME, variable, estimate, geometry) %>%
  pivot_wider(names_from = variable, values_from = estimate)
  
#filter for rail -----------------------------
table(routes$route_type)

rail_routes <- routes %>% 
  filter(route_type == 0) # 0 = rail

rail_trips <- trips %>%
  inner_join(rail_routes, by = "route_id") %>%
  distinct(route_id, shape_id, trip_id)

stops_sf <- stops %>%
  st_as_sf(coords = c("stop_lon", "stop_lat"), crs = 4326) %>%
  st_transform(crs = 32615)

#filter the stops for rail only 
rail_stop_times <- stop_times %>%
  inner_join(rail_trips, by = "trip_id")

#extract unique stop IDs served by rail
rail_stop_ids <- rail_stop_times %>%
  distinct(stop_id)

rail_stops_sf <- stops_sf %>%
  inner_join(rail_stop_ids, by = "stop_id")

#join shapes to rail trips to get route geometries
rail_shapes <- shapes %>%
  inner_join(rail_trips, by = "shape_id") %>%
  arrange(shape_id, shape_pt_sequence)

#use of AI: rail points need to be connected in order to map the routes
rail_lines_sf <- rail_shapes %>%
  group_by(shape_id, route_id) %>%
  summarize(geometry = st_linestring(cbind(shape_pt_lon, shape_pt_lat)) %>% st_sfc(), .groups = "drop") %>%
  st_as_sf(crs = 4326) %>%
  st_transform(crs = 32615)

#------------------------------------------------------------
#descriptive statistics

nrow(rail_stops_sf) #includes SB and NB
#81

#remove directional suffixes of stops so that only unique stops are counted
rail_stops_unique <- rail_stops_sf %>%
  mutate(stop_name_clean = str_remove(stop_name, "\\s+(NB|SB|EB|WB)$")) %>%
  distinct(stop_name_clean)

nrow(rail_stops_unique)
#46

sum(harris_acs$near_rail, na.rm = TRUE)
#75
nrow(harris_acs)
#1115

#summary stats for demographic variables
summary(harris_acs$pct_commuters)
summary(harris_acs$pct_poverty)
summary(harris_acs$pct_zero_vhcl)

sum(harris_acs$transit_desert, na.rm = TRUE)
sum(harris_acs$transit_desert_strict, na.rm = TRUE)
rail_summary
#-------------------------------------------------------------
#basemap of houstons three rail lines 
ggplot() +
  annotation_map_tile(type = "osm", zoom = 11) +
  annotation_spatial(data = rail_lines_sf, color = "red", linewidth = 0.9) +
  shadow_spatial(st_bbox(c(xmin = -95.6, xmax = -95.1, ymin = 29.6, ymax = 30.0), crs = 4326)) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    panel.grid = element_blank()
  ) 

#buffer half mile (800m)
rail_buffer <- rail_stops_sf %>%
  st_buffer(dist = 800) %>%
  st_union() %>% #st_union dissolves individual buffers into one shape so that tracts near multiple stops are only counted once
  st_as_sf()

nrow(rail_buffer)

#DEMOGRAPHIC PERCENTAGES
#commuters per tract ----------------------------------------
harris_acs <- harris_acs %>%
  mutate(
    pct_commuters = transit_commute / total_workers * 100
  )

#classify each tract as near rail or not based if intersecting with buffer
harris_acs <- harris_acs %>%
  mutate(near_rail = apply(st_intersects(geometry, rail_buffer), 1, any))

#compare mean demographic indicators between near-rail and non-rail tracts
 rail_summary <- harris_acs %>%
  st_drop_geometry() %>%
  group_by(near_rail) %>%
  summarise(
    avg_pct_commuters = mean(pct_commuters, na.rm = TRUE),
    avg_zero_vehicle = mean(zero_vehicle_hh, na.rm = TRUE),
    avg_poverty = mean(poverty_rate, na.rm = TRUE)
  )
  
#map near rail tracts
ggplot() + 
  annotation_map_tile(type = "osm", zoom = 11) +
  annotation_spatial(data = harris_acs, aes(fill = near_rail), alpha = 0.8) +
  annotation_spatial(rail_lines_sf, color = "red", linewidth = 1.5) +
  annotation_spatial(rail_stops_sf, color = "darkred", size = 1.2) +
  shadow_spatial(st_bbox(c(xmin = -95.6, xmax = -95.1, ymin = 29.6, ymax = 30.0), crs = 4326)) +
  scale_fill_manual(values = c("FALSE" = NA, "TRUE" = "lightgreen", name = "Near Rail")) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    panel.grid = element_blank()
  ) 


#plotting commuters
ggplot() + 
  annotation_map_tile(type = "osm", zoom = 11) +
  annotation_spatial(data = harris_acs, aes(fill = pct_commuters), alpha = 0.8, color = "black", linewidth = 0.1) +
  scale_fill_distiller(palette = "Blues", direction = 1) +
  annotation_spatial(rail_lines_sf, color = "red", linewidth = 1.5) +
  annotation_spatial(rail_stops_sf, color = "darkred", size = 1.2) +
  annotation_spatial(rail_buffer, fill = NA, color = "green", linewidth = 0.7) +
  shadow_spatial(st_bbox(c(xmin = -95.6, xmax = -95.1, ymin = 29.6, ymax = 30.0), crs = 4326)) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    panel.grid = element_blank()
  ) 

#population poverty
harris_acs <- harris_acs %>%
  mutate(pct_poverty = poverty_rate / total_pop * 100)

ggplot() + 
  annotation_map_tile(type = "osm", zoom = 11) +
  annotation_spatial(data = harris_acs, aes(fill = pct_poverty), alpha = 0.8, color = "black", linewidth = 0.1) +
  scale_fill_distiller(palette = "Blues", direction = 1) +
  annotation_spatial(rail_lines_sf, color = "red", linewidth = 1.5) +
  annotation_spatial(rail_stops_sf, color = "darkred", size = 1.2) +
  annotation_spatial(rail_buffer, fill = NA, color = "green", linewidth = 0.7) +
  shadow_spatial(st_bbox(c(xmin = -95.6, xmax = -95.1, ymin = 29.6, ymax = 30.0), crs = 4326)) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    panel.grid = element_blank()
  ) 
 

#zero vehicle households 
harris_acs <- harris_acs %>%
  mutate(pct_zero_vhcl = zero_vehicle_hh / total_hh * 100)

ggplot() + 
  annotation_map_tile(type = "osm", zoom = 11) +
  annotation_spatial(data = harris_acs, aes(fill = pct_zero_vhcl), alpha = 0.65, color = "black", linewidth = 0.1) +
  scale_fill_distiller(palette = "Blues", direction = 1) +
  annotation_spatial(rail_lines_sf, color = "red", linewidth = 1.2) +
  annotation_spatial(rail_stops_sf, color = "darkred", size = 1.0) +
  annotation_spatial(rail_buffer, fill = NA, color = "green", linewidth = 0.5) +
  shadow_spatial(st_bbox(c(xmin = -95.6, xmax = -95.1, ymin = 29.6, ymax = 30.0), crs = 4326)) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    panel.grid = element_blank()
  ) 


#transit deserts -------------------------

#far from rail AND above median poverty or zero vehicle rates
harris_acs <- harris_acs %>% 
  mutate(transit_desert = !near_rail &
           (pct_zero_vhcl > median(pct_zero_vhcl,0.75, na.rm = TRUE) |
              pct_poverty > median(pct_poverty, 0.75, na.rm = TRUE)))

ggplot() +
  annotation_map_tile(type = "osm", zoom = 11) +
  annotation_spatial(data = harris_acs, aes(fill = transit_desert), alpha = 0.65, color = "black", linewidth = 0.1) +
  annotation_spatial(rail_lines_sf, color = "red", linewidth = 1.2) +
  annotation_spatial(rail_stops_sf, color = "darkred", size = 1.0) +
  annotation_spatial(rail_buffer, fill = NA, color = "green", linewidth = 0.5) +
  shadow_spatial(st_bbox(c(xmin = -95.6, xmax = -95.1, ymin = 29.6, ymax = 30.0), crs = 4326)) +
  scale_fill_manual(values = c("FALSE" = NA, "TRUE" = "orange"), name = "Transit Desert") +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    panel.grid = element_blank()
  ) 


#far from rail AND above median poverty or zero vehicle rates
harris_acs <- harris_acs %>% 
  mutate(transit_desert_strict = !near_rail &
           (pct_zero_vhcl > median(pct_zero_vhcl, 0.75, na.rm = TRUE) &
              pct_poverty > median(pct_poverty, 0.75, na.rm = TRUE)))

transit_desert_both <- bind_rows(
  harris_acs %>%
    mutate(definition = "Poverty OR zero-vehicle",
           desert = transit_desert),
  harris_acs %>% mutate(definition = "Poverty AND zero-vehicle",
                        desert = transit_desert_strict)
)

ggplot() +
  annotation_map_tile(type = "osm", zoom = 11) +
  geom_sf(data = transit_desert_both, aes(fill = desert), color = "black", linewidth = 0.1, alpha = 0.7) +
  facet_wrap(~definition) +
  scale_fill_manual(values = c("FALSE" = "white", "TRUE" = "orange", "NA" = "grey80"),
                               name = "Transit Desert") +
                      theme_minimal() +
                      theme(
                        axis.text = element_blank(),
                        panel.grid = element_blank()
                      ) 

