# Author: Selene Banuelos
# Date: 11/9/2026
# Description: calculate distance from residential address to major roadway for 
# PEARLS participants

# setup
library(dplyr)
library(sf) # to work with vector data, make sure spherical geometry switched on
library(tigris) # download TIGER/Line shapefiles from US Census Bureau
library(ggplot2)
options(scipen = 999,
        tigris_use_cache = TRUE) # so you don't need to re-download each time

# load data --------------------------------------------------------------------
# coordinates of residential addresses
#address_coords <- file with coordinates of residential addresses

# get addresses, counties, and roads as geometries -----------------------------
# convert residential address coordinates to point geometry type
addresses<- st_as_sf(address_coords, 
                         # specify lat & long columns
                         coords = c('Longitude', 'Latitude'),
                         # all geometries must have same coordinate reference system (CRS)
                         crs = 4269 
                         ) %>%
  # 'geometry' var contains addresses as points
  rename(address_geom = geometry)

# get county lines in all of California as polygon geometry type
all_counties <- tigris::counties(state = 'CA', 
                         year = 2017 # county lines during year of study 
                         ) %>%
  # county is stored in column called 'county_name'
  rename(county_name = NAME)

# check that address points use same CRS as county polygons
st_crs(addresses) == st_crs(all_counties) # TRUE, good to go

# identify county that each address is in
addresses_counties <- st_join(addresses, all_counties, join = st_within) 

# create character vector of county names that participants live in
county_residence <- addresses_counties %>%
  pull(county_name) %>%
  unique()
# checked map (code below) to see if participants are on county lines
# if they are, add bordering county names to this vector so that major roads
# in those counties are considered when identifying the closest major road to
# residential address

# get all roads within the counties participants live in as linestring geometries
all_roads <- tigris::roads(state = 'CA', 
                   county = county_residence, 
                   year = 2017 # recorded roads during year of study
                   )

# MTFCC are feature classification codes 
# (https://www.census.gov/library/reference/code-lists/mt-feature-class-codes.html)
# S1100 = primary road, S1200 = secondary road, 
# and S1400 = local neighborhood road, rural road, city street

# here, we're interested in major roads, so filter for MTFCC == S1100 | S1200
# includes Interstates, U.S. highway, state highway, or county highway systems
major_roads <- all_roads %>%
  filter(MTFCC == 'S1100' | MTFCC == 'S1200')

# calculate distance between address and nearest major road --------------------
# check that CRS matches across geometries
st_crs(addresses_counties) == st_crs(major_roads) # TRUE

# identify row index of nearest major road for each address point
nearest <- st_nearest_feature(addresses_counties, major_roads)

# calculate distance (meters) between each address point and nearest 
# major road linestring
sf_use_s2(TRUE) # use great circle distance on a sphere
addresses_counties$distance_majorroad_m <- st_distance(addresses_counties, major_roads[nearest, ],
                                               by_element = TRUE) %>%
  as.numeric() # remove [m] unit from value

# data wrangling ---------------------------------------------------------------
# add mtfcc of nearest major road
addresses_counties$road_mtfcc <- major_roads$MTFCC[nearest]

# add linestring geometry of nearest major road
addresses_counties$road_geom <- st_geometry(major_roads)[nearest]

# add road name
addresses_counties$road_name = major_roads$FULLNAME[nearest]

# data visualization on map ----------------------------------------------------
# check coordinate ranges for participants houses
coord_range <- st_bbox(st_transform(addresses_counties, 4326))
xmin <- coord_range[['xmin']]
xmax <- coord_range[['xmax']]
ymin <- coord_range[['ymin']]
ymax <- coord_range[['ymax']]

# visualize all addresses and roads on map
ggplot() +
  geom_sf(data = major_roads,
          mapping = aes(geometry = geometry),
          color = 'blue', 
          linewidth = 0.5) + 
  # add road names
  geom_sf_text(data=major_roads, aes(label = FULLNAME)) +
  # add county lines
  geom_sf(data = all_counties,fill = NA, color = 'grey', linewidth = 0.5) +
  # add county names
  geom_sf_text(data=all_counties, aes(label = county_name)) +
  # add address point
  geom_sf(data = addresses_counties,
          color = 'red', size = 1) + 
  # add participant IDs
  geom_sf_text(data=addresses_counties, aes(label = pearls_id)) +
  # restrict map to coordinate ranges for participant homes
  coord_sf(xlim=c(xmin, xmax), ylim=c(ymin, ymax), default_crs = st_crs(4269)) +
  theme_minimal()
# check dense intersections to check that 'nearest' major road is reasonable 

# check if any residential addresses fall on county lines
# if so, include major roads from bordering counties to ensure nearest major
# road is found
ggplot() +
  geom_sf(data = addresses_counties,
          color = 'red', size = 1) + 
  # add county lines
  geom_sf(data = all_counties,fill = NA, color = 'grey', linewidth = 0.5) +
  # add county names
  geom_sf_text(data=all_counties, aes(label = county_name)) +
  theme_minimal()

# remove PII before downloading ------------------------------------------------
non_ident <- data.frame(
  pearls_id = addresses_counties$pearls_id,
  distance_majorroad_m = addresses_counties$distance_majorroad_m)

# identify participants with non-residential address (PO box, etc.)
#non_residential<- character vector with participant IDs

# replace values with NA for anyone that did not provide residential address
non_ident$distance_majorroad_m[non_ident$pearls_id %in% non_residential]=NA

# output -----------------------------------------------------------------------
write.csv(non_ident, 
          #file path, 
          row.names=FALSE)