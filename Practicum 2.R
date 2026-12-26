
library(tidyverse)
library(sf)
us_counties <- read_sf("data/cb_2024_us_county_500k/cb_2024_us_county_500k.shp")
ny_counties <- us_counties |> filter(STATE_NAME == "New York")
ggplot(ny_counties) + geom_sf()
ny_counties |> arrange(desc(ALAND)) |> select(NAME, ALAND)
ny_counties |> arrange(ALAND) |> select(NAME, ALAND)    
highpoints <- read_csv("data/nyshighpoints.csv")
ggplot() +
  geom_sf(data = ny_counties) +
  geom_point(data = highpoints, aes(x = Longitude, y = Latitude))
ggplot() +
  geom_sf(data = ny_counties) +
  geom_point(data = highpoints,
             aes(x = Longitude, y = Latitude, fill = Elevation_Feet),
             shape = 21, size = 3) +
  scale_fill_gradientn(colors = c("darkgreen", "yellow", "saddlebrown", "white"))

highpoints |> arrange(desc(Elevation_Feet)) |> select(County, High_Point_Name, Elevation_Feet)
highpoints |> arrange(Elevation_Feet) |> select(County, High_Point_Name, Elevation_Feet)
highpoints |> count(County) |> arrange(desc(n))
highpoints |> filter(County == "Steuben")

ggplot(ny_pop) +
  geom_sf(aes(fill = estimate)) +
  scale_fill_gradient(low = "lightyellow", high = "darkorange")


ny_land <- ny_counties |> st_drop_geometry() |> select(GEOID, ALAND)

ny_pop <- ny_pop |> left_join(ny_land, by = "GEOID")
ny_pop <- ny_pop |> mutate(density = estimate / (ALAND / 1e6))

ggplot(ny_pop) +
  geom_sf(aes(fill = density)) +
  scale_fill_gradient(low = "lavender", high = "purple4")


ny_pop |> st_drop_geometry() |> slice_max(estimate, n = 1) |> select(NAME, estimate)
ny_pop |> st_drop_geometry() |> slice_min(estimate, n = 1) |> select(NAME, estimate)
ny_pop |> st_drop_geometry() |> slice_max(density, n = 1) |> select(NAME, density)
ny_pop |> st_drop_geometry() |> slice_min(density, n = 1) |> select(NAME, density)

p_high <- ggplot() +
  geom_sf(data = ny_counties) +
  geom_point(data = highpoints,
             aes(x = Longitude, y = Latitude, fill = Elevation_Feet),
             shape = 21, size = 3) +
  scale_fill_gradientn(colors = c("darkgreen", "yellow", "saddlebrown", "white")) +
  geom_label(data = highest,
             aes(x = Longitude, y = Latitude, label = High_Point_Name),
             nudge_y = 0.3, size = 3)

p_pop <- ggplot(ny_pop) +
  geom_sf(aes(fill = estimate)) +
  scale_fill_gradient(low = "lightyellow", high = "darkorange")

p_dens <- ggplot(ny_pop) +
  geom_sf(aes(fill = density)) +
  scale_fill_gradient(low = "lavender", high = "purple4")

ggsave("figures/highpoints_map.png", p_high, width = 8, height = 6)
ggsave("figures/population_map.png", p_pop, width = 8, height = 6)
ggsave("figures/density_map.png", p_dens, width = 8, height = 6)





