library(sf)
library(readr)
library(dplyr)

streams_sf <- st_read(
  "data/Tuolumne_project.gdb",
  layer = "Synthetic_streams_basin",
  quiet = TRUE
)

streams_timing <- read_csv(
  "data/streams_for_visualization.csv",
  show_col_types = FALSE
)

nrow(streams_sf)
st_crs(streams_sf)







streams_anim <- streams_sf %>%
  left_join(
    streams_timing %>%
      select(
        reach_id,
        visualization_activation_hr,
        cumulative_travel_time_hours,
        travel_time_hours,
        velocity_m_s
      ),
    by = "reach_id"
  )

streams_anim %>%
  summarise(
    n_features = n(),
    missing_activation =
      sum(is.na(visualization_activation_hr)),
    missing_cumulative_time =
      sum(is.na(cumulative_travel_time_hours)),
    missing_travel_time =
      sum(is.na(travel_time_hours))
  )














streams_anim %>%
  st_drop_geometry() %>%
  summarise(
    n_features = n(),
    missing_activation =
      sum(is.na(visualization_activation_hr)),
    missing_cumulative_time =
      sum(is.na(cumulative_travel_time_hours)),
    missing_travel_time =
      sum(is.na(travel_time_hours))
  )












st_write(
  streams_anim,
  "data/streams_for_visualization.gpkg",
  layer = "streams",
  delete_layer = TRUE,
  quiet = TRUE
)







library(ggplot2)

preview_hour <- 38

active_streams <- streams_anim %>%
  filter(
    visualization_activation_hr <= preview_hour
  )

ggplot() +
  geom_sf(
    data = streams_anim,
    color = "grey85",
    linewidth = 0.1
  ) +
  geom_sf(
    data = active_streams,
    color = "steelblue",
    linewidth = 0.35
  ) +
  theme_void() +
  labs(
    title = paste(
      "Modeled storm response:",
      preview_hour,
      "hours since storm start"
    ),
    subtitle = paste(
      nrow(active_streams),
      "of",
      nrow(streams_anim),
      "reaches active"
    )
  )



st_layers("data/Tuolumne_project.gdb")$name


st_write(
  streams_anim,
  "data/streams_for_visualization.gpkg",
  layer = "streams",
  delete_layer = TRUE,
  quiet = TRUE
)




write_csv(
  storm_forcing,
  "data/storm_forcing_168h_provisional.csv"
)