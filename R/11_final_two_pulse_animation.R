library(sf)
library(readr)
library(dplyr)
library(ggplot2)
library(gganimate)
library(gifski)
library(lubridate)

streams_anim <- st_read(
  "data/streams_for_visualization.gpkg",
  layer = "streams",
  quiet = TRUE
)

storm_forcing <- read_csv(
  "data/storm_forcing_168h_extended_discharge.csv",
  show_col_types = FALSE
) %>%
  mutate(
    time = as.POSIXct(time, tz = "UTC")
  )

storm_start <- min(
  storm_forcing$time,
  na.rm = TRUE
)

streams_for_animation <- st_simplify(
  streams_anim,
  dTolerance = 1,
  preserveTopology = TRUE
)

frame_hours <- seq(
  0,
  52,
  by = 2
)

forcing_hours <- storm_forcing$hour_since_storm
forcing_effective <- storm_forcing$effective_precipitation_mm

discharge_lag_hours <- 3.25

frame_list <- lapply(
  frame_hours,
  function(h) {
    
    precipitation_source_time <-
      h -
      streams_for_animation$visualization_activation_hr
    
    precipitation_pulse_mm <- approx(
      x = forcing_hours,
      y = forcing_effective,
      xout = precipitation_source_time,
      rule = 1,
      ties = "ordered"
    )$y
    
    precipitation_pulse_mm[
      is.na(precipitation_pulse_mm)
    ] <- 0
    
    discharge_source_time <-
      h -
      discharge_lag_hours -
      streams_for_animation$visualization_activation_hr
    
    discharge_pulse_mm <- approx(
      x = forcing_hours,
      y = forcing_effective,
      xout = discharge_source_time,
      rule = 1,
      ties = "ordered"
    )$y
    
    discharge_pulse_mm[
      is.na(discharge_pulse_mm)
    ] <- 0
    
    precipitation_active <-
      precipitation_pulse_mm > 0
    
    discharge_active <-
      discharge_pulse_mm > 0 &
      streams_for_animation$strahler_order >= 3
    
    active_count <-
      sum(precipitation_active | discharge_active)
    
    streams_for_animation %>%
      mutate(
        frame_hour = h,
        precipitation_pulse_mm =
          precipitation_pulse_mm,
        discharge_pulse_mm =
          discharge_pulse_mm,
        precipitation_active =
          precipitation_active,
        discharge_active =
          discharge_active,
        active =
          precipitation_active | discharge_active,
        frame_label = paste0(
          "Modeled storm pulse: ",
          h,
          " hours since storm start | ",
          format(
            storm_start + hours(h),
            "%b %d, %Y %H:%M UTC"
          ),
          " | ",
          active_count,
          " reaches active"
        )
      )
  }
)

frames_sf <- do.call(
  rbind,
  frame_list
)

frames_sf %>%
  st_drop_geometry() %>%
  summarise(
    n_rows = n(),
    precipitation_rows =
      sum(precipitation_active),
    discharge_rows =
      sum(discharge_active),
    final_discharge_hour =
      max(frame_hour[discharge_active], na.rm = TRUE)
  )

routing_animation <- ggplot() +
  
  geom_sf(
    data = frames_sf %>%
      filter(
        !precipitation_active,
        !discharge_active
      ),
    aes(linewidth = strahler_order),
    color = "grey88"
  ) +
  
  geom_sf(
    data = frames_sf %>%
      filter(
        precipitation_active,
        !discharge_active
      ),
    aes(linewidth = strahler_order),
    color = "#6baed6"
  ) +
  
  geom_sf(
    data = frames_sf %>%
      filter(discharge_active),
    aes(linewidth = strahler_order),
    color = "#08306b"
  ) +
  
  scale_linewidth_continuous(
    range = c(0.08, 1.2),
    guide = "none"
  ) +
  
  theme_void() +
  
  labs(
    title = "Tuolumne River",
    subtitle = "{frame_label}"
  ) +
  
  transition_manual(
    frame_hour
  )

dir.create(
  "outputs",
  showWarnings = FALSE
)

animation_output <- animate(
  routing_animation,
  nframes = length(frame_hours),
  fps = 4,
  width = 1000,
  height = 700,
  renderer = gifski_renderer(
    "outputs/tuolumne_two_pulses_no_fade.gif"
  )
)

animation_output