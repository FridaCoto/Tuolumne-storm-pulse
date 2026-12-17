library(sf)
library(readr)
library(dplyr)
library(ggplot2)
library(gganimate)
library(gifski)

streams_anim <- st_read(
  "data/streams_for_visualization.gpkg",
  layer = "streams",
  quiet = TRUE
)

storm_forcing <- read_csv(
  "data/storm_forcing_168h_provisional.csv",
  show_col_types = FALSE
)

storm_start <- min(
  storm_forcing$time,
  na.rm = TRUE
)

streams_for_animation <- st_simplify(
  streams_anim,
  dTolerance = 5,
  preserveTopology = TRUE
)

frame_hours <- seq(
  0,
  38,
  by = 2
)

frame_list <- lapply(
  frame_hours,
  function(h) {
    active <- streams_for_animation$visualization_activation_hr <= h
    active_count <- sum(active)
    
    streams_for_animation %>%
      mutate(
        frame_hour = h,
        active = active,
        frame_label = paste0(
          h,
          " hours since storm start | ",
          format(
            storm_start + lubridate::hours(h),
            "%b %d, %Y %H:%M UTC"
          ),
          " | ",
          active_count,
          " of ",
          nrow(streams_anim),
          " reaches active"
        )
      )
  }
)

frames_sf <- do.call(
  rbind,
  frame_list
)

map_animation <- ggplot(frames_sf) +
  geom_sf(
    aes(color = active),
    linewidth = 0.15,
    show.legend = FALSE
  ) +
  scale_color_manual(
    values = c(
      "FALSE" = "grey88",
      "TRUE" = "steelblue"
    )
  ) +
  theme_void() +
  labs(
    title = "Tuolumne River",
    subtitle = "{frame_label}"
  ) +
  transition_time(frame_hour) +
  ease_aes("linear")

animate(
  map_animation,
  nframes = length(frame_hours),
  fps = 4,
  width = 800,
  height = 600,
  renderer = gifski_renderer(
    "outputs/tuolumne_map_preview_0_38h.gif"
  )
)