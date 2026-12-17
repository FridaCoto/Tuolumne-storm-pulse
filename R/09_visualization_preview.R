library(sf)
library(readr)
library(dplyr)
library(ggplot2)
library(patchwork)
library(lubridate)
library(scales)

# -----------------------------
# Read pour point
# -----------------------------

pour_point <- st_read(
  "data/Tuolumne_project.gdb",
  layer = "pour_point",
  quiet = TRUE
)

# -----------------------------
# Read extended storm forcing
# -----------------------------

storm_forcing <- read_csv(
  "data/storm_forcing_168h_extended_discharge.csv",
  show_col_types = FALSE
) %>%
  mutate(
    time = as.POSIXct(
      time,
      tz = "UTC"
    )
  )

storm_start <- min(
  storm_forcing$time,
  na.rm = TRUE
)

# -----------------------------
# Preview settings
# -----------------------------

preview_hour <- 24

display_window_hours <- 52

frame_time <- storm_start +
  hours(preview_hour)

# -----------------------------
# Read and simplify stream network
# -----------------------------

streams_anim <- st_read(
  "data/streams_for_visualization.gpkg",
  layer = "streams",
  quiet = TRUE
)

streams_for_animation <- st_simplify(
  streams_anim,
  dTolerance = 1,
  preserveTopology = TRUE
)

# -----------------------------
# Prepare plotting data
# -----------------------------

plot_data <- storm_forcing %>%
  filter(
    hour_since_storm <= display_window_hours
  )

plot_streams <- streams_for_animation %>%
  mutate(
    active =
      visualization_activation_hr <= preview_hour
  )

# -----------------------------
# Map panel
# -----------------------------

map_plot <- ggplot(plot_streams) +
  
  geom_sf(
    aes(
      color = active,
      linewidth = strahler_order
    ),
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    values = c(
      "FALSE" = "grey82",
      "TRUE" = "steelblue"
    )
  ) +
  
  scale_linewidth_continuous(
    range = c(0.12, 0.8),
    guide = "none"
  ) +
  
  theme_void() +
  
  labs(
    title = "Tuolumne River",
    subtitle = paste0(
      "Modeled storm response: ",
      preview_hour,
      " hours since storm start (",
      format(
        frame_time,
        "%b %d, %Y %H:%M UTC"
      ),
      ")\n",
      comma(sum(plot_streams$active)),
      " of ",
      comma(nrow(plot_streams)),
      " reaches active"
    )
  ) +
  
  theme(
    plot.title = element_text(
      size = 18,
      face = "bold"
    ),
    plot.subtitle = element_text(
      size = 10
    )
  )

# Match pour-point CRS to stream network

pour_point <- st_transform(
  pour_point,
  st_crs(streams_anim)
)

map_plot <- map_plot +
  
  geom_sf(
    data = pour_point,
    shape = 21,
    size = 3,
    fill = "red",
    color = "black",
    stroke = 0.8,
    inherit.aes = FALSE
  )

# -----------------------------
# Precipitation panel
# -----------------------------

precip_plot <- ggplot(
  plot_data,
  aes(x = time)
) +
  
  geom_col(
    aes(
      y = precip_mm,
      fill = "Observed precipitation"
    ),
    width = 2400,
    alpha = 0.8
  ) +
  
  geom_col(
    aes(
      y = effective_precipitation_mm,
      fill = "Effective precipitation"
    ),
    width = 1500
  ) +
  
  geom_vline(
    xintercept = frame_time,
    linetype = "dashed",
    color = "firebrick"
  ) +
  
  scale_fill_manual(
    name = NULL,
    values = c(
      "Observed precipitation" = "tan",
      "Effective precipitation" = "darkorange"
    )
  ) +
  
  scale_x_datetime(
    limits = c(
      min(plot_data$time, na.rm = TRUE),
      max(plot_data$time, na.rm = TRUE)
    ),
    date_breaks = "12 hours",
    date_labels = "%b %d\n%H:%M",
    timezone = "UTC"
  ) +
  
  labs(
    title = "Precipitation",
    subtitle = "[O22] Columbia ASOS",
    x = NULL,
    y = "mm"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(
      size = 14
    ),
    plot.subtitle = element_text(
      size = 8
    ),
    axis.text.x = element_text(
      size = 7,
      hjust = 0.5
    ),
    legend.position = "bottom",
    legend.direction = "horizontal"
  )

# -----------------------------
# Discharge panel
# -----------------------------

discharge_plot <- plot_data %>%
  filter(
    !is.na(discharge_m3s)
  ) %>%
  ggplot(
    aes(
      x = time,
      y = discharge_m3s
    )
  ) +
  
  geom_line(
    color = "darkgreen",
    linewidth = 0.8
  ) +
  
  geom_vline(
    xintercept = frame_time,
    linetype = "dashed",
    color = "firebrick"
  ) +
  
  scale_x_datetime(
    limits = c(
      min(plot_data$time, na.rm = TRUE),
      max(plot_data$time, na.rm = TRUE)
    ),
    date_breaks = "12 hours",
    date_labels = "%b %d\n%H:%M",
    timezone = "UTC"
  ) +
  
  labs(
    title = "Observed discharge",
    subtitle = "USGS Gage 11274790",
    x = NULL,
    y = "Discharge (m³/s)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(
      size = 14
    ),
    plot.subtitle = element_text(
      size = 8
    ),
    axis.text.x = element_text(
      size = 7,
      hjust = 0.5
    )
  )

# -----------------------------
# Final composite preview
# -----------------------------

final_preview <-
  
  map_plot +
  
  (precip_plot / discharge_plot) +
  
  plot_layout(
    widths = c(3, 1)
  ) +
  
  plot_annotation(
    caption = paste(
      "Frida Contreras | GEOG 576 |",
      "Red: gauge pour point |",
      "Gray: inactive reaches |",
      "Light blue: active modeled reaches |",
      "Line width = Strahler order |",
      "Sources: [O22] Columbia ASOS,",
      "USGS Gage 11274790,",
      "DEM-derived synthetic streams"
    ),
    theme = theme(
      plot.caption = element_text(
        size = 8,
        hjust = 0
      )
    )
  )

# Display preview

final_preview

# -----------------------------
# Save static figure
# -----------------------------

dir.create(
  "figures",
  showWarnings = FALSE
)

ggsave(
  "figures/tuolumne_static_preview.png",
  final_preview,
  width = 14,
  height = 8,
  units = "in",
  dpi = 300
)