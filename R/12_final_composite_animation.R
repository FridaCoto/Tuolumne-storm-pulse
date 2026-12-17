library(sf)
library(readr)
library(dplyr)
library(ggplot2)
library(patchwork)
library(gifski)
library(scales)

storm_forcing <- read_csv(
  "data/storm_forcing_168h_extended_discharge.csv",
  show_col_types = FALSE
) %>%
  mutate(
    time = as.POSIXct(time, tz = "UTC")
  )

# Confirm required objects exist
stopifnot(
  exists("frames_sf"),
  exists("storm_forcing"),
  exists("streams_anim")
)

# Read the pour point
pour_point <- st_read(
  "data/Tuolumne_project.gdb",
  layer = "pour_point",
  quiet = TRUE
)

# Use the complete 168-hour window
plot_data <- storm_forcing %>%
  filter(hour_since_storm <= 52)

frame_hours_final <- sort(
  unique(frames_sf$frame_hour)
)

# Create folder for temporary PNG frames
dir.create(
  "outputs/composite_frames",
  showWarnings = FALSE,
  recursive = TRUE
)

png_files <- character(
  length(frame_hours_final)
)

for (i in seq_along(frame_hours_final)) {
  
  h <- frame_hours_final[i]
  
  frame_data <- frames_sf %>%
    filter(frame_hour == h)
  
  inactive_data <- frame_data %>%
    filter(
      !precipitation_active,
      !discharge_active
    )
  
  precipitation_data <- frame_data %>%
    filter(
      precipitation_active,
      !discharge_active
    )
  
  discharge_data <- frame_data %>%
    filter(discharge_active)
  
  active_count <- frame_data %>%
    summarise(
      n_active = sum(
        precipitation_active |
          discharge_active
      )
    ) %>%
    pull(n_active)
  
  frame_time <- min(
    plot_data$time,
    na.rm = TRUE
  ) + h * 3600
  
  # Map panel
  map_plot <- ggplot() +
    
    geom_sf(
      data = inactive_data,
      aes(linewidth = strahler_order),
      color = "grey82"
    ) +
    
    geom_sf(
      data = precipitation_data,
      aes(linewidth = strahler_order),
      color = "#6baed6"
    ) +
    
    geom_sf(
      data = discharge_data,
      aes(linewidth = strahler_order),
      color = "#08306b"
    ) +
    
    scale_linewidth_continuous(
      range = c(0.12, 0.8),
      guide = "none"
    ) +
    
    geom_sf(
      data = pour_point,
      color = "red",
      fill = "red",
      size = 2.5,
      inherit.aes = FALSE
    ) +
    
    theme_void() +
    
    labs(
      title = "Tuolumne River",
      subtitle = paste0(
        "Modeled storm pulse: ",
        h,
        " hours since storm start (",
        format(
          frame_time,
          "%b %d, %Y %H:%M UTC"
        ),
        ")\n",
        comma(active_count),
        " of ",
        comma(nrow(streams_anim)),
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
      ),
      plot.margin = margin(
        10, 10, 10, 10
      )
    )
  
  # Precipitation panel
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
      limits = range(plot_data$time, na.rm = TRUE),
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
      plot.title = element_text(size = 14),
      plot.subtitle = element_text(size = 9),
      legend.position = "bottom",
      legend.direction = "horizontal",
      axis.text.x = element_text(size = 7),
      plot.margin = margin(
        5, 5, 5, 5
      )
    )
  
  # Discharge panel
  discharge_plot <- plot_data %>%
    filter(!is.na(discharge_m3s)) %>%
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
      limits = range(plot_data$time, na.rm = TRUE),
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
      plot.title = element_text(size = 14),
      plot.subtitle = element_text(size = 9),
      axis.text.x = element_text(size = 7),
      plot.margin = margin(
        5, 5, 5, 5
      )
    )
  
  # Assemble the complete figure
  final_frame <-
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
        "Light blue: precipitation pulse |",
        "Dark blue: discharge-routing pulse |",
        "Line width = Strahler order |" ,
        "Sources: [O22] Columbia ASOS,",
        "USGS Gage 11274790,",
        "DEM-derived synthetic streams"
      ),
      theme = theme(
        plot.caption = element_text(
          size = 7,
          hjust = 0
        )
      )
    )
  
  png_files[i] <- file.path(
    "outputs/composite_frames",
    sprintf(
      "frame_%03d.png",
      i
    )
  )
  
  ggsave(
    filename = png_files[i],
    plot = final_frame,
    width = 14,
    height = 8,
    units = "in",
    dpi = 120,
    limitsize = FALSE
  )
  
  message(
    "Created frame ",
    i,
    " of ",
    length(frame_hours_final)
  )
}

# Create the final animated GIF
gifski(
  png_files,
  gif_file = "outputs/tuolumne_final_composite_animation.gif",
  width = 1800,
  height = 900,
  delay = 0.5,
  loop = TRUE
)