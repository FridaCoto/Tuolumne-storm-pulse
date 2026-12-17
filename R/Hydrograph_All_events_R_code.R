# ================================================================
# Tuolumne River Watershed
# All Precipitation-Event Discharge Responses
# Exact Five Events from the First Hydrograph Highlighted
# ================================================================

# install.packages("tidyverse")
# install.packages("lubridate")
# install.packages("patchwork")
# install.packages("zoo")
# install.packages("scales")

library(tidyverse)
library(lubridate)
library(patchwork)
library(zoo)
library(scales)
# ----------------------------------------------------------------
# 1. File locations
# ----------------------------------------------------------------

data_dir <- "C:/Columbia_station_Tuolumne"

histogram_dir <- file.path(
  data_dir,
  "Histogram"
)

output_dir <- file.path(
  data_dir,
  "HYdrograph_2"
)

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

discharge_file <- file.path(
  data_dir,
  "Tuolumne_discharge_continuous_15_min.csv"
)

precip_file <- file.path(
  data_dir,
  "Precip_hourly_Columbia.csv"
)

event_results_file <- file.path(
  histogram_dir,
  "Tuolumne_All_Precipitation_Event_Runoff_Ratios.csv"
)

summary_file <- file.path(
  histogram_dir,
  "Tuolumne_Runoff_Ratio_Summary.csv"
)

fixed_events_file <- file.path(
  data_dir,
  "Tuolumne_fixed_hydrograph_events.csv"
)

watershed_name <- "Tuolumne River"
usgs_id <- "11274790"
common_window_hours <- 168

# ----------------------------------------------------------------
# 2. Confirm files exist
# ----------------------------------------------------------------

if (!file.exists(discharge_file)) {
  stop("Discharge file not found: ", discharge_file)
}

if (!file.exists(precip_file)) {
  stop("Precipitation file not found: ", precip_file)
}

if (!file.exists(event_results_file)) {
  stop(
    "Event-results file not found: ",
    event_results_file
  )
}

if (!file.exists(summary_file)) {
  stop(
    "Summary file not found: ",
    summary_file
  )
}

if (!file.exists(fixed_events_file)) {
  stop(
    "Fixed hydrograph event file not found: ",
    fixed_events_file
  )
}

# ----------------------------------------------------------------
# 3. Correct UTC parser
# ----------------------------------------------------------------

parse_utc <- function(x) {
  
  x <- trimws(as.character(x))
  
  # Remove UTC or GMT suffix.
  x <- sub(
    "\\s+(UTC|GMT)$",
    "",
    x,
    ignore.case = TRUE
  )
  
  # Replace T separators.
  x <- gsub(
    "T",
    " ",
    x,
    fixed = TRUE
  )
  
  # Initialize output as UTC time.
  parsed_time <- rep(
    as.POSIXct(
      NA,
      origin = "1970-01-01",
      tz = "UTC"
    ),
    length(x)
  )
  
  # Parse YYYY-MM-DD HH:MM:SS
  parsed_seconds <- suppressWarnings(
    as.POSIXct(
      strptime(
        x,
        format = "%Y-%m-%d %H:%M:%S",
        tz = "UTC"
      )
    )
  )
  
  has_seconds <- !is.na(parsed_seconds)
  parsed_time[has_seconds] <- parsed_seconds[has_seconds]
  
  # Parse YYYY-MM-DD HH:MM
  needs_minutes <- is.na(parsed_time)
  
  if (any(needs_minutes)) {
    
    parsed_minutes <- suppressWarnings(
      as.POSIXct(
        strptime(
          x[needs_minutes],
          format = "%Y-%m-%d %H:%M",
          tz = "UTC"
        )
      )
    )
    
    parsed_time[needs_minutes] <- parsed_minutes
  }
  
  # Fallback for other date formats.
  needs_fallback <- is.na(parsed_time)
  
  if (any(needs_fallback)) {
    
    parsed_fallback <- suppressWarnings(
      parse_date_time(
        x[needs_fallback],
        orders = c(
          "ymd HMS",
          "ymd HM",
          "ymd",
          "mdy HMS",
          "mdy HM",
          "mdy",
          "dmy HMS",
          "dmy HM",
          "dmy"
        ),
        tz = "UTC",
        quiet = TRUE
      )
    )
    
    parsed_time[needs_fallback] <- parsed_fallback
  }
  
  parsed_time
}

read_numeric <- function(x) {
  parse_number(
    as.character(x),
    na = c("", "NA", "NaN", "--", "-999")
  )
}

# ----------------------------------------------------------------
# 4. Read discharge data
# ----------------------------------------------------------------

discharge_raw <- read_csv(
  discharge_file,
  show_col_types = FALSE,
  name_repair = "unique"
)

discharge <- discharge_raw %>%
  transmute(
    datetime = parse_utc(Date),
    discharge = read_numeric(discharge)
  ) %>%
  filter(
    !is.na(datetime),
    is.finite(discharge),
    discharge >= 0
  ) %>%
  group_by(datetime) %>%
  summarise(
    discharge = mean(discharge),
    .groups = "drop"
  ) %>%
  arrange(datetime)

# ----------------------------------------------------------------
# 5. Read precipitation data
# ----------------------------------------------------------------

precip_raw <- read_csv(
  precip_file,
  show_col_types = FALSE,
  name_repair = "unique"
)

precip <- precip_raw %>%
  transmute(
    datetime = parse_utc(Date),
    precipitation = read_numeric(Precipitation_In)
  ) %>%
  filter(
    !is.na(datetime),
    is.finite(precipitation),
    precipitation >= 0
  ) %>%
  group_by(datetime) %>%
  summarise(
    precipitation = sum(precipitation),
    .groups = "drop"
  ) %>%
  arrange(datetime)

# ----------------------------------------------------------------
# 6. Read event-level histogram results
# ----------------------------------------------------------------

event_results <- read_csv(
  event_results_file,
  show_col_types = FALSE
) %>%
  mutate(
    event = as.character(event),
    storm_start = parse_utc(storm_start_utc),
    runoff_ratio_percent = read_numeric(
      runoff_ratio_percent
    ),
    lag_hours = read_numeric(lag_hours)
  )

event_results_start <- min(
  event_results$storm_start,
  na.rm = TRUE
)

event_results_end <- max(
  event_results$storm_start,
  na.rm = TRUE
)

message(
  "Event-results file being used: ",
  event_results_file
)

message(
  "Event-results date range: ",
  format(event_results_start, "%Y-%m-%d"),
  " to ",
  format(event_results_end, "%Y-%m-%d")
)

if (
  event_results_start <
  ymd_hms(
    "2009-01-01 00:00:00",
    tz = "UTC"
  )
) {
  stop(
    "The event-results CSV contains dates before 2009. ",
    "Check the CSV in the Histogram folder."
  )
}

# Use the same 0–100% runoff-ratio events as the histogram.
valid_results <- event_results %>%
  filter(
    is.finite(lag_hours),
    is.finite(runoff_ratio_percent),
    runoff_ratio_percent >= 0,
    runoff_ratio_percent <= 100
  )

# ----------------------------------------------------------------
# 7. Read exact five events from first hydrograph
# ----------------------------------------------------------------

fixed_events <- read_csv(
  fixed_events_file,
  show_col_types = FALSE
) %>%
  mutate(
    hydrograph_event = as.character(event),
    storm_start = parse_utc(storm_start)
  ) %>%
  select(
    hydrograph_event,
    storm_start
  )

if (nrow(fixed_events) != 5) {
  stop(
    "The fixed hydrograph event file must contain exactly five events."
  )
}

# ----------------------------------------------------------------
# 8. Read histogram summary values
# ----------------------------------------------------------------

histogram_summary <- read_csv(
  summary_file,
  show_col_types = FALSE
)

events_analyzed <- histogram_summary$
  precipitation_events_analyzed[1]

mean_lag_hours <- histogram_summary$
  mean_lag_hours[1]

mean_runoff_ratio_percent <- histogram_summary$
  mean_runoff_ratio_percent[1]

analysis_start <- min(
  precip$datetime,
  na.rm = TRUE
)

analysis_end <- max(
  precip$datetime,
  na.rm = TRUE
)

# ----------------------------------------------------------------
# 9. Create faint discharge responses for all events
# ----------------------------------------------------------------

all_discharge_plot_data <- map_dfr(
  seq_len(nrow(valid_results)),
  function(i) {
    
    event_info <- valid_results[i, ]
    
    event_start <- event_info$storm_start
    event_end <- event_start +
      hours(common_window_hours)
    
    discharge %>%
      filter(
        datetime >= event_start,
        datetime <= event_end
      ) %>%
      arrange(datetime) %>%
      transmute(
        event = event_info$event,
        hydrograph_event = NA_character_,
        elapsed_hours = as.numeric(
          difftime(
            datetime,
            event_start,
            units = "hours"
          )
        ),
        discharge = discharge
      ) %>%
      mutate(
        discharge_smooth = rollapply(
          discharge,
          width = 13,
          FUN = mean,
          fill = NA_real_,
          partial = TRUE,
          align = "center"
        ),
        largest_five = FALSE
      )
  }
)

# ----------------------------------------------------------------
# 10. Create highlighted discharge responses for exact five events
# ----------------------------------------------------------------

highlight_discharge_plot_data <- map_dfr(
  seq_len(nrow(fixed_events)),
  function(i) {
    
    event_start <- fixed_events$storm_start[i]
    event_end <- event_start +
      hours(common_window_hours)
    
    event_label <- fixed_events$hydrograph_event[i]
    
    discharge %>%
      filter(
        datetime >= event_start,
        datetime <= event_end
      ) %>%
      arrange(datetime) %>%
      transmute(
        event = event_label,
        hydrograph_event = event_label,
        elapsed_hours = as.numeric(
          difftime(
            datetime,
            event_start,
            units = "hours"
          )
        ),
        discharge = discharge
      ) %>%
      mutate(
        discharge_smooth = rollapply(
          discharge,
          width = 13,
          FUN = mean,
          fill = NA_real_,
          partial = TRUE,
          align = "center"
        ),
        largest_five = TRUE
      )
  }
)

discharge_plot_data <- bind_rows(
  all_discharge_plot_data,
  highlight_discharge_plot_data
)

# ----------------------------------------------------------------
# 11. Create faint precipitation responses for all events
# ----------------------------------------------------------------

all_precip_plot_data <- map_dfr(
  seq_len(nrow(valid_results)),
  function(i) {
    
    event_info <- valid_results[i, ]
    
    event_start <- event_info$storm_start
    event_end <- event_start +
      hours(common_window_hours)
    
    precip %>%
      filter(
        datetime >= event_start,
        datetime <= event_end
      ) %>%
      arrange(datetime) %>%
      transmute(
        event = event_info$event,
        hydrograph_event = NA_character_,
        elapsed_hours = as.numeric(
          difftime(
            datetime,
            event_start,
            units = "hours"
          )
        ),
        precipitation = precipitation
      ) %>%
      mutate(
        largest_five = FALSE
      )
  }
)

# ----------------------------------------------------------------
# 12. Create highlighted precipitation responses for exact five events
# ----------------------------------------------------------------

highlight_precip_plot_data <- map_dfr(
  seq_len(nrow(fixed_events)),
  function(i) {
    
    event_start <- fixed_events$storm_start[i]
    event_end <- event_start +
      hours(common_window_hours)
    
    event_label <- fixed_events$hydrograph_event[i]
    
    precip %>%
      filter(
        datetime >= event_start,
        datetime <= event_end
      ) %>%
      arrange(datetime) %>%
      transmute(
        event = event_label,
        hydrograph_event = event_label,
        elapsed_hours = as.numeric(
          difftime(
            datetime,
            event_start,
            units = "hours"
          )
        ),
        precipitation = precipitation
      ) %>%
      mutate(
        largest_five = TRUE
      )
  }
)

precip_plot_data <- bind_rows(
  all_precip_plot_data,
  highlight_precip_plot_data
)

# ----------------------------------------------------------------
# 13. Plot settings
# ----------------------------------------------------------------

top_five_colors <- c(
  "Event 1" = "#D95F7A",
  "Event 2" = "#A58A00",
  "Event 3" = "#00A65A",
  "Event 4" = "#00A6C7",
  "Event 5" = "#A66DD4"
)

x_breaks <- seq(
  0,
  common_window_hours,
  by = 12
)

# ----------------------------------------------------------------
# 14. Header
# ----------------------------------------------------------------

header_plot <- ggplot() +
  annotate(
    "text",
    x = 0,
    y = 0.94,
    label = "Precipitation and Discharge Response",
    hjust = 0,
    size = 7,
    fontface = "bold",
    color = "#174A75"
  ) +
  annotate(
    "text",
    x = 0,
    y = 0.70,
    label = watershed_name,
    hjust = 0,
    size = 4.5,
    color = "grey30"
  ) +
  annotate(
    "text",
    x = 0,
    y = 0.49,
    label = paste0(
      "USGS station: ",
      usgs_id,
      " | Analysis period: ",
      format(analysis_start, "%d %B %Y"),
      " – ",
      format(analysis_end, "%d %B %Y"),
      " UTC"
    ),
    hjust = 0,
    size = 3.5,
    color = "grey35"
  ) +
  annotate(
    "text",
    x = 0,
    y = 0.27,
    label = paste0(
      "All analyzed precipitation events | ",
      "Separated by at least 24 rain-free hours | ",
      "Common window: 0–",
      common_window_hours,
      " hours"
    ),
    hjust = 0,
    size = 3.5,
    color = "grey35"
  ) +
  annotate(
    "text",
    x = 0.45,
    y = 0.03,
    label = "EVENTS ANALYZED",
    hjust = 0.5,
    size = 3.2,
    fontface = "bold",
    color = "grey45"
  ) +
  annotate(
    "text",
    x = 0.45,
    y = -0.18,
    label = comma(events_analyzed),
    hjust = 0.5,
    size = 6,
    fontface = "bold",
    color = "#174A75"
  ) +
  annotate(
    "text",
    x = 1.55,
    y = 0.03,
    label = "MEAN LAG TIME",
    hjust = 0.5,
    size = 3.2,
    fontface = "bold",
    color = "grey45"
  ) +
  annotate(
    "text",
    x = 1.55,
    y = -0.18,
    label = paste0(
      round(mean_lag_hours, 1),
      " hours"
    ),
    hjust = 0.5,
    size = 6,
    fontface = "bold",
    color = "#174A75"
  ) +
  annotate(
    "text",
    x = 2.75,
    y = 0.03,
    label = "MEAN RUNOFF COEFFICIENT",
    hjust = 0.5,
    size = 3.2,
    fontface = "bold",
    color = "grey45"
  ) +
  annotate(
    "text",
    x = 2.75,
    y = -0.18,
    label = paste0(
      round(mean_runoff_ratio_percent, 1),
      "%"
    ),
    hjust = 0.5,
    size = 6,
    fontface = "bold",
    color = "#174A75"
  ) +
  xlim(0, 3.2) +
  ylim(-0.3, 1) +
  theme_void() +
  theme(
    plot.margin = margin(
      10,
      20,
      0,
      20
    )
  )

# ----------------------------------------------------------------
# 15. Discharge panel
# ----------------------------------------------------------------

p_discharge <- ggplot() +
  geom_line(
    data = discharge_plot_data %>%
      filter(!largest_five),
    aes(
      x = elapsed_hours,
      y = discharge_smooth,
      group = event
    ),
    color = "#88AFC7",
    alpha = 0.15,
    linewidth = 0.16,
    na.rm = TRUE
  ) +
  geom_line(
    data = discharge_plot_data %>%
      filter(largest_five),
    aes(
      x = elapsed_hours,
      y = discharge_smooth,
      color = hydrograph_event,
      group = event
    ),
    linewidth = 0.85,
    na.rm = TRUE
  ) +
  scale_color_manual(
    values = top_five_colors,
    name = "Five events from first hydrograph"
  ) +
  scale_x_continuous(
    limits = c(0, common_window_hours),
    breaks = x_breaks,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    name = "Discharge (ft³/s)",
    labels = comma
  ) +
  theme_minimal(
    base_size = 12
  ) +
  theme(
    axis.title.x = element_blank(),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      color = "grey85"
    ),
    legend.position = "top",
    legend.direction = "horizontal",
    legend.justification = "left",
    plot.margin = margin(
      0,
      20,
      0,
      20
    )
  )

# ----------------------------------------------------------------
# 16. Precipitation panel
# ----------------------------------------------------------------

p_precip <- ggplot() +
  geom_segment(
    data = precip_plot_data,
    aes(
      x = elapsed_hours,
      xend = elapsed_hours,
      y = 0,
      yend = -precipitation
    ),
    color = "#78A2BA",
    alpha = 0.14,
    linewidth = 0.16,
    na.rm = TRUE
  ) +
  geom_segment(
    data = precip_plot_data %>%
      filter(largest_five),
    aes(
      x = elapsed_hours,
      xend = elapsed_hours,
      y = 0,
      yend = -precipitation,
      color = hydrograph_event
    ),
    linewidth = 0.5,
    alpha = 0.75,
    na.rm = TRUE
  ) +
  scale_color_manual(
    values = top_five_colors,
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(0, common_window_hours),
    breaks = x_breaks,
    expand = c(0, 0),
    name = "Elapsed time since storm start (hours)"
  ) +
  scale_y_continuous(
    name = "Hourly precipitation (in)",
    labels = function(x) {
      number(
        abs(x),
        accuracy = 0.1
      )
    }
  ) +
  theme_minimal(
    base_size = 12
  ) +
  theme(
    axis.title.x = element_text(
      face = "bold",
      color = "#174A75"
    ),
    axis.title.y = element_text(
      face = "bold",
      color = "#174A75"
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      color = "grey85"
    ),
    plot.margin = margin(
      0,
      20,
      10,
      20
    )
  )

# ----------------------------------------------------------------
# 17. Combine and export
# ----------------------------------------------------------------

final_plot <- (
  header_plot /
    p_discharge /
    p_precip
) +
  plot_layout(
    heights = c(
      1.35,
      3.8,
      1.15
    )
  ) &
  theme(
    legend.position = "top"
  )

print(final_plot)

output_file <- file.path(
  output_dir,
  "Tuolumne_All_Event_Discharge_Response_Hydrograph.pdf"
)

ggsave(
  filename = output_file,
  plot = final_plot,
  width = 14,
  height = 10,
  units = "in",
  device = cairo_pdf,
  bg = "white"
)

# ----------------------------------------------------------------
# 18. Save supporting event data
# ----------------------------------------------------------------

event_summary_file <- file.path(
  output_dir,
  "Tuolumne_All_Event_Discharge_Response_Summary.csv"
)

valid_results %>%
  mutate(
    storm_start_utc = format(
      storm_start,
      "%Y-%m-%d %H:%M UTC"
    ),
    peak_discharge_time_utc = format(
      peak_discharge_time,
      "%Y-%m-%d %H:%M UTC"
    )
  ) %>%
  select(
    event,
    storm_start_utc,
    peak_discharge_time_utc,
    total_precip_in,
    peak_discharge_cfs,
    lag_hours,
    runoff_ratio_percent
  ) %>%
  write_csv(event_summary_file)

message(
  "Hydrograph saved to: ",
  output_file
)

message(
  "Event summary saved to: ",
  event_summary_file
)