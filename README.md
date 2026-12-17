# Storm Pulse Through the Tuolumne River Watershed

Author: Frida Contreras  
Course: GEOG 576  
Department of Geography, San Diego State University  
Date: December 17, 2026

## Project overview

This project analyzes a complete precipitation event in the Tuolumne River watershed and visualizes the movement of a modeled storm pulse through a synthetic stream network.

The analysis combines:

- hourly precipitation;
- observed USGS discharge;
- synthetic stream reaches;
- reach length;
- slope;
- Strahler stream order;
- length-based travel-time routing.

The final animation synchronizes the modeled network response with hourly precipitation bars and the observed discharge hydrograph.

## Main outputs

- Quarto report: `report/tuolumne_storm_pulse_report.qmd`
- Static visualization: `figures/tuolumne_static_preview.png`
- Final animation: `outputs/tuolumne_final_composite_animation.gif`

## Main scripts

- `01_select_event.R` — selects the precipitation event for analysis.
- `02_prepare_event.R` — prepares and cleans the selected event data.
- `03_prepare_network.R` — prepares the synthetic stream network and network attributes.
- `04_effective_precipitation.R` — calculates effective precipitation using the runoff coefficient.
- `05_calculate_travel_time.R` — calculates reach-level travel times.
- `06_cumulative_travel_time.R` — routes cumulative travel time through the network.
- `07_route_storm_response.R` — prepares the modeled storm-response data.
- `08_create_animation_frames.R` — creates time-specific animation frames.
- `09_visualization_preview.R` — creates the final static visualization.
- `10_map_animation_prototype.R` — tests map-animation timing and rendering.
- `11_final_two_pulse_animation.R` — creates the final map animation.
- `12_final_composite_animation.R` — combines the map, precipitation bars, and discharge hydrograph.
- `Hydrograph_All_events_R_code.R` — reads and cleans the 15-minute discharge record, reads hourly precipitation, compares candidate events, and highlights the five selected events.

The event-exploration script uses the original local data directory from the analysis computer and is included to document the event-selection process. The final routing and visualization scripts use project-relative data paths.

## Reproducibility

The project uses RStudio, R, ArcGIS Pro, and Quarto. Relative file paths are used throughout the project.

To reproduce the analysis:

1. Open the project in RStudio.
2. Set the working directory to the project root.
3. Run the numbered R scripts in sequence.
4. Render the Quarto report.

## Data sources

- `[O22] Columbia ASOS` hourly precipitation observations.
- USGS Gage 11274790 observed discharge.
- DEM-derived synthetic stream network prepared in ArcGIS Pro.

## Important assumptions

The model uses a basin-wide runoff coefficient and a slope-based velocity estimate. It is a simplified one-dimensional routing model and does not simulate storage, attenuation, backwater effects, or spatially varying runoff processes.

## License and attribution

This project was created for GEOG 576 at San Diego State University.