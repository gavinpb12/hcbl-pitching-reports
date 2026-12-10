# Load Libraries and Data
library(ggplot2)
library(dplyr)
library(tidyr)
library(gridExtra)
library(flextable)
library(sqldf)

## BASIC DATA CLEANING

# Clean and prepare data
load_pitch_data <- function(path) {
  data <- read.csv(path, stringsAsFactors = FALSE)

  data$Pitch.Type <- gsub("^\\d+\\s+", "", data$Pitch.Type)
  data$First.Pitch <- grepl("0-0", data$Count)
  data$Runners.On.Base. <- data$Runners.On.Base. == "Yes"
  data$Hit <- data$AB.Result %in% c("1 Single", "2 Double", "3 Triple", "4 Home Run")

  # Input correct missing value format
  data$Pitch.Type[data$Pitch.Type == ""] <- NA
  data$Pitch.Location[data$Pitch.Location == ""] <- NA

  data$Strike <- data$Pitch.Result %in% c("2 Looking Strike", "1 Swinging Strike",
                                          "3 Foul Ball", "4 In Play")
  data$SwingMiss <- data$Pitch.Result == "1 Swinging Strike"
  data$Swing <- data$Pitch.Result %in% c("1 Swinging Strike", "3 Foul Ball",
                                         "4 In Play")
  data$OutOfZone <- !(data$Pitch.Location %in% as.character(1:9))
  data$Chase <- data$Swing & data$OutOfZone

  data
}

## HELPER FUNCTIONS

# Specific Pitcher Data Filter
filter_pitcher <- function(data, pitcher_name) {
  data |> filter(Pitcher.Name == pitcher_name)
}


# Function to calculate pitcher summary statistics

calculate_pitcher_stats <- function(pitcher_data) {
  total_pitches <- nrow(pitcher_data)
  strikes <- sum(pitcher_data$Strike, na.rm = TRUE)

  # first pitch
  first_pitch_data <- pitcher_data |> filter(First.Pitch)
  first_pitch_strikes <- sum(first_pitch_data$Strike, na.rm = TRUE)

  # runners on
  runners_on_data <- pitcher_data |> filter(Runners.On.Base.)
  runners_on_strikes <- sum(runners_on_data$Strike, na.rm = TRUE)

  runners_on_first_pitch <- runners_on_data |> filter(First.Pitch)
  runners_on_first_strikes <- sum(runners_on_first_pitch$Strike, na.rm = TRUE)

  # swing and miss
  swings <- sum(pitcher_data$Swing, na.rm = TRUE)
  swing_miss <- sum(pitcher_data$SwingMiss, na.rm = TRUE)

  # chase %
  pitches_out_of_zone <- sum(pitcher_data$OutOfZone, na.rm = TRUE)
  chases <- sum(pitcher_data$Chase, na.rm = TRUE)

  data.frame(
    # name of statistic
    Statistic = c("Strike %", "First Pitch Strike %",
                  "% of Pitches Thrown With Runners On",
                  "Strike % Runners On",
                  "First Pitch Strike % Runners On",
                  "Swing & Miss %",
                  "Chase %"),
    # statistic value, ensuring correct NA inputs if no data available
    Value = c(
      if (total_pitches > 0) round(strikes / total_pitches * 100, 1) else NA,
      if (nrow(first_pitch_data) > 0) round(first_pitch_strikes / nrow(first_pitch_data) * 100, 1) else NA,
      if (total_pitches > 0) round(nrow(runners_on_data) / total_pitches * 100, 1) else NA,
      if (nrow(runners_on_data) > 0) round(runners_on_strikes / nrow(runners_on_data) * 100, 1) else NA,
      if (nrow(runners_on_first_pitch) > 0) round(runners_on_first_strikes / nrow(runners_on_first_pitch) * 100, 1) else NA,
      if (swings > 0) round(swing_miss / swings * 100, 1) else NA,
      if (pitches_out_of_zone > 0) round(chases / pitches_out_of_zone * 100, 1) else NA
    )
  )
}


# Function to calculate pitcher splits by batter handedness and pitch type

calculate_detailed_splits <- function(pitcher_data) {
  pitcher_data |>
    filter(!is.na(Pitch.Type)) |>
    group_by(Batter.Hand, Pitch.Type) |> # group data to aggregate stats
    summarise( # including all useful stats
      Pitches = n(),
      Total_Strikes = sum(Strike, na.rm = TRUE),
      Avg_Velo = round(mean(Velocity, na.rm = TRUE), 1),
      TotalSwings = sum(Swing, na.rm = TRUE),
      Misses = sum(SwingMiss, na.rm = TRUE),
      Hits = sum(Hit, na.rm = TRUE),
      PitchesOutOfZone = sum(OutOfZone, na.rm = TRUE),
      Chases = sum(Chase, na.rm = TRUE),
      .groups = "drop" # drop grouping after summarise
    ) |>
    group_by(Batter.Hand) |> # calculate percentages within each handedness group
    mutate(
      `Strike %` = round((Total_Strikes / Pitches) * 100, 0),
      `Swing & Miss %` = ifelse(TotalSwings > 0, round((Misses / TotalSwings) * 100, 0), 0),
      `Chase %` = ifelse(PitchesOutOfZone > 0, round((Chases / PitchesOutOfZone) * 100, 0), 0),
      Usage_Pct = round(Pitches / sum(Pitches) * 100, 1)
    ) |>
    ungroup() |>
    select(
      Batter.Hand, `Pitch Type` = Pitch.Type, `Usage %` = Usage_Pct, `Strike %`,
      `Avg Velo` = Avg_Velo, `Swing & Miss %`, `Chase %`, Hits
    ) |>
    arrange(Batter.Hand, desc(`Usage %`)) |>
    mutate(Batter.Hand = ifelse(Batter.Hand == "R", "vs. RH Batters", "vs. LH Batters"))
}


# Function to calculate aggregate velocity stats
calculate_velocity_stats <- function(pitcher_data) {
  sqldf("
    SELECT
      `Pitch.Type`,
      MIN(Velocity) AS Min,
      ROUND(AVG(Velocity), 2) AS Average,
      MAX(Velocity) AS Max
    FROM pitcher_data
    WHERE Velocity IS NOT NULL
    GROUP BY `Pitch.Type`
    ORDER BY `Pitch.Type`
  ")
}

# Function to create count pie charts

create_count_pie_charts <- function(pitcher_data, legend_counts = "1-0", pitch_colors) {
  count_types <- c("0-0", "0-1", "0-2", "1-0", "1-1",
                   "1-2", "2-0", "2-1", "2-2", "3-0", "3-1", "3-2")

  # calculate pitch distribution for each count type
  count_data_list <- list()
  for (count_type in count_types) {
    count_pitches <- pitcher_data |>
      filter(Count == count_type, !is.na(Pitch.Type)) |>
      count(Pitch.Type) |>
      mutate(count_type = count_type,
             percentage = round(n / sum(n) * 100, 1))

    if (nrow(count_pitches) > 0) {
      count_data_list[[count_type]] <- count_pitches
    }
  }

  if (length(count_data_list) == 0) return(NULL)

  pie_plots <- list()
  for (count_type in names(count_data_list)) {
    # create a plot for each specific count type
    count_data <- count_data_list[[count_type]]
    show_legend <- count_type %in% legend_counts

    # plot formatting
    pie_plots[[count_type]] <- ggplot(count_data, aes(x = "", y = n, fill = Pitch.Type)) +
      geom_bar(stat = "identity", width = 1) +
      coord_polar("y", start = 0) +
      scale_fill_manual(values = pitch_colors, na.value = "gray") +
      theme_void() +
      theme(legend.position = if (show_legend) "left" else "none",
            legend.text = element_text(size = 6),
            legend.title = element_text(size = 7, face = "bold"),
            plot.title = element_text(hjust = 0.5, size = 8, face = "bold")) +
      guides(fill = guide_legend(title = "Pitch Type")) +
      ggtitle(count_type)
  }

  pie_plots
}

## SUMMARY STATS TABLES AND GRAPHICS CODE

# Calculate pitch usage statistics from pitcher_data
calculate_pitch_usage <- function(pitcher_data) {
  sqldf("
    SELECT
      `Pitch.Type` AS `Pitch Type`,
      COUNT(*) AS `Count`,
      ROUND(CAST(COUNT(*) AS REAL) / (SELECT COUNT(*) FROM pitcher_data WHERE `Pitch.Type` IS NOT NULL) * 100, 1) AS `Usage %`
    FROM pitcher_data
    WHERE `Pitch.Type` IS NOT NULL
    GROUP BY `Pitch.Type`
    ORDER BY `Count` DESC
  ")
}

table_pitch_usage <- function(pitcher_data) {
  flextable(calculate_pitch_usage(pitcher_data)) |>
    # formatting
    add_header_lines(values = "Pitch Usage Summary") |>
    bold(part = "header", i = 1) |>
    fontsize(part = "header", i = 1, size = 12) |>
    bold(part = "header", i = 2) |>
    align(j = 1, align = "left", part = "all") |>
    align(j = c(2, 3), align = "center", part = "all") |>
    fontsize(part = "body", size = 10) |>
    width(width = c(2, 1, 1)) |>
    align(align = "center", part = "all")
}

# basic performance metrics for the pitcher and a summary table
table_pitcher_stats <- function(pitcher_data) {
  flextable(calculate_pitcher_stats(pitcher_data)) |>
    # formatting
    set_header_labels(Statistic = "Metric", Value = "Value (%)") |>
    add_header_lines(values = "Basic Performance Metrics") |>
    bold(part = "header", i = 1) |>
    fontsize(part = "header", i = 1, size = 12) |>
    bold(part = "header", i = 2) |>
    align(j = 1, align = "left", part = "all") |>
    align(j = 2, align = "center", part = "all") |>
    fontsize(part = "body", size = 10) |>
    width(width = c(3, 1.5)) |>
    align(align = "center", part = "all")
}


# Velocity for all Pitches
table_velocity <- function(pitcher_data) {
  flextable(calculate_velocity_stats(pitcher_data)) |>
    # formatting
    set_header_labels(Pitch.Type = "Pitch Type") |>
    add_header_lines(values = "Velocity by Pitch Type") |>
    bold(part = "header", i = 1) |>
    fontsize(part = "header", i = 1, size = 12) |>
    bold(part = "header", i = 2) |>
    colformat_double(j = "Average", digits = 1) |>
    align(j = 1, align = "left", part = "all") |>
    align(j = 2:4, align = "center", part = "all") |>
    fontsize(part = "body", size = 10) |>
    width(width = c(2, 1, 1, 1)) |>
    align(align = "center", part = "all")
}

#  Fastball Velocity Over Time Graph
plot_fastball_velocity <- function(pitcher_data) {
  # Filter for only fastballs and add a pitch number to serve as x axis
  fastball_data <- pitcher_data |>
    filter(Pitch.Type == "Fastball" & !is.na(Velocity)) |>
    mutate(PitchNumber = 1:n())

  # Plot fastball velocity over time
  ggplot(fastball_data, aes(x = PitchNumber, y = Velocity)) +

    # Plot each individual fastball
    geom_point(alpha = 0.6, color = "blue") +

    # Add a trend line to visualize velocity pattern
    geom_smooth(method = "loess", se = FALSE, color = "red", linewidth = 1.2) +

    # Labels and theme
    labs(
      subtitle = "Each Point Represents a Single Fastball, Red Line Shows the Overall Trend",
      x = "Fastball Number",
      y = "Velocity"
    ) +
    theme_minimal() +
    theme(plot.subtitle = element_text(hjust = 0.5))
}


# Performance statistics against LH and RH
table_handedness_splits <- function(pitcher_data) {
  flextable(calculate_detailed_splits(pitcher_data)) |>
    # formatting
    merge_v(j = "Batter.Hand") |>
    set_header_labels(
      Batter.Hand = "Split",
      `Pitch Type` = "Pitch"
    ) |>
    add_header_lines(values = "Pitch Performance by Batter Handedness") |>
    bold(part = "header") |>
    colformat_double(j = "Usage %", suffix = "%") |>
    colformat_double(j = "Swing & Miss %", suffix = "%") |>
    colformat_double(j = "Chase %", suffix = "%") |>
    align(j = c("Batter.Hand", "Pitch Type"), align = "left") |>
    align(j = c("Usage %", "Strike %", "Avg Velo", "Swing & Miss %", "Chase %", "Hits"), align = "center") |>
    fontsize(part = "body", size = 9) |>
    fit_to_width(max_width = 6.5) |>
    align(align = "center", part = "header")
}


# Create strike zone heat maps by pitch type

create_zone_heatmap <- function(pitcher_data, pitch_type_name) {
  location_data <- pitcher_data |>
    filter(!is.na(Pitch.Location), Pitch.Type == pitch_type_name) |>
    mutate(Zone = as.numeric(Pitch.Location)) |>
    filter(Zone %in% 1:9) |>
    count(Zone) |>
    complete(Zone = 1:9, fill = list(n = 0))

  # Create a data frame for the 3x3 grid positioning
  zone_positions <- data.frame(
    Zone = 1:9,
    x = c(1, 2, 3, 1, 2, 3, 1, 2, 3),
    y = c(3, 3, 3, 2, 2, 2, 1, 1, 1)
  )

  # Merge the location data with positions
  heatmap_data <- merge(location_data, zone_positions, by = "Zone")

  # Create the heat map
  ggplot(heatmap_data, aes(x = x, y = y, fill = n)) +
    geom_tile(color = "black", linewidth = 0.3) +
    geom_text(aes(label = Zone), color = "black", size = 2) +
    scale_fill_gradientn(colors = c("yellow", "orange", "red"),
                         values = scales::rescale(c(0, 0.5, 1)),
                         name = "Pitch Count") +
    labs(title = pitch_type_name) +
    theme_void() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 10, face = "bold"),
      legend.position = "right",
      legend.text = element_text(size = 7),
      legend.title = element_text(size = 8)
    ) +
    coord_fixed(ratio = 1)
}

plot_zone_heatmaps <- function(pitcher_data) {
  # Get pitch types
  pitch_types <- unique(
    pitcher_data$Pitch.Type[!is.na(pitcher_data$Pitch.Type) & !(pitcher_data$OutOfZone)])

  # Create heat maps for each pitch type
  heatmap_plots <- lapply(pitch_types, function(pt) create_zone_heatmap(pitcher_data, pt))
  grid.arrange(grobs = heatmap_plots, ncol = length(pitch_types))
}


# Pitch Usage Across Different Counts Using Pie Charts
plot_count_pies <- function(pitcher_data, legend_counts = "0-0") {
  # Assign colors to each pitch type
  pitch_colors <- c("Fastball" = "blue",
                    "Curveball" = "red",
                    "Slider" = "green",
                    "Change Up" = "yellow")

  # Create pie charts for each count
  plots <- create_count_pie_charts(pitcher_data, legend_counts = legend_counts,
                                   pitch_colors = pitch_colors)
  grid.arrange(grobs = plots, ncol = 3)
}


## Opponent Success Metrics - Log of Every Hit Allowed

# Select columns
calculate_hits_log <- function(pitcher_data) {
  sqldf("
    SELECT
      `AB.Result` AS `Hit Type`,
      `Pitch.Type` AS `Pitch`,
      Velocity AS `Velo`,
      `Pitch.Location` AS `Pitch Location`,
      Count,
      `Batter.Hand` AS `Batter Hand`,
      CASE
        WHEN `Runners.On.Base.` = 1 THEN 'Yes'
        ELSE 'No'
      END AS `Runners on Base`,
      Outs
    FROM pitcher_data
    WHERE Hit = 1
  ")
}

table_hits_log <- function(pitcher_data) {
  set_flextable_defaults(na_str = "NA")
  # Reset the default NA string to avoid affecting other tables in the document
  on.exit(set_flextable_defaults(na_str = ""))

  flextable(calculate_hits_log(pitcher_data)) |>
    # formatting
    add_header_lines(values = "Log of Every Hit Allowed") |>
    bold(part = "header") |>
    align(j = c("Hit Type", "Pitch", "Batter Hand", "Runners on Base", "Outs"),
          align = "left") |>
    align(j = c("Velo", "Pitch Location", "Count"), align = "center") |>
    fontsize(part = "body", size = 9) |>
    width(width = c(1.2, 1, 0.5, 1, 0.5, 1, 1.2, 0.4)) |>
    fit_to_width(max_width = 6.5) |>
    align(align = "center", part = "all")
}
