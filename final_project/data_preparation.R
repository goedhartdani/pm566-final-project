# Run this line once to install the package
install.packages("jsonlite")

# Load the package
library(jsonlite)

# Download the 2023 Women's World Cup match list
matches_url <- paste0(
  "https://raw.githubusercontent.com/",
  "statsbomb/open-data/master/data/matches/72/107.json"
)

matches <- fromJSON(matches_url, flatten = TRUE)

# Check the number of matches
nrow(matches)

# Open the match list
View(matches)

# Download shot events from each match
shot_list <- lapply(seq_len(nrow(matches)), function(i) {
  
  match_id <- matches$match_id[i]
  
  message("Downloading match ", i, " of ", nrow(matches))
  
  events_url <- paste0(
    "https://raw.githubusercontent.com/",
    "statsbomb/open-data/master/data/events/",
    match_id,
    ".json"
  )
  
  events <- fromJSON(events_url, flatten = TRUE)
  
  # Keep only shots
  match_shots <- events[
    !is.na(events$type.name) & events$type.name == "Shot",
  ]
  
  # Keep the variables needed for our analysis
  data.frame(
    event_id = match_shots$id,
    match_id = match_id,
    player = match_shots$player.name,
    team = match_shots$team.name,
    minute = match_shots$minute,
    period = match_shots$period,
    x = vapply(
      match_shots$location,
      function(z) as.numeric(z[1]),
      numeric(1)
    ),
    y = vapply(
      match_shots$location,
      function(z) as.numeric(z[2]),
      numeric(1)
    ),
    outcome = match_shots$shot.outcome.name,
    body_part = match_shots$shot.body_part.name,
    shot_type = match_shots$shot.type.name
  )
})

# Combine shots from all matches into one table
shots_raw <- do.call(rbind, shot_list)

# Check the total number of shots
nrow(shots_raw)

# Check that all 64 matches are represented
length(unique(shots_raw$match_id))

# Open the shot data
View(shots_raw)

# Check for duplicate shot events
sum(duplicated(shots_raw$event_id))

# Check for missing values in key variables
colSums(is.na(shots_raw[
  c("event_id", "period", "x", "y", "outcome", "shot_type")
]))

# Keep shots from regulation time and extra time,
# excluding penalty kicks
keep_shot <- with(
  shots_raw,
  !is.na(period) &
    period %in% 1:4 &
    !is.na(shot_type) &
    shot_type != "Penalty"
)

shots <- shots_raw[keep_shot, ]

# Create scoring indicator: 1 = goal, 0 = other outcome
shots$goal <- ifelse(shots$outcome == "Goal", 1L, 0L)

# Show how many shots were retained and excluded
data.frame(
  Category = c(
    "All downloaded shots",
    "Penalties and shootouts excluded",
    "Shots retained for analysis"
  ),
  Shots = c(
    nrow(shots_raw),
    nrow(shots_raw) - nrow(shots),
    nrow(shots)
  )
)

# Check the remaining shot outcomes
table(shots$outcome, useNA = "ifany")


# Check the range of shot locations
range(shots$x)
range(shots$y)

# Flag locations outside the standardized pitch
shots$outside_pitch <- with(
  shots,
  x < 0 | x > 120 | y < 0 | y > 80
)

table(shots$outside_pitch)

# Distance to the center of the goal (120, 40)
shots$distance <- with(
  shots,
  sqrt((120 - x)^2 + (40 - y)^2)
)

# Angle between the two goalposts, in degrees
shots$angle_deg <- with(
  shots,
  atan2(
    8 * abs(120 - x),
    (120 - x)^2 + (36 - y) * (44 - y)
  ) * 180 / pi
)

# Group shots by body part
shots$body_group <- ifelse(
  shots$body_part %in% c("Left Foot", "Right Foot"),
  "Foot",
  ifelse(shots$body_part == "Head", "Header", "Other")
)

# Check the calculated variables
summary(shots[c("distance", "angle_deg")])

# Check body-part groups
table(shots$body_group, useNA = "ifany")




# Inspect the shot outside the pitch
shots[
  shots$outside_pitch,
  c(
    "event_id", "match_id", "player", "team",
    "minute", "x", "y", "outcome",
    "distance", "angle_deg"
  )
]

# Inspect the shot with the largest shooting angle
shots[
  which.max(shots$angle_deg),
  c(
    "player", "team", "x", "y", "outcome",
    "distance", "angle_deg"
  )
]


# Preserve the record excluded for an out-of-bounds location
shots_excluded_location <- shots[shots$outside_pitch, ]

# Keep locations within the standardized pitch
shots <- shots[!shots$outside_pitch, ]

# Summarize the final analysis sample
data.frame(
  Shots = nrow(shots),
  Goals = sum(shots$goal),
  Scoring_percentage = round(100 * mean(shots$goal), 2)
)






# Install once
install.packages("ggplot2")

library(ggplot2)

# Create readable outcome labels
shots$result <- factor(
  ifelse(shots$goal == 1, "Goal", "No goal"),
  levels = c("No goal", "Goal")
)

# Compare shot distances by outcome
ggplot(shots, aes(x = result, y = distance, fill = result)) +
  geom_boxplot(width = 0.5, outlier.alpha = 0.3) +
  scale_fill_manual(
    values = c("No goal" = "#64748B", "Goal" = "#008577")
  ) +
  labs(
    title = "Shot distance by scoring outcome",
    subtitle = "2023 FIFA Women's World Cup",
    x = NULL,
    y = "Distance to goal center (StatsBomb coordinate units)",
    caption = paste(
      "Source: StatsBomb.",
      "Excludes penalties, shootouts, and one out-of-bounds location."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  )


# Group shots into distance intervals
shots$distance_group <- cut(
  shots$distance,
  breaks = c(0, 6, 12, 18, 24, Inf),
  labels = c("0–6", "6–12", "12–18", "18–24", "Over 24"),
  right = TRUE,
  include.lowest = TRUE
)

# Count shots and goals within each group
distance_summary <- data.frame(
  Distance_group = levels(shots$distance_group),
  Shots = as.integer(table(shots$distance_group)),
  Goals = as.integer(
    tapply(shots$goal, shots$distance_group, sum)
  )
)

# Calculate scoring percentages
distance_summary$Scoring_percentage <- round(
  100 * distance_summary$Goals / distance_summary$Shots,
  2
)

distance_summary

# Group shots into distance intervals
shots$distance_group <- cut(
  shots$distance,
  breaks = c(0, 6, 12, 18, 24, Inf),
  labels = c("0–6", "6–12", "12–18", "18–24", "Over 24"),
  right = TRUE,
  include.lowest = TRUE
)

# Count shots and goals within each group
distance_summary <- data.frame(
  Distance_group = levels(shots$distance_group),
  Shots = as.integer(table(shots$distance_group)),
  Goals = as.integer(
    tapply(shots$goal, shots$distance_group, sum)
  )
)

# Calculate scoring percentages
distance_summary$Scoring_percentage <- round(
  100 * distance_summary$Goals / distance_summary$Shots,
  2
)

distance_summary

# Preserve the distance groups in their intended order
distance_summary$Distance_group <- factor(
  distance_summary$Distance_group,
  levels = c("0–6", "6–12", "12–18", "18–24", "Over 24")
)

# Plot scoring percentage by distance group
ggplot(
  distance_summary,
  aes(x = Distance_group, y = Scoring_percentage)
) +
  geom_col(fill = "#008577", width = 0.65) +
  geom_text(
    aes(
      label = sprintf(
        "%.1f%%\n(%d shots)",
        Scoring_percentage,
        Shots
      )
    ),
    vjust = -0.3,
    size = 3.5
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.2))
  ) +
  labs(
    title = "Scoring percentage decreases with shot distance",
    subtitle = "2023 FIFA Women's World Cup",
    x = "Distance to goal center (StatsBomb coordinate units)",
    y = "Shots resulting in goals (%)",
    caption = "Source: StatsBomb | Non-penalty shots with valid locations"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  )

# Shorten labels on the most recent plot
distance_plot <- last_plot() +
  labs(
    title = "Closer shots scored more often",
    x = "Shot distance (StatsBomb units)",
    caption = "Source: StatsBomb | Penalties and shootouts excluded;\none out-of-bounds shot excluded"
  )

distance_plot

# Group shots by the angle between the goalposts
shots$angle_group <- cut(
  shots$angle_deg,
  breaks = c(0, 15, 30, 45, 180),
  labels = c("0–15", "15–30", "30–45", "Over 45"),
  include.lowest = TRUE,
  right = TRUE
)

# Count shots and goals within each angle group
angle_summary <- data.frame(
  Angle_group = levels(shots$angle_group),
  Shots = as.integer(table(shots$angle_group)),
  Goals = as.integer(
    tapply(shots$goal, shots$angle_group, sum)
  )
)

# Calculate scoring percentages
angle_summary$Scoring_percentage <- round(
  100 * angle_summary$Goals / angle_summary$Shots,
  2
)

angle_summary

# Keep angle groups in order
angle_summary$Angle_group <- factor(
  angle_summary$Angle_group,
  levels = c("0–15", "15–30", "30–45", "Over 45")
)

# Plot scoring percentage by shooting angle
angle_plot <- ggplot(
  angle_summary,
  aes(x = Angle_group, y = Scoring_percentage)
) +
  geom_col(fill = "#008577", width = 0.65) +
  geom_text(
    aes(
      label = sprintf(
        "%.1f%%\n(%d shots)",
        Scoring_percentage,
        Shots
      )
    ),
    vjust = -0.3,
    size = 3.5
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.25))
  ) +
  labs(
    title = "Wider shooting angles had higher scoring rates",
    subtitle = "2023 FIFA Women's World Cup",
    x = "Angle between goalposts (degrees)",
    y = "Shots resulting in goals (%)",
    caption = paste0(
      "Source: StatsBomb | Penalties and shootouts excluded;\n",
      "one out-of-bounds shot excluded"
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold", size = 13)
  )

angle_plot

body_summary <- aggregate(
  cbind(Shots = rep(1L, nrow(shots)), Goals = shots$goal),
  by = list(Body_part = shots$body_group),
  FUN = sum
)

body_summary$Scoring_percentage <- round(
  100 * body_summary$Goals / body_summary$Shots,
  2
)

body_summary

# Compare median distance and angle by body part
body_location_summary <- aggregate(
  cbind(
    Median_distance = shots$distance,
    Median_angle_deg = shots$angle_deg
  ),
  by = list(Body_part = shots$body_group),
  FUN = median
)

# Round for readability
body_location_summary$Median_distance <- round(
  body_location_summary$Median_distance, 2
)

body_location_summary$Median_angle_deg <- round(
  body_location_summary$Median_angle_deg, 2
)

body_location_summary
# Compare median distance and angle by body part
body_location_summary <- aggregate(
  cbind(
    Median_distance = shots$distance,
    Median_angle_deg = shots$angle_deg
  ),
  by = list(Body_part = shots$body_group),
  FUN = median
)

# Round for readability
body_location_summary$Median_distance <- round(
  body_location_summary$Median_distance, 2
)

body_location_summary$Median_angle_deg <- round(
  body_location_summary$Median_angle_deg, 2
)

body_location_summary

# Install once
install.packages("plotly")

library(plotly)

# Build hover text
shots$hover_text <- with(
  shots,
  paste0(
    "Player: ", player,
    "<br>Team: ", team,
    "<br>Minute: ", minute,
    "<br>Outcome: ", outcome,
    "<br>Body part: ", body_part,
    "<br>Distance: ", round(distance, 1), " StatsBomb units",
    "<br>Shooting angle: ", round(angle_deg, 1), "°"
  )
)

# Draw shots that did not score first, then goals
shots_map <- shots[order(shots$goal), ]

# Create a half-pitch shot map
shot_map_static <- ggplot() +
  annotate(
    "rect",
    xmin = 60, xmax = 120,
    ymin = 0, ymax = 80,
    fill = "#F0F7F2", colour = "#64748B"
  ) +
  annotate(
    "rect",
    xmin = 102, xmax = 120,
    ymin = 18, ymax = 62,
    fill = NA, colour = "#64748B"
  ) +
  annotate(
    "rect",
    xmin = 114, xmax = 120,
    ymin = 30, ymax = 50,
    fill = NA, colour = "#64748B"
  ) +
  annotate(
    "segment",
    x = 120, xend = 120,
    y = 36, yend = 44,
    colour = "#111827", linewidth = 2
  ) +
  geom_point(
    data = shots_map,
    aes(x = x, y = y, colour = result, text = hover_text),
    alpha = 0.65,
    size = 2
  ) +
  scale_colour_manual(
    values = c("No goal" = "#64748B", "Goal" = "#008577")
  ) +
  scale_y_reverse() +
  coord_fixed(
    xlim = c(60, 122),
    ylim = c(80, 0),
    expand = FALSE
  ) +
  labs(
    title = "Where were shots taken?",
    subtitle = "2023 Women's World Cup · Attacking toward the right",
    colour = "Shot outcome",
    x = NULL,
    y = NULL
  ) +
  theme_void(base_size = 12) +
  theme(legend.position = "bottom")

# Make the map interactive
shot_map <- ggplotly(
  shot_map_static,
  tooltip = "text"
)

shot_map

# Create a local data folder
dir.create("data", showWarnings = FALSE)

# Save the prepared data and summaries
saveRDS(
  list(
    shots = shots,
    shots_raw = shots_raw,
    shots_excluded_location = shots_excluded_location,
    distance_summary = distance_summary,
    angle_summary = angle_summary,
    body_summary = body_summary,
    body_location_summary = body_location_summary
  ),
  file = "data/soccer_analysis.rds"
)

# Keep datasets out of GitHub
ignore_entries <- c(
  "data/",
  "docs/data/",
  ".RData",
  ".Rhistory"
)

existing_entries <- if (file.exists(".gitignore")) {
  readLines(".gitignore", warn = FALSE)
} else {
  character()
}

writeLines(
  unique(c(existing_entries, ignore_entries)),
  ".gitignore"
)

# Confirm the data file was saved
file.exists("data/soccer_analysis.rds")

# Select foot shots and headers
model_data <- shots[
  shots$body_group %in% c("Foot", "Header"),
]

# Set foot shots as the reference group
model_data$body_group <- factor(
  model_data$body_group,
  levels = c("Foot", "Header")
)

# Model scoring outcome
scoring_model <- glm(
  goal ~ distance + angle_deg + body_group,
  data = model_data,
  family = binomial()
)

# Calculate odds ratios and approximate 95% confidence intervals
model_coefficients <- summary(scoring_model)$coefficients

model_results <- data.frame(
  Term = rownames(model_coefficients),
  Odds_ratio = exp(model_coefficients[, "Estimate"]),
  Lower_95_CI = exp(
    model_coefficients[, "Estimate"] -
      1.96 * model_coefficients[, "Std. Error"]
  ),
  Upper_95_CI = exp(
    model_coefficients[, "Estimate"] +
      1.96 * model_coefficients[, "Std. Error"]
  ),
  row.names = NULL
)

# Remove the intercept from the displayed table
model_results <- model_results[
  model_results$Term != "(Intercept)",
]

# Round the numeric columns
model_results[2:4] <- lapply(
  model_results[2:4],
  round,
  digits = 3
)

model_results

# Check the sample used in the model
data.frame(
  Shots = nobs(scoring_model),
  Goals = sum(model_data$goal)
)

# Include the excluded shot using its as-recorded coordinates
model_columns <- c(
  "goal", "distance", "angle_deg", "body_group"
)

sensitivity_data <- rbind(
  shots[shots$body_group %in% c("Foot", "Header"),
        model_columns],
  shots_excluded_location[
    shots_excluded_location$body_group %in% c("Foot", "Header"),
    model_columns
  ]
)

sensitivity_data$body_group <- factor(
  sensitivity_data$body_group,
  levels = c("Foot", "Header")
)

sensitivity_model <- glm(
  goal ~ distance + angle_deg + body_group,
  data = sensitivity_data,
  family = binomial()
)

# Compare odds ratios with and without the excluded shot
sensitivity_comparison <- data.frame(
  Term = names(coef(scoring_model))[-1],
  Main_analysis_OR = unname(exp(coef(scoring_model)[-1])),
  Including_excluded_shot_OR = unname(
    exp(coef(sensitivity_model)[-1])
  )
)

sensitivity_comparison[2:3] <- lapply(
  sensitivity_comparison[2:3],
  round,
  digits = 3
)

sensitivity_comparison


# Save the results and graphics for the website
report_objects <- list(
  distance_plot = distance_plot,
  angle_plot = angle_plot,
  shot_map = shot_map,
  body_summary = body_summary,
  model_results = model_results,
  sensitivity_comparison = sensitivity_comparison
)

saveRDS(
  report_objects,
  "data/report_objects.rds"
)

# Select goals only
goals_map_data <- shots[shots$goal == 1, ]

goals_map_data$body_group <- factor(
  goals_map_data$body_group,
  levels = c("Foot", "Header", "Other")
)

# Reuse the pitch from the original map,
# removing its shot layer
goal_map_static <- shot_map_static
goal_map_static$layers <- Filter(
  function(layer) !inherits(layer$geom, "GeomPoint"),
  goal_map_static$layers
)

# Add goals colored by body-part group
goal_map_static <- goal_map_static +
  geom_point(
    data = goals_map_data,
    aes(
      x = x,
      y = y,
      colour = body_group,
      shape = body_group,
      text = hover_text
    ),
    alpha = 0.85,
    size = 3
  ) +
  scale_colour_manual(
    values = c(
      "Foot" = "#0072B2",
      "Header" = "#D55E00",
      "Other" = "#8B5CF6"
    )
  ) +
  scale_shape_manual(
    values = c("Foot" = 16, "Header" = 17, "Other" = 15)
  ) +
  labs(
    title = "Where were goals scored by body part?",
    subtitle = "2023 Women's World Cup · 135 non-penalty goals",
    colour = "Body part",
    shape = "Body part"
  )

# Make the map interactive
goal_map <- ggplotly(
  goal_map_static,
  tooltip = "text"
)

goal_map

report_objects <- readRDS("data/report_objects.rds")
report_objects$goal_map <- goal_map

saveRDS(
  report_objects,
  "data/report_objects.rds"
)