library(MASS)
library(conflicted)

conflict_prefer("select","dplyr")
# calculateing encounter rates for canopy and ground cameras 

#read in deployment data 
deployments <- read_csv(here("Wildlife_Insights","deployments.csv"))

# fix the camera names so that numbers are left padded 
deployments1 <- deployments |> mutate(placename= gsub("^GNR ([0-9])$", "GNR 0\\1", placename)) |> 
  arrange(placename)

# calculate trapnights
deployments1 <- deployments1 %>%
  mutate(
    start_date = as.Date(start_date),
    end_date = as.Date(end_date),
    
    trap_nights = as.numeric(end_date - start_date)
  )

#read in detections data 
#read in detection data 
detections <- read_csv(here("Wildlife_Insights","images_2004208.csv"))


# add the tidy camera names to the deployments data and select only ground cameras
cam_inf <- deployments1 |> select(deployment_id,placename,sensor_height)
detections <- detections |> left_join(cam_inf, by = "deployment_id")

#calculate independent events for squirrels 

# squirrel detection events - group images of squirrels within 15 mins to be a single detection event
events <- detections |> 
  filter(species == "carolinensis") |> 
  mutate(timestamp = ymd_hms(timestamp) ) |> 
  arrange(deployment_id, timestamp) |> 
  group_by(deployment_id) |> 
  mutate(time_diff = as.numeric(difftime(timestamp, lag(timestamp), units = "mins") ),
         new_event = if_else(
           is.na(time_diff) | time_diff > 15, 1L, 0L),
         eventID = cumsum(new_event)) |> 
  ungroup()
# calculate squirrel detections per camera 
squirrel_counts <- events %>%
  count(placename, name = "Detections")

# join detection counts to deployment data 
camera_data <- deployments1 %>%
  select(placename, sensor_height, trap_nights) %>%
  left_join(squirrel_counts, by = "placename") %>%
  mutate(
    Detections = replace_na(Detections, 0L)
  )

# calculate encounter rate 
camera_data <- camera_data %>%
  filter(!is.na(trap_nights), trap_nights > 0) %>%
  mutate(
    EncounterRate = (Detections / trap_nights) * 100
  )

# compare between canopy and ground 
habitat_rates <- camera_data %>%
  group_by(sensor_height) %>%
  summarise(
    Cameras = n(),
    TotalDetections = sum(Detections),
    TotalTrapDays = sum(trap_nights),
    EncounterRate =
      (TotalDetections / TotalTrapDays) * 100,
    .groups = "drop"
  )

habitat_rates

ggplot(camera_data,
       aes(x = sensor_height, y = EncounterRate, fill = sensor_height)) +
  geom_boxplot( alpha = 0.4, outlier.shape = NA) +
  geom_jitter(width = 0.12, size = 2, alpha = 0.8) +
  labs( x = "Camera placement", y = "Independent squirrel detections per 100 trap-days",
    title = "Squirrel encounter rates by camera placement") +
  theme_classic() +
  theme(legend.position = "none")


# comparison with glm
camera_data <- camera_data %>%
  mutate(sensor_height = factor(sensor_height,levels = c("Knee height", "Canopy")))

model_nb <- MASS::glm.nb(Detections ~ sensor_height +offset(log(trap_nights)),data = camera_data)

summary(model_nb)
exp(confint(model_nb))
performance::check_overdispersion(model_nb)

# squirrel encounters were lower in the canopy than the ground but no a significan difference



# plotting model setimated encounter rates 
library(emmeans)

estimated_rates <- emmeans(
  model_nb,
  ~ sensor_height,
  offset = log(100),
  type = "response"
)

plot_data <- as.data.frame(summary(estimated_rates))

plot_data

ggplot(plot_data,
       aes(x = sensor_height,
           y = response,
           fill = sensor_height)) +
  geom_col(
    width = 0.6,
    alpha = 0.7,
    colour = "black"
  ) +
  geom_errorbar(
    aes(ymin = asymp.LCL,
        ymax = asymp.UCL),
    width = 0.15,
    linewidth = 0.7
  ) +
  scale_fill_manual(
    values = c("Knee height" = "#C49A6C",
               "Canopy" = "#4A8B61")
  ) +
  labs(
    x = "Camera placement",
    y = "Independent squirrel detections per 100 trap-days",
    title = "Model-estimated squirrel encounter rates"
  ) +
  theme_classic(base_size = 13) +
  theme(
    legend.position = "none",
    axis.text = element_text(colour = "black")
  )



contrast(
  emmeans(model_nb, ~ sensor_height),
  method = "revpairwise",
  type = "response")


conflicts_prefer(dplyr::filter)
# proportions of camera positive days 
library(lubridate)
# Count unique days with squirrel detections at each camera
squirrel_days <- events %>%
  filter(species == "carolinensis") %>%
  mutate(Date = as.Date(timestamp)) %>%
  distinct(placename, Date) %>%
  count(placename, name = "PositiveDays")

# Join with camera effort data
camera_days <- camera_data %>%
  select(placename, sensor_height, trap_nights) %>%
  left_join(squirrel_days, by = "placename") %>%
  mutate(
    PositiveDays = replace_na(PositiveDays, 0L),
    Proportion = PositiveDays / trap_nights
  )

# Summarise by camera placement
day_summary <- camera_days %>%
  group_by(sensor_height) %>%
  summarise(
    Cameras = n(),
    PositiveDays = sum(PositiveDays),
    TotalCameraDays = sum(trap_nights),
    Proportion = PositiveDays / TotalCameraDays,
    Percentage = Proportion * 100,
    .groups = "drop"
  )

day_summary

ggplot(day_summary,
       aes(x = sensor_height,
           y = Percentage,
           fill = sensor_height)) +
  geom_col(
    width = 0.6,
    colour = "black",
    alpha = 0.8
  ) +
  geom_text(
    aes(label = paste0(round(Percentage, 1), "%")),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(
    values = c(
      "Ground" = "#C49A6C",
      "Canopy" = "#4A8B61"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = "Camera placement",
    y = "Camera-days with squirrel detections (%)",
    title = "Proportion of camera-days with squirrel detections"
  ) +
  theme_classic(base_size = 13) +
  theme(legend.position = "none")
