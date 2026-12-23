# trap effort 

library(tidyverse)
library(lubridate)

deployments <- read_csv(here("Wildlife_Insights","deployments.csv"))

names(deployments)

effort <- deployments %>%
  mutate(
    start_date = as.Date(start_date),
    end_date = as.Date(end_date),
    
    trap_nights = as.numeric(end_date - start_date)
  )

# plot number of trap nights 
ggplot(effort,
       aes(x = reorder(deployment_id, trap_nights),
           y = trap_nights)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    x = "Camera deployment",
    y = "Camera-trap nights",
    title = "Trapping effort by deployment"
  ) +
  theme_classic()


# create table from effort data frame 

effort1 <- effort |>  mutate(placename= gsub("^GNR ([0-9])$", "GNR 0\\1", placename)) |> 
  arrange(placename) |> 
  select(placename,latitude, longitude,start_date,end_date,sensor_height,camera_functioning,trap_nights,remarks)



# Plotting monthly effort 
monthly_effort <- effort %>%
  filter(!is.na(start_date),
         !is.na(end_date),
         end_date > start_date) %>%
  rowwise() %>%
  mutate(
    date = list(seq(
      from = start_date,
      to = end_date - days(1),
      by = "day"
    ))
  ) %>%
  unnest(date) %>%
  ungroup() %>%
  mutate(month = floor_date(date, "month")) %>%
  count(month, name = "trap_nights")

ggplot(monthly_effort,
       aes(x = month, y = trap_nights)) +
  geom_col(fill = "steelblue", width = 25) +
  labs(
    x = "Month",
    y = "Total camera-trap nights",
    title = "Monthly camera-trapping effort"
  ) +
  theme_classic()


# camera trap operation plot 
library (camtrapR)

deployments1 <- deployments |> mutate(placename= gsub("^GNR ([0-9])$", "GNR 0\\1", placename)) |> 
  arrange(placename)


camOPmatrix <- cameraOperation(CTtable = deployments1, 
                               stationCol = "placename", 
                               setupCol = "start_date", 
                               retrievalCol = "end_date", 
                               hasProblems = FALSE, 
                               dateFormat   = "%d/%m/%Y")



library(tidyr)
library(ggplot2)

cam_op_long <- as.data.frame(camOPmatrix) %>%
  mutate(Station = rownames(camOPmatrix)) %>%
  pivot_longer(
    cols = -Station,
    names_to = "Date",
    values_to = "Operation"
  ) %>%
  mutate(Date = as.Date(Date)) |> 
  mutate(Group = case_when(
    Station %in% c("GNR 01", "GNR 02", "GNR 03", "GNR 04", "GNR 15", "GNR 16", "GNR 17", "GNR 18") ~ "Ground",
    Station %in% c("GNR 05", "GNR 06", "GNR 07", "GNR 08", "GNR 09", "GNR 10", "GNR 11", "GNR 12", "GNR 13", "GNR 14") ~"Canopy",
    TRUE~ NA_character_
  ))

cam_op_long %>%
  mutate(
    PlotGroup = if_else(Operation == 1, as.character(Group), NA_character_)
  ) %>%
  ggplot(aes(x = Date, y = Station, fill = PlotGroup)) +
  geom_tile() +
  scale_fill_viridis_d(
    #na.value = "white",
    name = "Camera group"
  ) +
  labs(
    x = "Date",
    y = "Camera station",
    title = "Camera-trap operation"
  ) +
  theme_bw()


# turn our matrix into a dataframe of camera trap operation for later use...

camOP_df <- as.data.frame(camOPmatrix) %>%
  rownames_to_column(., "Point_ID") %>% 
  pivot_longer(cols = -1, names_to = "Date") %>%
  filter(value == 1) %>%
  dplyr::select(-value)  

# all cameras active 18th Sept 2020 - 19th Oct 2020 

# trap nights need adjusting for cameras that malfunctioned - see remarks column

# Squirrel detections -----------------------------------------------------



detections <- read_csv(here("Wildlife_Insights","images_2004208.csv"))


# filter detections data to only include data within the date range Sept 18th to Oct 19th- date range for which both arboreal and canopy cameras were active 


detections <- detections |> 
  filter(
    as.Date(timestamp)>= as.Date("2020-09-18"),
    as.Date(timestamp)<= as.Date("2020-10-19")
  )

squirrel <- detections|> 
  filter(species == "carolinensis")

# detections per camera 
detections_per_camera <- squirrel %>%
  group_by(deployment_id) %>%
  summarise(
    squirrel_detections = n(),
    .groups = "drop"
  )

# join back to deployments to account for any cameras where squirrels werent detected
detections_per_camera <- deployments %>%
  left_join(
    detections_per_camera,
    by = "deployment_id"
  ) %>%
  mutate(
    squirrel_detections = coalesce(squirrel_detections, 0L)
  )


# take only placename and squirrel detections and join to effort data frame 

squirrel_detections <- detections_per_camera |>
  select(placename, squirrel_detections) |> 
  mutate(placename= gsub("^GNR ([0-9])$", "GNR 0\\1", placename))

squirrel_effort <- left_join(effort1, squirrel_detections, by = "placename")

# squirrel detection events - group images of squirrels within 15 mins to be a single detection event
squirrel_events <- squirrel %>%
  mutate(
    timestamp = ymd_hms(timestamp)
  ) %>%
  arrange(deployment_id, timestamp) %>%
  group_by(deployment_id) %>%
  mutate(
    time_diff = as.numeric(
      difftime(timestamp, lag(timestamp), units = "mins")
    ),
    
    new_event = if_else(
      is.na(time_diff) | time_diff > 15,
      1L, 0L
    ),
    
    eventID = cumsum(new_event)
  ) %>%
  ungroup()

# event summary
event_summary <- squirrel_events %>%
  group_by(deployment_id, eventID) %>%
  summarise(
    event_start = min(timestamp),
    event_end = max(timestamp),
    n_images = n(),
    .groups = "drop"
  )


# events per camera
events_per_camera <- event_summary %>%
  count(
    deployment_id,
    name = "n_events"
  )

events_per_camera <- deployments %>%
  left_join(
    events_per_camera,
    by = "deployment_id"
  ) %>%
  mutate(
    n_events = coalesce(n_events, 0L)
  ) 

events_per_camera <- select(events_per_camera,n_events,placename) |> 
  mutate(placename= gsub("^GNR ([0-9])$", "GNR 0\\1", placename))

# table with camera info, trap nights (according to start and end date) and squirrel events
effort2 <- effort1 |> left_join(events_per_camera, by = "placename")


#### activity patterns 

# start by seperating data into ground and canopy 

cam_inf <- deployments1 |> select(deployment_id,placename,sensor_height)
ground <- detections |> left_join(cam_inf, by = "deployment_id") |> filter(sensor_height == "Knee height")

ground_events <- ground %>%
  mutate(
    timestamp = ymd_hms(timestamp)
  ) %>%
  arrange(deployment_id, timestamp) %>%
  group_by(deployment_id) %>%
  mutate(
    time_diff = as.numeric(
      difftime(timestamp, lag(timestamp), units = "mins")
    ),
    
    new_event = if_else(
      is.na(time_diff) | time_diff > 15,
      1L, 0L
    ),
    
    eventID = cumsum(new_event)
  ) %>%
  ungroup()


ground_events2 <-  ground_events |> mutate(
  timestamp = ymd_hms(timestamp)
) %>%
  group_by(placename,  eventID) %>%
  summarise(
    event_time = min(timestamp, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    hour = hour(event_time),
    time_decimal = hour(event_time) +
      minute(event_time) / 60 +
      second(event_time) / 3600
  )


hourly_events <- ground_events2 %>%
  count( hour, name = "detections") %>%
  tidyr::complete(
    hour = 0:23,
    fill = list(detections = 0)
  )

ggplot(hourly_events,
       aes(x = hour, y = detections)) +
  geom_col(
    width = 1,
    fill = "steelblue",
    colour = "white"
  ) +
  coord_polar(
    theta = "x",
    start = 0
  ) +
  scale_x_continuous(
    breaks = seq(0, 23, 3),
    labels = paste0(
      sprintf("%02d", seq(0, 23, 3)),
      ":00"
    ),
    limits = c(-0.5, 23.5)
  ) 

