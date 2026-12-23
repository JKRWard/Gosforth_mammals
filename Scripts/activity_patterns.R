library(dplyr)
library(lubridate)
library(ggplot2)
library(suncalc)


# Diel activity patterns 
deployments <- read_csv(here("Wildlife_Insights","deployments.csv"))

# fix the camera names so that numbers are left padded 
deployments1 <- deployments |> mutate(placename= gsub("^GNR ([0-9])$", "GNR 0\\1", placename)) |> 
  arrange(placename)

#read in detection data 
detections <- read_csv(here("Wildlife_Insights","images_2004208.csv"))


# add the tidy camera names to the deployments data and select only ground cameras
cam_inf <- deployments1 |> select(deployment_id,placename,sensor_height)
ground <- detections |> left_join(cam_inf, by = "deployment_id") |> filter(sensor_height != "Knee height")

# for activity patterns we need to remove all data where the date/time data may be incorrect
# remove cameras 3,7,9,10,12
#camera 01 has incorrect date/time data 
#ground <- ground |> filter(placename != "GNR 03") |> filter(placename != "GNR 01")
ground <- ground |> filter(!placename %in% c("GNR 07", "GNR 09", "GNR 10", "GNR 12"))

# select only squirrels to look at 
squirrel <- ground|> 
  filter(species == "carolinensis")

# group squirrel detections into events 
# squirrel detection events - group images of squirrels within 15 mins to be a single detection event
squirrel_events <- squirrel %>%
  mutate(
    timestamp = ymd_hms(timestamp) ) %>%
  arrange(deployment_id, timestamp) %>%
  group_by(deployment_id) %>%
  mutate(time_diff = as.numeric(difftime(timestamp, lag(timestamp), units = "mins") ),
    
    new_event = if_else(
      is.na(time_diff) | time_diff > 15,
      1L, 0L),
    
    eventID = cumsum(new_event)) %>%
  ungroup()

# get event times based on time of initial image in event
ground_events <-  squirrel_events |> mutate(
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

# add month to the hourly events so that plot can be split by month 
ground_events$month <- format(ground_events$event_time, "%b")

# work out hourly events 
hourly_events <- ground_events %>%
  group_by(month) |> 
  count( hour, name = "detections") %>%
  tidyr::complete(
    hour = 0:23,
    fill = list(detections = 0)
  )





ggplot(hourly_events,
       aes(x = hour, y = detections, group = month)) +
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
  ) + facet_wrap(~month)


# add darkness shading to the plot 

# convert time to UTS to avoind clock change issues
events <- ground_events %>%
  mutate(
    event_time_utc = with_tz(event_time, "UTC"),
    hour = hour(event_time_utc)
  )



# calculate darkness hours 

dates <- seq(
  as.Date("2020-09-18"),
  as.Date("2021-08-30"),
  by = "day"
)

sun_times <- getSunlightTimes(
  date = dates,
  lat = 54.9783,
  lon = -1.6178,
  keep = c("sunrise", "sunset"),
  tz = "UTC"
)

monthly_sun <- sun_times %>%
  mutate(month = month(date, label = TRUE, abbr = FALSE),sunrise_hour = hour(sunrise) +
      minute(sunrise) / 60 +
      second(sunrise) / 3600, sunset_hour = hour(sunset) +
      minute(sunset) / 60 +
      second(sunset) / 3600 ) %>%
  group_by(month) %>%
  summarise(
    sunrise = mean(sunrise_hour),
    sunset = mean(sunset_hour),
    .groups = "drop")

darkness <- monthly_sun %>%
  tidyr::crossing(hour = 0:23) %>%
  mutate(
    # Centre of each hourly bin
    hour_mid = hour + 0.5,
    
    # Identify darkness hours
    dark = hour_mid < sunrise |
      hour_mid >= sunset
  ) %>%
  filter(dark)

# monthly detection counts 
monthly_events <- events %>%
  mutate(event_time_utc = with_tz(event_time, "UTC"),month = month(event_time_utc,
                  label = TRUE, abbr = FALSE),hour = hour(event_time_utc)) %>%
  count(month, hour, name = "detections") %>%
  complete(month,hour = 0:23,fill = list(detections = 0)
  )



plot_events <- monthly_events |> filter(month %in% c("September", "October", "November", "December"))
max_det <- max(plot_events$detections, na.rm = TRUE)
darkness <- darkness |> filter(month %in% c("September", "October", "November", "December"))
# plotting with darkness shading
ggplot(plot_events,
       aes(x = hour, y = detections)) +
  geom_col(data = darkness, aes(x = hour, y = max_det * 1.1), inherit.aes = FALSE, fill = "grey30",
    alpha = 0.2, width = 1 ) +
  geom_col(fill = "steelblue", colour = "white", width = 1) +
  coord_polar(start = 0) +
  scale_x_continuous( breaks = seq(0, 23, 3),labels = sprintf("%02d:00", seq(0, 23, 3)),limits = c(-0.5, 23.5)) +
  facet_wrap(~ month) +
  labs(
    title = "Monthly diel activity patterns at canopy level",
    subtitle = "Shading represents mean darkness hours",x = NULL, y = "Independent detection events" ) +
  theme_minimal()
