library(readxl)
library(tidyverse)
a1 <- read_excel("donot/a1.xlsx")
View(a1)

library(readxl)
a2 <- read_excel("donot/a2.xlsx")
View(a2)


df_combined <- bind_rows(a1, 
                         a2
                         )
View(df_combined)
head(df_combined)

df_combined <- df_combined %>%
  mutate(COLLARID = recode(COLLARID, "6161" = "A2"))

df_combined <- df_combined %>%
  rename(datetime = `GPS TIME`) %>%
  mutate(
    datetime = ymd_hm(format(datetime, "%Y-%m-%d %H:%M")))



df_combined <- df_combined %>%
  mutate(
    datetime = as.POSIXct(
      format(datetime, "%Y-%m-%d %H:%M"),
      format = "%Y-%m-%d %H:%M",
      tz = "UTC"
    )
  )

write.csv(df_combined, file = "donot/df_combined.csv")

library(trackable)
df_combined_trk <- trackable(
  data = df_combined,
  time = datetime,
  x = LON,
  y = LAT,
  key = COLLARID,
  crs = 4326
)

library(lubridate)

#track_gaps(df_combined_trk)
january_data <- df_combined_trk %>%
  filter(format(datetime, "%m") == "01")
View(january_data )
fbaseline <- track_forecast_baseline(january_data, 
                                     n=3, 
                                     horizon = 3
                                     )
View(fbaseline)

feb_data <- df_combined_trk %>%
  filter(format(datetime, "%m") == "02")
View(feb_data )
feb_data <- feb_data[c(1, 2, 3, 671, 672, 673),]


#reg
fregression <- track_forecast_regression_locationmatch(
  january_data, radius = 3000, horizon = 3,)
View(fregression)

# rolling
#frolling <- track_forecast_rolling(
#  january_data, n=3, horizon = 3)
#View(frolling )

#smooth
fsmooth <- track_forecast_smooth(january_data,
                                 horizon = 3)
fsmooth

# location match
track_forecast_step_locationmatch(january_data,
                                  radius = 3000,
                                  horizon = 3)
# step
track_forecast_step(january_data,
                    horizon = 3)


# weighted_locationmatch
track_forecast_weighted_locationmatch(january_data,
                                      radius = 3000,
                                      horizon = 3)
