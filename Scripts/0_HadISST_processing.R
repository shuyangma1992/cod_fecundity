library(ncdf4)
library(tidyverse)
library(tidync)
library(lubridate)
library(ggsci)

# data information
data <- nc_open("Data/HadISST_1870.01-2022.09_20-50_71-77.5.nc")

# open the data
sst <- tidync("Data/HadISST_1870.01-2022.09_20-50_71-77.5.nc")

sst <- sst %>%
  hyper_filter(
    latitude = between(latitude, 71, 77.5),
    longitude = between(longitude, 20, 50)
  ) # 20-50,71-77.5

# change list to dataframe
sst_long <- sst %>%
  hyper_tibble()

# sst -1000 change to NA
sst_long <- sst_long %>% 
  mutate(sst = na_if(sst, -1000))

# add year, month
sst_long <- sst_long %>%
  mutate(year = year(time),
         month = month(time))

# August - September
sst_aug_sep <- sst_long %>%
  filter(month %in% c(8,9)) %>%
  group_by(year) %>%
  summarise(sst_8_9 = mean(sst)) %>% 
  ungroup()

# save adata
write_rds(sst_aug_sep,"Output/HadISST_aug_sep.rds")







