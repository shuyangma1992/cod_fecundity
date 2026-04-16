library(ncdf4)
library(tidyverse)
library(tidync)
library(lubridate)
library(ggsci)
library(RColorBrewer)

# map
library(ggOceanMaps)
library(sf)
library(rnaturalearth)

# 1 HadISST  -----------------------------------------------------------------------
# data information
data <- nc_open("Data/HadISST_1980.01-2023.09_0-60_60-85.nc")

# open the data
sst <- tidync("Data/HadISST_1980.01-2023.09_0-60_60-85.nc")

# sst <- sst %>%
#   hyper_filter(latitude = latitude>=71&latitude<=77.5,
#                longitude = longitude>=20&longitude<=50) #20-50,71-77.5

# list to dataframe
sst_long <- sst %>%
  hyper_tibble()

# sst -1000 change to NA
sst_long$sst[sst_long$sst == -1000] <- NA

# add time
sst_long <- sst_long %>%
  mutate(time = as_date(sst_long$time / 60 / 60 / 24, origin = "1970-01-01"))

sst_long <- sst_long %>%
  mutate(year = year(time)) %>%
  mutate(month = month(time)) %>%
  mutate(day = day(time)) %>%
  mutate(time = ymd(paste(year, month, day, sep = "-")))

# #Aug-Sep
# sst.8_9 <- sst.long %>%
#   filter(month %in% c(8,9)) %>%
#   group_by(year) %>%
#   summarise(sst_8_9=mean(sst))
#
# #Aug-Feb
# sst.8_2_part1 <- sst.long %>%
#   filter(month %in% c(8,9,10,11,12))
#
# sst.8_2_part2 <- sst.long %>%
#   filter(month %in% c(1,2)) %>%
#   mutate(year=year-1)
#
# sst.8_2 <- bind_rows(sst.8_2_part1,sst.8_2_part2)
#
# sst.8_2 <- sst.8_2 %>%
#   filter(year>=1980&year<=2023) %>%
#   group_by(year) %>%
#   summarise(sst_8_2=mean(sst))

# #annual temperature
# sst_annual <- sst_long %>%
#   group_by(year) %>%
#   summarise(annual_sst = mean (sst, na.rm =T))

# sst_hadisst <- left_join(sst.8_9,sst.8_2)

# 1980s mean temperature, 1980-1989
sst_1980 <- sst_long %>%
  filter(year %in% 1980:1989) %>%
  group_by(longitude, latitude) %>%
  summarise(sst_mean_1980s = mean(sst, na.rm = T)) %>%
  ungroup()

# 2010s mean temperature, 2010-2019
sst_2010 <- sst_long %>%
  filter(year %in% 2010:2019) %>%
  group_by(longitude, latitude) %>%
  summarise(sst_mean_2010s = mean(sst, na.rm = T)) %>%
  ungroup()
#
# #combine data
# sst_difference <- left_join(sst_1980, sst_2010)
#
# #calculate difference
# sst_difference <- sst_difference %>%
#   mutate(sstdif = sst_mean_2010s-sst_mean_1980s)
#
# # delete grids in Baltic Sea and White Sea
# sst_difference <- sst_difference %>%
#   filter(!(longitude>17&latitude<67))
#
# # select grids in 10-50, 65-80
# sst_difference <- sst_difference %>%
#   filter(longitude>10&longitude<50&latitude>65&latitude<80)

# sst 2010s
sst_2010 <- sst_2010 %>%
  filter(longitude > 10 & longitude < 50 & latitude > 67 & latitude < 80)

# 2 Map -------------------------------------------------------------------
# Font
windowsFonts(B = windowsFont("Calibri"))
# theme
theme_set(theme_bw())

# #world map data
# world <- map_data("world")

# world data (rnaturalearth package)
world <- ne_countries(scale = "medium", returnclass = "sf")

# plot
f <- ggplot() +
  geom_raster(
    data = sst_2010, aes(x = as.numeric(longitude), y = as.numeric(latitude), fill = sst_mean_2010s),
    interpolate = T
  ) +
  scale_fill_gradientn(colors = rev(brewer.pal(9, "Spectral"))) +
  labs(fill = "SST (\u00B0C)") +
  scale_x_continuous("Longitude", limits = c(10, 50), expand = c(0, 0), breaks = seq(10, 50, 10)) +
  scale_y_continuous("Latitude", limits = c(67, 80), expand = c(0, 0), breaks = seq(65, 80, 5)) +
  geom_sf(data = world, fill = "grey75", color = "black") +
  # geom_map(map=world,data=world,aes(x=long,y=lat,map_id=region),fill="grey75",color="black")+
  theme(
    axis.text = element_text(family = "Calibri"),
    axis.title = element_text(family = "Calibri"),
    legend.position = "right",
    legend.direction = "vertical",
    legend.background = element_blank(),
    legend.title = element_text(family = "Calibri"),
    legend.text = element_text(family = "Calibri")
  )

ggsave("Figures/sst_2010s.pdf", device = cairo_pdf, width = 5, height = 5)

# Europe map

# plot
f <- ggplot() +
  scale_x_continuous("Longitude", limits = c(-10, 70), expand = c(0, 0), breaks = seq(0, 60, 10)) +
  scale_y_continuous("Latitude", limits = c(45, 85), expand = c(0, 0), breaks = seq(65, 85, 5)) +
  geom_sf(data = world, fill = "grey75", color = "black") +
  # geom_map(map=world,data=world,aes(x=long,y=lat,map_id=region),fill="grey75",color="black")+
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    legend.position = "right",
    legend.direction = "vertical",
    legend.background = element_blank(),
    legend.title = element_text(family = "Calibri"),
    legend.text = element_text(family = "Calibri")
  )

ggsave("Figures/Europe.pdf", device = cairo_pdf, width = 5, height = 5)


