# install.packages("NMDsnapshot", repos = c("HI_TESTING" = "https://build.imr.no/nexus/repository/r-hosted/hi/testing/", getOption("repos")))
# install.packages("RstoxData", repos = c("https://stoxproject.github.io/repo/", getOption("repos")))
# install.packages("RstoxBase", repos = c("https://stoxproject.github.io/repo", getOption("repos")))

library(NMDsnapshot)
library(RstoxData)
library(RstoxBase)
library(tidyverse)
library(sf)
library(rnaturalearth)
library(ggsci)
library(ggpubr)
library(scales)

# plot setting
theme_set(theme_classic()) # theme
windowsFonts(A = windowsFont("Times New Roman"), B = windowsFont("Arial")) # font
show_col(pal_observable()(10))
mypal <- pal_observable()(10) # colour
mytheme <- theme(
  # title
  plot.title = element_text(family = "Arial"),
  plot.subtitle = element_text(face = 3, family = "Arial"),
  # axis
  axis.text = element_text(family = "Arial"),
  axis.title = element_text(family = "Arial"),
  # legend
  legend.title = element_text(family = "Arial"),
  legend.text = element_text(family = "Arial"),
  # strip
  strip.text = element_text(family = "Arial")
)

# 1 Download data ---------------------------------------------------------
download <- napi_snap_biotic_download_cruise_series(cruiseSeriesCode = c(6), year = c(2001:2026), outdir = "Survey_data/")

surveys <- list.files("Survey_data/")

df <- NULL
for (i in surveys) {
  # i <- surveys[1]
  biotic <- ReadBiotic(paste0("Survey_data/", i))

  sbiotic <- RstoxData::StoxBiotic(BioticData = biotic)

  columns <- as.character(expression(length, lengthresolution, individualweight, sex, maturationstage, age, spawningage, readability, otolithedge, otolithtype))

  sbiotic <- AddToStoxBiotic(StoxBioticData = sbiotic, BioticData = biotic, VariableNames = columns)

  allbiotic <- MergeStoxBiotic(sbiotic, TargetTable = "Individual")

  df <- rbind(df, allbiotic)
}

cod <- df %>%
  filter(str_starts(SpeciesCategory, "torsk"))

write_rds(cod, "Survey_data/cod_data.rds")

colnames(cod)


# 2 Distribution map ---------------------------------------------------
cod <- read_rds("Survey_data/cod_data.rds")

# filter type 4 and 5
cod <- cod %>%
  filter(otolithtype %in% c("4", "5"))
glimpse(cod)
cod %>%
  count(otolithtype)

# # filter readability 1
# cod <- cod %>%
#   filter(readability == "1")
# cod %>%
#   count(otolithtype)

# survey time
cod <- cod %>%
  mutate(month = month(DateTime))
unique(cod$month)


# plot
# world map
world <- ne_countries(returnclass = "sf", scale = 50)

# dataframe to sf
points_sf <- st_as_sf(cod,
  coords = c("Longitude", "Latitude"),
  crs = 4326
)

# centroids
centroids <- points_sf %>%
  group_by(otolithtype) %>%
  summarise() %>%
  st_centroid()

# plot
f <- ggplot() +
  geom_sf(data = points_sf, aes(color = otolithtype, size = otolithtype), alpha = 0.25) +
  geom_sf(data = world, fill = "black") +
  geom_sf(data = centroids, aes(fill = otolithtype), size = 4, shape = 24, stroke = 1, color = "black") +
  scale_x_continuous("Longtitude", limits = c(5, 50)) +
  scale_y_continuous("Latitude", limits = c(69, 81)) +
  scale_color_manual(values = c("4" = mypal[3], "5" = mypal[4])) +
  scale_fill_manual(values = c("4" = mypal[3], "5" = mypal[4])) +
  scale_size_manual(values = c("4" = 2, "5" = 1)) +
  mytheme

ggsave("Figures/Type_4_5_distribution.pdf", device = cairo_pdf, width = 6, height = 6)


# 3 Distribution map older than 5---------------------------------------------------
cod <- read_rds("Survey_data/cod_data.rds")

# filter type 4 and 5
cod <- cod %>%
  filter(
    otolithtype %in% c("4", "5"),
    age >= 5
  )
glimpse(cod)
cod %>%
  count(otolithtype)

# # filter readability 1
# cod <- cod %>%
#   filter(readability == "1")
# cod %>%
#   count(otolithtype)

# survey time
cod <- cod %>%
  mutate(month = month(DateTime))
unique(cod$month)

# plot
# world map
world <- ne_countries(returnclass = "sf", scale = 50)

# dataframe to sf
points_sf <- st_as_sf(cod,
  coords = c("Longitude", "Latitude"),
  crs = 4326
)

# centroids
centroids <- points_sf %>%
  group_by(otolithtype) %>%
  summarise() %>%
  st_centroid()

# plot
f <- ggplot() +
  geom_sf(data = points_sf, aes(color = otolithtype, size = otolithtype), alpha = 0.25) +
  geom_sf(data = world, fill = "black") +
  geom_sf(data = centroids, aes(fill = otolithtype), size = 4, shape = 24, stroke = 1, color = "black") +
  scale_x_continuous("Longtitude", limits = c(5, 50)) +
  scale_y_continuous("Latitude", limits = c(69, 81)) +
  scale_color_manual(values = c("4" = mypal[3], "5" = mypal[4])) +
  scale_fill_manual(values = c("4" = mypal[3], "5" = mypal[4])) +
  scale_size_manual(values = c("4" = 2, "5" = 1)) +
  mytheme

ggsave("Figures/Type_4_5_distribution_5+cod.pdf", device = cairo_pdf, width = 6, height = 6)


# 4 Distribution map before and after 2012 --------------------------------------------
cod <- read_rds("Survey_data/cod_data.rds")

# filter type 4 and 5
cod <- cod %>%
  filter(
    otolithtype %in% c("4", "5"),
    age >= 5
  )
glimpse(cod)
cod %>%
  count(otolithtype)

# # filter readability 1
# cod <- cod %>%
#   filter(readability == "1")
# cod %>%
#   count(otolithtype)

# survey time
cod <- cod %>%
  mutate(month = month(DateTime),
         year = year(DateTime))
unique(cod$month)
unique(cod$year)

filter(cod, year <= 2013) %>%
  count(otolithtype)
filter(cod, year > 2013) %>%
  count(otolithtype)

# plot
# world map
world <- ne_countries(returnclass = "sf", scale = 50)

# dataframe to sf
points_sf <- st_as_sf(cod,
                      coords = c("Longitude", "Latitude"),
                      crs = 4326
)

# centroids
centroids_before_2013 <- points_sf %>%
  filter(year <= 2013) %>% 
  group_by(otolithtype) %>%
  summarise() %>%
  st_centroid()
centroids_after_2013 <- points_sf %>%
  filter(year > 2013) %>% 
  group_by(otolithtype) %>%
  summarise() %>%
  st_centroid()

# plot
f <- ggplot() +
  geom_sf(data = points_sf, aes(color = otolithtype, size = otolithtype), alpha = 0.25) +
  geom_sf(data = world, fill = "black") +
  geom_sf(data = centroids_before_2013, aes(fill = otolithtype), size = 4, shape = 24, stroke = 1, color = "black") +
  geom_sf(data = centroids_after_2013, aes(fill = otolithtype), size = 4, shape = 23, stroke = 1, color = "black") +
  scale_x_continuous("Longtitude", limits = c(5, 50)) +
  scale_y_continuous("Latitude", limits = c(69, 81)) +
  scale_color_manual(values = c("4" = mypal[3], "5" = mypal[4])) +
  scale_fill_manual(values = c("4" = mypal[3], "5" = mypal[4])) +
  scale_size_manual(values = c("4" = 2, "5" = 1)) +
  mytheme

ggsave("Figures/Type_4_5_distribution_5+cod.pdf", device = cairo_pdf, width = 6, height = 6)
















