library(tidyverse)
library(readxl)
library(ggsci)
library(scales)
library(ggpubr)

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

# 1 Data compile ----------------------------------------------------------
# # read cod survey data
# cod <- read_rds("Survey_data/cod_data.rds")
#
# # filter type 4 and 5
# cod <- cod %>%
#   filter(otolithtype %in% c("4", "5"),
#          age %in% c("6", "7", "8", "9", "10"))
#
# cod %>%
#   count(otolithtype)
#
# # data summary
# cod_summary <- cod %>%
#   group_by(otolithtype, age) %>%
#   summarize(mean = mean(length*100),
#             sd = sd(length*100))
#
# cod_summary <- cod_summary %>%
#   rename(type = 1, total_length = 3) %>%
#   mutate(period = 2,
#          data_source = "survey")

# sample data
data <- read_excel("Data/Table_S3_comparison_type_4_5_length_v2.xlsx", sheet = "forR") %>%
  mutate(
    type = as.character(type),
    period = as.character(period),
    data_source = "sample"
  )

# # combine data
# data <- bind_rows(data, cod_summary) %>%
#   mutate(period = as.character(period)) %>%
#   mutate


# 2 Plot ------------------------------------------------------------------
f <- ggplot(data) +
  geom_errorbar(
    aes(
      x = age, ymin = total_length - 1.96 * sd, ymax = total_length + 1.96 * sd,
      linetype = period, color = type
    ),
    position = position_dodge(width = 0.5), width = 0.1
  ) +
  geom_point(aes(x = age, y = total_length, shape = period, color = type),
    position = position_dodge(width = 0.5), size = 3
  ) +
  labs(color = "Type", shape = "Period", linetype = "Period") +
  scale_color_manual(
    values = c("4" = mypal[3], "5" = mypal[4]),
    labels = c("4" = "Type 4", "5" = "Type 5")
  ) +
  scale_shape_manual(
    values = c("1" = 16, "2" = 17),
    labels = c("1" = "Period I", "2" = "Period II")
  ) +
  scale_linetype_manual(
    values = c("1" = 2, "2" = 1),
    labels = c("1" = "Period I", "2" = "Period II")
  ) +
  scale_x_continuous("Age (year)") +
  scale_y_continuous("TL (cm)") +
  mytheme +
  theme(legend.position = c(0.1, 0.8))

ggsave("Figures/Type_4_5_length_at_age.pdf", device = cairo_pdf, width = 6, height = 4)
