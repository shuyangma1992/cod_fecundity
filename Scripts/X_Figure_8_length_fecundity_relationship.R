library(tidyverse)
library(readxl)
library(sjPlot)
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


# 1 Period 1 --------------------------------------------------------------
# read data
data <- read_excel("Data/Fekunditet Andenes 1986_2025_6_osk_v3.xlsx")

# data filter
# Main_series: Y, Calendarday: delete 86, Sex: F, Oto_Type: 5, Oocyte_Stage: v, Year: 2001-2025
data <- data %>%
  filter(
    Main_series == "Y",
    Calendarday != 86,
    Sex == "F",
    Oto_Type %in% c(1, 2, 4, 5),
    Oocyte_Stage %in% c("v"),
    Year <= 2000
  ) %>%
  drop_na(Fec_Mill)

# model plot
glm_type4 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length),
  data = filter(data, Oto_Type == "4"), family = gaussian(),
)
plot_model(glm_type4, type = "pred")

glm_type5 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length),
  data = filter(data, Oto_Type == "5"), family = gaussian(),
)
plot_model(glm_type5, type = "pred")

# figure data
a <- as.data.frame(plot_model(glm_type4, type = "pred", terms = "Fish_Length [50, 60, 70, 80, 90, 100, 110, 120]")$data) %>%
  mutate(type = "type4")

b <- as.data.frame(plot_model(glm_type5, type = "pred", terms = "Fish_Length [50, 60, 70, 80, 90, 100, 110, 120]")$data) %>%
  mutate(type = "type5")

figure_data_period1 <- bind_rows(a, b) %>%
  mutate(period = "Period I")

# f1 <- ggplot(figure_data) +
#   geom_ribbon(aes(x = x, ymin = conf.low, ymax = conf.high, fill = type), alpha = 0.10) +
#   geom_line(aes(x = x, y = predicted, color = type)) +
#   scale_x_continuous("TL (cm)", breaks = seq(0, 130, 10)) +
#   scale_y_continuous("Fp (million)") +
#   scale_color_manual(values = c("type1" = mypal[1],
#                                 "type2" = mypal[2],
#                                 "type4" = mypal[3],
#                                 "type5" = mypal[4])) +
#   scale_fill_manual(values = c("type1" = mypal[1],
#                                "type2" = mypal[2],
#                                "type4" = mypal[3],
#                                "type5" = mypal[4])) +
#   mytheme +
#   theme(legend.position = c(0.25, 0.75))

# 2 Period 2 --------------------------------------------------------------
# read data
data <- read_excel("Data/Fekunditet Andenes 1986_2025_6_osk_v3.xlsx")

# data filter
# Main_series: Y, Calendarday: delete 86, Sex: F, Oto_Type: 5, Oocyte_Stage: v, Year: 2001-2025
data <- data %>%
  filter(
    Main_series == "Y",
    Calendarday != 86,
    Sex == "F",
    Oto_Type %in% c(1, 2, 4, 5),
    Oocyte_Stage %in% c("v", "ca"),
    Year >= 2001
  ) %>%
  drop_na(Fec_Mill)

# model plot
glm_type1 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length),
  data = filter(data, Oto_Type == "1"), family = gaussian(),
)
plot_model(glm_type1, type = "pred")

glm_type2 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length),
  data = filter(data, Oto_Type == "2"), family = gaussian(),
)
plot_model(glm_type2, type = "pred")

glm_type4 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length),
  data = filter(data, Oto_Type == "4"), family = gaussian(),
)
plot_model(glm_type4, type = "pred")

glm_type5 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length),
  data = filter(data, Oto_Type == "5"), family = gaussian(),
)
plot_model(glm_type5, type = "pred")

# figure data
a <- as.data.frame(plot_model(glm_type1, type = "pred", terms = "Fish_Length [50, 60, 70, 80, 90, 100]")$data) %>%
  mutate(type = "type1")

b <- as.data.frame(plot_model(glm_type2, type = "pred", terms = "Fish_Length [50, 60, 70, 80, 90, 100]")$data) %>%
  mutate(type = "type2")

c <- as.data.frame(plot_model(glm_type4, type = "pred", terms = "Fish_Length [50, 60, 70, 80, 90, 100, 110, 120]")$data) %>%
  mutate(type = "type4")

d <- as.data.frame(plot_model(glm_type5, type = "pred", terms = "Fish_Length [50, 60, 70, 80, 90, 100, 110, 120]")$data) %>%
  mutate(type = "type5")

figure_data_period2 <- bind_rows(a, b, c, d) %>%
  mutate(period = "Period II")


# 3 Figure ----------------------------------------------------------------
f <- ggplot() +
  geom_ribbon(
    data = figure_data_period1,
    aes(x = x, ymin = conf.low, ymax = conf.high, fill = type), alpha = 0.10
  ) +
  geom_line(
    data = figure_data_period1,
    aes(x = x, y = predicted, color = type), linetype = "dashed"
  ) +
  geom_ribbon(
    data = figure_data_period2,
    aes(x = x, ymin = conf.low, ymax = conf.high, fill = type), alpha = 0.10
  ) +
  geom_line(
    data = figure_data_period2,
    aes(x = x, y = predicted, color = type), linetype = "solid"
  ) +
  scale_x_continuous("TL (cm)", breaks = seq(0, 130, 10)) +
  scale_y_continuous("Fp (million)") +
  scale_color_manual(values = c(
    "type1" = mypal[1],
    "type2" = mypal[2],
    "type4" = mypal[3],
    "type5" = mypal[4]
  )) +
  scale_fill_manual(values = c(
    "type1" = mypal[1],
    "type2" = mypal[2],
    "type4" = mypal[3],
    "type5" = mypal[4]
  )) +
  scale_linetype_manual(values = c(
    "Period 1" = "dashed",
    "Period 2" = "solid"
  )) +
  mytheme +
  theme(legend.position = c(0.25, 0.75))


ggsave("Figures/Fecundity_length_relationship.pdf", device = cairo_pdf, width = 6, height = 4)



# X sample size for different types ---------------------------------------
# read data
data <- read_excel("Data/Fekunditet Andenes 1986_2025_6_osk_v3.xlsx")

# data filter
# Main_series: Y, Calendarday: delete 86, Sex: F, Oto_Type: 5, Oocyte_Stage: v, Year: 2001-2025
data <- data %>%
  filter(
    Main_series == "Y",
    Calendarday != 86,
    Sex == "F",
    Oto_Type %in% c(1, 2, 3, 4, 5),
    Oocyte_Stage %in% c("v", "ca")
  ) %>%
  drop_na(Fec_Mill)

# full period
data %>%
  group_by(Oto_Type) %>%
  summarize(sample_size = n())

# before 2000
data %>%
  filter(Year <= 2000) %>%
  group_by(Oto_Type) %>%
  summarize(sample_size = n())

# after 2001
data %>%
  filter(Year >= 2001) %>%
  group_by(Oto_Type) %>%
  summarize(sample_size = n())
