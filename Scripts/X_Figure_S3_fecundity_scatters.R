library(tidyverse)
library(readxl)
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
  legend.text = element_text(family = "Arial")
)

# read data
data <- read_excel("Data/Fekunditet Andenes 1986_2025_6_osk_v3.xlsx")

# data filter
# Main_series: Y, Calendarday: delete 86, Sex: F, Oto_Type: 5, Oocyte_Stage: v, Year: 1999-2008
data <- data %>%
  filter(
    Main_series == "Y",
    Calendarday != 86,
    Sex == "F",
    Oto_Type %in% c(4, 5),
    Oocyte_Stage %in% c("v", "ca")
  ) %>%
  drop_na(Fec_Mill)

# # year group
# data <- data %>%
#   mutate(group = case_match(Year,
#                             c(1986:1989) ~ "1986-1989",
#                             c(1999:2009) ~ "1999-2009",
#                             c(2021:2025) ~ "2021-2025"))

f_TL <- ggplot(data) +
  geom_point(aes(x = Fish_Length, y = Fec_Mill), alpha = 0.5) +
  # geom_point(data = filter(data, Year == 2024), aes(x = Fish_Length, y = Fec_Mill), color = "black") +
  # scale_color_manual(values = c("1986-1989" = mypal[1],
  #                               "1999-2009" = mypal[2],
  #                               "2021-2025" = mypal[3])) +
  scale_x_continuous("TL (cm)") +
  scale_y_continuous("Fp (million)") +
  mytheme +
  theme(legend.position = c(0.2, 0.8))

f_C <- ggplot(data) +
  geom_point(aes(x = C_weight, y = Fec_Mill), alpha = 0.5) +
  scale_x_continuous("Cweight") +
  scale_y_continuous("Fp (million)") +
  mytheme +
  theme(legend.position = c(0.2, 0.8))

f_MOD <- ggplot(data) +
  geom_point(aes(x = Ooc_Mean_Dia_VIT, y = Fec_Mill), alpha = 0.5) +
  scale_x_continuous("MOD (um)") +
  scale_y_continuous("Fp (million)") +
  mytheme +
  theme(legend.position = c(0.2, 0.8))

f_TVN <- ggplot(data) +
  geom_point(aes(x = VN_new_Aug_Sept, y = Fec_Mill), alpha = 0.5) +
  scale_x_continuous("TVN (°C)") +
  scale_y_continuous("Fp (million)") +
  mytheme +
  theme(legend.position = c(0.2, 0.8))

# combine figures
ggarrange(f_TL, f_C, f_MOD, f_TVN,
  nrow = 2, ncol = 2, align = "hv",
  labels = c("a", "b", "c", "d"), font.label = list(family = "Arial")
)

ggsave("Figures/Fecundity_scatters.pdf", device = cairo_pdf, width = 6, height = 6)
