library(tidyverse)
library(readxl)
library(ggsci)
library(ggpubr)
library(scales)
library(psych)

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


# temperature VN 8-9
vn <- read_excel("Data/VN_aug_1953_2024.xlsx") %>%
  rename(year = 1, T_vn = 3) %>%
  select(1, 3)

# temperature kola section 8-9
kola <- read_excel("Data/kolatab_incl_2024.xlsx") %>%
  rename(year = 1, T_kola = 16) %>%
  select(1, 16)

# temperature HadISST
sst <- read_rds("Outputs/HadISST_aug_sep.rds") %>% 
  rename(sst = 2)

# combine data
temp <- left_join(sst, vn) %>%
  left_join(kola) %>%
  filter(year >= 1900)

# calculate anomaly, climatology period set as 1971-2000
temp_climatology <- temp %>% 
  filter(between(year, 1971, 2000)) %>% 
  summarize(across(c(sst, T_vn, T_kola), ~ mean(.x, na.rm = TRUE)))
  
temp_anomaly <- temp %>% 
  mutate(sst = sst - temp_climatology$sst,
         T_vn = T_vn - temp_climatology$T_vn,
         T_kola = T_kola - temp_climatology$T_kola)

# correlation
print(corr.test(temp_anomaly), digits = 5)

# figure
f_vn <- ggplot(temp_anomaly) +
  annotate("rect", xmin = 1985.5, xmax = 2025, ymin = -Inf, ymax = Inf, fill = "grey90") +
  geom_bar(aes(x = year, y = T_vn, fill = ifelse(T_vn > 0, "positive", "negative")),
    stat = "identity", show.legend = FALSE
  ) +
  # geom_smooth(aes(x = year, y = T_vn), method = "loess", color = "black") +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 2000, linetype = "dashed") +
  annotate("text",
    label = "Temperature (Vardø North)",
    x = 1900, hjust = 0.05, y = Inf, vjust = 1,
    family = "Arial"
  ) +
  scale_fill_manual(values = c(positive = mypal[3],
                               negative = mypal[1])) + 
  scale_x_continuous("Year", limits = c(1900, 2025), breaks = seq(1900, 2025, 20)) +
  scale_y_continuous("TVN (°C)") +
  mytheme

f_kola <- ggplot(temp_anomaly) +
  annotate("rect", xmin = 1985.5, xmax = 2025, ymin = -Inf, ymax = Inf, fill = "grey90") +
  geom_bar(aes(x = year, y = T_kola, fill = ifelse(T_kola > 0, "positive", "negative")),
           stat = "identity", show.legend = FALSE
  ) +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 2000, linetype = "dashed") +
  annotate("text",
           label = "Temperature (Kola)",
           x = 1900, hjust = 0.05, y = Inf, vjust = 1,
           family = "Arial"
  ) +
  scale_fill_manual(values = c(positive = mypal[3],
                               negative = mypal[1])) + 
  scale_x_continuous("Year", limits = c(1900, 2025), breaks = seq(1900, 2025, 20)) +
  scale_y_continuous("TKola (°C)") +
  mytheme

f_sst <- ggplot(temp_anomaly) +
  annotate("rect", xmin = 1985.5, xmax = 2025, ymin = -Inf, ymax = Inf, fill = "grey90") +
  geom_bar(aes(x = year, y = sst, fill = ifelse(sst > 0, "positive", "negative")),
           stat = "identity", show.legend = FALSE
  ) +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 2000, linetype = "dashed") +
  annotate("text",
           label = "Sea surface temperature (Barents Sea)",
           x = 1900, hjust = 0.05, y = Inf, vjust = 1,
           family = "Arial"
  ) +
  scale_fill_manual(values = c(positive = mypal[3],
                               negative = mypal[1])) + 
  scale_x_continuous("Year", limits = c(1900, 2025), breaks = seq(1900, 2025, 20)) +
  scale_y_continuous("SST (°C)") +
  mytheme

# combine figures
ggarrange(f_vn, f_kola, f_sst, nrow = 3, align = "hv", 
          labels = c("a", "b", "c"), font.label = list(family = "Arial"))
  
ggsave("Figures/Temperature.pdf", device = cairo_pdf, width = 4, height = 6)









