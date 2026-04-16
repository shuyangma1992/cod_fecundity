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

# 1 Fecundity 7090 --------------------------------------------------------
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

# fecundity 90
fec90 <- read_rds("Outputs/Fecundity_90.rds")
fec90_mod648 <- read_rds("Outputs/Fecundity_90_MOD_648.rds")

# period mean (ground mean)
mean(fec90_mod648$fec90[1:4])
mean(fec90_mod648$fec90[5:13])
mean(fec90_mod648$fec90[14:18])
mean(fec90_mod648$fec70[1:4])
mean(fec90_mod648$fec70[5:13])
mean(fec90_mod648$fec70[14:18])

# condition factor
condition_factor <- data %>%
  select(Year, C_weight) %>%
  group_by(Year) %>%
  summarise(mean = mean(C_weight, na.rm = TRUE), sd = sd(C_weight, na.rm = TRUE)) %>%
  ungroup()

# fecundity 90 figure
f_fec_90 <- ggplot(fec90_mod648) +
  geom_point(aes(x = Year - 0.25, y = fec90), size = 0.75) +
  geom_errorbar(aes(x = Year - 0.25, ymin = fec90_low, ymax = fec90_high), width = 0.25, linewidth = 0.35) +
  geom_point(aes(x = Year - 0.25, y = fec70), color = mypal[1], size = 0.75) +
  geom_errorbar(aes(x = Year - 0.25, ymin = fec70_low, ymax = fec70_high), width = 0.25, color = mypal[1], linewidth = 0.35) +
  geom_point(data = condition_factor, aes(x = Year + 0.25, y = mean * 2.75), color = mypal[3], size = 0.75) +
  geom_errorbar(
    data = condition_factor,
    aes(x = Year + 0.25, ymin = mean * 2.75 - 5.5 * sd, ymax = mean * 2.75 + 5.5 * sd),
    width = 0.25, , color = mypal[3], linewidth = 0.35
  ) +
  annotate("text",
    label = "Fecundity at 90 and 70 cm (MOD 648 μm) and relative condition factor",
    x = 1985, hjust = 0.05, y = Inf, vjust = 1,
    family = "Arial"
  ) +
  annotate("segment",
    x = 1985.5, xend = 1989.5,
    y = mean(fec90_mod648$fec90[1:4]), yend = mean(fec90_mod648$fec90[1:4]),
    linetype = "dashed"
  ) +
  annotate("segment",
    x = 1998.5, xend = 2009.5,
    y = mean(fec90_mod648$fec90[5:13]), yend = mean(fec90_mod648$fec90[5:13]),
    linetype = "dashed"
  ) +
  annotate("segment",
    x = 2020.5, xend = 2025.5,
    y = mean(fec90_mod648$fec90[14:18]), yend = mean(fec90_mod648$fec90[14:18]),
    linetype = "dashed"
  ) +
  annotate("segment",
    x = 1985.5, xend = 1989.5,
    y = mean(fec90_mod648$fec70[1:4]), yend = mean(fec90_mod648$fec70[1:4]),
    linetype = "dashed", color = mypal[1]
  ) +
  annotate("segment",
    x = 1998.5, xend = 2009.5,
    y = mean(fec90_mod648$fec70[5:13]), yend = mean(fec90_mod648$fec70[5:13]),
    linetype = "dashed", color = mypal[1]
  ) +
  annotate("segment",
    x = 2020.5, xend = 2025.5,
    y = mean(fec90_mod648$fec70[14:18]), yend = mean(fec90_mod648$fec70[14:18]),
    linetype = "dashed", color = mypal[1]
  ) +
  scale_x_continuous("Year", limits = c(1985, 2025.5), breaks = seq(1985, 2025, 5)) +
  scale_y_continuous("Fecundity (million)",
    sec.axis = sec_axis(~ . / 2.5, name = "Relative condition factor", breaks = c(0.5, 1.0, 1.5))
  ) +
  mytheme +
  theme(
    axis.line.y.right = element_line(color = mypal[3]),
    axis.ticks.y.right = element_line(color = mypal[3]),
    axis.title.y.right = element_text(color = mypal[3], angle = 90),
    axis.text.y.right = element_text(color = mypal[3])
  )

# MOD
f_MOD <- ggplot(data) +
  geom_boxplot(aes(x = Year, y = Ooc_Mean_Dia_VIT, group = Year), linewidth = 0.35, outlier.size = 0.5) +
  geom_hline(yintercept = 648, linetype = "dashed") +
  annotate("text",
    label = "MOD",
    x = 1985, hjust = 0.05, y = Inf, vjust = 1,
    family = "Arial"
  ) +
  scale_x_continuous("Year", limits = c(1985, 2025.5), breaks = seq(1985, 2025, 5)) +
  scale_y_continuous("MOD (μm)") +
  mytheme

# Fecundity vs. condition factor
F_C <- left_join(fec90_mod648, condition_factor)

F_C <- F_C %>%
  mutate(period = case_when(
    Year %in% c(1986:1989) ~ "1980s",
    Year %in% c(1999:2009) ~ "2000s",
    Year %in% c(2021:2025) ~ "2020s",
  ))

pairwise.t.test(F_C$fec90, F_C$period)
pairwise.t.test(F_C$fec70, F_C$period)

F_C_summary <- F_C %>%
  group_by(period) %>%
  summarize(
    fec90_mean = mean(fec90),
    fec70_mean = mean(fec70),
    con_f = mean(mean)
  )

f_F_C <- ggplot(F_C) +
  geom_point(aes(x = mean, y = fec90)) +
  geom_errorbar(aes(x = mean, ymin = fec90_low, ymax = fec90_high), width = 0, linewidth = 0.1) +
  geom_errorbar(aes(y = fec90, xmin = mean - 2 * sd, xmax = mean + 2 * sd), width = 0, linewidth = 0.1) +
  facet_wrap(~period, scale = "free_x") +
  scale_x_continuous("Cweight") +
  scale_y_continuous("Fp (million)") +
  mytheme




# data <- data %>%
#   filter(C_weight < 1.7)
#
# f_fec_con <- ggplot(data) +
#   geom_point(aes(x = C_weight, y = Fec_Mill, color = period)) +
#   geom_smooth(aes(x = C_weight, y = Fec_Mill, color = period), method = "lm") +
#   scale_x_continuous("Cweight") +
#   scale_y_continuous("Fp (million)") +
#   mytheme
#



# fecundity figure
ggarrange(f_MOD, f_fec_90,
  nrow = 2, align = "hv",
  labels = c("a", "b"), font.label = list(family = "Arial")
)

ggsave("Figures/Fecundity.pdf", device = cairo_pdf, width = 6, height = 5)



# 2 Other fecundity figure ------------------------------------------------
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

# fecundity other
fec_relative <- data %>%
  select(Year, Rel_Fec) %>%
  group_by(Year) %>%
  summarise(mean = mean(Rel_Fec, na.rm = TRUE), sd = sd(Rel_Fec, na.rm = TRUE)) %>%
  ungroup()

fec_somatic <- data %>%
  select(Year, Rel_Fec_somatic) %>%
  group_by(Year) %>%
  summarise(mean = mean(Rel_Fec_somatic, na.rm = TRUE), sd = sd(Rel_Fec_somatic, na.rm = TRUE)) %>%
  ungroup()

fec_cubic <- data %>%
  select(Year, R_Fec_cubic) %>%
  group_by(Year) %>%
  summarise(mean = mean(R_Fec_cubic, na.rm = TRUE), sd = sd(R_Fec_cubic, na.rm = TRUE)) %>%
  ungroup()




# relative fecundity
f_fec_relative <- ggplot(fec_relative) +
  geom_point(aes(x = Year, y = mean)) +
  geom_errorbar(aes(x = Year, ymin = ifelse((mean - 2 * sd) < 0, 0, mean - 2 * sd), ymax = mean + 2 * sd), width = 0.25) +
  annotate("text",
    label = "Relative fecundity (RFP)",
    x = 1985, hjust = 0.05, y = Inf, vjust = 1,
    family = "Arial"
  ) +
  scale_x_continuous("Year", limits = c(1985, 2025.5), breaks = seq(1985, 2025, 5)) +
  scale_y_continuous("RFP") +
  mytheme

# fecundity somatic
f_fec_somatic <- ggplot(fec_somatic) +
  geom_point(aes(x = Year, y = mean)) +
  geom_errorbar(aes(x = Year, ymin = ifelse((mean - 2 * sd) < 0, 0, mean - 2 * sd), ymax = mean + 2 * sd), width = 0.25) +
  annotate("text",
    label = "Somatic relative fecundity (RFS)",
    x = 1985, hjust = 0.05, y = Inf, vjust = 1,
    family = "Arial"
  ) +
  scale_x_continuous("Year", limits = c(1985, 2025.5), breaks = seq(1985, 2025, 5)) +
  scale_y_continuous("RFS") +
  mytheme

# fecundity cubic
f_fec_cubic <- ggplot(fec_cubic) +
  geom_point(aes(x = Year, y = mean)) +
  geom_errorbar(aes(x = Year, ymin = ifelse((mean - 2 * sd) < 0, 0, mean - 2 * sd), ymax = mean + 2 * sd), width = 0.25) +
  annotate("text",
    label = "Cubic relative fecundity (RFC)",
    x = 1985, hjust = 0.05, y = Inf, vjust = 1,
    family = "Arial"
  ) +
  scale_x_continuous("Year", limits = c(1985, 2025.5), breaks = seq(1985, 2025, 5)) +
  scale_y_continuous("RFC") +
  mytheme


# relative fecundity figure
ggarrange(f_fec_relative, f_fec_somatic, f_fec_cubic,
  nrow = 3, align = "hv",
  labels = c("a", "b", "c"), font.label = list(family = "Arial")
)

ggsave("Figures/Relative_fecundity.pdf", device = cairo_pdf, width = 6, height = 6)
