library(tidyverse)
library(readxl)
library(mgcv)
library(broom)
library(sjPlot)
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

# read model
model <- read_rds("Outputs/Fecundity_model_2001_2005_temperature_type_interaction.rds")

coeffient <- plot_model(model, type = "est")$data

fitted <- plot_model(model, type = "pred", terms = c("VN_new_Aug_Sept", "Oto_Type"))$data

# figure
f1 <- ggplot(coeffient) +
  geom_vline(xintercept = 0) +
  geom_errorbar(
    aes(
      xmin = conf.low, xmax = conf.high, y = term,
      color = ifelse(estimate >= 0, "positive", "negative")
    ),
    width = 0, show.legend = FALSE
  ) +
  geom_point(
    aes(
      x = estimate, y = term,
      color = ifelse(estimate >= 0, "positive", "negative")
    ),
    show.legend = FALSE
  ) +
  scale_color_manual(values = c(
    "positive" = mypal[1],
    "negative" = mypal[3]
  )) +
  scale_x_continuous("Coefficient") +
  scale_y_discrete("Variable", label = c(
    "Tvn X Contingent (Migrant)",
    "Contingent (Migrant)",
    "Tvn",
    "MOD",
    "Relative condition factor",
    "Total length"
  )) +
  mytheme

f2 <- ggplot(fitted) +
  geom_ribbon(aes(x = x, ymin = conf.low, ymax = conf.high, color = group, fill = group), alpha = 0.25) +
  geom_line(aes(x = x, y = predicted, color = group)) +
  scale_color_manual("Contingent",
    labels = c("Resident", "Migrant"),
    values = c("4" = mypal[6], "5" = mypal[4])
  ) +
  scale_fill_manual("Contingent",
    labels = c("Resident", "Migrant"),
    values = c("4" = mypal[6], "5" = mypal[4])
  ) +
  scale_x_continuous("Tvn (°C)") +
  scale_y_continuous("Partial effect on fecundity") +
  mytheme +
  theme(legend.position = c(0.25, 0.25))

ggarrange(f1, f2,
  nrow = 1, ncol = 2, widths = c(1, 1), labels = c("a", "b"),
  font.label = list(family = "Arial")
)

ggsave("Figures/Temperature_type.pdf", device = cairo_pdf, width = 7, height = 3)








