library(tidyverse)
library(readxl)

# read data
data <- read_excel("Data/Fekunditet Andenes 1986_2025_6_osk_v3.xlsx")

# data filter
# Main_series: Y, Calendarday: delete 86, Sex: F, Oto_Type: 5, Oocyte_Stage: v, Year: 1999-2008
data <- data %>% 
  filter(Main_series == "Y",
         Calendarday != 86,
         Sex == "F",
         Oto_Type %in% c(4, 5),
         Oocyte_Stage %in% c("v", "ca")) %>% 
  drop_na(Fec_Mill)

# mean MOD
mean(data$Ooc_Mean_Dia_VIT) # 648

# estimate fecundity at 90cm by GLM
fec90 <- NULL
for (i in unique(data$Year)) {
  
  # i=1986
  data_loop <- filter(data, Year == i)
  mod <- glm(log(Fec_Mill) ~ log(Fish_Length) + log(Ooc_Mean_Dia_VIT), data = data_loop)
  mod_parameter <- as.data.frame(summary(mod)$coefficients)
  fec90_loop <- data.frame(
    Year = i,
    Intercept = mod_parameter[1, 1], Intercept.std.error = mod_parameter[1, 2],
    Slope = mod_parameter[2, 1], Slope.std.error = mod_parameter[2, 2],
    fit = predict(mod, newdata = data.frame(Fish_Length = 90, Ooc_Mean_Dia_VIT = 648), type = "response", se.fit = TRUE)$fit,
    fit_se = predict(mod, newdata = data.frame(Fish_Length = 90, Ooc_Mean_Dia_VIT = 648), type = "response", se.fit = TRUE)$se.fit,
    fit2 = predict(mod, newdata = data.frame(Fish_Length = 70, Ooc_Mean_Dia_VIT = 648), type = "response", se.fit = TRUE)$fit,
    fit_se2 = predict(mod, newdata = data.frame(Fish_Length = 70, Ooc_Mean_Dia_VIT = 648), type = "response", se.fit = TRUE)$se.fit
  )

  fec90 <- rbind(fec90, fec90_loop)
  
}
# calculate fec90
fec90 <- fec90 %>%
  mutate(
    fec90 = exp(fit),
    fec90_high = exp(fit + 2 * fit_se),
    fec90_low = exp(fit - 2 * fit_se),
    fec70 = exp(fit2),
    fec70_high = exp(fit2 + 2 * fit_se2),
    fec70_low = exp(fit2 - 2 * fit_se2)
  ) %>%
  mutate(model = "GLM")

# save data
saveRDS(fec90, "Outputs/Fecundity_90_MOD_648.rds")

