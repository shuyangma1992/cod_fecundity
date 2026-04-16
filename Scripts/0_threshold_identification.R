library(tidyverse)
library(mgcv)
library(DHARMa)

# read data
data <- read_excel("Data/Fekunditet Andenes 1986_2025_6_osk_v3.xlsx")

# data filter
# Main_series: Y, Calendarday: delete 86, Sex: F, Oto_Type: 5, Oocyte_Stage: v, Year: 1999-2008
data <- data %>% 
  filter(Main_series == "Y",
         Calendarday != 86,
         Sex == "F",
         Oto_Type %in% c(4, 5),
         Oocyte_Stage %in% c("v", "ca"))

# full model, 1986-2025
model_1986_2025 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length) +
    log10(C_weight) +
    log10(Ooc_Mean_Dia_VIT) +
    log10(VN_new_Aug_Sept),
  data = data, family = gaussian(),
)

summary(model_1986_2025)
plot(model_1986_2025)

# gam
model_1986_2025 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length)+
    log10(C_weight) +
    log10(Ooc_Mean_Dia_VIT) +
    log10(VN_new_Aug_Sept),
  data = data, family = gaussian(),
)

summary(model_1986_2025)
plot(model_1986_2025, pages = 1)



simulationOutput <- simulateResiduals(fittedModel = model_1986_2025)
plot(simulationOutput)







# threshold model, 1986-2025
i = 2008
model_threshold <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length):I(Year <= i) + 
    log10(C_weight):I(Year <= i) +
    log10(Ooc_Mean_Dia_VIT):I(Year <= i) + 
    log10(VN_new_Aug_Sept):I(Year <= i),
  data = data, family = gaussian,
)
summary(model_threshold)
plot(model_threshold)

simulationOutput <- simulateResiduals(fittedModel = model_threshold)
plot(simulationOutput)

model_threshold <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length) + 
    log10(C_weight) +
    log10(Ooc_Mean_Dia_VIT) + 
    log10(VN_new_Aug_Sept):I(Year <= i),
  data = data, family = gaussian,
)
summary(model_threshold)
plot(model_threshold)

