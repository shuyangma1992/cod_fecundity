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
         Oto_Type %in% c(5),
         Oocyte_Stage %in% c("v"),
         Year %in% c(1999:2008))

# total length and c_weight_corrected are not correlated
cor.test(data$Fish_Length, data$C_weight_corrected)
cor.test(data$Fish_Length, data$C_weight)

# normal distribution
hist(log(data$Fec_Mill))

# previous model Formula 13, Kjesbu et al.
previous_model <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length) +
    log10(C_weight) +
    log10(Ooc_LC_Mean) +
    log10(VN_old_Aug_Sept),
  data = data, family = gaussian,
)

summary(previous_model)
