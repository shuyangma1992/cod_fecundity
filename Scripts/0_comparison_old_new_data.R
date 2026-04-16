library(tidyverse)
library(psych)
library(readxl)

# read data
data <- read_excel("Data/Fekunditet Andenes 1986_2025_6_osk_v3.xlsx")
VN <- read_excel("Data/VN_aug_1953_2024.xlsx")
kola <- read_excel("Data/kolatab_incl_2023.xlsx")
sst <- read_rds("Outputs/HadISST_aug_sep.rds") %>% 
  rename(sst = 2)

# data filter
# Main_series: Y, Calendarday: delete 86, Sex: F, Oto_Type: 5, Oocyte_Stage: v, Year: 1999-2008
data <- data %>% 
  filter(Main_series == "Y",
         Calendarday != 86,
         Sex == "F",
         Oto_Type %in% c(4, 5),
         Oocyte_Stage %in% c("v", "ca")) %>% 
  drop_na(Fec_Mill)

data_2 <- data %>% 
  filter(Main_series == "Y",
         Calendarday != 86,
         Sex == "F",
         Oto_Type %in% c(4, 5)) %>% 
  drop_na(Fec_Mill)

a <- anti_join(data_2, data)

# new data summary
data_summary <- data %>% 
  group_by(Year, Calendarday) %>% 
  summarise(number = n())

# C_weight and C_correct
cor.test(data$C_weight, data$C_weight_corrected) # 0.45

# LC and MOD
cor.test(data$Ooc_LC_Mean, data$Ooc_Mean_Dia_VIT) # 0.92

# VN old and new
cor.test(VN$Old, VN$New) # 0.99

# VN new and kola
VN <- left_join(VN, kola) 
cor.test(VN$New, VN$Aug_Sept) # 0.85

# VN new and SST
sst <- left_join(sst, rename(VN, year = 1))
cor.test(sst$New, sst$sst) # 0.62

# VN and growth
data <- data %>% 
  mutate(growth = Fish_Length/Oto_Age)
cor.test(data$growth, data$VN_new_Aug_Sept) # -0.16

data_growth <- data %>% 
  group_by(Year) %>% 
  summarise(growth_sd = sd(growth))
  
f_growth <- ggplot(data) +
  geom_boxplot(aes(x = Year, y = growth, group = Year))





