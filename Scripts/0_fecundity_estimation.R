library(readxl)
library(tidyverse)
library(nlme)
library(broom)
library(mgcv)
library(randomForest)
library(ggsci)

# Estimate FEC90 for all the years ----------------------------------------
#read data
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


estimate_results <- NULL
for (i in unique(data$Year)) {
  
    # i = 1999
    
    data_loop <- data %>% 
      filter(Year == i)
    
    mod <- glm(log10(Fec_Mill)~log10(Fish_Length), data = data_loop)
    a <- as.data.frame(summary(mod)$coefficients)
    estimate_loop <- data.frame(Year = i, 
                                n = dim(data_loop)[1],
                                Intercept = a[1,1], Intercept.std.error = a[1,2],
                                Slope = a[2,1], Slope.std.error = a[2,2],
                                FEC90_log10 = predict(mod, newdata = data.frame(Fish_Length=90), type = 'response', se.fit = TRUE)$fit,
                                FEC90_se_log10 = predict(mod, newdata = data.frame(Fish_Length=90), type = 'response', se.fit = TRUE)$se.fit,
                                FEC70_log10 = predict(mod, newdata = data.frame(Fish_Length=70), type = 'response', se.fit = TRUE)$fit,
                                FEC70_se_log10 = predict(mod, newdata = data.frame(Fish_Length=70), type = 'response', se.fit = TRUE)$se.fit)
      
    estimate_results <- rbind(estimate_results,estimate_loop)
      

    
  }
  

estimate_results_antilog <- estimate_results %>% 
  mutate(FEC90 = 10^FEC90_log10,
         FEC90_up = 10^(FEC90_log10+1.96*FEC90_se_log10),
         FEC90_low = 10^(FEC90_log10-1.96*FEC90_se_log10),
         FEC70 = 10^FEC70_log10,
         FEC70_up = 10^(FEC70_log10+1.96*FEC70_se_log10),
         FEC70_low = 10^(FEC70_log10-1.96*FEC70_se_log10),
         a = 10^Intercept,
         a_se_log = Intercept.std.error,
         b = Slope,
         b_se = Slope.std.error) 

write_csv(estimate_results_antilog,"Outputs/FEC.csv")





