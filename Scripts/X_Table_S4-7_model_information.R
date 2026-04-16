library(tidyverse)
library(DHARMa)
library(readxl)
library(mgcv)
library(randomForest)
library(broom)
library(sjPlot)
library(pdp)
library(ggsci)
library(ggpubr)
library(scales)
library(DT)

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

data_rf <- data %>% 
  select(Year, Fec_Mill, Fish_Length, C_weight, Ooc_Mean_Dia_VIT, VN_new_Aug_Sept) %>% 
  drop_na() 

# model list
model_list <- read_rds("Outputs/Fecundity_model_list.rds")

# loop
model_information <- NULL
model_parameter <- list()
for (i in 1:9) {
  
  # i = 4
  # model type
  model_type <- case_when(
    i %in% c(1, 4, 7) ~ "glm",
    i %in% c(2, 5, 8) ~ "gam",
    i %in% c(3, 6, 9) ~ "rf"
  )
  
  # model period
  model_period <- case_when(
    i %in% c(1, 2, 3) ~ "1986-2025",
    i %in% c(4, 5, 6) ~ "1986-2000",
    i %in% c(7, 8, 9) ~ "2001-2025"
  )
  
  # model
  model_loop <- model_list[[i]]
  
  # r2
  r2 <- ifelse(model_type == "glm", 
               (glance(model_loop)$null.deviance - glance(model_loop)$deviance)/glance(model_loop)$null.deviance,
               ifelse(model_type == "gam", 
                      summary(model_loop)$dev.expl, 
                      tail(model_loop$rsq, 1)))
  
  # RMSE
  rmse <- ifelse(model_type == "glm", 
                 sqrt(sum(residuals(model_loop)^2)/length(residuals(model_loop))),
                 ifelse(model_type == "gam", 
                        sqrt(sum(residuals(model_loop)^2)/length(residuals(model_loop))),
                        sqrt(sum((log10(model_loop$y) - log10(model_loop$predicted))^2)/length(model_loop$y - model_loop$predicted))))
  
  # AIC
  aic <- ifelse(model_type == "glm",
                glance(model_loop)$AIC,
                ifelse(model_type == "gam", glance(model_loop)$AIC, NA))
  
  # parameters
  model_parameter_loop <- if(model_type == "glm") {
    
    tidy(model_loop, conf.int = T)
    
  } else {
    
    if(model_type == "gam") {
      
      tidy(model_loop, conf.int = T)
      
    } else {
      
      importance(model_loop)
      
    }
    
  }
  
  # combine results
  model_information_loop <- data.frame(model_period = model_period,
                                       model_type = model_type,
                                       r2 = r2,
                                       rmse = rmse, 
                                       aic = aic)
  
  model_information <- bind_rows(model_information, model_information_loop)
  
  model_parameter_loop <- list(model_parameter_loop)
  model_parameter <- c(model_parameter, model_parameter_loop)
  
}

saveRDS(model_information, "Outputs/Fecundity_model_information.rds")
saveRDS(model_parameter, "Outputs/Fecundity_model_parameter.rds")

datatable(model_information)
datatable(model_parameter[[9]])

