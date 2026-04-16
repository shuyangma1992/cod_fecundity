library(tidyverse)
library(DHARMa)
library(readxl)
library(mgcv)
library(randomForest)
library(broom)
# library(mgcViz)
# library(jtools)
library(sjPlot)
library(pdp)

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

# data <- data %>% 
#   mutate(Oto_Type = factor(Oto_Type)) 
# mutate(VN_new_Aug_Sept = log10(VN_new_Aug_Sept))

hist(log10(data$Fec_Mill), breaks = 50)
hist(log10(filter(data, between(Year, 1986, 2000))$Fec_Mill), breaks = 50)
hist(log10(filter(data, between(Year, 2001, 2025))$Fec_Mill), breaks = 50)

# 1 Temperature X Type----------------------------------------------------------------------
#################################################################### Full period
glm_1986_2025 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length) +
    log10(C_weight) +
    log10(Ooc_Mean_Dia_VIT) +
    log10(VN_new_Aug_Sept)*as.factor(Oto_Type),
  data = data, family = gaussian(),
)

# R2
(glance(glm_1986_2025)$null.deviance - glance(glm_1986_2025)$deviance)/glance(glm_1986_2025)$null.deviance

# RMSE
sqrt(sum(residuals(glm_1986_2025)^2)/length(residuals(glm_1986_2025)))

# AIC
glance(glm_1986_2025)$AIC

# parameters
tidy(glm_1986_2025, conf.int = T)

# plot
plot_model(glm_1986_2025, type = "est")

plot_model(glm_1986_2025, type = "pred", terms = "Fish_Length")
plot_model(glm_1986_2025, type = "pred", terms = "C_weight")
plot_model(glm_1986_2025, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(glm_1986_2025, type = "pred", terms = "VN_new_Aug_Sept")

# standard coefficient
standardize_parameters(glm_1986_2025, method = "basic") 


############################################################# Period I 1986-2000
glm_1986_2000 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length) +
    log10(C_weight) +
    log10(Ooc_Mean_Dia_VIT) +
    log10(VN_new_Aug_Sept)*as.factor(Oto_Type),
  data = filter(data, between(Year, 1986, 2000)), family = gaussian(),
)

# R2
(glance(glm_1986_2000)$null.deviance - glance(glm_1986_2000)$deviance)/glance(glm_1986_2000)$null.deviance

# RMSE
sqrt(sum(residuals(glm_1986_2000)^2)/length(residuals(glm_1986_2000)))

# AIC
glance(glm_1986_2000)$AIC

# parameters
tidy(glm_1986_2000, conf.int = T)

# plot
plot_model(glm_1986_2025, type = "est")

plot_model(glm_1986_2000, type = "pred", terms = "Fish_Length")
plot_model(glm_1986_2000, type = "pred", terms = "C_weight")
plot_model(glm_1986_2000, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(glm_1986_2000, type = "pred", terms = "VN_new_Aug_Sept")

# standard coefficient
standardize_parameters(glm_1986_2000, method = "basic") 

############################################################ Period II 2001-2025
glm_2001_2025 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length) +
    log10(C_weight) +
    log10(Ooc_Mean_Dia_VIT) +
    log10(VN_new_Aug_Sept)*as.factor(Oto_Type),
  data = filter(data, between(Year, 2001, 2025)), family = gaussian(),
)

# R2
(glance(glm_2001_2025)$null.deviance - glance(glm_2001_2025)$deviance)/glance(glm_2001_2025)$null.deviance

# RMSE
sqrt(sum(residuals(glm_2001_2025)^2)/length(residuals(glm_2001_2025)))

# AIC
glance(glm_2001_2025)$AIC

# parameters
tidy(glm_2001_2025, conf.int = T)

# plot
plot_model(glm_2001_2025, type = "est")
plot_model(glm_2001_2025, type = "pred", terms = "Fish_Length")
plot_model(glm_2001_2025, type = "pred", terms = "C_weight")
plot_model(glm_2001_2025, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(glm_2001_2025, type = "pred", terms = "VN_new_Aug_Sept")
plot_model(glm_2001_2025, type = "est", terms = "Oto_Type")

plot_model(glm_2001_2025, type = "pred", terms = c("VN_new_Aug_Sept", "Oto_Type"))
plot_model(glm_2001_2025, type = "pred", terms = c("Fish_Length", "Oto_Type"))

# standard coefficient
standardize_parameters(glm_2001_2025, method = "basic") 

# save model
saveRDS(glm_2001_2025, "Outputs/Fecundity_model_2001_2005_temperature_type_interaction.rds")



# 2 Temperature X Type and Fish length X Type -----------------------------
############################################################ Period II 2001-2025
glm_2001_2025 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length)*as.factor(Oto_Type) +
    log10(C_weight) +
    log10(Ooc_Mean_Dia_VIT) +
    log10(VN_new_Aug_Sept)*as.factor(Oto_Type),
  data = filter(data, between(Year, 2001, 2025)), family = gaussian(),
)

# R2
(glance(glm_2001_2025)$null.deviance - glance(glm_2001_2025)$deviance)/glance(glm_2001_2025)$null.deviance

# RMSE
sqrt(sum(residuals(glm_2001_2025)^2)/length(residuals(glm_2001_2025)))

# AIC
glance(glm_2001_2025)$AIC # worse model

# parameters
tidy(glm_2001_2025, conf.int = T)


# 3 Fish length vs. Fecundity Type specific --------------------------------------------

f <- ggplot(data, aes(x = Fish_Length, y = Fec_Mill )) +
  geom_point(aes(color = Oto_Type)) +
  geom_smooth(aes(color = Oto_Type, group = Oto_Type))
  














