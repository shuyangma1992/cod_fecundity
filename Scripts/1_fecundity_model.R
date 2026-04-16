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
library(effectsize)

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


# 1 Full model, 1986-2025 -------------------------------------------------
################################################### glm
glm_1986_2025 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length) +
    log10(C_weight) +
    log10(Ooc_Mean_Dia_VIT) +
    log10(VN_new_Aug_Sept),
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
plot_model(glm_1986_2025, type = "pred", terms = "Fish_Length")
plot_model(glm_1986_2025, type = "pred", terms = "C_weight")
plot_model(glm_1986_2025, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(glm_1986_2025, type = "pred", terms = "VN_new_Aug_Sept")

# model check
simulationOutput <- simulateResiduals(fittedModel = glm_1986_2025)
plot(simulationOutput)

# standard coefficient
standardize_parameters(glm_1986_2025, method = "basic") 


##################################################### gam
gam_1986_2025 <- gam(
  log10(Fec_Mill) ~ s(log10(Fish_Length), k = 3) +
    s(log10(C_weight), k = 3) +
    s(log10(Ooc_Mean_Dia_VIT), k = 3) +
    s(log10(VN_new_Aug_Sept), k = 3),
  data = data, family = gaussian(),
)

# R2
summary(gam_1986_2025)$dev.expl

# RMSE
sqrt(sum(residuals(gam_1986_2025)^2)/length(residuals(gam_1986_2025)))

# AIC
glance(gam_1986_2025)$AIC

# parameters
tidy(gam_1986_2025, conf.int = T)

# plot
plot_model(gam_1986_2025, type = "pred", terms = "Fish_Length")
plot_model(gam_1986_2025, type = "pred", terms = "C_weight")
plot_model(gam_1986_2025, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(gam_1986_2025, type = "pred", terms = "VN_new_Aug_Sept")

# model check
simulationOutput <- simulateResiduals(fittedModel = gam_1986_2025)
plot(simulationOutput)

##################################################### RF
data_rf <- data %>% 
  select(Year, Fec_Mill, Fish_Length, C_weight, Ooc_Mean_Dia_VIT, VN_new_Aug_Sept) %>% 
  drop_na() 

rf_1986_2025 <- randomForest(
  Fec_Mill ~ Fish_Length +
    C_weight +
    Ooc_Mean_Dia_VIT +
    VN_new_Aug_Sept,
  data = data_rf,
  mtry = 2,
  ntree = 1000,
  importance = TRUE
)

# R2
tail(rf_1986_2025$rsq, 1)

# RMSE
sqrt(sum((log10(data_rf$Fec_Mill)-log10(predict(rf_1986_2025)))^2)/length(log10(data_rf$Fec_Mill)-log10(predict(rf_1986_2025))))

# AIC

# parameters

# importance
importance(rf_1986_2025)

# plot
partialPlot(rf_1986_2025, as.data.frame(data_rf), x.var = Fish_Length, n.pt = 101)
partialPlot(rf_1986_2025, as.data.frame(data_rf), x.var = C_weight, n.pt = 101)
partialPlot(rf_1986_2025, as.data.frame(data_rf), x.var = Ooc_Mean_Dia_VIT, n.pt = 101)
partialPlot(rf_1986_2025, as.data.frame(data_rf), x.var = VN_new_Aug_Sept, n.pt = 101)

autoplot(partial(rf_1986_2025, pred.var = "Fish_Length", ice = TRUE), alpha = 0.1)
autoplot(partial(rf_1986_2025, pred.var = "C_weight", ice = TRUE), alpha = 0.1)
autoplot(partial(rf_1986_2025, pred.var = "Ooc_Mean_Dia_VIT", ice = TRUE), alpha = 0.1)
autoplot(partial(rf_1986_2025, pred.var = "VN_new_Aug_Sept", ice = TRUE), alpha = 0.1)

# 2 Period I, 1986-2000 ---------------------------------------------------
################################################### glm
glm_1986_2000 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length) +
    log10(C_weight) +
    log10(Ooc_Mean_Dia_VIT) +
    log10(VN_new_Aug_Sept),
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
plot_model(glm_1986_2000, type = "pred", terms = "Fish_Length")
plot_model(glm_1986_2000, type = "pred", terms = "C_weight")
plot_model(glm_1986_2000, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(glm_1986_2000, type = "pred", terms = "VN_new_Aug_Sept")

# model check
simulationOutput <- simulateResiduals(fittedModel = glm_1986_2000)
plot(simulationOutput)

# standard coefficient
standardize_parameters(glm_1986_2000, method = "basic") 

##################################################### gam
gam_1986_2000 <- gam(
  log10(Fec_Mill) ~ s(log10(Fish_Length), k = 3) +
    s(log10(C_weight), k = 3) +
    s(log10(Ooc_Mean_Dia_VIT), k = 3) +
    s(log10(VN_new_Aug_Sept), k = 3), 
  data = filter(data, between(Year, 1986, 2000)), family = gaussian(),
)

# R2
summary(gam_1986_2000)$dev.expl

# RMSE
sqrt(sum(residuals(gam_1986_2000)^2)/length(residuals(gam_1986_2000)))

# AIC
glance(gam_1986_2000)$AIC

# parameters
tidy(gam_1986_2000)

# plot
plot_model(gam_1986_2000, type = "pred", terms = "Fish_Length")
plot_model(gam_1986_2000, type = "pred", terms = "C_weight")
plot_model(gam_1986_2000, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(gam_1986_2000, type = "pred", terms = "VN_new_Aug_Sept")

# model check
simulationOutput <- simulateResiduals(fittedModel = gam_1986_2000)
plot(simulationOutput)

##################################################### RF
data_rf <- data %>% 
  select(Year, Fec_Mill, Fish_Length, C_weight, Ooc_Mean_Dia_VIT, VN_new_Aug_Sept) %>% 
  drop_na() 

rf_1986_2000 <- randomForest(
  Fec_Mill ~ Fish_Length +
    C_weight +
    Ooc_Mean_Dia_VIT +
    VN_new_Aug_Sept,
  data = filter(data_rf, between(Year, 1986, 2000)),
  mtry = 2,
  ntree = 1000,
  importance = TRUE
)

# R2
tail(rf_1986_2000$rsq, 1)

# RMSE
sqrt(sum((log10(rf_1986_2000$y)-log10(predict(rf_1986_2000)))^2)/length(log10(rf_1986_2000$y)-log10(predict(rf_1986_2000))))

# AIC

# parameters

# importance
importance(rf_1986_2000)

# plot
partialPlot(rf_1986_2000, as.data.frame(filter(data_rf, between(Year, 1986, 2000))), x.var = Fish_Length, n.pt = 51)
partialPlot(rf_1986_2000, as.data.frame(filter(data_rf, between(Year, 1986, 2000))), x.var = C_weight, n.pt = 51)
partialPlot(rf_1986_2000, as.data.frame(filter(data_rf, between(Year, 1986, 2000))), x.var = Ooc_Mean_Dia_VIT, n.pt = 51)
partialPlot(rf_1986_2000, as.data.frame(filter(data_rf, between(Year, 1986, 2000))), x.var = VN_new_Aug_Sept, n.pt = 51)

autoplot(partial(rf_1986_2000, pred.var = "Fish_Length", ice = TRUE), alpha = 0.1)
autoplot(partial(rf_1986_2000, pred.var = "C_weight", ice = TRUE), alpha = 0.1)
autoplot(partial(rf_1986_2000, pred.var = "Ooc_Mean_Dia_VIT", ice = TRUE), alpha = 0.1)
autoplot(partial(rf_1986_2000, pred.var = "VN_new_Aug_Sept", ice = TRUE), alpha = 0.1)



# 3 Period II, 2001-2025 --------------------------------------------------
################################################### glm
glm_2001_2025 <- glm(
  log10(Fec_Mill) ~ log10(Fish_Length) +
    log10(C_weight) +
    log10(Ooc_Mean_Dia_VIT) +
    log10(VN_new_Aug_Sept),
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
plot_model(glm_2001_2025, type = "pred", terms = "Fish_Length")
plot_model(glm_2001_2025, type = "pred", terms = "C_weight")
plot_model(glm_2001_2025, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(glm_2001_2025, type = "pred", terms = "VN_new_Aug_Sept")
plot_model(glm_2001_2025, type = "pred", terms = "Oto_Type")

# model check
simulationOutput <- simulateResiduals(fittedModel = glm_2001_2025)
plot(simulationOutput)

# standard coefficient
standardize_parameters(glm_2001_2025, method = "basic") 

##################################################### gam
gam_2001_2025 <- gam(
  log10(Fec_Mill) ~ s(log10(Fish_Length), k = 3) +
    s(log10(C_weight), k = 3) +
    s(log10(Ooc_Mean_Dia_VIT), k = 3) +
    s(log10(VN_new_Aug_Sept), k = 3), 
  data = filter(data, between(Year, 2001, 2025)), family = gaussian(),
)

# R2
summary(gam_2001_2025)$dev.expl

# RMSE
sqrt(sum(residuals(gam_2001_2025)^2)/length(residuals(gam_2001_2025)))

# AIC
glance(gam_2001_2025)$AIC

# parameters
tidy(gam_2001_2025)

# plot
plot_model(gam_2001_2025, type = "pred", terms = "Fish_Length")
plot_model(gam_2001_2025, type = "pred", terms = "C_weight")
plot_model(gam_2001_2025, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(gam_2001_2025, type = "pred", terms = "VN_new_Aug_Sept")

# model check
simulationOutput <- simulateResiduals(fittedModel = gam_2001_2025)
plot(simulationOutput)

##################################################### RF
data_rf <- data %>% 
  select(Year, Fec_Mill, Fish_Length, C_weight, Ooc_Mean_Dia_VIT, VN_new_Aug_Sept) %>% 
  drop_na() 

rf_2001_2025 <- randomForest(
  Fec_Mill ~ Fish_Length +
    C_weight +
    Ooc_Mean_Dia_VIT +
    VN_new_Aug_Sept,
  data = filter(data_rf, between(Year, 2001, 2025)),
  mtry = 2,
  ntree = 1000,
  importance = TRUE
)

# R2
tail(rf_2001_2025$rsq, 1)

# RMSE
sqrt(sum((log10(rf_2001_2025$y)-log10(predict(rf_2001_2025)))^2)/length(log10(rf_2001_2025$y)-log10(predict(rf_2001_2025))))

# AIC

# parameters

# importance
importance(rf_2001_2025)

# plot
partialPlot(rf_2001_2025, as.data.frame(filter(data_rf, between(Year, 2001, 2025))), x.var = Fish_Length, n.pt = 51)
partialPlot(rf_2001_2025, as.data.frame(filter(data_rf, between(Year, 2001, 2025))), x.var = C_weight, n.pt = 51)
partialPlot(rf_2001_2025, as.data.frame(filter(data_rf, between(Year, 2001, 2025))), x.var = Ooc_Mean_Dia_VIT, n.pt = 51)
partialPlot(rf_2001_2025, as.data.frame(filter(data_rf, between(Year, 2001, 2025))), x.var = VN_new_Aug_Sept, n.pt = 51)

autoplot(partial(rf_2001_2025, pred.var = "Fish_Length", ice = TRUE), alpha = 0.1)
autoplot(partial(rf_2001_2025, pred.var = "C_weight", ice = TRUE), alpha = 0.1)
autoplot(partial(rf_2001_2025, pred.var = "Ooc_Mean_Dia_VIT", ice = TRUE), alpha = 0.1)
autoplot(partial(rf_2001_2025, pred.var = "VN_new_Aug_Sept", ice = TRUE), alpha = 0.1)



# 4 Model list ------------------------------------------------------------

model_list <- list(glm_1986_2025, gam_1986_2025, rf_1986_2025,
                   glm_1986_2000, gam_1986_2000, rf_1986_2000,
                   glm_2001_2025, gam_2001_2025, rf_2001_2025)

saveRDS(model_list, "Outputs/Fecundity_model_list.rds")



# test temperature*otolith type interaction -------------------------------
###################################################### All period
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
plot_model(glm_1986_2025, type = "pred", terms = "Fish_Length")
plot_model(glm_1986_2025, type = "pred", terms = "C_weight")
plot_model(glm_1986_2025, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(glm_1986_2025, type = "pred", terms = "VN_new_Aug_Sept")

############################################################# Period I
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
plot_model(glm_1986_2000, type = "pred", terms = "Fish_Length")
plot_model(glm_1986_2000, type = "pred", terms = "C_weight")
plot_model(glm_1986_2000, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(glm_1986_2000, type = "pred", terms = "VN_new_Aug_Sept")

########################################################## Period II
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
plot_model(glm_2001_2025, type = "pred", terms = "Fish_Length")
plot_model(glm_2001_2025, type = "pred", terms = "C_weight")
plot_model(glm_2001_2025, type = "pred", terms = "Ooc_Mean_Dia_VIT")
plot_model(glm_2001_2025, type = "pred", terms = "VN_new_Aug_Sept")
plot_model(glm_2001_2025, type = "est", terms = "Oto_Type")

plot_model(glm_2001_2025, type = "est")

plot_model(glm_2001_2025, type = "pred", terms = c("VN_new_Aug_Sept", "Oto_Type"))


