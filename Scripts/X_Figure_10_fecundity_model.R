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



# 1 Get figure data -------------------------------------------------------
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
results <- NULL
for (i in 1:9) {
  
  # i = 1
  # model type
  model_type <- case_when(
    i %in% c(1, 4, 7) ~ "glm",
    i %in% c(2, 5, 8) ~ "gam",
    i %in% c(3, 6, 9) ~ "rf",
  )
  
  # model period
  model_period <- case_when(
    i %in% c(1, 2, 3) ~ "1986-2025",
    i %in% c(4, 5, 6) ~ "1986-2000",
    i %in% c(7, 8, 9) ~ "2001-2025",
  )
  
  # model
  model_loop <- model_list[[i]]
  
  # plot data
  if(model_type %in% c("glm", "gam")) {
    
    a <- as.data.frame(plot_model(model_loop, type = "pred", terms = "Fish_Length")$data) %>% 
      mutate(variable  = "Fish_Length",
             model = model_type,
             time = model_period) 
    
    b <- as.data.frame(plot_model(model_loop, type = "pred", terms = "C_weight")$data) %>% 
      mutate(variable  = "C_weight",
             model = model_type,
             time = model_period) 
    
    c <- as.data.frame(plot_model(model_loop, type = "pred", terms = "Ooc_Mean_Dia_VIT")$data) %>% 
      mutate(variable  = "Ooc_Mean_Dia_VIT",
             model = model_type,
             time = model_period) 
    
    d <- as.data.frame(plot_model(model_loop, type = "pred", terms = "VN_new_Aug_Sept")$data) %>% 
      mutate(variable  = "VN_new_Aug_Sept",
             model = model_type,
             time = model_period)
    
    results_loop <- bind_rows(a, b, c, d)
    
    
  } else {
    
    a <- partial(model_loop, pred.var = "Fish_Length", ice = TRUE) %>% 
      group_by(Fish_Length) %>% 
      summarize(median = median(yhat),
                low = quantile(yhat, 0.25),
                high = quantile(yhat, 0.75)) %>% 
      ungroup() %>% 
      mutate(variable  = "Fish_Length",
             model = model_type,
             time = model_period) %>% 
      rename(x = 1, predicted = 2, conf.low = 3, conf.high =4 )
    
    b <- partial(model_loop, pred.var = "C_weight", ice = TRUE) %>% 
      group_by(C_weight) %>% 
      summarize(median = median(yhat),
                low = quantile(yhat, 0.25),
                high = quantile(yhat, 0.75)) %>% 
      ungroup() %>% 
      mutate(variable  = "C_weight",
             model = model_type,
             time = model_period) %>% 
      rename(x = 1, predicted = 2, conf.low = 3, conf.high =4 )
    
    c <- partial(model_loop, pred.var = "Ooc_Mean_Dia_VIT", ice = TRUE) %>% 
      group_by(Ooc_Mean_Dia_VIT) %>% 
      summarize(median = median(yhat),
                low = quantile(yhat, 0.25),
                high = quantile(yhat, 0.75)) %>% 
      ungroup() %>% 
      mutate(variable  = "Ooc_Mean_Dia_VIT",
             model = model_type,
             time = model_period) %>% 
      rename(x = 1, predicted = 2, conf.low = 3, conf.high =4 )
    
    d <- partial(model_loop, pred.var = "VN_new_Aug_Sept", ice = TRUE) %>% 
      group_by(VN_new_Aug_Sept) %>% 
      summarize(median = median(yhat),
                low = quantile(yhat, 0.25),
                high = quantile(yhat, 0.75)) %>% 
      ungroup() %>% 
      mutate(variable  = "VN_new_Aug_Sept",
             model = model_type,
             time = model_period) %>% 
      rename(x = 1, predicted = 2, conf.low = 3, conf.high =4 )
    
    results_loop <- bind_rows(a, b, c, d)
    
  }
  
  # combine results
  results <- bind_rows(results, results_loop)
  
}

results <- results %>% 
  mutate(model = factor(model, levels = c("glm", "gam", "rf")),
         time = factor(time, levels = c("1986-2025", "1986-2000", "2001-2025")))

saveRDS(results, "Outputs/Fecundity_model_fitted_results.rds")


# 2 Plot ------------------------------------------------------------------
# read figure data
results <- read_rds("Outputs/Fecundity_model_fitted_results.rds")

# figures
f_TL <- ggplot(filter(results, variable == "Fish_Length")) +
  geom_ribbon(aes(x = x, ymin = conf.low, ymax = conf.high, fill = model), alpha = 0.25) +
  geom_line(aes(x = x, y = predicted, color = model)) +
  facet_wrap(time~.) +
  scale_color_manual(values = c("glm" = mypal[1],
                                "gam" = mypal[2],
                                "rf" = mypal[3])) +
  scale_fill_manual(values = c("glm" = mypal[1],
                               "gam" = mypal[2],
                               "rf" = mypal[3])) +
  scale_x_continuous("Fish length (cm)") +
  scale_y_continuous("Fecundity (million)") +
  mytheme +
  theme(legend.position = c(0.25, 0.75))
  
f_C <- ggplot(filter(results, variable == "C_weight")) +
  geom_ribbon(aes(x = x, ymin = conf.low, ymax = conf.high, fill = model), alpha = 0.25) +
  geom_line(aes(x = x, y = predicted, color = model)) +
  facet_wrap(time~.) +
  scale_color_manual(values = c("glm" = mypal[1],
                                "gam" = mypal[2],
                                "rf" = mypal[3])) +
  scale_fill_manual(values = c("glm" = mypal[1],
                               "gam" = mypal[2],
                               "rf" = mypal[3])) +
  scale_x_continuous("Condition factor") +
  scale_y_continuous("Fecundity (million)") +
  mytheme +
  theme(legend.position = c(0.25, 0.75))

f_MOD <- ggplot(filter(results, variable == "Ooc_Mean_Dia_VIT")) +
  geom_ribbon(aes(x = x, ymin = conf.low, ymax = conf.high, fill = model), alpha = 0.25) +
  geom_line(aes(x = x, y = predicted, color = model)) +
  facet_wrap(time~.) +
  scale_color_manual(values = c("glm" = mypal[1],
                                "gam" = mypal[2],
                                "rf" = mypal[3])) +
  scale_fill_manual(values = c("glm" = mypal[1],
                               "gam" = mypal[2],
                               "rf" = mypal[3])) +
  scale_x_continuous("MOD (um)") +
  scale_y_continuous("Fecundity (million)") +
  mytheme +
  theme(legend.position = c(0.25, 0.75))

f_TVN <- ggplot(filter(results, variable == "VN_new_Aug_Sept")) +
  geom_ribbon(aes(x = x, ymin = conf.low, ymax = conf.high, fill = model), alpha = 0.25) +
  geom_line(aes(x = x, y = predicted, color = model)) +
  facet_wrap(time~.) +
  scale_color_manual(values = c("glm" = mypal[1],
                                "gam" = mypal[2],
                                "rf" = mypal[3])) +
  scale_fill_manual(values = c("glm" = mypal[1],
                               "gam" = mypal[2],
                               "rf" = mypal[3])) +
  scale_x_continuous("TVN (°C)") +
  scale_y_continuous("Fecundity (million)") +
  mytheme +
  theme(legend.position = c(0.25, 0.75))

# combine figures
ggarrange(f_TL, f_C, f_MOD, f_TVN, nrow = 4, align = "hv", 
          labels = c("a", "b", "c", "d"), font.label = list(family = "Arial"))


