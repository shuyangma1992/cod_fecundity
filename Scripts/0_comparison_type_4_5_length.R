library(tidyverse)
library(readxl)

#################################################################### full period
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

# Year, type, age and length
data <- data %>% 
  select(Year, Fish_Length, Oto_Age, Oto_Type)

result1 <- NULL
for(age in sort(unique(na.omit(data$Oto_Age)))) {
  
  # age <- 7
  data_loop <- data %>% 
    filter(Oto_Age == age)
  a <- try(t.test(Fish_Length ~ Oto_Type, data = data_loop))
  
  if(is.character(a)) {
    
    next
    
  } else {
    
  result_loop <- data.frame(age = age, t = a$statistic, df = a$parameter, p = a$p.value, 
                            mean_type_4 = a$estimate[1], mean_type_5 = a$estimate[2],
                            sample_size_type_4 = nrow(filter(data_loop, Oto_Type == "4")),
                            sample_size_type_5 = nrow(filter(data_loop, Oto_Type == "5")))
  
  }
  
  result1 <- bind_rows(result1, result_loop)
}

###################################################################### 1986-2000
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


# Year, type, age and length
data <- data %>% 
  select(Year, Fish_Length, Oto_Age, Oto_Type)

data <- data %>% 
  filter(Year %in% c(1986:2000))

result2 <- NULL
for(age in sort(unique(na.omit(data$Oto_Age)))) {
  
  # age <- 7
  data_loop <- data %>% 
    filter(Oto_Age == age)
  a <- try(t.test(Fish_Length ~ Oto_Type, data = data_loop))
  
  if(is.character(a)) {
    
    next
    
  } else {
    
    result_loop <- data.frame(age = age, t = a$statistic, df = a$parameter, p = a$p.value, 
                              mean_type_4 = a$estimate[1], mean_type_5 = a$estimate[2],
                              sample_size_type_4 = nrow(filter(data_loop, Oto_Type == "4")),
                              sample_size_type_5 = nrow(filter(data_loop, Oto_Type == "5")))
    
  }
  
  result2 <- bind_rows(result2, result_loop)
}

###################################################################### 2001-2025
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


# Year, type, age and length
data <- data %>% 
  select(Year, Fish_Length, Oto_Age, Oto_Type)

data <- data %>% 
  filter(Year %in% c(2001:2025))

result3 <- NULL
for(age in sort(unique(na.omit(data$Oto_Age)))) {
  
  # age <- 7
  data_loop <- data %>% 
    filter(Oto_Age == age)
  a <- try(t.test(Fish_Length ~ Oto_Type, data = data_loop))
  
  if(is.character(a)) {
    
    next
    
  } else {
    
    result_loop <- data.frame(age = age, t = a$statistic, df = a$parameter, p = a$p.value, 
                              mean_type_4 = a$estimate[1], mean_type_5 = a$estimate[2],
                              sample_size_type_4 = nrow(filter(data_loop, Oto_Type == "4")),
                              sample_size_type_5 = nrow(filter(data_loop, Oto_Type == "5")))
    
  }
  
  result3 <- bind_rows(result3, result_loop)
}

################################################################ combine results

result1 <- result1 %>% 
  mutate(period = "1986-2025")

result2 <- result2 %>% 
  mutate(period = "1986-2000")

result3 <- result3 %>% 
  mutate(period = "2001-2025")

result <- bind_rows(result1, result2, result3)

write_csv(result, "Outputs/comparison_type_4_5_length.csv")
