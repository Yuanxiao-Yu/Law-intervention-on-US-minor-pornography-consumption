library(dplyr)
library(tidyverse)
library(readxl)
library(lubridate)
library(mgcv)
library(ggplot2)
library(nlme)
library(zoo)

data <- read_rds("data.rds")


data <- data |> 
  mutate(
    Population = `Total Unique Visitors (000)`,
    date = as.Date(date),
    group = factor(ifelse(is.target == 1, "Minor", "Adult"), 
                   levels = c("Adult", "Minor")),
    total_minutes = `Total Minutes (MM)`,
    month = month(date),
    Average_minutes = `Average Minutes per Visitor`,
    ID = factor(as.character(ID)),
    Reach = `% Reach` / 100
  ) |> 
  select(-c(`Total Minutes (MM)`, `Total Unique Visitors (000)`,`Average Minutes per Visitor`, `% Reach`))


data$series_id <- interaction(data$ID, data$group, drop = TRUE)

remove_extreme_spikes <- function(x) {
  med <- median(x, na.rm = TRUE)
  mad_val <- mad(x, constant = 1.4826, na.rm = TRUE)
  
  threshold <- med + 5 * mad_val
  x[x > threshold] <- NA
  
  return(x)
}

# 3. 执行处理
data <- data %>%
  arrange(series_id, date) %>% 
  group_by(series_id) %>%
  mutate(
    total_minutes = na.approx(remove_extreme_spikes(total_minutes), na.rm = FALSE, rule = 2),
    
    Average_minutes = na.approx(remove_extreme_spikes(Average_minutes), na.rm = FALSE, rule = 2),
    
    Reach = na.approx(Reach, na.rm = FALSE, rule = 2)
  )%>%
  ungroup()



legislation_map <- data %>%
  filter(treated == 1) %>%
  group_by(ID) %>%
  summarise(leg_date = min(date)) %>%
  ungroup()

data <- data %>%
  left_join(legislation_map, by = "ID") %>%
  mutate(
    rel_time = as.numeric(round((date - leg_date)/30))
  )


data <- data %>%
  arrange(series_id, rel_time)


data$start_event <- FALSE
data$start_event[1] <- TRUE

data$start_event[-1] <- data$series_id[-1] != data$series_id[-nrow(data)]

summary(data)

total_minutes_gam <- bam(total_minutes ~ 
                           
                           is.target:treated +
                           
                           s(rel_time, k = 20, bs = "ps") + 
                           
                           s(series_id, bs = "re") + 
                      
                           
                           s(rel_time, by = is.target, k = 20, bs = "ps") + 
                           
                           s(month, bs = "cc", k = 12) +
                           
                           
                           offset(log(Population)),
                         control = gam.control(maxit = 1000, trace = FALSE),
                         weights = Population,
                         data = data, 
                         family = tw(), 
                         method = "fREML", 
                         rho = 0.5, 
                         AR.start = data$start_event, 
                         discrete = TRUE
)

summary(total_minutes_gam)

plot(total_minutes_gam, pages = 1, shade = TRUE, seWithMean = TRUE)


Ave_gam <- bam(
  Average_minutes ~ 
    
    is.target:treated +
    
    s(rel_time, k = 20, bs = "ps") + 
    
    
    s(rel_time, by = is.target, k = 20, bs = "ps") + 
    
    s(series_id, bs = "re") + 
    s(month,  bs = "cc", k = 12),
  control = gam.control(maxit = 1000, trace = FALSE),
  data = data,
  family = tw(link = "log"),
  weights = Population, 
  method = "fREML", 
  rho = 0.5, 
  AR.start = data$start_event, 
  discrete = TRUE
)

summary(Ave_gam)
plot(Ave_gam, pages = 1, shade = TRUE, seWithMean = TRUE)

Reach_gam <- bam(
  Reach ~ 
    is.target:treated +
    
    s(rel_time, k = 40, bs = "ps") + 
    
    
    s(rel_time, by = is.target, k = 40, bs = "ps") + 
    
    s(series_id, bs = "re") + 
    
    s(month, bs = "cc", k = 12),
  
  data = data,
  family = quasibinomial(link = "logit"),
  weights = Population,
  method = "fREML", 
  rho = 0.35, 
  AR.start = data$start_event, 
  discrete = TRUE
)

summary(Reach_gam)

plot(Reach_gam, pages = 1, shade = TRUE, seWithMean = TRUE)


par(mfrow = c(2, 2))
gam.check(Reach_gam)
checkresiduals(Reach_gam)
