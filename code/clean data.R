library(dplyr)
library(tidyverse)
library(readxl)
library(lubridate)

clean_data <- function(data){
  data |> 
    select(-c(1,2,3)) |> 
    slice(c(2, 20, 22, 28)) |>  ### Total Unique Visitors (000), % Reach, Total Minutes (MM), Average Minutes per Visitor
    rename(Media = `Media/Measures`) |> 
    pivot_longer(
      cols = -Media, 
      names_to = "raw_date", 
      values_to = "value"
    ) |> 
    mutate(
      date = my(raw_date),
      value = as.numeric(value)
    ) |> 
    pivot_wider(
      id_cols = date, 
      names_from = Media, 
      values_from = value
    ) |> 
    arrange(date) |> 
    slice(-50)
}
### the total unique Vistors is for the total Internet, the other three is for xxx adult

folder_path_experiment <- "original experiment data"
file_paths_experiment <- list.files(path = folder_path_experiment, pattern = "\\.xlsx$", full.names = TRUE)

experiment_list <- file_paths_experiment |> 
  set_names(basename) |>
  map(\(x) read_excel(x, skip = 9)) 

folder_path_control <- "original control data"
file_paths_control <- list.files(path = folder_path_control, pattern = "\\.xlsx$", full.names = TRUE)

control_list <- file_paths_control |> 
  set_names(basename) |>
  map(\(x) read_excel(x, skip = 9))



#Treated Group #######
Austin <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Austin-TX_4995391.xlsx"]]) |> 
  mutate(ID = 'Austin') |> 
  mutate(treated = if_else(row_number() <= 26, 0, 1)) |> 
  mutate(is.target = 1)

Dallas_Ft_Worth <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Dallas-Ft-Worth-TX_4995402.xlsx"]]) |> 
  mutate(ID = 'Dallas_Ft_Worth') |> 
  mutate(treated = if_else(row_number() <= 26, 0, 1)) |> 
  mutate(is.target = 1)

Houston <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Houston-TX_4995411.xlsx"]]) |> 
  mutate(ID = 'Houston') |> 
  mutate(treated = if_else(row_number() <= 26, 0, 1)) |> 
  mutate(is.target = 1)

San_Antonio <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-San-Antonio-TX_4995441.xlsx"]]) |> 
  mutate(ID = 'San_Antonio') |> 
  mutate(treated = if_else(row_number() <= 26, 0, 1)) |> 
  mutate(is.target = 1)

Waco_Killeen <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Waco-Killeen-TX_4995447.xlsx"]]) |> 
  mutate(ID = 'Waco_Killeen') |> 
  mutate(treated = if_else(row_number() <= 26, 0, 1)) |> 
  mutate(is.target = 1)

Miami <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Miami-FL_4995422.xlsx"]]) |> 
  mutate(ID = 'Miami') |> 
  mutate(treated = if_else(row_number() <= 39, 0, 1)) |> 
  mutate(is.target = 1)

Orlando <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Orlando-FL_4995432.xlsx"]]) |> 
  mutate(ID = 'Orlando') |> 
  mutate(treated = if_else(row_number() <= 39, 0, 1)) |> 
  mutate(is.target = 1)

Tampa_St_Petersburg <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Tampa-St-Petersburg-FL_4995446.xlsx"]]) |> 
  mutate(ID = 'Tampa_St_Petersburg') |> 
  mutate(treated = if_else(row_number() <= 39, 0, 1)) |> 
  mutate(is.target = 1)

Ft_Myers_Cape_Coral <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Ft-Myers-Cape-Coral-FL_4995406.xlsx"]]) |> 
  mutate(ID = 'Ft_Myers_Cape_Coral') |> 
  mutate(treated = if_else(row_number() <= 39, 0, 1)) |> 
  mutate(is.target = 1)

Columbia <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Columbia-SC_4995400.xlsx"]]) |> 
  mutate(ID = 'Columbia') |> 
  mutate(treated = if_else(row_number() <= 39, 0, 1)) |> 
  mutate(is.target = 1)

Cleveland <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Cleveland-OH_4995399.xlsx"]]) |> 
  mutate(ID = 'Cleveland') |> 
  mutate(treated = if_else(row_number() <= 48, 0, 1)) |> 
  mutate(is.target = 1)

Columbus <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Columbus-OH_4995401.xlsx"]]) |> 
  mutate(ID = 'Columbus') |> 
  mutate(treated = if_else(row_number() <= 48, 0, 1)) |> 
  mutate(is.target = 1)

Phoenix <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Phoenix-AZ_4995434.xlsx"]]) |> 
  mutate(ID = 'Phoenix') |> 
  mutate(treated = if_else(row_number() <= 48, 0, 1)) |> 
  mutate(is.target = 1)

Indianapolis <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Indianapolis-IN_4995412.xlsx"]]) |> 
  mutate(ID = 'Indianapolis') |> 
  mutate(treated = if_else(row_number() <= 34, 0, 1)) |> 
  mutate(is.target = 1)

Lexington <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Lexington-KY_4995417.xlsx"]]) |> 
  mutate(ID = 'Lexington') |> 
  mutate(treated = if_else(row_number() <= 34, 0, 1)) |> 
  mutate(is.target = 1)

Birmingham <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Birmingham-AL_4995393.xlsx"]]) |> 
  mutate(ID = 'Birmingham') |> 
  mutate(treated = if_else(row_number() <= 36, 0, 1)) |> 
  mutate(is.target = 1)

Little_Rock <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Little-Rock-AR_4995418.xlsx"]]) |> 
  mutate(ID = 'Little_Rock') |> 
  mutate(treated = if_else(row_number() <= 22, 0, 1)) |> 
  mutate(is.target = 1)

Oklahoma <- clean_data(experiment_list[["13-17-years-old-XXX-Adult-Oct21-Oct25-Oklahoma-City-OK_4995430.xlsx"]]) |> 
  mutate(ID = 'Oklahoma') |> 
  mutate(treated = if_else(row_number() <= 37, 0, 1)) |> 
  mutate(is.target = 1)


#Control Group ######

Austin.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Austin-TX_4996834.xlsx"]]) |> 
  mutate(ID = 'Austin') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Birmingham.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Birmingham-AL_4996836.xlsx"]]) |> 
  mutate(ID = 'Birmingham') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Cleveland.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Cleveland-OH_4996842.xlsx"]]) |> 
  mutate(ID = 'Cleveland') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Columbia.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Columbia-SC_4996843.xlsx"]]) |> 
  mutate(ID = 'Columbia') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Columbus.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Columbus-OH_4996844.xlsx"]]) |> 
  mutate(ID = 'Columbus') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Dallas_Ft_Worth.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Dallas-Ft-Worth-TX_4996845.xlsx"]]) |> 
  mutate(ID = 'Dallas_Ft_Worth') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)


Ft_Myers_Cape_Coral.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Ft-Myers-Cape-Coral-FL_4996849.xlsx"]]) |> 
  mutate(ID = 'Ft_Myers_Cape_Coral') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Houston.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Houston-TX_4996854.xlsx"]]) |> 
  mutate(ID = 'Houston') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Indianapolis.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Indianapolis-IN_4996855.xlsx"]]) |> 
  mutate(ID = 'Indianapolis') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Lexington.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Lexington-KY_4996860.xlsx"]]) |> 
  mutate(ID = 'Lexington') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Little_Rock.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Little-Rock-AR_4996861.xlsx"]]) |> 
  mutate(ID = 'Little_Rock') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Miami.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Miami-FL_4996865.xlsx"]]) |> 
  mutate(ID = 'Miami') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Oklahoma.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Oklahoma-City-OK_4996873.xlsx"]]) |> 
  mutate(ID = 'Oklahoma') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Orlando.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Orlando-FL_4996875.xlsx"]]) |> 
  mutate(ID = 'Orlando') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Phoenix.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Phoenix-AZ_4996877.xlsx"]]) |> 
  mutate(ID = 'Phoenix') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)


Tampa_St_Petersburg.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Tampa-St-Petersburg-FL_4996889.xlsx"]]) |> 
  mutate(ID = 'Tampa_St_Petersburg') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

Waco_Killeen.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-Waco-Killeen-TX_4996890.xlsx"]]) |> 
  mutate(ID = 'Waco_Killeen') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)

San_Antonio.c <- clean_data(control_list[["18-year-and-older-XXX-Adult-Oct21-Oct25-San-Antonio-TX_4996884.xlsx"]]) |> 
  mutate(ID = 'San_Antonio') |> 
  mutate(treated = 0) |> 
  mutate(is.target = 0)
########

treated <- rbind(Austin, Birmingham, Cleveland, Columbia, Dallas_Ft_Worth,
                 Ft_Myers_Cape_Coral, Houston, Indianapolis, Lexington, Little_Rock, Miami,
                 Oklahoma, Orlando, San_Antonio, Tampa_St_Petersburg, Waco_Killeen, Columbus, Phoenix)

control <- rbind(Austin.c, Birmingham.c, Cleveland.c, Columbia.c, Dallas_Ft_Worth.c,
                 Ft_Myers_Cape_Coral.c, Houston.c, Indianapolis.c, Lexington.c, Little_Rock.c, Miami.c,
                 Oklahoma.c, Orlando.c, San_Antonio.c, Tampa_St_Petersburg.c, Waco_Killeen.c, Columbus.c, Phoenix.c)

data <- rbind(treated, control)

saveRDS(treated, file = "treated.rds")
saveRDS(control, file = "control.rds")
saveRDS(data, file = "data.rds")


