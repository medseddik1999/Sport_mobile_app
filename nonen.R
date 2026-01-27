library ("googledrive") 
library(dplyr)
library(echarts4r)
library(lubridate)
library(charpente) 

sheet_url <- "https://docs.google.com/spreadsheets/d/1yI7nJ5DMDanYHfqhP_GmQAmjB5KKp17qRQ8V-0NXtJQ/edit?gid=1389436504#gid=1389436504"

# Lire la feuille de calcul
sheet <- read_sheet(sheet_url)


data_squat = sheet %>% filter(Exercise == 'Chest Press')  %>% arrange(Date) 

data_squat <- data_squat %>%
  mutate(Date = as.Date(Date))  # S'assurer que la colonne Date est au format Date


data_squat %>%
  e_charts(Date) %>%
  e_area(Weight) %>%
  e_title("Line and area charts") %>%
  e_x_axis(type = "time") %>%  # Utilisation de l'axe temporel sans formateur
  e_format_y_axis(suffix = "KG") %>%
  e_grid(height = "38%", top = "10%") %>%  e_legend(FALSE) 



remotes::install_github("RinteRface/charpente") 

library(charpente) 


set_pwa(".") 

df <- data.frame(
  Date = as.Date(character()),
  Exercise = character(),
  Weight = numeric(),
  Repetitions = integer(),
  Sets = integer(),
  Struggling_Index = integer(),
  stringsAsFactors = FALSE
) 

as.numeric()

chestdata <-  load_data() %>% filter(Exercise == 'Chest Press') %>% mutate(Volume=as.numeric(Weight)*as.numeric(Repetitions) *as.numeric(Sets)) %>% arrange(Date)  

chestdata  %>%
  e_charts(Date) %>%
  e_area(Volume) %>%
  e_x_axis(type = "time") %>%  # Utilisation de l'axe temporel sans formateur
  e_grid(height = "38%", top = "10%") %>%  e_legend(FALSE) %>% e_title(text = "Your Main Title",textStyle = list(color = "white") , 
                                                                       left = "center", top = "top" ) 





e_charts() |> 
  e_gauge(max(as.numeric(chestdata$Weight)), "Kg") |> 
  e_title("Gauge")



exercise_data <- load_data() 

B <- e_charts() |>
  e_gauge(round(mean(as.numeric(exercise_data$Weight))), "AVG Weight (KG)" , startAngle = 180,
          endAngle = 0 , min=40 , max=150 , pointer = list(show = TRUE, icon = "triangle", length = "80%")) 

c<- e_charts() |>
  e_gauge(round(mean(as.numeric(exercise_data$Weight))), "AVG Weight (KG)" , startAngle = 180,
          endAngle = 0 , min=40 , max=150 , pointer = list(show = TRUE, icon = "triangle", length = "80%") )   


 

Volume
