
library(googledrive)
library(readr)
library("googlesheets4") 
library(tibble) 


sheet_url <- "https://docs.google.com/spreadsheets/d/1yI7nJ5DMDanYHfqhP_GmQAmjB5KKp17qRQ8V-0NXtJQ/edit?gid=1389436504#gid=1389436504"

# Lire la feuille de calcul
sheet <- read_sheet(sheet_url)

# Trouver le numéro de la dernière ligne
last_row <- nrow(sheet) + 1

# Définir la nouvelle ligne de données
new_row <- data.frame(
  Date = as.Date('2024-08-10'), 
  Hour = 25,
  Exercise = 'squat',
  Weight = 110,
  Repetitions = 12,
  Sets = 2,
  Struggling_Index = 9
)




# Ajouter la nouvelle ligne après la dernière ligne
range_write(sheet_url,
            range = paste0("performance_tracking!A", last_row + 1),
            data = new_row,
            col_names = FALSE,
            sheet = "performance_tracking") 







'
if (last_row == 0) {
  # Ajouter les noms des colonnes (si le fichier est vide)
  col_names <- c("Date", "Exercise", "Weight", "Repetitions", "Sets", "Struggling_Index")
  col_names_df <- as.data.frame(t(col_names), stringsAsFactors = FALSE)
  range_write(sheet_url,
              range = "performance_tracking!A1",
              data = col_names_df,
              col_names = FALSE,
              sheet = "performance_tracking")
  
  # Réinitialiser la dernière ligne après avoir ajouté les noms de colonnes
  last_row <- 1
} ' 

