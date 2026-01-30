load_data <- function(){
  sheet_url <- "https://docs.google.com/spreadsheets/d/1yI7nJ5DMDanYHfqhP_GmQAmjB5KKp17qRQ8V-0NXtJQ/edit?gid=1389436504#gid=1389436504"
  
  # Lire la feuille de calcul
  data <- read_sheet(sheet_url)  
  return(data)
}

curr_time<- function(){
  current_time <- Sys.time()
  
  # Convertir l'heure actuelle en heure française
  french_time <- with_tz(current_time, tzone = "Europe/Paris")
  formatted_french_time <- format(french_time, "%H:%M")  
  formatted_french_time 
}  



card_info <- function(
    valeur,
    label = "Average Lifted Weight",
    unite = "kg",
    progress = NULL,
    progress_type = c("kg", "percent")
) {
  
  progress_type <- match.arg(progress_type)
  
  progress_class <- ""
  progress_text <- ""
  
  if (!is.null(progress)) {
    
    progress_class <- ifelse(
      progress > 0, "kpi-positive",
      ifelse(progress < 0, "kpi-negative", "kpi-neutral")
    )
    
    if (progress_type == "percent") {
      progress_text <- paste0(
        ifelse(progress > 0, "+", ""),
        round(progress, 1), " %"
      )
    } else {
      progress_text <- paste0(
        ifelse(progress > 0, "+", ""),
        round(progress, 1), " kg"
      )
    }
  }
  
  tags$div(
    class = "kpi-box",
    tags$div(class = "kpi-label", label),
    tags$div(
      class = "kpi-value",
      paste0(round(valeur, 1), " ", unite)
    ),
    if (progress_text != "")
      tags$div(
        class = paste("kpi-progress", progress_class),
        progress_text
      )
  )
}


