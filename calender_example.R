prepare_calendar_data <- function() {
  data <- dtt
  
  # Conversion et calcul du volume
  data$Weight <- as.numeric(data$Weight)
  data$Sets <- as.numeric(data$Sets)
  data$Repetitions <- as.numeric(data$Repetitions)
  data$Date <- as.Date(data$Date)
  
  data <- data %>%
    mutate(Volume = Weight * Repetitions * Sets)
  
  # Agrégation par jour
  daily_data <- data %>%
    group_by(Date) %>%
    summarise(Total_Volume = sum(Volume, na.rm = TRUE)) %>%
    ungroup()
  
  return(daily_data)
}

# Date courante
date <- Sys.Date()
year_val <- lubridate::year(date)
month_val <- lubridate::month(date)

# Données journalières
daily_data <- prepare_calendar_data()

# Afficher les données pour déboguer
print("Données journalières :")
print(daily_data)

# Début / fin du mois
month_start <- as.Date(paste(year_val, month_val, "01", sep = "-"))
month_end <- lubridate::ceiling_date(month_start, "month") - lubridate::days(1)

# Tous les jours du mois
month_days <- seq(month_start, month_end, by = "day")

# Construction du calendrier
calendar_df <- data.frame(
  Date = month_days,
  Day = lubridate::day(month_days)
) %>%
  dplyr::left_join(daily_data, by = "Date") %>%
  dplyr::mutate(
    Total_Volume = ifelse(is.na(Total_Volume), 0, Total_Volume)
  )

# Afficher le calendrier pour déboguer
print("Calendrier dataframe :")
print(calendar_df)

# Seuil de volume
volume_threshold <- 1500

# Palette bleu clair → bleu foncé
blue_palette <- colorRampPalette(c("#dbeafe", "#08306b"))

# Initialiser tout en transparent avec NA
calendar_colors <- rep(NA, nrow(calendar_df))

# Jours à afficher (>= seuil)
idx_active <- calendar_df$Total_Volume >= volume_threshold

print(paste("Jours actifs:", sum(idx_active)))
print(paste("Volumes actifs:", paste(calendar_df$Total_Volume[idx_active], collapse = ", ")))

# Sécurité : au moins 1 jour actif
if (any(idx_active)) {
  
  vol_active <- calendar_df$Total_Volume[idx_active]
  print(paste("Volumes actifs (min/max):", min(vol_active), max(vol_active)))
  
  # Vérifier si tous les volumes sont identiques
  if (length(unique(vol_active)) > 1) {
    # Normalisation
    vol_min <- min(vol_active)
    vol_max <- max(vol_active)
    
    print(paste("Min:", vol_min, "Max:", vol_max))
    
    vol_norm <- (vol_active - vol_min) / (vol_max - vol_min)
    print(paste("Vol normalisés:", paste(round(vol_norm, 2), collapse = ", ")))
    
    # Génération des couleurs
    colors <- blue_palette(100)
    
    # Créer les breaks
    breaks <- seq(0, 1, length.out = 101)
    
    # Assigner les couleurs
    color_indices <- findInterval(vol_norm, breaks, all.inside = TRUE)
    print(paste("Indices de couleur:", paste(color_indices, collapse = ", ")))
    
    calendar_colors[idx_active] <- colors[color_indices]
    
  } else {
    # Tous les volumes sont identiques
    print("Tous les volumes sont identiques")
    colors <- blue_palette(100)
    calendar_colors[idx_active] <- colors[50]  # Couleur du milieu
  }
}

print("Couleurs finales (premières 10) :")
print(calendar_colors[1:min(10, length(calendar_colors))])

# Affichage du calendrier
calendR::calendR(
  year = year_val,
  month = month_val,
  start = "M",
  weeknames = c("Lun", "Mar", "Mer", "Jeu", "Ven", "Sam", "Dim"),
  weeknames.size = 4,
  title = "",
  special.days = calendar_df$Day,   # TOUS les jours
  special.col = calendar_colors,    # NA pour les jours sans entraînement
  gradient = FALSE,  # IMPORTANT : désactiver le gradient
  bg.col = "white",
  title.col = "#2c3e50",
  days.col = "#34495e",
  col = "#2c3e50",
  week.number = TRUE,
  week.number.col = "#95a5a6",
  week.number.size = 8,
  lty = 1,
  lwd = 0.5
)
