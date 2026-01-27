library(shiny)
library(shinyMobile)
library(lubridate)
library(gargle)
library(googlesheets4)
library(googledrive)
library(readr)
library(tibble)
library(dplyr)
library(echarts4r)
library(plotly)

# Google Sheets Authentication
gs4_auth(cache = ".secrets", email = "seddik.abdelhakim99@gmail.com")

# Load external scripts
source("func.R")
source("mod.R")

# Charger les styles CSS
addResourcePath("styles", ".")

# Function to load data from Google Sheets
load_data <- function() {
  sheet_url <- "https://docs.google.com/spreadsheets/d/1yI7nJ5DMDanYHfqhP_GmQAmjB5KKp17qRQ8V-0NXtJQ/edit?gid=1389436504#gid=1389436504"
  data <- read_sheet(sheet_url)
  return(data)
}

# Function to get the current time formatted in French timezone
curr_time <- function() {
  current_time <- Sys.time()
  french_time <- with_tz(current_time, tzone = "Europe/Paris")
  formatted_french_time <- format(french_time, "%H:%M")
  return(formatted_french_time)
}

#--------------------------------------------------------------------
# App options for shinyMobile
app_opts <- list(
  theme = "md",
  dark = "auto",
  skeletonsOnLoad = FALSE,
  preloader = FALSE,
  filled = FALSE,
  color = "blue",
  touch = list(
    touchClicksDistanceThreshold = 5,
    tapHold = TRUE,
    tapHoldDelay = 750,
    tapHoldPreventClicks = TRUE,
    iosTouchRipple = FALSE,
    mdTouchRipple = TRUE
  ),
  iosTranslucentBars = FALSE,
  navbar = list(
    iosCenterTitle = TRUE,
    hideOnPageScroll = TRUE
  ),
  toolbar = list(
    hideOnPageScroll = FALSE
  ),
  pullToRefresh = TRUE
)

#---------------------------------------
# Shiny app UI
ui <- f7Page(
  options = app_opts,
  title = "OSPERAS",
  
  # Load external resources
  tags$head(
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/icon?family=Material+Icons"),
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$link(rel = "manifest", href = "manifest.webmanifest"),
    tags$script(src = "service-worker.js")
  ),
  
  f7Login(id = "login", title = "Welcome", cancellable = FALSE),
  
  # Main UI layout
  f7TabLayout(
    tagList(
      # Left Panel
      f7Panel(
        id = "mypanel1",
        side = "left",
        effect = "push",
        title = "Left panel",
        f7Block("A panel with push effect"),
        f7PanelMenu(
          id = "menu",
          f7PanelItem(
            tabName = "Tab1",
            title = "Tab 1",
            icon = tags$i(class = "material-icons", "fitness_center"),
            active = TRUE
          ),
          f7PanelItem(
            tabName = "Tab2",
            title = "Tab 2",
            icon = tags$i(class = "material-icons", "calendar_month")
          ),
          f7PanelItem(
            tabName = "Tab3",
            title = "Tab 3",
            icon = tags$i(class = "material-icons", "layers")
          )
        )
      ),
      
      # Right Panel
      f7Panel(
        id = "mypanel2",
        side = "right",
        effect = "floating",
        title = "Right panel",
        f7Block("A panel with cover effect")
      ),
      
      # Tabs layout
      f7Tabs(
        id = "tabs",
        animated = TRUE,
        f7Tab(
          title = "Home",
          tabName = "Tab2",
          icon = f7Icon("home", lib = "md"),
          
          f7Card(
            title = "Profile", 
            f7Block(
              tags$div(
                class = "kpi-container",
                uiOutput('kpi_poids'),
                uiOutput('kpi_volume')
              )
            ),
            br(),
            echarts4rOutput("Spider", height = "350px") 
          ),
          f7Card(
            title = "Days of performance",
            plotlyOutput("heatmap")
          )
        ),
        
        # Tab 1: Performance tracking
        f7Tab(
          title = "Performance",
          tabName = "Tab1",
          icon = f7Icon("fitness_center", lib = "md"),
          active = FALSE,
          
          # Performance input card
          f7Card(
            title = "Add a performance",
            subtitle = "Add data about your exercises to track your performance",
            raised = TRUE,
            f7Select(
              inputId = "exercise",
              label = "Select Exercise",
              choices = sort(c(
                "Squat","Pull Down", "Bench Press", "Deadlift", "Seated Cable", "Bar Curls",
                "Overhead press", "Rope Pullover","Dumbbell triceps","Pull Down2",
                "Incline Curls","Incline Bench Press","Dips","Barbel rows","Back Exercice", 
                "Chest Exercice","Shoulder Exercice", "Triceps Exercice","Biceps Exercice", 
                "Lowbody Exercice" 
              ))
            ),
            br(),
            f7Text(inputId = "sets", label = "Number of Sets", value = ""),
            br(),
            f7Text(inputId = "maxx_kg", label = "Max Mass (kg)", value = ""),
            br(),
            f7Text(inputId = "mass_kg", label = "Mass (kg)", value = ""),
            br(),
            f7Text(inputId = "avg_reps", label = "Avg Repetitions per Set", value = ""),
            br(),
            f7Slider(inputId = "difficulty", label = "Level of Difficulty", min = 1, max = 10, value = 5),
            br(), br(),
            f7Button("add_perfo", "Add")
          ),
          
          # Expandable cards for exercise performance
          f7ExpandableCard(title = "Squat Performance", class = 'ExoBox', image = "squat.jpg", mod_graphic_ui("squatExo")),
          f7ExpandableCard(title = "Deadlift Performance", class = 'ExoBox', image = "deadlift.jpg", mod_graphic_ui("dlExo")),
          f7ExpandableCard(title = "Rope Pullover Performance", class = 'ExoBox', image = "tricieps.jpg", mod_graphic_ui("rpExo")),
          f7ExpandableCard(title = "Pull Down Performance", class = 'ExoBox', image = "pulldown.jpg", mod_graphic_ui("pdExo")),
          f7ExpandableCard(title = "Pull Down2 Performance", class = 'ExoBox', image = "pulldown2.jpg", mod_graphic_ui("pdExo2")),
          f7ExpandableCard(title = "Seated Cable Performance", class = 'ExoBox', image = "cable.jpg", mod_graphic_ui("scExo")),
          f7ExpandableCard(title = "Bench Press Performance", class = 'ExoBox', image = "press.jpg", mod_graphic_ui("chestExo")),
          f7ExpandableCard(title = "Overhead press Performance", class = 'ExoBox', image = "shoulder.jpg", mod_graphic_ui("opExo")),
          f7ExpandableCard(title = "Bar Curls Performance", class = 'ExoBox', image = "curls.jpg", mod_graphic_ui("bcExo")),
          f7ExpandableCard(title = "Incline Curls Performance", class = 'ExoBox', image = "curls2.jpg", mod_graphic_ui("IcExo")),
          f7ExpandableCard(title = "Incline Bench Press Performance", class = 'ExoBox', image = "Ichest.jpg", mod_graphic_ui("IchestExo")),
          f7ExpandableCard(title = "Dips Performance", class = 'ExoBox', image = "Dips.jpg", mod_graphic_ui("DipsExo")),
          f7ExpandableCard(title = "Barbell rows Performance", class = 'ExoBox', image = "Barb.jpg", mod_graphic_ui("BarBExo"))
        ),
        
        # Tab 3
        f7Tab(
          title = "Extras",
          tabName = "Tab3",
          icon = f7Icon("layers", lib = "md"),
          f7Card(title = "Consumption", "Another card"),
          f7Card(title = "Sport & Mental Health", "Another card")
        )
      )
    ),
    navbar = f7Navbar(
      title = p("OSPERAS", class = "navbar-title"), 
      hairline = TRUE,
      leftPanel = FALSE,
      rightPanel = FALSE
    )
  )
)

# Server function
server <- function(input, output, session) {
  valid_user <- "Midou"
  valid_password <- "789452"
  
  # Handle login module
  loginData <- f7LoginServer(id = "login")
  
  ReactData <- reactive({
    sheet_url <- "https://docs.google.com/spreadsheets/d/1yI7nJ5DMDanYHfqhP_GmQAmjB5KKp17qRQ8V-0NXtJQ/edit?gid=1389436504#gid=1389436504"
    data <- read_sheet(sheet_url)
    return(data)
  })
  
  dtt <- load_data()
  
  # Authentication check
  observe({
    req(loginData$authenticated())
    
    if (loginData$user() == valid_user && loginData$password() == valid_password) {
      showNotification("Login successful", type = "message")
    } else {
      showNotification("Invalid credentials, please try again", type = "error")
      loginData$reset()
    }
  })
  
  # Export values for testing purposes
  exportTestValues(
    status = loginData$status(),
    user = loginData$user(),
    password = loginData$password(),
    authenticated = loginData$authenticated(),
    cancelled = loginData$cancelled()
  )
  
  # Display the username if logged in successfully
  output$user <- renderText({
    req(loginData$authenticated())
    loginData$user()
  })
  
  # Handle performance data addition
  observeEvent(input$add_perfo, {
    sheet_url <- "https://docs.google.com/spreadsheets/d/1yI7nJ5DMDanYHfqhP_GmQAmjB5KKp17qRQ8V-0NXtJQ/edit?gid=1389436504#gid=1389436504"
    
    sheet <- read_sheet(sheet_url)
    
    col_names <- c("Date", "Hour", "Exercise", "Weight", "Max_Weight", "Repetitions", "Sets", "Struggling_Index")
    
    if (ncol(sheet) == 0 || !all(col_names %in% colnames(sheet))) {
      range_write(
        sheet_url,
        range = "performance_tracking!A1",
        data = as.data.frame(t(col_names)),
        col_names = FALSE,
        sheet = "performance_tracking"
      )
      last_row <- 1
    } else {
      last_row <- nrow(sheet) + 1
    }
    
    new_row <- data.frame(
      Date = as.Date(Sys.Date()),
      Hour = curr_time(),
      Exercise = input$exercise,
      Weight = input$mass_kg,
      Max_Weight = input$maxx_kg,
      Repetitions = input$avg_reps,
      Sets = input$sets,
      Struggling_Index = input$difficulty,
      stringsAsFactors = FALSE
    )
    
    range_write(
      sheet_url,
      range = paste0("performance_tracking!A", last_row + 1),
      data = new_row,
      col_names = FALSE,
      sheet = "performance_tracking"
    )
    
    f7Notif(
      text = "",
      icon = f7Icon("bolt_fill"),
      title = "Your exercise is submitted",
      subtitle = "Don't forget to tell us about the next one",
      titleRightText = "Now"
    )
  })
  
  # Render radar chart
  output$Spider <- renderEcharts4r({
    dita_1 <- dtt
    
    dita_1$Weight <- as.numeric(dita_1$Weight)
    dita_1$Sets <- as.numeric(dita_1$Sets)
    dita_1$Repetitions <- as.numeric(dita_1$Repetitions)
    
    dita_1 <- dita_1 %>%
      mutate(Muscle = ifelse(Exercise %in% c("Deadlift", "Squat","Lowbody Exercice"), "LowerBody",
                             ifelse(Exercise %in% c("Seated Cable","Barbel rows","Pull Down","Back Exercice","Pull Down2"), "Back",
                                    ifelse(Exercise %in% c("Bar Curls","Rope Pullover","Incline Curls","Triceps Exercice","Biceps Exercice"), "Arms",
                                           ifelse(Exercise %in% c("Bench Press","Incline Bench Press","Chest Exercice","Dips"), "Chest",
                                                  ifelse(Exercise %in%c("Overhead press","Shoulder Exercice"), "Shoulder", NA)
                                           )
                                    )
                             )
      )) %>%
      mutate(Volume = Weight * Repetitions * Sets)
    
    dita_2 <- dita_1 %>%
      group_by(Muscle) %>%
      summarise(number_of_Exo = n(), Weight = mean(Weight), Volume = mean(Volume))
    
    dita_2$coeff <- c(1.2, 0.8, 0.8, 0.7, 1.0)
    dita_2$Weight_co <- dita_2$Weight * dita_2$coeff
    dita_2$Volume_co <- (dita_2$Volume * dita_2$coeff) / 100
    
    dita_2 |>
      e_charts(Muscle) |>
      e_radar(Weight_co, name = "Weight", legend = FALSE) |>
      e_color("blue")
  })
  
  # Render heatmap
  output$heatmap <- renderPlotly({
    day_levels <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
    data <- dtt
    
    data$Weight <- as.numeric(data$Weight)
    data$Sets <- as.numeric(data$Sets)
    data$Repetitions <- as.numeric(data$Repetitions)
    data$Date <- as.Date(data$Date)
    data$day <- weekdays(data$Date)
    data$Hour1 <- substr(data$Hour, 1, 2)
    
    data <- data %>%
      mutate(
        Volume = Weight * Repetitions * Sets,
        Hour1 = factor(Hour1, levels = sprintf("%02d", 0:23))
      )
    
    data$day <- factor(data$day, levels = day_levels)
    
    performance_data <- data %>%
      group_by(day, Hour1) %>%
      summarise(Total_Volume = sum(Volume, na.rm = TRUE)) %>%
      ungroup()
    
    weekPer <- ggplot(performance_data, aes(x = Hour1, y = day, fill = Total_Volume)) +
      geom_tile() +
      scale_fill_gradient(low = "white", high = "blue", guide = "none") +
      labs(x = "Heure", y = "", fill = "Volume total") +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 0, hjust = 1, color = "white"),
        axis.text.y = element_text(color = "white"),
        axis.title.x = element_text(color = "white"),
        axis.title.y = element_text(color = "white"),
        plot.title = element_text(color = "white")
      )
    
    ggplotly(weekPer) %>% layout(
      plot_bgcolor = "#202529",
      paper_bgcolor = "#202529",
      font = list(color = "red")
    )
  })
  
  output$infoboxPK <- renderUI({
    div(
      class = "info-box",
      
      div(
        class = "info-box-item",
        h4("AVG Maximum Weight", class = "info-box-label"),
        h3(paste0(round(max(as.numeric(dtt$Weight))), " Kg"), class = "info-box-value")
      ),
      
      div(
        class = "info-box-item",
        h4("AVG Volume", class = "info-box-label"),
        h3(paste0(round(mean(as.numeric(dtt$Weight) * as.numeric(dtt$Repetitions) * as.numeric(dtt$Sets))), ""), 
           class = "info-box-value")
      )
    )
  })
  
  output$kpi_poids <- renderUI({
    dita_1 <- dtt
    dita_1$Weight <- as.numeric(dita_1$Weight)
    card_info(mean(dita_1$Weight))
  })
  
  output$kpi_volume <- renderUI({
    data <- dtt
    data$Weight <- as.numeric(data$Weight)
    data$Sets <- as.numeric(data$Sets)
    data$Repetitions <- as.numeric(data$Repetitions)
    
    data <- data %>%
      mutate(Volume = Weight * Repetitions * Sets)
    
    data$Date <- as.Date(data$Date)
    data2 <- data %>% 
      group_by(Date) %>% 
      summarise(Volume = sum(Volume))
    
    card_info(mean(data2$Volume), label = 'Average Daily Volume', unite = '')
  })
  
  # Initialize exercise modules
  mod_exercise_server("chestExo", exercise = "Bench Press")
  mod_exercise_server("squatExo", exercise = "Squat")
  mod_exercise_server("pdExo", exercise = "Pull Down")
  mod_exercise_server("pdExo2", exercise = "Pull Down2")
  mod_exercise_server("dlExo", exercise = "Deadlift")
  mod_exercise_server("rpExo", exercise = "Rope Pullover")
  mod_exercise_server("bcExo", exercise = "Bar Curls")
  mod_exercise_server("IcExo", exercise = "Incline Curls")
  mod_exercise_server("opExo", exercise = "Overhead press")
  mod_exercise_server("scExo", exercise = "Seated Cable")
  mod_exercise_server("IchestExo", exercise = "Incline Bench Press")
  mod_exercise_server("DipsExo", exercise = "Dips")
  mod_exercise_server("BarBExo", exercise = "Barbel rows")
}

# Run the application
shinyApp(ui = ui, server = server)