

dtt <- load_data()


mod_graphic_ui <- function(id) {
  ns <- NS(id) 
  
  fluidPage(
  fluidRow(column(4,uiOutput(ns('infoboxPK')))) ,
  div(class = 'graphiccont',  
      echarts4rOutput(ns("kgExercise"), height = "230px"), 
      echarts4rOutput(ns("volExercise"), height = "230px"),
      echarts4rOutput(ns('strugExercise'), height = "230px")
  )) 
}


mod_exercise_server <- function(id, exercise) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    exercise_data <-  dtt %>% filter(Exercise == exercise) %>% arrange(Date)
    output$kgExercise <- renderEcharts4r({
      
      
      exercise_data %>%
        e_charts(Date) %>%
        e_area(Weight) %>%
        e_x_axis(type = "time") %>%
        e_format_y_axis(suffix = "KG") %>%
        e_grid(height = "38%", top = "10%") %>%
        e_legend(FALSE) %>%
        e_title(text = paste0(exercise, " - Weight"), textStyle = list(color = "white"),
                left = "center", top = "top")
    })
    
    output$volExercise <- renderEcharts4r({
      exercise_data <- exercise_data %>%
        mutate(Volume = as.numeric(Weight) * as.numeric(Repetitions) * as.numeric(Sets)) %>%
        arrange(Date)
      
      exercise_data %>%
        e_charts(Date) %>%
        e_area(Volume) %>%
        e_x_axis(type = "time") %>%
        e_grid(height = "38%", top = "10%") %>%
        e_legend(FALSE) %>%
        e_title(text = paste0(exercise , " - Volume"), textStyle = list(color = "white"),
                left = "center", top = "top")
    })
    
    output$strugExercise <- renderEcharts4r({
     
      
      exercise_data %>%
        e_charts(Date) %>%
        e_area(Struggling_Index) %>%
        e_x_axis(type = "time") %>%
        e_grid(height = "38%", top = "10%") %>%
        e_legend(FALSE) %>%
        e_title(text = paste0(exercise, " - Struggling Index"), textStyle = list(color = "white"),
                left = "center", top = "top")
    }) 
    
    output$gauge1<- renderEcharts4r({
      B <- e_charts() |>
        e_gauge(round(mean(as.numeric(exercise_data$Weight))), "AVG Weight (KG)" , startAngle = 180,
                endAngle = 0 , min=40 , max=150 , pointer = list(show = TRUE, icon = "triangle", length = "80%")) 
      
     c<- e_charts() |>
       e_gauge(round(mean(as.numeric(exercise_data$Repetitions))), "REp" , startAngle = 180,
               endAngle = 0 , min=40 , max=150 , pointer = list(show = TRUE, icon = "triangle", length = "80%") )  |> 
       e_dims(width = 140) 
     
     B 
    })
    
    
    output$gauge2 <- renderEcharts4r({
      B <- e_charts() |>
        e_gauge(round(mean(as.numeric(exercise_data$Weight))), "AVG Weight (KG)" , startAngle = 180,
                endAngle = 0 , min=40 , max=150 , pointer = list(show = TRUE, icon = "triangle", length = "80%")) 
      B
    })
    
   
      
    
    
    output$infoboxPK <- renderUI({
      # Calculate average rent and average surface
      avg_max_kg <- round(max(as.numeric(exercise_data$Weight))) # Replace with actual rent column
      avg_volume<- round(mean(as.numeric(exercise_data$Weight) * as.numeric(exercise_data$Repetitions) * as.numeric(exercise_data$Sets))) # Replace with actual surface column
      
      # Render UI with horizontal alignment of rent and surface information
      div(
        style = '
     height: 60px;
     background: #3b5959;
     margin-top: 0px;
     margin-bottom: 20px;
     border-radius: 30px;
      border-radius: 10px;
      box-shadow: 0 2px 5px rgba(0,0,0,0.1);
      padding: 10px;
      display: flex;
      justify-content: space-between;
    ',
        
        # Info box content for Average Rent
        div(
          style = 'width: 48%; text-align: center;',
          h4("AVG Maximum Weight", 
             style = '
           font-size: 12px;
           margin-top: 3px;
           margin-bottom: -2px;
         '),
          h3(
            paste0(avg_max_kg, " Kg"),
            style = '
          font-size: 22px;
          margin-top: 2px;
          margin-bottom: 0;
        '
          )
        ),
        
        # Info box content for Average Surface
        div(
          style = 'width: 48%; text-align: center;',
          h4("AVG Volume", 
             style = '
           font-size: 12px;
           margin-top: 3px;
           margin-bottom: -2px;
         '),
          h3(
            paste0(avg_volume, ""),
            style = '
          font-size: 22px;
          margin-top: 2px;
          margin-bottom: 0;
        '
          )
        )
      )
    })
    
    

  
  
  
  
  output$infoboxPK2<-renderUI({
    infobox <- column( style='height: 60px;
    background: #3b5959;
    margin-top: 0px;
    margin-bottom: 20px;
    border-radius: 30px; 
                   ' , 
                       
                       width = 1,
                       h4("Maximum AVG Weight" , style='font-size: 6px; 
                                  margin-top: 3px;
                                  text-align: center;
                                  font-size: 12px;
                                  margin-bottom: -2px;'), 
                       
                       h3(paste0(as.character(round(mean(as.numeric(exercise_data$Weight)))))," Kg") ,style='font-size: 28px;
                                margin-bottom: 12px; 
                                margin-top: 2px;
                                text-align: center;' ) }) 
  

  
  })

}


