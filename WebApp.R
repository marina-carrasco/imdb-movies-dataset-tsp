
library(shiny)

ui <- fluidPage(
  
  # HEADER
  fluidRow(
    column(
      width = 8,
      titlePanel("IMDB Data - Group 16"),
           ),
    column(
      width = 4,

      selectInput(
        "gSelector",
        "¿What do you want to see?",
        c("Select an option" ,"Film explorer", "Certificate - Duration relation", "Genre - Release Year"),# AÑADIR AQUI EL NOMBRE DE LOS GRAFICOS
        "Select an option"
      )
    )
  ),
  # FIN HEADER
  
  fluidRow(
    
    # MENU
    column(
      width = 3,
      h4(strong("Ajustar")),
      uiOutput("menu")
    ),
    # FIN MENU
    
    # CONTENIDO
    column(
      width = 9,
      uiOutput("main"),
    )
    # FIN CONTENIDO
    
  )
)

server <- function(input, output, session) {
  #Film filter function
  filter_films <- reactive({
    genre_filter <- c()
    for (i in 1:nrow(movtib)){
      genre_filter <- c(genre_filter, all(input$Genre %in% as.character(movtib$Genre[[i]])
      ))
    }
    films <- filter(movtib, Meta_score >= input$Ratting*10 & genre_filter)
    if (input$order_desc){
      films <- arrange(films, desc(.data[[input$Order]]))
    }
    else{
      films <- arrange(films, .data[[input$Order]])
    }
  })
  
  #NO CAMBIA
  output$main <- renderUI({
    #para que se puedan visualizar cosas distintas (gráfico, tabla...) sin que se reserve espacio para lo demás
    #se crea el output en vase a la seleccion. Si quereis otro tipo de visualización añadidlo aqui. Si ya esta
    #metedlo dentro de la condición del if con un or para que salga:
    
    if (input$gSelector == "Select an option") {
      tagList(
        h2(strong("Welcome to an analysis of an IMDb movies dataset")),
        br(),
        h3("On the upper right part of your screen you will find a selector where you can choose what to see"),
        br(),
        h4(em("What can you find here?")),
        br(),
        tags$ol(
          tags$li("Film Explorer"),
          tags$li("Certificate - Duration relation"),
          tags$li("Genre - Release Year")
        )
      )
      
    }else if (input$gSelector == "Certificate - Duration relation" || input$gSelector == "Genre - Release Year") {
      plotOutput("grafico")
    }
    else if(input$gSelector == "Film explorer") {
      tagList(
        uiOutput("poster"),
        br(),
        tableOutput("tabla")
       
      )
    }
  })
  
  # AÑADIR else if (input$gSelector == NOMBRE DEL GRAFICO) Y DENTRO LOS SLIDERS, ETC...
  output$menu <- renderUI({
    
    if (input$gSelector == "Select an option") {
      tagList(
      br(),
      br(),
      p("Here you will see the menu with the different options to adjust the data to your preferences")
      )
      
    } else if (input$gSelector == "Certificate - Duration relation") {
      tagList(
      checkboxGroupInput(
        inputId = "certificados",
        label = "Show:",
        choices = c("APTA", "+7", "+12", "+18", "Not Classified"),
        selected = c("APTA", "+7", "+12", "+18")
      ),
      sliderInput(inputId = "RuntimeRange", label = "Specific runtime range", min = min(movtib$Runtime), max = max(movtib$Runtime), value = c(min(movtib$Runtime), max(movtib$Runtime))),
      sliderInput(inputId = "YearRange", label = "Specific year range", min = min(movtib$Released_Year), max = max(movtib$Released_Year), value = c(min(movtib$Released_Year), max(movtib$Released_Year)))
      )
    }
    else if (input$gSelector == "Genre - Release Year") {
        selectInput(inputId = "Genre_year", "Choose a genre: ", choices = nivelesG, multiple = TRUE,
                    selected = c("Drama","Action"))
    }
    
    else if(input$gSelector == "Film explorer") {
      tagList(
        selectInput(inputId = "Genre", "Choose a genre: ", choices = nivelesG, multiple = TRUE),
        br(),
        sliderInput(inputId = "Ratting", "Select a minimum score: ", min = min(movtib$Meta_score)/10, 
                    max = max(movtib$Meta_score)/10, value = min(movtib$Meta_score)/10),
        br(),
        selectInput(inputId = "Order", "Choose a criteria to order: ", 
                    choices = c("Series_Title", "Genre","Released_Year","Meta_score", "Runtime","Certificate") ),
        br(),
        checkboxInput(inputId = "order_desc", label = "Descending order: ", value = TRUE),
        br(),
        textInput(inputId = "film_title", label = "Entre the titlle of a film: ")
      )
    }
    
  })
  
  # AÑADIR else if (input$gSelector == NOMBRE DEL GRAFICO) Y DENTRO EL GRAFICO
  output$grafico <- renderPlot({
      if (input$gSelector == "Certificate - Duration relation"){
        ntibb <- filter(movtib, Certificate %in% input$certificados)
        ntibb <- filter( ntibb, Runtime >= input$RuntimeRange[1], Runtime <= input$RuntimeRange[2] )
        ntibb <- filter( ntibb, Released_Year >= input$YearRange[1], Released_Year <= input$YearRange[2] )
        ggplot(ntibb, aes(x=Runtime, colour = Certificate)) + geom_density(alpha = 0.4) + theme_minimal()
      }
      else if (input$gSelector == "Genre - Release Year"){
        #Second graph data
        years <- unique(movtib$Released_Year)
        table_year_genre <- data.frame()
        for (genre in input$Genre_year){
          count_genre <- c()
          
          for (year in years){
            films_of_year <- filter(movtib, Released_Year == year)
            count_film <- 0
            for (n in 1:nrow(films_of_year)){
              if(genre %in% films_of_year$Genre[[n]]){
                count_film <- count_film + 1
              }
            }
            count_genre <- c(count_genre, count_film)
          }
          table_genre <- data.frame(years = years, films = count_genre, Genre = genre)
          table_year_genre <- rbind(table_year_genre, table_genre)
        }
        
        
        ggplot(table_year_genre, aes(x = years, y= films, colour = Genre)) + geom_line(linewidth = 1)
   
      }
    
    })
  #visualizar imagen del poster
  output$poster <- renderUI({
    if(input$gSelector == "Film explorer"){
       films <- filter_films()
        
        if (nrow(films) >0){
          index_film <- 1
          if (input$film_title != ""){
            index_film <- which(films$Series_Title == input$film_title)
          }
          tagList(
            #Título de la peli:
            h3(films$Series_Title[index_film]),
            
            fluidRow(
              column(
                width = 3,
                #Imagen del poster
                img(src = films$Poster_Link[index_film], width = "100px")
              ),
              column( 
                width = 9,
                #Sinopsis de la peli:
                p(films$Overview[index_film]))
            )
          )
        }
    }
  })
  #visualizar tabla de películas
  output$tabla <- renderTable({
    
    if(input$gSelector == "Film explorer") {
      films <- filter_films()
      
      #La columna de los géneros es una lista y entonces no se puede mostrar en la app, si se convierte a caracter si
      #se puede dejar esta parte para mostrar también esa columna o directamente no se saca por pantalla
      films$Genre <- sapply(
        films$Genre,
        function(x) paste(as.character(x), collapse = ", ")
      )
      
      films <- films[, c("Series_Title", "Genre","Released_Year","Meta_score", "Runtime","Certificate")]
      
      films
    }
  })
}

shinyApp(ui, server)

