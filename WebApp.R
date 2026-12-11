
library(shiny)

ui <- fluidPage(
  tags$style(HTML("
    .container-fluid {
      padding-left: 0;
      padding-right: 0;
    }
  ")),
  # HEADER
  div(
    style = "
    background-color: #121212;
    padding: 15px;
    font-family: 'Verdana', sans-serif;
  ",
  fluidRow(
    column(
      width = 8,
      titlePanel(h2(strong("IMDB Data - Group 16", style = "color : #E2B616;"))),
           ),
    column(
      width = 4,

      tags$div(
        style = "color: white;",
        selectInput(
          "gSelector",
          "¿What do you want to see?",
          c("Select an option", "Film explorer", "Certificate - Duration relation",
            "Genre - Release Year", "IMDb Rating - Meta Score by Genre",
            "Gross - No_of_Votes"),
          "Select an option"
        )
      )
    )
  )
  ),
  # FIN HEADER
  
  fluidRow(
    
    # MENU
    column(
      width = 3,
      div(
        style = "
      background-color: #1F1F1F;
      font-family: 'Verdana', sans-serif;
      color: white;
      padding: 15px;
      min-height: 100vh;
    ",
        h4(strong("Ajustar")),
        uiOutput("menu")
      )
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
        tags$head(
            tags$style(HTML("
        body {
          font-family: 'Verdana', sans-serif;
          background-color: #363A3A;
          color: white;
        }
      "))
          ),
        h2(strong("Welcome to an analysis of an IMDb movies dataset")),
        br(),
        h3("On the upper right part of your screen you will find a selector where you can choose what to see"),
        br(),
        h4(em("What can you find here?")),
        br(),
        tags$ol(
          tags$li("Film Explorer"),
          tags$li("Certificate - Duration relation"),
          tags$li("Genre - Release Year"),
          tags$li("IMDb Rating - Meta Score by Genre"),
          tags$li("Gross - No_of_Votes")
        )
      )
      
    }else if (input$gSelector == "Certificate - Duration relation" || input$gSelector == "Genre - Release Year" || input$gSelector == "IMDb Rating - Meta Score by Genre" || input$gSelector == "Gross - No_of_Votes") {
          div(
            style = "
        background-color: #121212;
        padding: 10px;
        margin: 20px;
        border-radius: 5px;
      ",
            plotOutput("grafico")
          )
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
      selectInput(inputId = "GenreR", "Choose a genre: ", choices = nivelesG, multiple = TRUE, selected = c("Drama"))
      )
    }
    else if (input$gSelector == "Genre - Release Year") {
        selectInput(inputId = "Genre_year", "Choose a genre: ", choices = nivelesG, multiple = TRUE,
                    selected = c("Drama","Action"))
    }
    
    
    else if (input$gSelector == "IMDb Rating - Meta Score by Genre") {
      tagList(
        selectInput(
          inputId = "Genre_rating",
          label = "Choose a genre:",
          choices = nivelesG,
          multiple = TRUE,
          selected = c("Drama", "Action", "Comedy")
        ),
        sliderInput(
          inputId = "RatingYearRange",
          label = "Specific year range:",
          min = min(movtib$Released_Year, na.rm = TRUE),
          max = max(movtib$Released_Year, na.rm = TRUE),
          value = c(min(movtib$Released_Year, na.rm = TRUE),
                    max(movtib$Released_Year, na.rm = TRUE))
        ),
        sliderInput(
          inputId = "MinVotes",
          label = "Minimum number of votes:",
          min = 0,
          max = max(movtib$No_of_Votes),
          value = 0
        )
      )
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
    
    else{
      tagList(
      sliderInput(inputId = "VotesRange", label = "Number of votes range:", 
                  min = min(movtib$No_of_Votes, na.rm = TRUE),
                  max = max(movtib$No_of_Votes, na.rm = TRUE),
                  value = c(min(movtib$No_of_Votes, na.rm = TRUE), max(movtib$No_of_Votes, na.rm = TRUE))),
      radioButtons(
        inputId = "Choose_a_color",
        label = "Choose a color:",
        choices = c("blue", "red", "green", "pink"),
        selected = "blue"
      )
      )
    }
    
  })
  
  # AÑADIR else if (input$gSelector == NOMBRE DEL GRAFICO) Y DENTRO EL GRAFICO
  output$grafico <- renderPlot({
      if (input$gSelector == "Certificate - Duration relation"){
        ntibb <- filter(movtib, Certificate %in% input$certificados)
        ntibb <- filter( ntibb, Runtime >= input$RuntimeRange[1], Runtime <= input$RuntimeRange[2] )
        
        genre_filter <- sapply(movtib$Genre, function(x) {
          any(input$GenreR %in% x)
        })
        
        ntibb <- filter(movtib, genre_filter)
        
        ggplot(ntibb, aes(x=Runtime, colour = Certificate)) + geom_density() + theme_minimal()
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
    
    
    else if (input$gSelector == "IMDb Rating - Meta Score by Genre") {
      
      # Filter the movies
      ntibb <- filter(movtib,
                      Released_Year >= input$RatingYearRange[1],
                      Released_Year <= input$RatingYearRange[2],
                      No_of_Votes >= input$MinVotes)
      
      table_ratings <- data.frame()
      
      # Calculate average ratings by genre
      for (genre in input$Genre_rating) {
        genre_filter <- c()
        for (n in 1:nrow(ntibb)) {
          genre_filter <- c(genre_filter,
                            genre %in% ntibb$Genre[[n]])
        }
        
        films_of_genre <- ntibb[genre_filter, ]
        
        if (nrow(films_of_genre) > 0) {
          
          imdb_mean <- mean(films_of_genre$IMDB_Rating)
          meta_mean <- mean(films_of_genre$Meta_score) / 10
          
          table_genre <- data.frame(
            Genre = genre,
            Rating = c(imdb_mean, meta_mean),
            Type = c("IMDb Rating", "Meta Score")
          )
          
          table_ratings <- rbind(table_ratings, table_genre)
        }
      }
      
      ggplot(table_ratings, aes(x = Genre, y = Rating, fill = Type)) +
        geom_col(position = "dodge") +
        labs(title = "Average IMDb Rating and Meta Score by Genre",
             x = "Genre",
             y = "Average rating",
             fill = "Rating type") +
        scale_y_continuous(limits = c(0, 10)) +
        theme_minimal()
    }
    
    else{
      ntibb <- filter(movtib, No_of_Votes >= input$VotesRange[1], No_of_Votes <= input$VotesRange[2])
      ggplot(ntibb, aes(x = No_of_Votes, y = Gross)) + 
      geom_point(colour = input$Choose_a_color) +
      labs(title = "Gross and Number of Votes", x = "Number of Votes", y = "Gross")
      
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

