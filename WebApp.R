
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
        c("Select an option" ,"Certificate - Duration relation","Genre - Release Year", "Film explorer"),# AÑADIR AQUI EL NOMBRE DE LOS GRAFICOS
        "Select an option"
      )
    )
  ),
  # FIN HEADER
  
  fluidRow(
    
    # MENU
    column(
      width = 3,
      h4("Ajustar"),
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
      
      h2("Welcome")
      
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
      
      h2("Welcome")
      
    } else if (input$gSelector == "Certificate - Duration relation") {
      tagList(
      checkboxGroupInput(
        inputId = "certificados",
        label = "Show:",
        choices = c("APTA", "+7", "+12", "+18", "Not Classified"),
        selected = c("APTA", "+7", "+12", "+18")
      )
      )
    }
    else if (input$gSelector == "Genre - Release Year") {
      tagList(
        sliderInput(inputId = "Released_Year", "Select year: ", min = min(movtib$Released_Year), 
                    max = max(movtib$Released_Year), value = min(movtib$Released_Year)),
        br(),
        selectInput(inputId = "Genre", "Choose a genre: ", choices = nivelesG)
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
    
  })
  
  # AÑADIR else if (input$gSelector == NOMBRE DEL GRAFICO) Y DENTRO EL GRAFICO
  output$grafico <- renderPlot({
      if (input$gSelector == "Certificate - Duration relation"){
        ntibb <- filter(movtib, Certificate %in% input$certificados)
        
        ggplot(ntibb, aes(x=Runtime, colour = Certificate)) + geom_density(alpha = 0.4) + theme_minimal()
      }
      else if (input$gSelector == "Genre - Release Year"){
        genre_of_year <- filter(movtib, Released_Year == input$Released_Year)
        genres <- unlist(genre_of_year$Genre)
        genre_table <- as.data.frame(table(genres))

        ggplot(genre_table, aes(x = reorder(genres, Freq), y = Freq, fill = genres)) +  geom_col() +
          coord_flip() + labs(x = "Genre", y = "Number of films") + theme(legend.position = "none")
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
      #más de lo mismo con el cast
      films$Cast <- sapply(
        films$Cast,
        function(x) paste(as.character(x), collapse = ", ")
      )
      films <- films[, c("Series_Title", "Genre","Released_Year","Meta_score", "Runtime","Certificate")]
      
      films
    }
  })
}

shinyApp(ui, server)

