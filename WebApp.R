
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
        c("Select an option" ,"Certificate - Duration relation", "Films by meta score"),# AÑADIR AQUI EL NOMBRE DE LOS GRAFICOS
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
  
  #NO CAMBIA
  output$main <- renderUI({
    #para que se puedan visualizar cosas distintas (gráfico, tabla...) sin que se reserve espacio para lo demás
    #se crea el output en vase a la seleccion. Si quereis otro tipo de visualización añadidlo aqui. Si ya esta
    #metedlo dentro de la condición del if con un or para que salga:
    
    if (input$gSelector == "Select an option") {
      
      h2("Welcome")
      
    }else if (input$gSelector == "Certificate - Duration relation") {
      plotOutput("grafico")
    }
    else if(input$gSelector == "Films by meta score") {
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
    else if(input$gSelector == "Films by meta score") {
      tagList(
        selectInput(inputId = "Genre", "Choose a genre: ", choices = nivelesG, multiple = TRUE),
        br(),
        sliderInput(inputId = "Ratting", "Select a minimum score: ", min = min(movtib$Meta_score)/10, 
                    max = max(movtib$Meta_score)/10, value = min(movtib$Meta_score)/10),
        br(),
        selectInput(inputId = "Order", "Choose a criteria to order: ", 
                    choices = c("Series_Title", "Genre","Released_Year","Meta_score", "Runtime","Certificate") )
      )
    }
    
  })
  
  # AÑADIR else if (input$gSelector == NOMBRE DEL GRAFICO) Y DENTRO EL GRAFICO
  output$grafico <- renderPlot({
    
      ntibb <- filter(movtib, Certificate %in% input$certificados)
      
      ggplot(ntibb, aes(x=Runtime, colour = Certificate)) + geom_density(alpha = 0.4) + theme_minimal()
      

    
  })
  #visualizar imagen del poster
  output$poster <- renderUI({
    if(input$gSelector == "Films by meta score"){
        genre_filter <- c()
        for (i in 1:nrow(movtib)){
          genre_filter <- c(genre_filter, all(input$Genre %in% as.character(movtib$Genre[[i]])
          ))
        }
        films <- filter(movtib, Meta_score >= input$Ratting*10 & genre_filter)
        films <- arrange(films, .data[[input$Order]])
        
        if (nrow(films) >0){
          tagList(
            #Título de la peli:
            h3(films$Series_Title[1]), 
            #Imagen del poster
            img(src = films$Poster_Link[1], width = "140px"),
            #Sinopsis de la peli:
            p(films$Overview[1])
            
          )
        }
    }
  })
  #visualizar tabla de películas
  output$tabla <- renderTable({
    if(input$gSelector == "Films by meta score") {
      genre_filter <- c()
      for (i in 1:nrow(movtib)){
        genre_filter <- c(genre_filter, all(input$Genre %in% as.character(movtib$Genre[[i]])
        ))
      }
      films <- filter(movtib, Meta_score >= input$Ratting*10 & genre_filter)
      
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
      #mirar como hacer lo de ordenar, y si poner un check box para que pueda ser descendente o ascendente
      films <- arrange(films, .data[[input$Order]])
      films
    }
  })
}

shinyApp(ui, server)

