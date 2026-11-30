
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
        c("Select an option" ,"View 1", "View 2"),# AÑADIR AQUI EL NOMBRE DE LOS GRAFICOS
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
    
    # GRAFICO
    column(
      width = 9,
      uiOutput("main"),
      plotOutput("grafico")
    )
    # FIN GRAFICO
    
  )
)

server <- function(input, output, session) {
  
  #NO CAMBIA
  output$main <- renderUI({
    
    if (input$gSelector == "Select an option") {
      
      h2("Welcome")
      
    }
  })
  
  # AÑADIR else if (input$gSelector == NOMBRE DEL GRAFICO) Y DENTRO LOS SLIDERS, ETC...
  output$menu <- renderUI({
    
    if (input$gSelector == "Select an option") {
      
      h2("Welcome")
      
    } else if (input$gSelector == "View 1") {
      selectInput("color", "Choose a color", choices = c("pink", "purple", "gray"))
    }
    
  })
  
  # AÑADIR else if (input$gSelector == NOMBRE DEL GRAFICO) Y DENTRO EL GRAFICO
  output$grafico <- renderPlot({
    
    if (input$gSelector == "View 1") {
      
      hist(movtib$Gross,
           main = "Movies by gross income",
           col = input$color)
      
    }
    
  })
}

shinyApp(ui, server)

