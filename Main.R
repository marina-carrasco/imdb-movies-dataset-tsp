install.packages(c("tibble", "dplyr", "shiny", "lubridate"))
library(shiny)
library(tibble)
library(dplyr)
library(lubridate)

# Data Loading
movies <- read.csv(file="imdb_top_1000.csv", na.strings = "")
movtib <- tibble(movies)

# Data Cleaning
  # Missing Values
movtib <- na.omit(movtib)
movtib <- filter(movtib, Gross >= 0 & Released_Year >= 1888 & Released_Year <= 2026
                 & IMDB_Rating >= 0 & IMDB_Rating <= 10 & Meta_score >= 0 & Meta_score <= 100
                 & No_of_Votes >= 0)


  # Duplicates And Inconsistencies




# Data Tansformation

  # Correcting Types
movtib <- mutate(movtib, Gross = as.numeric(gsub(",", "", Gross)))
#Convertir runtime a int????

movtib <- mutate(movtib, Runtime = as.integer(gsub("min", "", Runtime)))
movtib

#Released Year a date

movtib$Released_Year <- as.integer(movtib$Released_Year)

#Certificate factor
#Convertir las estrellas en un c()???


# Outliers
boxplot(movtib$Gross)
outliers_gross <- boxplot.stats(movtib$Gross)$out

boxplot(movtib$IMDB_Rating)
outliers_rattings <- boxplot.stats(movtib$IMDB_Rating)$out

boxplot(movtib$Runtime)
outliers_runtime <- boxplot.stats(movtib$Runtime)$out

boxplot(movtib$Meta_score)
outliers_meta_score <- boxplot.stats(movtib$Meta_score)$out

boxplot(movtib$No_of_Votes)
outliers_votes <- boxplot.stats(movtib$No_of_Votes)$out


# Web App
#ui <- fluidPage(
 # "imdb movies",
  #selectInput("color", "Choose a color", choices = c("pink", "purple", "gray")),
#  plotOutput("hist")
#)


#server <- function(input, output, session) {
 # output$hist <- renderPlot({
  #  hist(movtib$Gross, main= "Movies by gross income", col = input$color)
  #})
#}

#shinyApp(ui, server)

#Para ver la info bien
View(movtib)

