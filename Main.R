install.packages(c("tibble", "dplyr", "shiny", "lubridate", "ggplot2"))
library(shiny)
library(tibble)
library(dplyr)
library(lubridate)
library(ggplot2)

inicializar <- function() {
  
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
      # duplicates
  
  sum(duplicated(movtib))
  movtib <- distinct(movtib)
  
  #possible duplicates
  movtib %>%
    count(Series_Title, Released_Year) %>%
    filter(n > 1)
  
  
      #inconsistencies
  unique(movtib$Released_Year)
  unique(movtib$Certificate)
  
  movtib %>%
    filter(!grepl("^[0-9]{4}$", Released_Year))
  
  movtib %>%
    filter(!grepl("^[0-9]+ min$", Runtime))
  
  movtib %>%
    filter(!grepl("^[0-9,]+$", Gross))
  
  
  # Data Tansformation
  
    # Correcting Types
  #stars -> c()
  movtib <- movtib %>%
    rowwise() %>%
    mutate(Cast = list(c(Star1, Star2, Star3, Star4))) %>%
    ungroup()
  
  #gross -> int
  movtib <- mutate(movtib, Gross = as.numeric(gsub(",", "", Gross)))
  
  #runtime -> int
  movtib <- mutate(movtib, Runtime = as.integer(gsub("min", "", Runtime)))
  
  #released year -> int
  movtib$Released_Year <- as.integer(movtib$Released_Year)
  
  #certificate -> ordered factor
  movtib <- movtib %>%
    mutate(Certificate = case_match(
      Certificate,
      c("U", "G", "Passed", "Approved") ~ "APTA",
      c("PG", "GP", "TV-PG") ~ "+7",
      c("UA", "U/A", "PG-13") ~ "+12",
      c("A", "R") ~ "+18",
      .default = "Not Classified"
    ))
  movtib <- mutate( movtib, Certificate = factor(Certificate, c("APTA", "+7", "+12", "+18", "Not Classified"), ordered = T))
  
  #genres -> list of factor
  nivelesG <- movtib$Genre %>% strsplit(",") %>% unlist() %>% trimws() %>% unique()
  movtib <- mutate(movtib, Genre = lapply(Genre, function(x) {
    factor(trimws(strsplit(x, ",")[[1]]), levels = nivelesG)
  }))
  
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
  
}

inicializar()

#Para ver la info bien
View(movtib)

