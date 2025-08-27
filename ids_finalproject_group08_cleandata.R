# Install required packages if not already installed
install.packages(c("readr", "dplyr", "stringr", "tm"))

# Load libraries
library(readr)
library(dplyr)
library(stringr)
library(tm)

file_path <- "C:/Users/USER/Downloads/gg.csv"

df <- read_csv(file_path, locale = locale(encoding = "ISO-8859-1"))

df$Description <- as.character(df$Description)

clean_text <- function(text) {
  if (is.na(text) || !is.character(text)) {
    return("")
  }
  text <- tolower(text)                          
  text <- removePunctuation(text)                  
  text <- removeNumbers(text)                     
  text <- stripWhitespace(text)                    
  text <- removeWords(text, stopwords("en"))       
  return(text)
}

df <- df %>%
  mutate(`clear description` = sapply(Description, clean_text))

head(df)

write_csv(df, "C:/Users/USER/Downloads/processed_gg.csv")