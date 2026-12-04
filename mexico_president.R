library(RSelenium)
library(tidyverse)
library(rvest)
library(httr)
library(here)

# Start Selenium ----

url <- "https://www.gob.mx/presidencia/es/archivo/prensa?idiom=es&order=DESC&page=1"

rD <-  rsDriver(port = 3248L, browser = "chrome", chromever = NULL, geckover = "latest", check = FALSE)
remDr <- rD$client


remDr$navigate(url)
# Extract the HTML content
web_content <- remDr$getPageSource()[[1]]

# Titles
title <- web_content %>%
  read_html() %>%
  html_nodes("article h2") %>%
  html_text2()

# Links
link <- web_content %>%
  read_html() %>%
  html_nodes("article a.small-link") %>%
  html_attr("href") %>%
  xml2::url_absolute("https://www.gob.mx/")

# Dates
date <- web_content %>%
  read_html() %>%
  html_nodes("article") %>%
  html_text2() %>%
  str_extract("\\d{2} de \\w+ de \\d{4}")

# Type
type <- web_content %>%
  read_html() %>%
  html_nodes("article") %>%
  html_text2() %>%
  str_extract("Comunicado|Boletín|Prensa|Nota")



# Load required libraries
library(RSelenium)
library(dplyr)
library(stringr)
library(rvest)

# Start RSelenium
rD <- rsDriver(browser = "firefox", port = 4571L, verbose = FALSE)
remDr <- rD$client

# Initialize an empty list to store data from all pages
all_articles <- list()

# Loop through pages 1 to 10
for (page in 1:10) {
  # Construct the URL for the current page
  url <- paste0("https://www.gob.mx/presidencia/es/archivo/prensa?idiom=es&order=DESC&page=", page)
  
  # Navigate to the URL
  remDr$navigate(url)
  
  # Extract the HTML content
  web_content <- remDr$getPageSource()[[1]]
  
  # Scrape and clean the data
  articles <- web_content %>%
    read_html() %>%
    html_nodes("article") %>%
    html_text() %>%
    str_squish() %>% # Remove extra whitespace
    as_tibble() %>% # Convert to tibble for better manipulation
    rename(raw_text = value) %>% # Rename column
    mutate(
      # Extract date
      date = str_extract(raw_text, "\\d{2} de \\w+ de \\d{4}"),
      # Extract and clean title
      title = raw_text %>%
        gsub(".*Comunicado\\n|\\n Continuar leyendo.*", "", .),
      # Set type explicitly as 'Comunicado'
      type = "Comunicado"
    ) %>%
    # Keep only relevant columns
    select(date, type, title)
  
  # Scrape links for the articles
  links <- web_content %>%
    read_html() %>%
    html_nodes("a.small-link") %>%
    html_attr("href") %>%
    xml2::url_absolute("https://www.gob.mx/") %>%
    .[-1]
  
  # Combine articles and links
  page_data <- cbind(articles, links = links)
  
  # Append the data for the current page to the list
  all_articles[[page]] <- page_data
  
  Sys.sleep(4)
}

# Combine all pages into a single data frame
mexico_hog_merged <- bind_rows(all_articles)

# View the resulting data
print(mexico_hog_merged)



mexico_hog_links       <-  mexico_hog_merged$links %>% map(read_html)



mexico_hog_merged$links[1] %>% read_html() %>% html_nodes("h2") %>% html_text() %>% .[1]


mexico_hog_merged$links[1] %>% read_html() %>% html_nodes("div.article-body") %>% html_text()

mexico_hog_links       <-  mexico_hog_merged$links %>% map(read_html)

mexico_hog_content <- mexico_hog_links  %>% 
  map(. %>%   html_nodes("div.article-body") %>%   html_text()) 



mexico_hog_topline <- mexico_hog_links  %>% 
  map(. %>%   html_nodes("h2") %>%   html_text()) 




mexico_hog_final <- cbind(mexico_hog_merged,unlist(mexico_hog_content))

colnames(mexico_hog_final) <- c("date","type","title","links","content")

mexico_hog_final_corpus <- quanteda::corpus(mexico_hog_final, text_field = "content")


save(mexico_hog_final_corpus, file = file.path(getwd(), "corpora", "mexico_hog_corpus.RData"))

# Stop RSelenium
remDr$close()
rD$server$stop()

