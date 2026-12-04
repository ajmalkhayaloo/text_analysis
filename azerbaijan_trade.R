library(tidyverse)
library(rvest)
library(httr)
library(here)


urlexample <- paste("https://www.economy.gov.az/az/page/media/news?page=1")

title <- urlexample %>%
  read_html() %>%
  html_nodes(".news-section__item a.news-section__title") %>%
  html_text2()

title


link <- urlexample %>%
  read_html() %>%
  html_nodes(".news-section__item a.news-section__title") %>%
  html_attr("href") %>%
  xml2::url_absolute("https://economy.az/")

print(link)
date <- urlexample %>%
  read_html() %>%
  html_nodes(".news-section__item span") %>%
  html_text2()
date


az_motpage1 <- data.frame(cbind(date, link, title))

az_motpage1$date[1]


az_motpage1$link[9]
az_motpage1$link[9] %>% read_html() %>% html_element(".content-block__text") %>%
  html_text2()


az_motpage1 <- az_motpage1 %>%
  mutate(
    text = map_chr(
      link,
      ~ read_html(.x) %>%
        html_element(".content-block__text") %>%
        html_text2()
    )
  )

az_motpage1


# Step 1: Load Required Libraries
rm(list = ls())
library(RSelenium)
library(tidyverse)
library(rvest)
library(httr)
library(here)
library(purrr)

# Step 2: Initialize empty data frame
combined <- data.frame()
8*192+3
# Step 3: Loop through pages 1 to 193
for (i in 1:4) {
  cat("Scraping page:", i, "\n")
  
  url <- paste0("https://www.economy.gov.az/az/page/media/news?page=", i)
  
  title <- url %>%
    read_html() %>%
    html_nodes(".news-section__item a.news-section__title") %>%
    html_text2()
  
  link <- url %>%
    read_html() %>%
    html_nodes(".news-section__item a.news-section__title") %>%
    html_attr("href") %>%
    xml2::url_absolute("https://economy.az/")
  
  date <- url %>%
    read_html() %>%
    html_nodes(".news-section__item span") %>%
    html_text2()
  
  page_data <- data.frame(cbind(date, link, title))
  
  combined <- rbind(combined, page_data)
}

# Step 4: View the result
head(combined)

combined$link[2]

combined$link[2] %>% read_html() %>% html_nodes(".content-block__text") %>% html_text2()


az_mot <- combined


az_mot_mapped     <-  az_mot$link %>% map(read_html)

content <- az_mot_mapped   %>% 
  map(. %>%   html_nodes(".content-block__text") %>%   html_text()) 


text <- content %>% unlist() 

az_mot$text <- data.frame(text)



save(az_mot, file = here("corpora","executives","executives_notranslation","az_motnotranslation.RData"))