
library(rvest)
library(dplyr)
library(stringr)
library(readr)
library(purrr)

# --------------------------------------------------
# Let's investigate the first page first
# --------------------------------------------------

url <- "https://www.whitehouse.gov/news/page/1/"

# I usually first check only then put to an object

#################################################################
#this section prints heading 2 from the news website White-house###
#################################################################

url %>%
  read_html() %>%
  html_nodes("main li h2 a") %>%
  html_text()

url %>%
  read_html() %>%
  html_nodes("h2 a") %>%
  html_attr("href")

url %>%
  read_html() %>%
  html_nodes("time") %>%
  html_text2()

url %>%
  read_html() %>%
  html_nodes(".taxonomy-category.wp-block-post-terms") %>%
  html_text2()


# --------------------------------------------------
# Save titles
# --------------------------------------------------

title <- url %>%
  read_html() %>%
  html_nodes("main li h2 a") %>%
  html_text2()

# Save links
links <- url %>%
  read_html() %>%
  html_nodes("main li h2 a") %>%
  html_attr("href")

# Save dates
date <- url %>%
  read_html() %>%
  html_nodes("main li time") %>%
  html_text2()

# Save types
type <- url %>%
  read_html() %>%
  html_nodes(".taxonomy-category.wp-block-post-terms") %>%
  html_text2()

# Combine into a dataframe
us_trump <- data.frame(title, links, type, date)

View(us_trump)


# --------------------------------------------------
# Investigate full texts
# --------------------------------------------------

url_text <- "https://www.whitehouse.gov/releases/2026/10/katie-zacharia-delivers-powerful-inaugural-briefing-as-37th-white-house-press-secretary/"

url_text %>%
  read_html() %>%
  html_nodes("main p") %>%
  html_text2()

text <- url_text %>%
  read_html() %>%
  html_nodes("main p, main ul li") %>%
  html_text2() %>%
  paste(collapse = "\n\n")

text


# Extract texts for the first page
us_trump$text <- us_trump$links %>%
  map_chr(~ read_html(.x) %>%
            html_nodes("main p, main ul li") %>%
            html_text2() %>%
            paste(collapse = "\n\n"))


# ==================================================
# STAGE 1: SCRAPE METADATA FROM ALL 215 PAGES
# ==================================================

# Empty list to store results
all_data <- list()

failed_pages <- integer()

for (i in 1:2) {
  
  url <- paste0("https://www.whitehouse.gov/news/page/", i, "/")
  
  cat("Scraping page:", i, "\n")
  
  # Try up to 5 times
  page <- NULL
  
  for (attempt in 1:5) {
    
    page <- tryCatch(
      read_html(url),
      error = function(e) NULL
    )
    
    if (!is.null(page)) break
    
    cat("Attempt", attempt, "failed\n")
    if (attempt < 5) Sys.sleep(1)
  }
  
  if (is.null(page)) {
    failed_pages <- c(failed_pages, i)
    next
  }
  
  # Your original code
  
  title <- page %>%
    html_nodes("main li h2 a") %>%
    html_text2()
  
  links <- page %>%
    html_nodes("main li h2 a") %>%
    html_attr("href")
  
  date <- page %>%
    html_nodes("main li time") %>%
    html_text2()
  
  type <- page %>%
    html_nodes(".taxonomy-category.wp-block-post-terms") %>%
    html_text2()
  
  # Combine
  if (length(title) > 0 &&
      length(title) == length(links) &&
      length(title) == length(date) &&
      length(title) == length(type)) {
    
    all_data[[i]] <- data.frame(title, links, type, date)
    
    cat("Successfully scraped", length(title), "articles\n")
    
  } else {
    
    cat("Skipping page with mismatched columns:", i, "\n")
    cat("Titles:", length(title),
        "Links:", length(links),
        "Dates:", length(date),
        "Types:", length(type), "\n")
    
    failed_pages <- c(failed_pages, i)
  }
  
  Sys.sleep(1)
}

# Combine everything
us_trump <- bind_rows(all_data) %>%
  distinct(links, .keep_all = TRUE)

# Save metadata
write_csv(us_trump, "us_trump_metadata.csv")

# Save failed pages
write_csv(
  data.frame(page = failed_pages),
  "us_trump_failed_pages.csv"
)

# Check results
nrow(us_trump)
View(us_trump)


# ==================================================
# STAGE 2: SCRAPE FULL TEXTS FOR ALL ARTICLES
# ==================================================

# Function with 5 retry attempts
get_text <- function(url_text) {
  
  for (attempt in 1:5) {
    
    text <- tryCatch({
      
      url_text %>%
        read_html() %>%
        html_nodes("main p, main ul li") %>%
        html_text2() %>%
        paste(collapse = "\n\n")
      
    }, error = function(e) NA_character_)
    
    # Stop retrying if text was successfully extracted
    if (!is.na(text) && nzchar(text)) {
      return(text)
    }
    
    cat("Failed attempt", attempt, "for:", url_text, "\n")
    
    if (attempt < 5) Sys.sleep(1)
  }
  
  # Return NA after 5 failed attempts
  return(NA_character_)
}


# Map through all links and save directly as $text

us_trump$text <- us_trump$links %>%
  map_chr(function(x) {
    
    cat("Scraping text:", x, "\n")
    
    result <- get_text(x)
    
    Sys.sleep(1)
    
    return(result)
  })


# ==================================================
# STAGE 3: SAVE FINAL DATA
# ==================================================

# Save complete dataset
write_csv(us_trump, "us_trump_full.csv")

# Save articles with failed text extraction
failed_texts <- us_trump %>%
  filter(is.na(text))

write_csv(
  failed_texts,
  "us_trump_failed_texts.csv"
)

# Final checks
nrow(us_trump)

sum(!is.na(us_trump$text))

sum(is.na(us_trump$text))

View(us_trump)
