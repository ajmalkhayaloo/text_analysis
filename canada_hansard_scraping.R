
library(rvest)
library(xml2)
library(dplyr)
library(stringr)
library(readr)
library(purrr)


# #reading csv
# trump_full <- read.csv("us_trump_full.csv")
# summary(trump_full)
# print(trump_full[1,])
# --------------------------------------------------
# Canada - House of Commons Debates (Hansard)
# One row per speech: sitting, date, debate topic, speaker, party, text
#
# Every sitting day has its own page:
# https://www.ourcommons.ca/DocumentViewer/en/45-1/house/sitting-148/hansard
#   45-1 = 45th Parliament, 1st session
# --------------------------------------------------

parliament <- "45-1"

# --------------------------------------------------
# Let's investigate one sitting first
# --------------------------------------------------

url <- "https://www.ourcommons.ca/DocumentViewer/en/45-1/house/sitting-148/hansard"

page <- read_html(url)

# Title of the page holds the date
page %>%
  html_node("title") %>%
  html_text2()

# Every speech ("intervention") is in a box like this
page %>%
  html_nodes(".interventionBox") %>%
  length()

# Person speaking: "Name (Riding or Title, Party)"
page %>%
  html_nodes(".interventionBox .personSpeaking") %>%
  html_text2() %>%
  head(10)

# Topic of the debate (e.g. "Criminal Code", "Business of Supply")
page %>%
  html_nodes(".hansardH3") %>%
  html_text2() %>%
  head(10)

# Type of business (e.g. "[Oral Questions]", "[Government Orders]")
page %>%
  html_nodes(".hansardH5") %>%
  html_text2() %>%
  unique()

# Text of one speech
page %>%
  html_nodes(".interventionBox") %>%
  .[[3]] %>%
  html_nodes(".paratext") %>%
  html_text2()


# --------------------------------------------------
# Function that turns one sitting page into a data frame
# --------------------------------------------------

parse_sitting <- function(page, sitting) {

  boxes <- page %>% html_nodes(".interventionBox")

  if (length(boxes) == 0) return(NULL)

  # Date, e.g. "Debates (Hansard) No. 148 - October 8, 2026 (45-1) - ..."
  date <- page %>%
    html_node("title") %>%
    html_text2() %>%
    str_extract("[A-Z][a-z]+ \\d{1,2}, \\d{4}") %>%
    as.Date(format = "%B %d, %Y")

  speaker <- boxes %>%
    html_node(".personSpeaking") %>%
    html_text2() %>%
    str_remove(":\\s*$") %>%
    str_squish()

  # Debate topic = the heading right above the block of speeches
  topic <- boxes %>%
    map_chr(~ .x %>%
              html_node(xpath = "ancestor::div[@class='subjectofbusinesscontent'][1]/preceding-sibling::h3[@class='hansardH3'][1]") %>%
              html_text2())

  # Type of business = the closest "[...]" heading before the speech
  business <- boxes %>%
    map_chr(~ .x %>%
              html_node(xpath = "preceding::h3[@class='hansardH5'][1]") %>%
              html_text2()) %>%
    str_remove_all("\\[|\\]")

  # Remove the speaker name, navigation and "[Translation]" notes, keep only the speech
  xml_remove(html_nodes(boxes, ".personSpeaking, .ToC-Nav, .floorlanguage"))

  text <- boxes %>%
    map_chr(~ .x %>%
              html_nodes(".paratext") %>%
              html_text2() %>%
              str_squish() %>%
              .[nzchar(.)] %>%
              paste(collapse = "\n\n"))

  data.frame(
    sitting   = sitting,
    date      = date,
    speech_no = seq_along(boxes),
    business,
    topic,
    speaker,
    text
  )
}

parse_sitting(page, 148) %>% head() %>% View()


# ==================================================
# STAGE 1 + 2: SCRAPE ALL SPEECHES FROM ALL SITTINGS
# ==================================================

all_data <- list()

failed_sittings <- integer()

sittings <- 140:149   # set to 1:149 for the whole session

for (i in sittings) {

  url <- paste0("https://www.ourcommons.ca/DocumentViewer/en/", parliament,
                "/house/sitting-", i, "/hansard")

  cat("Scraping sitting:", i, "\n")

  # Try up to 5 times
  page <- NULL

  for (attempt in 1:5) {

    page <- tryCatch(
      read_html(url),
      error = function(e) NULL
    )

    if (!is.null(page)) break

    cat("Attempt", attempt, "failed\n")
    if (attempt < 5) Sys.sleep(2)
  }

  if (is.null(page)) {
    failed_sittings <- c(failed_sittings, i)
    next
  }

  result <- tryCatch(parse_sitting(page, i), error = function(e) NULL)

  if (is.null(result)) {
    cat("No speeches found for sitting:", i, "\n")
    failed_sittings <- c(failed_sittings, i)
    next
  }

  all_data[[as.character(i)]] <- result

  cat("Successfully scraped", nrow(result), "speeches\n")

  Sys.sleep(2)
}

ca_hansard <- bind_rows(all_data)


# --------------------------------------------------
# Clean speaker info: name, riding/role and party
# "Hon. Kevin Lamoureux (Parliamentary Secretary to ..., Lib.)"
# --------------------------------------------------

ca_hansard <- ca_hansard %>%
  mutate(
    name   = str_remove(speaker, "\\s*\\(.*\\)$") %>%
      str_remove("^(Hon\\.|Right Hon\\.|Mr\\.|Mrs\\.|Ms\\.)\\s+"),
    party  = str_match(speaker, ",\\s*([^,()]+)\\)$")[, 2],
    riding = str_match(speaker, "\\((.*),\\s*[^,()]+\\)$")[, 2],
    party  = recode(party,
                    "Lib." = "Liberal",
                    "CPC"  = "Conservative",
                    "BQ"   = "Bloc Québécois",
                    "NDP"  = "NDP",
                    "GP"   = "Green",
                    "Ind." = "Independent"),
    # The chair of the sitting (The Speaker, The Deputy Speaker, ...)
    party  = if_else(str_detect(speaker, "^The (Acting |Assistant )?(Deputy )?(Speaker|Chair)"),
                     "Chair", party),
    n_words = str_count(text, "\\S+")
  )

# When an MP speaks again in the same debate, Hansard often prints only
# the name ("Elizabeth May") -> take party and riding from their other speeches
speaker_info <- ca_hansard %>%
  filter(!is.na(riding)) %>%
  distinct(name, party_known = party, riding_known = riding) %>%
  distinct(name, .keep_all = TRUE)

ca_hansard <- ca_hansard %>%
  left_join(speaker_info, by = "name") %>%
  mutate(
    party  = coalesce(party, party_known),
    riding = coalesce(riding, riding_known)
  ) %>%
  select(sitting, date, speech_no, business, topic, speaker, name, party, riding, text, n_words)


# ==================================================
# STAGE 3: SAVE FINAL DATA
# ==================================================

# Save complete dataset (one row per speech)
write_csv(ca_hansard, "ca_hansard_full.csv")

# Save failed sittings
write_csv(
  data.frame(sitting = failed_sittings),
  "ca_hansard_failed_sittings.csv"
)

# Optional: turn it into a quanteda corpus for text analysis
# ca_corpus <- quanteda::corpus(ca_hansard %>% filter(!is.na(party)), text_field = "text")

# Final checks
nrow(ca_hansard)

n_distinct(ca_hansard$date)

count(ca_hansard, party, sort = TRUE)

count(ca_hansard, business, sort = TRUE)

View(ca_hansard)
