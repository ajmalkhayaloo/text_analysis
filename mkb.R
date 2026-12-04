# =====================================================================
# Paper 1 (type of BJP populism): scraping the corpus with R
# Sources: pmindia.gov.in, narendramodi.in, BJP / INC manifesto PDFs
# NOTE: CSS selectors marked "VERIFY" are best guesses. Websites change
# their HTML, so always run Step 1 first to confirm the nodes.
# =====================================================================

install.packages(c("rvest", "httr2", "polite", "xml2", "dplyr", "purrr", "stringr",
                   "lubridate", "readr", "pdftools", "quanteda", "chromote"))
library(rvest)      # read_html(), html_elements(), html_text2(), html_attr()
# library(polite)     # respects robots.txt and waits between requests
library(xml2)
library(dplyr); library(purrr); library(stringr); library(lubridate); library(readr)

dir.create("raw_html", showWarnings = FALSE)   # keep every page you download
dir.create("data", showWarnings = FALSE)
install.packages("installr")
library("installr")
updateR()

# ---------------------------------------------------------------------
# STEP 1. Helper functions: run this whole block first
# ---------------------------------------------------------------------
# Many Indian government sites return "HTTP error 403" to R's default request.
# Sending browser-like headers with httr2 usually solves this.
library(httr2)
ua <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/129.0 Safari/537.36"

get_page <- function(url) {
  request(url) |>
    req_user_agent(ua) |>
    req_headers(Accept = "text/html,application/xhtml+xml",
                `Accept-Language` = "en-US,en;q=0.9") |>
    req_retry(max_tries = 3) |>
    req_perform() |>
    resp_body_html()
}
# Still 403? The site checks for a real browser: use
#   pg <- read_html_live(url)        # rvest >= 1.0.4, opens Chrome in the background
# or the archived copy: read_html("https://web.archive.org/web/2024/<url>")

fetch <- function(url, delay = 3) {
  Sys.sleep(delay)                                   # be polite: one request every few seconds
  page <- tryCatch(get_page(url),
                   error = function(e) { message("Failed: ", url, " (", conditionMessage(e), ")"); NULL })
  if (!is.null(page)) {
    write_html(page, file.path("raw_html", paste0(digest_name(url), ".html")))
  }
  page
}
digest_name <- function(url) str_replace_all(str_remove(url, "^https?://"), "[^A-Za-z0-9]+", "_") |> str_sub(1, 150)
# Check robots.txt first:  polite::bow("https://www.pmindia.gov.in")

# ---------------------------------------------------------------------
# STEP 2. Find the nodes (do this by hand for every new website)
# ---------------------------------------------------------------------
# A web page is a tree of NODES. An ELEMENT is a node written as a tag:
#   <h3 class="title"><a href="https://...">PM's address ...</a></h3>
#   tag = h3, attribute class = "title", child element <a> with attribute href
# You select elements with CSS selectors:
#   "h3"            all <h3> elements
#   "h3 a"          <a> elements inside an <h3>
#   ".title"        any element with class="title"
#   "#content"      the element with id="content"
#   "div.entry p"   <p> inside <div class="entry">
#   "a[href*='news_updates']"  links whose href contains "news_updates"
# In the browser: right-click the title of a speech > Inspect. The
# highlighted HTML shows the tag and class. The SelectorGadget extension
# also gives you a selector by clicking.

url <- "https://www.pmindia.gov.in/en/tag/pmspeech/"
pg  <- get_page(url)

pg |> html_elements("h1, h2, h3") |> html_text2() |> head(20)   # which headings hold titles?
pg |> html_elements("h3 a") |> html_attr("href") |> head()         # links in the titles
pg |> html_elements("h3") |> xml_parent() |> html_attr("class") |> unique()  # class of the wrapper
# Open one speech page and find the container of the body text:
sp <- get_page("https://www.pmindia.gov.in/en/news_updates/pms-address-in-the-138th-episode-of-mann-ki-baat/")
sp |> html_elements("div") |> html_attr("class") |> table() |> sort(decreasing = TRUE) |> head(30)
sp |> html_elements("p") |> html_text2() |> head(10)
# Write down the selectors you found and put them into the functions below.

# ---------------------------------------------------------------------
# STEP 3. Collect speech links from listing pages (with pagination)
# ---------------------------------------------------------------------
get_links <- function(listing_url, pattern = "news_updates/") {
  page <- fetch(listing_url)
  if (is.null(page)) return(character(0))
  page |>
    html_elements("a") |>                    # robust: take all links ...
    html_attr("href") |>
    keep(~ !is.na(.x) && str_detect(.x, pattern)) |>   # ... and keep speech links only
    str_remove("\\?.*$") |>                  # drop ?tag_term=... so duplicates match
    unique()
}

# pmindia is built on WordPress, so older pages are usually at /page/2/, /page/3/ ...
# VERIFY in the browser. If "page/2" does not work, the list loads by JavaScript:
# use read_html_live() (Step 6).
crawl_listing <- function(base, max_pages = 5, pattern = "news_updates/") {
  all_links <- character(0)
  for (i in seq_len(max_pages)) {
    u <- if (i == 1) base else paste0(base, "page/", i, "/")
    new <- setdiff(get_links(u, pattern), all_links)
    message(i, ": ", length(new), " new links")
    if (length(new) == 0) break             # stop when a page brings nothing new
    all_links <- c(all_links, new)
  }
  all_links
}

# ---------------------------------------------------------------------
# STEP 4. Scrape one speech page: title, date, body
# ---------------------------------------------------------------------
first_nonempty <- function(page, selectors, min_chars = 1) {
  for (s in selectors) {
    x <- html_elements(page, s)
    if (length(x) > 0 && nchar(html_text2(x[[1]])) >= min_chars) return(x[[1]])
  }
  NULL
}

parse_date_any <- function(txt) {
  # pmindia uses "27 Sep, 2026" on speech pages and "Oct 15, 2026" on listings.
  # Hindi pages (/hi/) write dates differently: adapt the pattern after checking one page.
  m <- str_extract(txt, "\\b(\\d{1,2} [A-Z][a-z]{2},? \\d{4}|[A-Z][a-z]{2} \\d{1,2}, \\d{4})\\b")
  as_date(parse_date_time(m, orders = c("d b Y", "b d Y")))
}

get_speech <- function(url) {
  page <- fetch(url)
  if (is.null(page)) return(NULL)
  title_node <- first_nonempty(page, c("h1.entry-title", "h2.entry-title", "h1", "h2"))     # VERIFY
  body_node  <- first_nonempty(page, c(".entry-content", ".news-description", "article",    # VERIFY
                                       "#content", "main"), min_chars = 300)
  if (is.null(body_node)) return(NULL)                 # selector did not match: check Step 1
  xml_remove(html_elements(body_node, "blockquote, script, iframe, style"))  # drop embedded tweets/videos
  paras <- body_node |> html_elements("p") |> html_text2() |> str_squish()
  paras <- paras[nchar(paras) > 0]
  tibble(
    url      = url,
    title    = if (is.null(title_node)) NA else html_text2(title_node),
    date     = parse_date_any(html_text2(page)),
    n_paras  = length(paras),
    text     = paste(paras, collapse = "\n\n"),   # paragraphs kept: they are your unit of analysis
    retrieved = Sys.Date()
  )
}

# ---------------------------------------------------------------------
# STEP 5. Run it for Paper 1
# ---------------------------------------------------------------------
# Campaign windows: six weeks before the first polling day
windows <- tibble(
  election = c(2014, 2019, 2024),
  poll_start = as_date(c("2014-04-07", "2019-04-11", "2024-04-19")),
  poll_end   = as_date(c("2014-05-12", "2019-05-19", "2024-06-01"))
) |> mutate(window_start = poll_start - weeks(6))

# (a) Mann Ki Baat (pmindia; from Oct 2014)
mkb_links <- crawl_listing("https://www.pmindia.gov.in/en/mann-ki-baat/", pattern = "mann-ki-baat")
mkb <- map_dfr(mkb_links, get_speech) |> mutate(source = "pmindia", type = "mann_ki_baat", lang = "en")
write_csv(mkb, "data/mann_ki_baat_en.csv")

# (b) PM speeches (pmindia: government speeches only, from 26 May 2014)
pm_links <- crawl_listing("https://www.pmindia.gov.in/en/tag/pmspeech/")
pm <- map_dfr(pm_links, get_speech) |> mutate(source = "pmindia", type = "pm_speech", lang = "en")
write_csv(pm, "data/pm_speeches_en.csv")

# (c) Election rally speeches: these are PARTY events and mostly are NOT on pmindia.
#     Use narendramodi.in (speeches section; Hindi at /hi/). The 2014 rallies took
#     place before Modi became PM, so they exist only there. Inspect its listing
#     with Step 1 first: VERIFY the link pattern (e.g. "/speech/" or "/news/").
#     If read_html() returns an empty list, the site loads with JavaScript -> Step 6.
# nm_links <- crawl_listing("https://www.narendramodi.in/speech/searchspeech", pattern = "narendramodi.in/.+-\\d+$")
# rallies <- map_dfr(nm_links, get_speech) |>
#   filter(str_detect(title, regex("rally|public meeting|jansabha|sankalp", ignore_case = TRUE)))

# Keep only texts in a campaign window
in_window <- function(df) {
  df |> cross_join(windows) |>
    filter(date >= window_start, date <= poll_end) |>
    select(-poll_start, -poll_end, -window_start)
}

# ---------------------------------------------------------------------
# STEP 6. Pages that load with JavaScript (rvest >= 1.0.4, needs Chrome)
# ---------------------------------------------------------------------
# live <- read_html_live("https://www.narendramodi.in/speech/searchspeech")
# live$scroll_by(top = 5000)        # load more results ("infinite scroll")
# live$click(".load-more")          # or click a "View more" button  (VERIFY selector)
# links <- live |> html_elements("a") |> html_attr("href")

# ---------------------------------------------------------------------
# STEP 7. Manifestos (PDF): download by hand, then extract text
# ---------------------------------------------------------------------
library(pdftools)
# Save the files as manifestos/BJP_2014_en.pdf, BJP_2019_en.pdf, BJP_2024_en.pdf,
# INC_2014_en.pdf, INC_2019_en.pdf, INC_2024_en.pdf (bjp.org, inc.in; or the
# Manifesto Project / archive.org if a link has disappeared).
read_manifesto <- function(f) {
  pages <- pdf_text(f)                                  # one string per page
  tibble(file = basename(f), page = seq_along(pages), text = pages) |>
    mutate(party = str_extract(file, "^[A-Z]+"),
           year  = as.integer(str_extract(file, "\\d{4}")),
           lang  = str_extract(file, "(?<=_)[a-z]{2}(?=\\.pdf)"))
}
manifestos <- map_dfr(list.files("manifestos", "\\.pdf$", full.names = TRUE), read_manifesto)
# Hindi PDFs often give garbled text with pdf_text() because of font encoding.
# Then use OCR:  tesseract::ocr(pdftools::pdf_convert(f, dpi = 300), engine = tesseract("hin"))
write_csv(manifestos, "data/manifestos_pages.csv")

# ---------------------------------------------------------------------
# STEP 8. Build the corpus for coding / quanteda
# ---------------------------------------------------------------------
library(quanteda)
speeches <- bind_rows(mkb, pm) |> mutate(doc_id = paste0(type, "_", row_number()))
corp <- corpus(speeches, text_field = "text", docid_field = "doc_id")
corp_par <- corpus_reshape(corp, to = "paragraphs")    # paragraph = unit of analysis for speeches
summary(corp_par, n = 5)
# For MAXQDA: export each speech as a .txt file
# walk2(speeches$doc_id, speeches$text, ~ write_lines(.y, file.path("data/txt", paste0(.x, ".txt"))))

# Retrieval log for your methods section (Chapter 4: retrieval bias)
log <- tibble(source = c("pmindia Mann Ki Baat", "pmindia PM speeches"),
              n_links = c(length(mkb_links), length(pm_links)),
              n_scraped = c(nrow(mkb), nrow(pm)),
              date_retrieved = Sys.Date())
write_csv(log, "data/retrieval_log.csv")

