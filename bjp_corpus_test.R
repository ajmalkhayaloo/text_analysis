# =====================================================================
# Paper 1 (type of BJP populism): PILOT CORPUS, DICTIONARY AND TOPIC MODEL
#
# What this script does, in 8 parts:
#   Part 1  Settings: which websites, how many documents per category
#   Part 2  Helper functions (download pages and PDFs politely)
#   Part 3  Scrape the first 5-10 documents of each of the 6 categories
#   Part 4  Clean the texts and split them into paragraphs
#   Part 5  First look: size of the corpus per category
#   Part 6  Starter populism dictionary + keyword-in-context for checking
#   Part 7  Find new candidate words and phrases (keyness, collocations)
#   Part 8  Topic models: LDA, seeded LDA and (optional) STM
#
# The 6 categories (see Paper1_text_categories.docx):
#   MKB = Mann Ki Baat, MANIF = manifesto, MORCHA = morcha material,
#   MAG = e-magazine The Nationalist, KS = Kamal Sandesh,
#   SPEECH = speeches of national leaders
#
# HOW TO RUN: open this file in RStudio and run it part by part
# (select the lines and press Ctrl+Enter). Do not run everything at once
# the first time: check the output of Part 3 before going on.
#
# IMPORTANT: this is a PILOT. Website addresses and link patterns marked
# "VERIFY" are best guesses and must be checked in your browser. The pilot
# texts are your DEVELOPMENT material: later, do not use the same texts to
# validate the dictionary.
# =====================================================================


# =====================================================================
# PART 0. Packages (run this block at the start of EVERY R session)
# =====================================================================
# The first time, missing packages are installed (this can take a few
# minutes). After that they are only loaded.
pkgs <- c("rvest", "httr2", "xml2", "dplyr", "purrr", "stringr", "tidyr",
          "lubridate", "readr", "tibble", "pdftools", "ggplot2",
          "quanteda", "quanteda.textstats", "seededlda")
missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing) > 0) install.packages(missing, type = "binary")
invisible(lapply(pkgs, library, character.only = TRUE))
# Optional (only if you switch them on below):
#   install.packages("stm")       for Part 8C
#   install.packages("chromote")  for websites that need a real browser

# Folders. Everything this script creates goes into the folder "pilot"
# inside your working directory. Check your working directory with getwd();
# change it with Session > Set Working Directory in RStudio.
DIR_RAW   <- "pilot/raw"          # every downloaded page / PDF (a copy for your records)
DIR_LOCAL <- "pilot/local_files"  # files you downloaded BY HAND (see Part 3)
DIR_DATA  <- "pilot/data"         # tables (corpus, paragraphs)
DIR_OUT   <- "pilot/output"       # results (dictionary, topics, plots)
for (d in c(DIR_RAW, DIR_LOCAL, DIR_DATA, DIR_OUT)) dir.create(d, recursive = TRUE, showWarnings = FALSE)


# =====================================================================
# PART 1. Settings: the ONLY part you normally need to change
# =====================================================================
N_DOCS            <- 10    # documents per category for the pilot (5 to 10)
MAX_LISTING_PAGES <- 3     # how many listing pages to look through per source
DELAY_SECONDS     <- 3     # wait between two downloads (be polite to the servers)
PDF_MAX_PAGES     <- 40    # read only the first 40 pages of each PDF in the pilot (faster);
# set to Inf for the full texts later

# One row per category. Columns:
#   listing_url : the page that LISTS the texts (an archive or overview page)
#   link_pattern: a piece of text that appears in the links to single texts
#                 (a "regular expression"; "|" means OR, "\\.pdf$" = ends with .pdf)
#   page_style  : how the site numbers its listing pages
#                 "wordpress" = .../page/2/   "drupal" = ...?page=1   "none" = only one page
#                 "dspace" = ...?offset=20 (library.bjp.org)
#                 "self" = listing_url IS the document (e.g. a page with an embedded PDF);
#                          several such pages can be given, separated by " | "
#   live        : TRUE if the page only loads in a real browser (needs chromote)
#
# VERIFY every row: open listing_url in your browser, right-click a text
# title > "Copy link", and check that link_pattern appears in that link.
# Use show_links() in Part 3 to see all links R finds on a page.
sources <- tibble::tribble(
  ~category, ~listing_url,                                      ~link_pattern,                         ~page_style,  ~live,
  "MKB",     "https://www.pmindia.gov.in/en/mann-ki-baat/",      "news_updates/.*mann-ki-baat",         "wordpress",  FALSE,
  # Manifesto: the page itself is the document; the script finds the embedded PDF.
  # Add the 2019 and 2014 manifesto pages with " | " in between, e.g.
  # "https://www.bjp.org/bjp-manifesto-2024 | https://www.bjp.org/<2019 page>"
  "MANIF",   "https://www.bjp.org/bjp-manifesto-2024",           "",                                    "self",       FALSE,
  # Kisan Morcha website (VERIFY the pattern with show_links(), see Part 3a)
  "MORCHA",  "https://kisanmorcha.bjp.org/",                     "kisanmorcha\\.bjp\\.org/[^/?#]+/[^/?#]+", "wordpress",  FALSE,  # VERIFY
  # The Nationalist in the BJP Central Library (DSpace): item pages with 4+ digit numbers;
  # the script follows each item page to its PDF
  "MAG",     "https://library.bjp.org/jspui/handle/123456789/990", "jspui/handle/123456789/\\d{4,}$",     "dspace",     FALSE,
  "KS",      "https://www.kamalsandesh.org/",                    "kamalsandesh\\.org/.+",               "wordpress",  FALSE,  # VERIFY
  "SPEECH",  "https://www.bjp.org/speeches",                     "speech(es)?/.+",                      "drupal",     FALSE   # VERIFY
)

# Words that mark website clutter or translation notes. A paragraph that
# STARTS with one of these (and is short) is removed in Part 4.
BOILERPLATE <- regex(paste0(
  "^(share|tweet|print|e-?mail|read more|also read|follow us|download|click here|",
  "subscribe|copyright|all rights reserved|tags?:|related|photo:|image:|",
  "disclaimer|this is (an )?approximate translation|translation of|",
  "original (speech|text) (was )?(delivered )?in hindi)"), ignore_case = TRUE)

# Recurring formulas (greetings and slogans). These paragraphs are kept but
# FLAGGED, so you can test whether they change your results.
FORMULAS <- regex(paste0(
  "my dear (country ?men|countrymen|fellow citizens|family members)|",
  "mere pyare deshvasiyon|namaskar|bharat mata ki jai|vande mataram|",
  "thank you( very much)?[.!]?$|jai hind"), ignore_case = TRUE)


# =====================================================================
# PART 2. Helper functions: run this whole block once
# =====================================================================
# Many Indian government sites block R's default request ("HTTP 403").
# Sending browser-like headers usually solves this.
UA <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/129.0 Safari/537.36"

# Turn a web address into a safe file name, e.g. "www_bjp_org_speeches"
safe_name <- function(url) {
  url |> str_remove("^https?://") |> str_replace_all("[^A-Za-z0-9]+", "_") |> str_sub(1, 150)
}

is_pdf <- function(url) str_detect(url, regex("\\.pdf($|\\?)", ignore_case = TRUE))

# Download ONE web page. If we downloaded it before, read the saved copy
# instead (so you can re-run the script without downloading everything again).
fetch_html <- function(url, live = FALSE) {
  file <- file.path(DIR_RAW, paste0(safe_name(url), ".html"))
  if (file.exists(file)) return(read_html(file))
  Sys.sleep(DELAY_SECONDS)
  page <- tryCatch({
    if (live) {
      # Opens Chrome in the background (needs: install.packages("chromote"))
      lp <- read_html_live(url)
      Sys.sleep(5)                                  # give the page time to load
      read_html(as.character(html_element(lp, "html")))
    } else {
      request(url) |>
        req_user_agent(UA) |>
        req_headers(Accept = "text/html,application/xhtml+xml",
                    `Accept-Language` = "en-US,en;q=0.9") |>
        req_timeout(30) |>                          # give up after 30 seconds
        req_retry(max_tries = 2) |>
        req_perform() |>
        resp_body_html()
    }
  }, error = function(e) {
    message("  ! could not download ", url, "\n    (", conditionMessage(e), ")")
    NULL
  })
  if (!is.null(page)) write_html(page, file)
  page
}

# Download ONE PDF file (saved in pilot/raw). Returns the local file name.
fetch_pdf <- function(url) {
  file <- file.path(DIR_RAW, paste0(safe_name(str_remove(url, "\\.pdf$")), ".pdf"))
  if (file.exists(file)) return(file)
  Sys.sleep(DELAY_SECONDS)
  ok <- tryCatch({
    request(url) |> req_user_agent(UA) |> req_timeout(120) |> req_retry(max_tries = 2) |> req_perform(path = file)
    TRUE
  }, error = function(e) {
    message("  ! could not download ", url, "\n    (", conditionMessage(e), ")")
    FALSE
  })
  if (ok) file else NULL
}

# Look at all links on a page: USE THIS TO FIND THE RIGHT link_pattern.
# Example: show_links("https://www.bjp.org/speeches")
show_links <- function(url, live = FALSE) {
  page <- fetch_html(url, live)
  if (is.null(page)) return(invisible(NULL))
  a <- html_elements(page, "a")
  out <- tibble(text = str_squish(html_text2(a)), href = html_attr(a, "href")) |>
    filter(!is.na(href), href != "", !str_detect(href, "^(#|javascript|mailto)")) |>
    mutate(href = url_absolute(href, url)) |>
    distinct(href, .keep_all = TRUE)
  print(out, n = 100)
  invisible(out)
}

# The address of listing page number i
listing_page_url <- function(base, i, style) {
  if (i == 1 || style == "none") return(base)
  if (style == "wordpress") return(paste0(str_remove(base, "/$"), "/page/", i, "/"))
  if (style == "dspace") {
    sep <- if (str_detect(base, "\\?")) "&" else "?"
    return(paste0(base, sep, "offset=", (i - 1) * 20))   # DSpace shows 20 items per page
  }
  if (style == "drupal") {
    sep <- if (str_detect(base, "\\?")) "&" else "?"
    return(paste0(base, sep, "page=", i - 1))        # Drupal counts from 0
  }
  base
}

# All links on one listing page that match the pattern
links_on_page <- function(page_url, pattern, live = FALSE) {
  page <- fetch_html(page_url, live)
  if (is.null(page)) return(character(0))
  href <- page |> html_elements("a") |> html_attr("href")
  href <- href[!is.na(href) & href != "" & !str_detect(href, "^(#|javascript|mailto)")]
  href <- url_absolute(href, page_url)               # make relative links complete
  href <- str_remove(href, "#.*$")
  href <- href[str_detect(href, regex(pattern, ignore_case = TRUE))]
  href <- href[!str_detect(href, "/page/\\d+/?$|[?&]page=\\d+")]   # not other listing pages
  setdiff(unique(href), page_url)
}

# Collect up to n document links for one category (looks through several listing pages)
collect_links <- function(src, n = N_DOCS) {
  if (src$page_style == "self") {                    # the listing page IS the document
    return(head(str_trim(str_split(src$listing_url, "\\|")[[1]]), n))
  }
  found <- character(0)
  n_pages <- if (src$page_style == "none") 1 else MAX_LISTING_PAGES
  for (i in seq_len(n_pages)) {
    u <- listing_page_url(src$listing_url, i, src$page_style)
    new <- setdiff(links_on_page(u, src$link_pattern, src$live), found)
    message("  listing page ", i, ": ", length(new), " new links")
    found <- c(found, new)
    if (length(found) >= n || length(new) == 0) break
  }
  head(found, n)
}

# Find the first element that matches one of several CSS selectors
first_nonempty <- function(page, selectors, min_chars = 1) {
  for (s in selectors) {
    x <- html_elements(page, s)
    for (node in x) if (nchar(html_text2(node)) >= min_chars) return(node)
  }
  NULL
}

# Find a date like "27 Sep, 2026", "Oct 15, 2026", "15 October 2026" or "2026-10-15"
parse_date_any <- function(txt) {
  if (length(txt) == 0 || is.na(txt)) return(as.Date(NA))
  iso <- str_extract(txt, "\\d{4}-\\d{2}-\\d{2}")
  if (!is.na(iso)) return(as_date(iso))
  m <- str_extract(txt, "\\b(\\d{1,2} [A-Z][a-z]{2,8},? \\d{4}|[A-Z][a-z]{2,8} \\d{1,2},? \\d{4})\\b")
  suppressWarnings(as_date(parse_date_time(m, orders = c("d b Y", "b d Y"))))
}

# Possible containers of the main text on a page (VERIFY: see Part 3, step 3a)
BODY_SELECTORS <- c(".entry-content", ".news-description", ".field--name-body",
                    ".node__content", ".article-content", ".post-content",
                    "article", "#content", "main")

# Read title, date and paragraphs from a downloaded web page
parse_html_page <- function(page, url) {
  # title: the main heading, otherwise the hidden page title
  title <- first_nonempty(page, "h1")
  title <- if (!is.null(title)) str_squish(html_text2(title)) else
    html_attr(html_element(page, "meta[property='og:title']"), "content")
  if (is.na(title)) title <- str_squish(html_text2(html_element(page, "title")))
  
  # date: first from hidden page information, otherwise from the visible text
  meta_date <- html_attr(html_element(page, "meta[property='article:published_time']"), "content")
  time_date <- html_attr(html_element(page, "time[datetime]"), "datetime")
  date <- parse_date_any(meta_date)
  if (is.na(date)) date <- parse_date_any(time_date)
  if (is.na(date)) date <- parse_date_any(html_text2(page))
  
  body <- first_nonempty(page, BODY_SELECTORS, min_chars = 300)
  if (is.null(body)) body <- html_element(page, "body")
  # remove menus, scripts, embedded tweets/videos and forms
  xml_remove(html_elements(body, "script, style, nav, header, footer, aside, form, iframe, blockquote, noscript"))
  
  paras <- body |> html_elements("p") |> html_text2() |> str_squish()
  if (sum(nchar(paras)) < 300) {                       # few <p> tags: use the line breaks instead
    paras <- str_split(html_text2(body), "\\n+")[[1]] |> str_squish()
  }
  paras <- paras[nchar(paras) > 0]
  tibble(url = url, title = title, date = date, format = "html",
         text_raw = paste(paras, collapse = "\n\n"))      # paragraphs kept (blank line between)
}

# Read a PDF into paragraphs (a blank line or a bullet point starts a new paragraph)
parse_pdf_file <- function(file, url = file) {
  pages <- tryCatch(pdf_text(file), error = function(e) {
    message("  ! could not read PDF ", file); character(0) })
  if (length(pages) == 0) return(NULL)
  pages <- head(pages, PDF_MAX_PAGES)
  paras <- unlist(str_split(pages, "\\n\\s*\\n|\\n(?=\\s*[\u2022\u25cf\u25aa\u25a0\u25c6\u2713\u27a2-]\\s)"))
  paras <- str_squish(paras)                          # joins the lines inside a paragraph
  paras <- paras[nchar(paras) > 0]
  tibble(url = url, title = basename(file), date = as.Date(NA), format = "pdf",
         text_raw = paste(paras, collapse = "\n\n"))
}

# Find a PDF that belongs to a web page: the PDF link of a library record
# (DSpace "citation_pdf_url"), or a PDF embedded in an iframe/embed/object,
# including PDF viewers with "?file=...pdf". Returns NA if there is none.
find_pdf_in_page <- function(page, url, pdf_links = FALSE) {
  cand <- c(
    html_attr(html_elements(page, "meta[name='citation_pdf_url']"), "content"),
    html_attr(html_elements(page, "iframe, embed"), "src"),
    html_attr(html_elements(page, "object"), "data"),
    # ordinary download links only for "self" pages (e.g. the manifesto page),
    # because normal articles often have unrelated PDFs in the sidebar
    if (pdf_links) html_attr(html_elements(page, "a"), "href") else character(0)
  )
  cand <- cand[!is.na(cand) & cand != ""]
  viewer <- str_match(cand, "[?&]file=([^&]+)")[, 2]   # e.g. viewer.html?file=...pdf
  cand <- ifelse(is.na(viewer), cand,
                 vapply(viewer, function(v) if (is.na(v)) NA_character_ else utils::URLdecode(v), ""))
  cand <- cand[is_pdf(cand)]
  if (length(cand) == 0) return(NA_character_)
  url_absolute(cand[1], url)
}

# Scrape ONE document (web page or PDF)
scrape_doc <- function(url, live = FALSE, pdf_links = FALSE) {
  message("  ", url)
  if (is_pdf(url)) {
    f <- fetch_pdf(url)
    if (is.null(f)) return(NULL)
    return(parse_pdf_file(f, url))
  }
  page <- fetch_html(url, live)
  if (is.null(page)) return(NULL)
  pdf_url <- find_pdf_in_page(page, url, pdf_links)             # page with an embedded / attached PDF?
  if (!is.na(pdf_url)) {
    message("    -> PDF found: ", pdf_url)
    f <- fetch_pdf(pdf_url)
    if (is.null(f)) return(NULL)
    doc <- parse_pdf_file(f, url)
    h1 <- first_nonempty(page, "h1")
    if (!is.null(doc) && !is.null(h1)) doc$title <- str_squish(html_text2(h1))
    return(doc)
  }
  parse_html_page(page, url)
}

# Read files you saved BY HAND into pilot/local_files/<CATEGORY>/
# (.pdf, .html/.htm or .txt). Useful when a website blocks R.
read_local_files <- function(category) {
  folder <- file.path(DIR_LOCAL, category)
  files <- list.files(folder, pattern = "\\.(pdf|html?|txt)$", full.names = TRUE, ignore.case = TRUE)
  map_dfr(files, function(f) {
    if (str_detect(f, regex("\\.pdf$", ignore_case = TRUE))) return(parse_pdf_file(f))
    if (str_detect(f, regex("\\.txt$", ignore_case = TRUE))) {
      txt <- read_file(f)
      return(tibble(url = f, title = basename(f), date = as.Date(NA), format = "txt",
                    text_raw = str_replace_all(txt, "\\r\\n", "\n")))
    }
    parse_html_page(read_html(f), f)
  })
}


# =====================================================================
# PART 3. Scrape the pilot corpus
# =====================================================================
# 3a. CHECK EACH WEBSITE FIRST (do this by hand, one category at a time)
#   show_links("https://www.pmindia.gov.in/en/mann-ki-baat/")
#   -> look at the "href" column: which links lead to single texts?
#   -> copy a part that all of them share into link_pattern (Part 1).
# If show_links() prints "could not download": the site blocks R. Then
#   (1) try live = TRUE for that row (needs chromote and Chrome), or
#   (2) put the links by hand into pilot/manual_links.csv (see 3b), or
#   (3) save the files by hand into pilot/local_files/<CATEGORY>/.
# If a text page gives an empty or wrong text, open it in the browser,
# right-click the text > Inspect, and add the class of the container to
# BODY_SELECTORS (Part 2), e.g. ".speech-body".
#
# 3b. OPTIONAL: links by hand. Make a file pilot/manual_links.csv with two
# columns, "category" and "url" (one row per document). For a category that
# appears in this file, the script uses your links instead of the listing page.
# Example of how to make the file in R (run once, with your own links):
#   my_links <- tibble::tribble(
#     ~category, ~url,
#     "MANIF",   "https://www.bjp.org/files/....pdf",
#     "SPEECH",  "https://www.bjp.org/speeches/....",
#     "SPEECH",  "https://www.bjp.org/speeches/...."
#   )
#   write_csv(my_links, "pilot/manual_links.csv")
manual_file <- "pilot/manual_links.csv"
if (file.exists(manual_file)) {
  manual <- read_csv(manual_file, show_col_types = FALSE)   # your hand-made list of links
} else {
  manual <- tibble(category = character(), url = character())  # no file: an empty list, so
}                                                              # the script uses the listing pages

# 3c. Run the scraper (takes a few minutes because of the polite delay)
all_docs <- list()
retrieval_log <- list()
for (i in seq_len(nrow(sources))) {
  src <- sources[i, ]
  message("\n=== ", src$category, " ===")
  # tryCatch: if one category fails, the loop goes on with the next one
  links <- manual$url[manual$category == src$category]
  if (length(links) == 0) links <- tryCatch(collect_links(src), error = function(e) {
    message("  ! problem with the listing page: ", conditionMessage(e)); character(0) })
  links <- head(links, N_DOCS)
  web  <- tryCatch(map_dfr(links, ~ scrape_doc(.x, src$live, pdf_links = src$page_style == "self")), error = function(e) {
    message("  ! problem while scraping: ", conditionMessage(e)); tibble() })
  hand <- tryCatch(read_local_files(src$category), error = function(e) {   # files you saved by hand
    message("  ! problem with local files: ", conditionMessage(e)); tibble() })
  docs_cat <- bind_rows(web, hand) |> head(N_DOCS) |> mutate(category = src$category)
  message("  -> ", nrow(docs_cat), " documents for ", src$category)
  all_docs[[src$category]] <- docs_cat
  retrieval_log[[src$category]] <- tibble(category = src$category, listing_url = src$listing_url,
                                          n_links = length(links), n_local_files = nrow(hand),
                                          n_docs = nrow(docs_cat), retrieved = Sys.Date())
}
retrieval_log <- bind_rows(retrieval_log)
print(retrieval_log)          # categories with n_docs = 0 need fixing (see 3a)
write_csv(retrieval_log, file.path(DIR_DATA, "pilot_retrieval_log.csv"))
docs <- bind_rows(all_docs)
if (nrow(docs) == 0 || !"text_raw" %in% names(docs)) {
  # Nothing was scraped: do NOT run the next parts yet. Look at the messages
  # above ("could not download ...") and fix the websites (Part 3a).
  message("No documents were scraped yet. Fix the sources (Part 3a) before going on.")
}

# Give every document an id: MKB_001, MKB_002, ...
docs <- docs |>
  filter(!is.na(text_raw), nchar(text_raw) > 0) |>
  group_by(category) |>
  mutate(doc_id = sprintf("%s_%03d", category, row_number())) |>
  ungroup()


# =====================================================================
# PART 4. Clean the texts and split them into paragraphs
# =====================================================================
# Language: share of Devanagari (Hindi) letters among all letters
devanagari_share <- function(x) {
  str_count(x, "\\p{Devanagari}") / pmax(str_count(x, "\\p{L}"), 1)
}
docs <- docs |>
  mutate(text_raw = stringi::stri_trans_nfc(text_raw),       # normalise Unicode (Hindi letters)
         language = if_else(devanagari_share(text_raw) > 0.3, "hi", "en"))

# Remove exact duplicates (same text start), e.g. the same speech twice
docs <- docs |> distinct(str_sub(text_raw, 1, 200), .keep_all = TRUE) |>
  select(doc_id, category, language, title, date, url, format, text_raw)

# One row per paragraph. The raw text stays untouched in docs$text_raw.
paras <- docs |>
  select(doc_id, category, language, date, text_raw) |>
  mutate(text = str_split(text_raw, "\\n\\s*\\n")) |>
  select(-text_raw) |>
  unnest(text) |>
  mutate(text = text |>
           str_remove_all(regex("\\[(applause|laughter|cheers)[^\\]]*\\]", ignore_case = TRUE)) |>
           str_squish(),
         n_words = str_count(text, "\\S+")) |>
  filter(n_words > 0) |>
  filter(!(str_detect(text, BOILERPLATE) & n_words < 40)) |>     # website clutter
  distinct(doc_id, text, .keep_all = TRUE) |>                    # repeated menu lines
  group_by(doc_id) |>
  mutate(para_no = row_number(),
         para_id = sprintf("%s_p%03d", doc_id, para_no)) |>
  ungroup() |>
  mutate(formula_flag = str_detect(text, FORMULAS) & n_words < 30)

# Clean text per document (paragraphs joined again) and its length
docs <- docs |>
  left_join(paras |> group_by(doc_id) |>
              summarise(text_clean = paste(text, collapse = "\n\n"),
                        n_paras = n(), n_words = sum(n_words)), by = "doc_id")

# Save. .rds keeps everything exactly; the _excel.csv opens correctly in Excel (also Hindi).
saveRDS(docs,  file.path(DIR_DATA, "pilot_docs.rds"))
saveRDS(paras, file.path(DIR_DATA, "pilot_paras.rds"))
write_excel_csv(docs,  file.path(DIR_DATA, "pilot_docs_excel.csv"))
write_excel_csv(paras, file.path(DIR_DATA, "pilot_paras_excel.csv"))
# Next time you can start here without scraping again:
#   docs  <- readRDS("pilot/data/pilot_docs.rds")
#   paras <- readRDS("pilot/data/pilot_paras.rds")


# =====================================================================
# PART 5. First look at the pilot corpus
# =====================================================================
overview <- docs |>
  group_by(category, language) |>
  summarise(n_docs = n(), n_paras = sum(n_paras, na.rm = TRUE),
            n_words = sum(n_words, na.rm = TRUE),
            first_date = if (all(is.na(date))) as.Date(NA) else min(date, na.rm = TRUE),
            last_date  = if (all(is.na(date))) as.Date(NA) else max(date, na.rm = TRUE),
            .groups = "drop")
print(overview)
write_csv(overview, file.path(DIR_OUT, "01_corpus_overview.csv"))

# Read a few paragraphs of each category to check that the cleaning worked:
paras |> group_by(category) |> slice_head(n = 3) |> select(category, text) |> print(n = 30)

# The dictionary and topic models below use the ENGLISH paragraphs only.
# Hindi texts need their own dictionary and model (see the Word guide).
paras_en <- paras |> filter(language == "en")
message(sum(paras$language == "hi"), " Hindi paragraphs are left out of Parts 6-8.")

corp <- corpus(paras_en |> rename(document = doc_id), docid_field = "para_id", text_field = "text")
# Tokens for the dictionary: NO stopword removal and NO stemming, because
# words like "we", "they", "our" matter for populism (see the dictionary note).
toks <- tokens(corp, remove_punct = TRUE, remove_symbols = TRUE, remove_url = TRUE)


# =====================================================================
# PART 6. Starter populism dictionary
# =====================================================================
# These are CANDIDATE terms from the populism literature and BJP rhetoric
# (see Paper1_dictionary_corpus_preparation.docx, section 1). They are a
# starting point, not a validated dictionary.
#   * at the end = any ending (corrupt* = corrupt, corruption, corrupted ...)
#   phrases (several words) are written with spaces
# Dictionary based on Heinisch, "Populism in Qualitative Analysis" (Lectures 1-2):
# populism core (anti-elitism, people-centeredness, Manichean world view),
# radical right host ideologies (nationalism, nativism/out-group, religio-centrism),
# authoritarianism and change agency; conspiracy and leader-centrism are additional.
# Full table with coding rules: dissertation/Paper1_populism_dictionary.docx
pop_dict <- dictionary(list(
  anti_elitism = c("elite*", "establishment", "corrupt*", "dynast*", "scam*", "loot*", "betray*", "middlem*", "first family", "one family", "lutyens*", "khan market", "parivarvad*", "parivarwad*", "pariwarvad*", "vanshvad*", "vanshwad*", "naamdar*", "namdar*", "bhrashtachar*", "bichauliy*"),
  people_centrism = c("common man", "common people", "ordinary people", "ordinary citizen*", "hardworking", "140 crore*", "130 crore*", "the poor", "poor people", "countrymen", "my family members", "will of the people", "mandate*", "people have decided", "people's verdict", "voice of the people", "power to the people", "janata janardan", "garib*", "deshvasi*", "parivarjan*", "aam aadmi", "sabka saath*", "jan bhagidari", "janata ka faisla", "mehnatkash"),
  manichean = c("good and evil", "good versus evil", "evil*", "sinful", "honest*", "dishonest*", "pure", "patriot*", "traitor*", "moral battle", "fight against injustice", "either with", "dharma yuddh*", "dharmayuddh*", "adharm*", "paap*", "imaandar*", "beimaan*", "satya aur asatya"),
  conspiracy = c("conspir*", "foreign hand", "foreign forces", "toolkit*", "deep state", "break india", "breaking india", "defame india", "destabili*", "vested interest*", "nexus", "hidden agenda", "love jihad", "land jihad", "vote jihad", "sazish*", "saazish*", "shadyantra*", "videshi taakat*"),
  nationalism = c("bharat mata", "new india", "nation first", "self-reliant", "cultural nationalism", "integral humanism", "national pride", "sovereignty", "unity and integrity", "viksit bharat", "atmanirbhar*", "rashtravad*", "ek bharat shreshtha bharat", "vishwaguru", "rashtra pratham"),
  out_group = c("infiltrat*", "termite*", "appeasement", "vote bank*", "anti-national*", "anti national*", "urban naxal*", "pseudo-secular*", "pseudo secular*", "illegal migrant*", "demographic change", "outsiders", "ghuspaith*", "deemak", "tushtikaran", "tukde tukde", "deshdroh*"),
  religio_centrism = c("hindutva", "hindu nation", "ram temple", "ram mandir", "lord ram", "cow protection", "religious conversion", "faith", "temple*", "civilisation*", "sanatan*", "hindu rashtra", "ram rajya", "gau raksha", "gau mata", "dharm*", "ghar wapsi"),
  authoritarianism = c("law and order", "zero tolerance", "strict action", "tough action", "surgical strike*", "national security", "terror*", "crush*", "discipline", "sakht karvai", "kadi karvai", "bulldozer", "ghar mein ghus ke"),
  change_agency = c("thousand years", "slavery", "slave mentality", "colonial mindset", "restore glory", "golden age", "revival", "rebuild", "transform*", "decolonis*", "new era", "amrit kaal", "gulami ki mansikta", "gulami", "punarnirman", "amrit kaal", "ram rajya", "navnirman"),
  leader_centrism = c("modi's guarantee", "strong leader*", "decisive leader*", "strong government", "chowkidar*", "modi ki guarantee", "modi hai to mumkin hai", "majboot sarkar", "nirnayak sarkar")
))

# 6a. Count dictionary hits per paragraph (case does not matter)
dims <- names(pop_dict)
hits <- tokens_lookup(toks, dictionary = pop_dict) |> dfm() |> convert(to = "data.frame") |>
  rename(para_id = doc_id) |>
  left_join(paras_en |> select(para_id, doc_id, category, formula_flag), by = "para_id")
for (d in setdiff(dims, names(hits))) hits[[d]] <- 0     # dimensions without any hit

# 6b. Share of paragraphs with at least one hit, per category and dimension
share <- hits |>
  mutate(across(all_of(dims), ~ .x > 0),
         populist_core = people_centrism & anti_elitism) |>   # thin populism = both together
  group_by(category) |>
  summarise(n_paras = n(), across(c(all_of(dims), populist_core), mean), .groups = "drop")
print(share)
write_csv(share, file.path(DIR_OUT, "02_dictionary_share_by_category.csv"))

share |>
  pivot_longer(-c(category, n_paras), names_to = "dimension", values_to = "share") |>
  ggplot(aes(x = category, y = share, fill = category)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ dimension) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Pilot: share of paragraphs with at least one dictionary term",
       subtitle = "Starter dictionary, not yet validated", x = NULL, y = NULL) +
  theme_minimal()
ggsave(file.path(DIR_OUT, "02_dictionary_share_by_category.png"), width = 9, height = 6, dpi = 150)

# 6c. KEYWORD-IN-CONTEXT: does each word mean what you think?
# Open 03_kwic_check.csv in Excel and write 1 (correct) or 0 (wrong) in the
# column "correct". Drop or narrow terms that are right less than ~70-80% of the time.
kw <- kwic(toks, pattern = pop_dict, window = 10) |> as.data.frame() |>
  rename(para_id = docname, dimension = pattern) |>
  left_join(paras_en |> select(para_id, category), by = "para_id")
set.seed(2026)
kw_check <- kw |> group_by(dimension) |> slice_sample(n = 40) |> ungroup() |>
  select(dimension, category, para_id, pre, keyword, post) |>
  mutate(correct = NA)
write_excel_csv(kw_check, file.path(DIR_OUT, "03_kwic_check.csv"))

# 6d. WORD LOG: which actual words matched? (start of your methods appendix)
word_log <- kw |> mutate(word = str_to_lower(keyword)) |>
  count(dimension, word, sort = TRUE, name = "hits") |>
  mutate(precision_kwic = NA, decision = NA, note = NA)
write_excel_csv(word_log, file.path(DIR_OUT, "04_word_log.csv"))
print(word_log, n = 40)

### PLot for the word log

ggplot(word_log, aes(x = dimension, y = hits))+
geom_col(show.legend = FALSE) +
  facet_wrap(~ dimension) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Pilot: share of paragraphs with at least one dictionary term",
       subtitle = "Starter dictionary, not yet validated", x = NULL, y = NULL) +
  theme_minimal()

# =====================================================================
# PART 7. Find NEW candidate words and phrases for the dictionary
# =====================================================================
# For this part stopwords are removed (we look for content words).
toks_content <- toks |> tokens_tolower() |>
  tokens_remove(stopwords("en"), padding = TRUE)       # padding: words are not glued together

# 7a. Keyness: words typical of one category compared with all others
dfm_cat <- toks_content |> dfm(remove_padding = TRUE) |> dfm_group(groups = category)
if (ndoc(dfm_cat) >= 2) {
  keyness <- map_dfr(docnames(dfm_cat), function(cat) {
    textstat_keyness(dfm_cat, target = cat) |> head(30) |> mutate(category = cat)
  })
  write_excel_csv(keyness, file.path(DIR_OUT, "05_keyness_by_category.csv"))
  print(keyness |> group_by(category) |> slice_head(n = 10) |> select(category, feature, chi2), n = 60)
}

# 7b. Collocations: word pairs and triples that often appear together.
# Good for finding phrases such as "vote bank politics" or "double engine".
colloc <- textstat_collocations(toks_content, size = 2:3, min_count = 5) |>
  arrange(desc(count)) |> head(150)
write_excel_csv(colloc, file.path(DIR_OUT, "06_candidate_phrases.csv"))
print(head(colloc, 30))

# What to do with 7a and 7b: read the lists, pick words that may express a
# populism dimension, check them with kwic() (example below) and add the good
# ones to pop_dict in Part 6. Write every decision into the word log.
#   kwic(toks, pattern = phrase("double engine"), window = 10)
#   kwic(toks, pattern = "opposition*", window = 10)


# =====================================================================
# PART 8. Topic models: which themes come up in the pilot corpus?
# =====================================================================
# Unit = paragraph (at least 20 words). With only ~60 documents, whole
# documents are too few for a topic model; paragraphs give enough units and
# match your coding unit.
#
# Preprocessing for topic models is DIFFERENT from the dictionary step:
# here stopwords and very rare / very common words are removed.
CUSTOM_STOP <- c("also", "will", "can", "one", "us", "ji", "shri", "smt", "sri", "friends",
                 "brothers", "sisters", "bhaiyon", "behno", "today", "now", "year", "years",
                 "many", "every", "just", "even", "like", "said", "say", "says", "come",
                 "going", "get", "made", "make", "well", "time", "way", "lot", "would")

phrases <- unlist(as.list(pop_dict))
phrases <- phrases[str_detect(phrases, " ")]            # the multi-word dictionary terms

corp_tm <- corpus_subset(corp, n_words >= 20)
toks_tm <- tokens(corp_tm, remove_punct = TRUE, remove_symbols = TRUE, remove_url = TRUE) |>
  tokens_compound(pattern = phrase(phrases)) |>          # "vote bank" -> "vote_bank"
  tokens_tolower() |>
  tokens_remove(c(stopwords("en"), CUSTOM_STOP)) |>
  tokens_remove("^\\d+$", valuetype = "regex") |>        # pure numbers
  tokens_remove("^.{1,2}$", valuetype = "regex")        # words with only 1-2 letters
dfm_tm <- dfm(toks_tm) |>
  dfm_trim(min_termfreq = 5) |>                          # words used fewer than 5 times
  dfm_trim(max_docfreq = 0.3, docfreq_type = "prop")     # words in more than 30% of paragraphs
dfm_tm <- dfm_subset(dfm_tm, ntoken(dfm_tm) > 0)
message("Topic model input: ", ndoc(dfm_tm), " paragraphs, ", nfeat(dfm_tm), " different words")
# Rule of thumb: fewer than ~500 paragraphs gives unstable topics. Then raise N_DOCS.

# 8A. Plain LDA with several numbers of topics (K)
# There is no "correct" K. Fit a few, READ the topics, and choose the K whose
# topics are clearest. set.seed makes the result reproducible.
K_VALUES <- c(6, 10, 15)
lda_models <- list()
for (k in K_VALUES) {
  message("Fitting LDA with K = ", k, " ...")
  set.seed(2026)
  lda_models[[paste0("K", k)]] <- textmodel_lda(dfm_tm, k = k, max_iter = 1000)
  top <- terms(lda_models[[paste0("K", k)]], 12)
  write_excel_csv(as.data.frame(top), file.path(DIR_OUT, sprintf("07_lda_top_words_K%02d.csv", k)))
}
print(terms(lda_models[["K10"]], 10))

# A statistic that helps comparing K (higher = topics more distinct).
# Use it as a hint only; reading the topics decides.
sapply(lda_models, function(m) tryCatch(divergence(m), error = function(e) NA))

# Choose the K you want to look at more closely:
K_MAIN <- 10
lda <- lda_models[[paste0("K", K_MAIN)]]
theta <- lda$theta                                      # topic shares per paragraph
texts_tm <- as.character(corp_tm)[docnames(dfm_tm)]

# 8A-1. READ BEFORE YOU LABEL: the 8 paragraphs most typical of each topic.
# Open the file, read the paragraphs, and write a label for every topic.
top_paras <- map_dfr(seq_len(ncol(theta)), function(t) {
  idx <- order(theta[, t], decreasing = TRUE)[1:min(8, nrow(theta))]
  tibble(topic = colnames(theta)[t],
         top_words = paste(terms(lda, 8)[, t], collapse = ", "),
         para_id = rownames(theta)[idx],
         share = round(theta[idx, t], 2),
         text = texts_tm[idx])
}) |> mutate(your_label = NA)
write_excel_csv(top_paras, file.path(DIR_OUT, "08_lda_read_before_labelling.csv"))

# 8A-2. Which category talks about which topic? (average topic share per category)
topic_by_cat <- as.data.frame(theta) |>
  mutate(category = docvars(dfm_tm, "category")) |>
  pivot_longer(-category, names_to = "topic", values_to = "share") |>
  group_by(category, topic) |>
  summarise(share = mean(share), .groups = "drop") |>
  mutate(topic = factor(topic, levels = colnames(theta)))
write_csv(topic_by_cat, file.path(DIR_OUT, "09_lda_topic_share_by_category.csv"))

topic_labels <- setNames(paste0(colnames(theta), ": ", apply(terms(lda, 3), 2, paste, collapse = ", ")),
                         colnames(theta))
ggplot(topic_by_cat, aes(x = category, y = topic, fill = share)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = round(share * 100)), size = 3) +
  scale_y_discrete(labels = topic_labels) +
  scale_fill_gradient(low = "white", high = "darkorange", labels = scales::percent) +
  labs(title = paste0("Pilot LDA (K = ", K_MAIN, "): average topic share per category (%)"),
       x = NULL, y = NULL, fill = "Share") +
  theme_minimal()

ggsave(file.path(DIR_OUT, "09_lda_topic_share_by_category.png"), width = 10, height = 6, dpi = 150)

# 8B. Seeded LDA: topics built around your dictionary dimensions
# The dictionary terms are used as "seeds". The model keeps one topic per
# dimension and adds 'residual' free topics for everything else. Look at
# which NEW words the model puts next to your seeds: they are candidates
# for the dictionary (check them with kwic() first).
seed_dict <- dictionary(lapply(as.list(pop_dict), function(x) str_replace_all(str_to_lower(x), " ", "_")))
set.seed(2026)
slda <- tryCatch(textmodel_seededlda(dfm_tm, dictionary = seed_dict, residual = 8, max_iter = 1000),
                 error = function(e) { message("Seeded LDA failed: ", conditionMessage(e)); NULL })
if (!is.null(slda)) {
  print(terms(slda, 12))
  write_excel_csv(as.data.frame(terms(slda, 15)), file.path(DIR_OUT, "10_seeded_lda_top_words.csv"))
}
# If a dimension has no seed words in the pilot texts, the model cannot build
# that topic. This is itself a finding: write it down.

# 8C. OPTIONAL: Structural Topic Model (STM) with category as covariate
# STM is like LDA but uses the category directly in the model, so it can
# show with confidence intervals how much each category talks about each
# topic. Switch on with RUN_STM <- TRUE (needs install.packages("stm")).
RUN_STM <- FALSE
if (RUN_STM) {
  library(stm)
  stm_in <- convert(dfm_tm, to = "stm", docvars = docvars(dfm_tm))
  stm_in$meta$category <- factor(stm_in$meta$category)
  fit <- stm(stm_in$documents, stm_in$vocab, K = K_MAIN, prevalence = ~ category,
             data = stm_in$meta, init.type = "Spectral", seed = 2026, verbose = FALSE)
  labelTopics(fit, n = 10)                              # FREX words are often the most telling
  # read the 3 most typical paragraphs of topic 1 (change the number)
  findThoughts(fit, texts = texts_tm, topics = 1, n = 3)
  eff <- estimateEffect(1:K_MAIN ~ category, fit, metadata = stm_in$meta)
  summary(eff, topics = 1)
  png(file.path(DIR_OUT, "11_stm_topic_by_category.png"), width = 1400, height = 900, res = 130)
  plot(eff, covariate = "category", topics = 1:K_MAIN, method = "pointestimate",
       main = "STM: topic prevalence by category")
  dev.off()
}

# Save the models so you do not have to fit them again
saveRDS(list(lda_models = lda_models, seeded = slda), file.path(DIR_OUT, "topic_models.rds"))
writeLines(capture.output(sessionInfo()), file.path(DIR_OUT, "session_info.txt"))  # for your methods section
message("Done. Results are in ", normalizePath(DIR_OUT))

