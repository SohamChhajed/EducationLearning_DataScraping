# ---- Load Libraries ----
library(rvest)
library(dplyr)
library(stringr)
library(readr)
library(purrr)
library(urltools)

# ---- Base URL and Pagination ----
base_url <- "https://www.open.edu/openlearn/free-courses/full-catalogue"
pages_to_fetch <- 0:10

# ---- Function: Get course links from a single page ----
get_catalogue_links <- function(page_index = 0) {
  url <- if (page_index == 0) base_url else paste0(base_url, "?page=", page_index)
  h <- read_html(url)
  h %>%
    html_elements("h3 a") %>%
    html_attr("href") %>%
    url_absolute(url) %>%
    unique()
}

# ---- Gather all course links across pages ----
links <- map(pages_to_fetch, ~{
  Sys.sleep(runif(1, 0.4, 0.9))   # polite delay
  get_catalogue_links(.x)
}) %>%
  unlist() %>%
  unique()

# ---- Function: Scrape course details from each page ----
scrape_course <- function(u) {
  h <- read_html(u)
  
  # Title
  title <- h %>% html_element("h1") %>% html_text2()
  
  # Subject categories
  subject_levels <- c(
    "Money & Business","Education & Development","Health, Sports & Psychology",
    "History & The Arts","Languages","Nature & Environment",
    "Science, Maths & Technology","Society, Politics & Law","Digital & Computing"
  )
  
  breadcrumb_items <- h %>% html_elements("nav a, .breadcrumb a, .ou-breadcrumb a") %>% html_text2()
  subj_pick <- intersect(breadcrumb_items, subject_levels)
  subject <- if (length(subj_pick)) subj_pick[1] else NA_character_
  
  # Dates
  page_text <- h %>% html_text2() %>% str_squish()
  first_published <- stringr::str_match(page_text, "First Published:\\s*([0-9]{2}/[0-9]{2}/[0-9]{4})")[,2]
  updated         <- stringr::str_match(page_text, "Updated:\\s*([0-9]{2}/[0-9]{2}/[0-9]{4})")[,2]
  
  tibble(
    title = if (length(title)) title else NA_character_,
    url   = u,
    subject = subject,
    first_published = first_published,
    updated = updated
  )
}

# ---- Scrape all courses ----
courses_raw <- map_dfr(links, ~{
  Sys.sleep(runif(1, 0.3, 0.8))
  tryCatch(
    scrape_course(.x),
    error = function(e)
      tibble(title = NA_character_, url = .x, subject = NA_character_,
             first_published = NA_character_, updated = NA_character_)
  )
})

# ---- Save raw extracted data ----
write_csv(courses_raw, "scrape_catalogue_website_raw.csv")
message("saved")