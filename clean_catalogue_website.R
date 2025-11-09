# ---- Load Libraries ----
library(dplyr)
library(stringr)
library(readr)
library(janitor)
library(lubridate)
library(DBI)
library(RSQLite)

# ---- 1) Load the raw data ----
courses_raw <- read_csv("scrape_catalogue_website_raw.csv", show_col_types = FALSE)

# ---- 2) Clean and normalize ----
courses_clean <- courses_raw %>%
  clean_names() %>%
  mutate(across(everything(), str_squish)) %>%
  filter(!is.na(title) & title != "") %>%
  filter(!is.na(url) & url != "") %>%
  mutate(subject = if_else(is.na(subject) | subject == "", "Uncategorized", subject)) %>%
  distinct(title, url, .keep_all = TRUE) %>%
  mutate(
    first_published = suppressWarnings(dmy(first_published)),
    updated = suppressWarnings(dmy(updated))
  ) %>%
  filter(rowSums(is.na(.)) < ncol(.)) %>%
  mutate(last_scraped = Sys.Date())  # track scrape date

# ---- 3) Save cleaned version ----
write_csv(courses_clean, "scrape_catalogue_website_clean.csv")
message("saved")

# ---- 4) Upload into SQLite DB ----
con <- dbConnect(RSQLite::SQLite(), "ed_learn.db")
if ("openlearn_courses" %in% dbListTables(con)) {
  dbWriteTable(con, "openlearn_courses", courses_clean, append = TRUE)
  message("Appended clean data to existing table: openlearn_courses")
} else {
  dbWriteTable(con, "openlearn_courses", courses_clean, overwrite = TRUE)
  message("Created new table: openlearn_courses")
}

dbDisconnect(con)
message("Database connection closed successfully")

