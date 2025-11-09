# ---- Load Libraries ----
packages <- c("pdftools", "dplyr", "stringr", "readr", "tibble", "tidyr", "janitor", "DBI", "RSQLite")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])
lapply(packages, library, character.only = TRUE)


# Load raw data
data <- read_csv("pdf_raw.csv", show_col_types = FALSE)

# Remove noisy or redundant lines
clean_data <- data %>%
  filter(!str_detect(line_text, regex("Proceedings|Item 66|Annexure|Academic Council", ignore_case = TRUE))) %>%
  filter(!str_detect(line_text, regex("^Page", ignore_case = TRUE))) %>%
  filter(!str_detect(line_text, "^\\d+\\s*$"))

# Combine multiple lines into logical text blocks
clean_data <- clean_data %>%
  mutate(block_id = cumsum(str_detect(
    line_text,
    regex("^(Course|Module|Text|Reference|Mode|Approved|Total|Pre-requisite)", ignore_case = TRUE)
  ))) %>%
  group_by(block_id) %>%
  summarise(text_block = paste(line_text, collapse = " ")) %>%
  ungroup()

# Clean up extra spaces and formatting
clean_data <- clean_data %>%
  mutate(text_block = str_squish(text_block)) %>%
  mutate(text_block = str_replace_all(text_block, " +", " "))


modules <- clean_data %>%
  filter(str_detect(text_block, regex("^Module", ignore_case = TRUE))) %>%
  mutate(
    module_no = str_extract(text_block, "Module:?\\s*\\d+"),
    module_no = str_extract(module_no, "\\d+"),
    header_part = str_extract(text_block, "Module:?\\s*\\d+[^\\d]+\\d+\\s*hours"),
    duration = str_extract(header_part, "\\d+\\s*hours"),
    module_name = str_replace(header_part, "Module:?\\s*\\d+\\s*", ""),
    module_name = str_replace(module_name, "\\s*\\d+\\s*hours.*", ""),
    content = str_replace(text_block, ".*?\\d+\\s*hours\\s*", "")
  ) %>%
  mutate(
    module_no = str_trim(module_no),
    module_name = str_trim(module_name),
    duration = str_trim(duration),
    content = str_squish(content)
  ) %>%
  select(block_id, module_no, module_name, duration, content)


write_csv(modules, "pdf_clean.csv")
message("Saved: pdf_clean.csv")

con <- dbConnect(RSQLite::SQLite(), "ed_learn.db")

# Write structured module-level data
dbWriteTable(con, "programming_modules", modules, overwrite = TRUE)
message("Table 'programming_modules' written to database")

# Close database connection
dbDisconnect(con)
message("Database connection closed")

# Preview sample rows
print(head(modules, 10))
