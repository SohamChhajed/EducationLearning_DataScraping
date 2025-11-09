packages <- c("pdftools", "dplyr", "stringr", "readr", "tibble", "tidyr", "janitor")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])
lapply(packages, library, character.only = TRUE)
pdf_path <- "C:\\Users\\soham\\Downloads\\VIT Downloads\\Other Downloads\\Syllabus\\PROGRAMMING-FOR-DATA-SCIENCE (1).pdf"

pages <- pdf_text(pdf_path)
raw_tbl <- enframe(pages, name = "page", value = "text") %>%
  mutate(page = as.integer(page)) %>%
  mutate(lines = strsplit(text, "\n", fixed = TRUE)) %>%
  select(-text) %>%
  unnest(lines) %>%
  mutate(line = row_number(),
         line_text = str_squish(lines)) %>%
  select(page, line, line_text) %>%
  filter(line_text != "") %>%
  clean_names()
write_csv(raw_tbl, "pdf_raw.csv")
message("Saved: pdf_raw.csv")
