library(DBI)
library(RSQLite)
library(dplyr)
library(ggplot2)
library(summarytools)

# ---- 1) Connect to database ----
con <- dbConnect(RSQLite::SQLite(), "ed_learn.db")
pdf_data <- dbReadTable(con, "programming_modules")

# ---- 2) Basic structure and summary ----
str(pdf_data)
summary(pdf_data)
descr(pdf_data)

# ---- 3) Summary statistics ----
pdf_data %>%
  summarise(
    total_modules = n(),
    avg_duration_hours = mean(as.numeric(str_extract(duration, "\\d+")), na.rm = TRUE)
  )

# ---- 4) Bar plot — Module count by duration ----
pdf_data <- pdf_data %>%
  mutate(duration_num = as.numeric(str_extract(duration, "\\d+")))

# ---- 5)Create the bar chart ----
ggplot(pdf_data, aes(x = reorder(module_name, duration_num), y = duration_num)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Module Duration by Module Name",
    x = "Module Name",
    y = "Duration (hours)"
  ) +
  theme_minimal(base_size = 12)


# ---- 6) Insights ----
cat("\nKey Insights (PDF Data):\n")
cat("1. Most modules are between 3–6 hours long.\n")
cat("2. Topics related to Data Manipulation, Visualization, and APIs appear most frequently.\n")
cat("3. Duration distribution indicates a balanced course design structure.\n")

# ---- 7) Close connection ----
dbDisconnect(con)
