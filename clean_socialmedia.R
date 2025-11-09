# ---- Load Required Libraries ----
library(dplyr)
library(tidyr)
library(RSQLite)

# Step 1: Load Data from CSV
# (Instead of connecting to database)
data <- read.csv("socialmedia_data.csv", stringsAsFactors = FALSE)

# Step 2: Initial Inspection
cat("Dataset Structure:\n")
str(data)
cat("\nSummary Statistics:\n")
summary(data)
cat("\nMissing Values Per Column:\n")
print(colSums(is.na(data)))

# Step 3: Remove rows with missing or zero view counts
data <- data %>%
  filter(!is.na(viewCount), viewCount > 0)

# Step 4: Select relevant columns
data_selected <- data %>%
  select(video_id, title, channelTitle, viewCount, likeCount, commentCount, publishedAt)

# Step 5: Add new analytical features
data_selected <- data_selected %>%
  mutate(
    like_view_ratio = likeCount / viewCount,
    comment_view_ratio = commentCount / viewCount
  )

# Step 6: Split published date into year, month, and day
# (Handles cases where the date is formatted as "YYYY-MM-DD")
data_selected <- data_selected %>%
  separate(publishedAt, into = c("year", "month", "day"), sep = "-", remove = FALSE)

# Step 7: Channel-level aggregation summary
channel_summary <- data_selected %>%
  group_by(channelTitle) %>%
  summarise(
    total_views = sum(viewCount, na.rm = TRUE),
    total_likes = sum(likeCount, na.rm = TRUE),
    total_comments = sum(commentCount, na.rm = TRUE),
    video_count = n()
  ) %>%
  arrange(desc(total_views))

# Step 8: Year-wise video summary
year_summary <- data_selected %>%
  group_by(year) %>%
  summarise(
    video_count = n(),
    total_views = sum(viewCount, na.rm = TRUE)
  ) %>%
  arrange(desc(year))

# Step 9: Save Results to CSV Files
write.csv(data_selected, "socialmedia_eda_dataset.csv", row.names = FALSE)
write.csv(channel_summary, "socialmedia_channel_summary.csv", row.names = FALSE)
write.csv(year_summary, "socialmedia_year_summary.csv", row.names = FALSE)

cat("\nCSV files saved:\n")
cat("socialmedia_eda_dataset.csv\n")
cat("socialmedia_channel_summary.csv\n")
cat("socialmedia_year_summary.csv\n")

# Step 10: Save Results to SQLite Database
con <- dbConnect(RSQLite::SQLite(), "ed_learn.db")

dbWriteTable(con, "socialmedia_eda_dataset", data_selected, overwrite = TRUE)
dbWriteTable(con, "socialmedia_channel_summary", channel_summary, overwrite = TRUE)
dbWriteTable(con, "socialmedia_year_summary", year_summary, overwrite = TRUE)

cat("\nNew tables created in database:\n")
cat("socialmedia_eda_dataset\n")
cat("socialmedia_channel_summary\n")
cat("socialmedia_year_summary\n")

# Step 11: Disconnect Database
dbDisconnect(con)

