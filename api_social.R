library(plumber)
library(DBI)
library(RSQLite)
library(jsonlite)
library(dplyr)
library(ggplot2)

tbl <- "socialmedia_eda_dataset"

get_con <- function() dbConnect(SQLite(), "ed_learn.db")

#* @get /getData
function() {
  con <- get_con(); on.exit(dbDisconnect(con))
  dbReadTable(con, tbl)
}

#* @post /addData
#* @param video_id query Video ID
#* @param title query Video Title
#* @param channelTitle query Channel Name
#* @param viewCount query View Count
#* @param likeCount query Like Count
#* @param commentCount query Comment Count
#* @param publishedAt query Published Date (YYYY-MM-DD)
function(video_id, title, channelTitle, viewCount, likeCount, commentCount, publishedAt) {
  
  con <- get_con(); on.exit(dbDisconnect(con))
  
  df <- data.frame(
    video_id = video_id,
    title = title,
    channelTitle = channelTitle,
    viewCount = as.numeric(viewCount),
    likeCount = as.numeric(likeCount),
    commentCount = as.numeric(commentCount),
    publishedAt = publishedAt,
    stringsAsFactors = FALSE
  )
  
  dbWriteTable(con, tbl, df, append = TRUE)
  list(status = "success", inserted = df)
}

#* @delete /deleteData
#* @param video_id query Video ID to delete
function(video_id) {
  con <- get_con(); on.exit(dbDisconnect(con))
  dbExecute(con, paste0("DELETE FROM ", tbl, " WHERE video_id=?"), list(video_id))
  list(status="success", deleted_video_id = video_id)
}

#* @serializer png
#* @get /visualize
function() {
  con <- get_con(); on.exit(dbDisconnect(con))
  df <- dbReadTable(con, tbl)
  p <- df %>%
    ggplot(aes(x=viewCount)) +
    geom_histogram(fill="orange", bins=30) +
    scale_x_log10() +
    labs(title="Distribution of Video Views (Log Scale)", x="Views (log scale)", y="Video Count")
  print(p)
}
