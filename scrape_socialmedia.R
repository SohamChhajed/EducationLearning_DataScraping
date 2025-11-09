# Step 1: Install & Load Required Packages
packages <- c("tuber", "dplyr", "stringr", "tidyr", "httr", "jsonlite", "RSQLite","dotenv")
install.packages(setdiff(packages, rownames(installed.packages())))
lapply(packages, library, character.only = TRUE)

# Step 2: Set Your API Key
load_dot_env()
api_key <- Sys.getenv("API_KEY")
base_url <- "https://www.googleapis.com/youtube/v3/"

# Step 3: Helper function to search videos via HTTP GET
yt_search_api <- function(query, max_results = 30) {
  url <- paste0(
    base_url, "search?part=snippet&type=video&q=", URLencode(query),
    "&maxResults=", max_results,
    "&key=", api_key
  )
  res <- httr::GET(url)
  dat <- jsonlite::fromJSON(httr::content(res, "text"), flatten = TRUE)
  videos <- dat$items
  if (is.null(videos)) return(NULL)
  data.frame(
    video_id = videos$id.videoId,
    title = videos$snippet.title,
    description = videos$snippet.description,
    channelTitle = videos$snippet.channelTitle,
    publishedAt = videos$snippet.publishedAt,
    stringsAsFactors = FALSE
  )
}

# Step 4: Helper function to fetch video statistics
get_video_stats <- function(ids) {
  all_stats <- data.frame()
  for (chunk in split(ids, ceiling(seq_along(ids) / 40))) {
    id_string <- paste(chunk, collapse = ",")
    url <- paste0(
      base_url, "videos?part=statistics&id=", id_string, "&key=", api_key
    )
    res <- httr::GET(url)
    dat <- jsonlite::fromJSON(httr::content(res, "text"), flatten = TRUE)
    
    if (!is.null(dat$items) && length(dat$items) > 0) {
      stats <- data.frame(
        video_id = dat$items$id,
        viewCount = as.numeric(dat$items$statistics.viewCount),
        likeCount = as.numeric(dat$items$statistics.likeCount),
        commentCount = as.numeric(dat$items$statistics.commentCount),
        stringsAsFactors = FALSE
      )
      all_stats <- dplyr::bind_rows(all_stats, stats)
    }
    Sys.sleep(0.5)
  }
  
  if (nrow(all_stats) == 0) {
    warning("No statistics found for provided video IDs.")
    return(NULL)
  }
  
  return(all_stats)
}

# Step 5: Collect data for search queries
edu1 <- yt_search_api("education learning", 25)
edu2 <- yt_search_api("online education", 25)
edu3 <- yt_search_api("e-learning platforms", 25)
all_videos <- dplyr::bind_rows(edu1, edu2, edu3) %>% dplyr::distinct()

# Step 6: Fetch video statistics
stats <- get_video_stats(all_videos$video_id)
merged <- if (is.null(stats)) all_videos else dplyr::left_join(all_videos, stats, by = "video_id")

# Step 7: Data Cleaning
cleaned <- merged %>%
  dplyr::mutate(
    title = stringr::str_squish(stringr::str_replace_all(title, "[^[:alnum:] ]", "")),
    description = stringr::str_squish(stringr::str_replace_all(description, "[^[:alnum:] ]", "")),
    publishedAt = as.Date(publishedAt)
  ) %>%
  tidyr::drop_na(viewCount) %>%
  dplyr::distinct() %>%
  dplyr::arrange(desc(viewCount))

# Step 8: Save to CSV
write.csv(cleaned, "socialmedia_data.csv", row.names = FALSE)
cat("CSV saved: socialmedia_data\n")

