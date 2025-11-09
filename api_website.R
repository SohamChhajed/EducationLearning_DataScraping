library(plumber)
library(DBI)
library(RSQLite)
library(jsonlite)
library(dplyr)
library(ggplot2)

tbl <- "openlearn_courses"

get_con <- function() dbConnect(SQLite(), "ed_learn.db")

#* @get /getData
function() {
  con <- get_con(); on.exit(dbDisconnect(con))
  dbReadTable(con, tbl)
}

#* @post /addData
#* @param title query Course Title
#* @param url query URL of the course
#* @param subject query Subject category
#* @param first_published query First Published Date
#* @param updated query Updated Date
#* @param last_scraped query Last scraped date or numeric stamp
function(title, url, subject, first_published, updated, last_scraped) {
  
  con <- get_con(); on.exit(dbDisconnect(con))
  
  # Create row as dataframe
  df <- data.frame(
    title = title,
    url = url,
    subject = subject,
    first_published = first_published,
    updated = updated,
    last_scraped = last_scraped,
    stringsAsFactors = FALSE
  )
  
  dbWriteTable(con, tbl, df, append = TRUE)
  
  list(status="success", inserted=df)
}


#* @delete /deleteData
#* @param title query Title of course to delete
function(title) {
  con <- get_con(); on.exit(dbDisconnect(con))
  dbExecute(con, paste0("DELETE FROM ", tbl, " WHERE title=?"), list(title))
  list(status="success", deleted_title=title)
}

#* @serializer png
#* @get /visualize
function() {
  con <- get_con(); on.exit(dbDisconnect(con))
  df <- dbReadTable(con, tbl)
  p <- df %>% count(subject) %>%
    ggplot(aes(x=reorder(subject,n), y=n)) +
    geom_col(fill="steelblue") + coord_flip() +
    labs(title="Courses by Subject")
  print(p)
}
