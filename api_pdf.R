library(plumber)
library(DBI)
library(RSQLite)
library(jsonlite)
library(dplyr)
library(ggplot2)

tbl <- "programming_modules"

get_con <- function() dbConnect(SQLite(), "ed_learn.db")

#* @get /getData
function() {
  con <- get_con(); on.exit(dbDisconnect(con))
  dbReadTable(con, tbl)
}

#* @post /addData
#* @param block_id query Block ID Number
#* @param module_no query Module Number
#* @param module_name query Module Name
#* @param duration query Duration (e.g., "5 hours")
#* @param content query Module Content Summary
function(block_id, module_no, module_name, duration, content) {
  
  con <- get_con(); on.exit(dbDisconnect(con))
  
  df <- data.frame(
    block_id = block_id,
    module_no = module_no,
    module_name = module_name,
    duration = duration,
    content = content,
    stringsAsFactors = FALSE
  )
  
  dbWriteTable(con, tbl, df, append = TRUE)
  list(status="success", inserted=df)
}

#* @delete /deleteData
#* @param module_no query Module Number to delete
function(module_no) {
  con <- get_con(); on.exit(dbDisconnect(con))
  dbExecute(con, paste0("DELETE FROM ", tbl, " WHERE module_no=?"), list(module_no))
  list(status="success", deleted_module_no = module_no)
}

#* @serializer png
#* @get /visualize
function() {
  con <- get_con(); on.exit(dbDisconnect(con))
  df <- dbReadTable(con, tbl)
  df <- df %>% mutate(hours = as.numeric(gsub("[^0-9]", "", duration)))
  p <- ggplot(df, aes(x=reorder(module_name, hours), y=hours)) +
    geom_col(fill="purple") + coord_flip() +
    labs(title="Module Duration (Hours)", x="Module Name", y="Hours")
  print(p)
}
