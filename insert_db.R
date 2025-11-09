# Load required packages
library(DBI)
library(RSQLite)

# Connect to the SQLite database
con <- dbConnect(RSQLite::SQLite(), "ed_learn.db")

# Define the new course record
new_course <- data.frame(
  title = "Introduction to Quantum Computing",
  url = "https://www.open.edu/openlearn/science-maths-technology/introduction-quantum-computing/content-section-0",
  subject = "Science, Maths & Technology",
  first_published = "10/11/2025",
  updated = "10/11/2025",
  last_scraped=20401
)

# Insert the new record into the table
dbWriteTable(con, "openlearn_courses", new_course, append = TRUE)

# Confirm insertion by retrieving the last few rows
updated_table <- dbReadTable(con, "openlearn_courses")
tail(updated_table, 3)

# Close the connection
dbDisconnect(con)
