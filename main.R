library(dplyr)
library(ggplot2)

csv_path <- "data/student_records.csv"

create_empty_records <- function() {
  data.frame(
    StudentId      = integer(),
    FullName       = character(),
    Program        = character(),
    YearLevel      = integer(),
    MidtermGrade   = numeric(),
    FinalExamGrade = numeric(),
    AttendanceRate = numeric(),
    FinalAverage   = numeric(),
    Remarks        = character(),
    DateRecorded   = as.Date(character()),
    stringsAsFactors = FALSE
  )
}

student_records <- create_empty_records()
print(student_records)
str(student_records)

save_records <- function(df) {
  write.csv(df, csv_path, row.names = FALSE)
  cat("Records saved to", csv_path, "\n")
}

load_records <- function() {
  if (!file.exists(csv_path)) {
    cat("No saved file found. Starting with an empty dataset.\n")
    return(create_empty_records())
  }
  df <- read.csv(csv_path, stringsAsFactors = FALSE)
  df$StudentId      <- as.integer(df$StudentId)
  df$YearLevel      <- as.integer(df$YearLevel)
  df$MidtermGrade   <- as.numeric(df$MidtermGrade)
  df$FinalExamGrade <- as.numeric(df$FinalExamGrade)
  df$AttendanceRate <- as.numeric(df$AttendanceRate)
  df$FinalAverage   <- as.numeric(df$FinalAverage)
  df$DateRecorded   <- as.Date(df$DateRecorded)
  cat("Loaded", nrow(df), "records from", csv_path, "\n")
  df
}