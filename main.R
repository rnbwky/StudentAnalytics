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

# PLACEHOLDERS: teammates replace these with their real functions
add_record     <- function(df) { cat("Add Record: not yet implemented\n"); df }
view_records   <- function(df) { cat("View Records: not yet implemented\n") }
search_records <- function(df) { cat("Search/Filter: not yet implemented\n") }
update_grades  <- function(df) { cat("Update Grades: not yet implemented\n"); df }
delete_record  <- function(df) { cat("Delete Record: not yet implemented\n"); df }
summary_stats  <- function(df) { cat("Statistical Summary: not yet implemented\n") }
generate_plots <- function(df) { cat("Generate Plots: not yet implemented\n") }
# END PLACEHOLDERS

main_menu <- function() {
  student_records <- create_empty_records()

  repeat {
    cat("\n===== Student Performance & Academic Analytics System =====\n")
    cat("1. Add Record\n")
    cat("2. View All Records\n")
    cat("3. Search/Filter Records\n")
    cat("4. Update Grades\n")
    cat("5. Delete Record\n")
    cat("6. Save to CSV\n")
    cat("7. Load from CSV\n")
    cat("8. Statistical Summary\n")
    cat("9. Generate Plots\n")
    cat("0. Exit\n")

    choice <- trimws(readline("Enter choice: "))

    if (choice == "1") {
      student_records <- add_record(student_records)
    } else if (choice == "2") {
      view_records(student_records)
    } else if (choice == "3") {
      search_records(student_records)
    } else if (choice == "4") {
      student_records <- update_grades(student_records)
    } else if (choice == "5") {
      student_records <- delete_record(student_records)
    } else if (choice == "6") {
      save_records(student_records)
    } else if (choice == "7") {
      student_records <- load_records()
    } else if (choice == "8") {
      summary_stats(student_records)
    } else if (choice == "9") {
      generate_plots(student_records)
    } else if (choice == "0") {
      cat("Goodbye.\n")
      break
    } else {
      cat("Invalid choice. Please enter a number from 0 to 9.\n")
    }
  }
}

main_menu()