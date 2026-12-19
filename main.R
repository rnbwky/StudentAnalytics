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

# Search/Filter, Update Grades, Delete Record,
# and Shared FinalAverage and Remarks Computation

# SHARED FINAL AVERAGE AND REMARKS COMPUTATION

compute_grades <- function(mid, exam) {

  grades <- c(mid, exam)

  # Validate grades
  if (!is.numeric(mid) || !is.numeric(exam) ||
      length(mid) != 1L || length(exam) != 1L ||
      any(!is.finite(grades) | grades < 0 | grades > 100)) {

    stop("Both grades must be numbers from 0 to 100.")
  }

  # Compute weighted average (40% midterm, 60% final exam)
  avg <- (2 * mid + 3 * exam) / 5

  # Determine remarks
  list(
    FinalAverage = avg,
    Remarks = if (avg >= 75) "Passed" else "Failed"
  )
}


# SEARCH AND FILTER RECORDS

search_records <- function(df) {

  # Check if dataset is empty
  if (!nrow(df)) {
    message("No records available.")
    return(invisible(df))
  }

  # Accept search criteria
  program <- toupper(trimws(
    readline("Program (Enter for all): ")
  ))

  status <- tolower(trimws(
    readline("Passed or Failed (Enter for all): ")
  ))

  # Validate remarks
  if (!status %in% c("", "passed", "failed")) {
    message("Invalid remarks. Use Passed or Failed.")
    return(invisible(df[0, ]))
  }

  # Filter records using dplyr
  result <- dplyr::filter(
    df,
    .env$program == "" |
      toupper(trimws(Program)) == .env$program,
    .env$status == "" |
      tolower(trimws(Remarks)) == .env$status
  )

  # Display matching records
  if (nrow(result)) {
    print(result, row.names = FALSE)
  } else {
    message("No matches.")
  }

  invisible(result)
}


# SHARED STUDENT LOOKUP FUNCTION

find_student <- function(df) {

  # Check if dataset is empty
  if (!nrow(df)) {
    message("No records available.")
    return(NULL)
  }

  # Ask for student ID
  id <- trimws(readline("Student ID: "))

  # Locate matching student
  i <- which(as.character(df$StudentId) == id)

  # Validate student ID
  if (!grepl("^[0-9]+$", id) || length(i) != 1L) {
    message("Invalid, missing or duplicate student ID.")
    return(NULL)
  }

  # Display selected student
  print(df[i, , drop = FALSE], row.names = FALSE)

  i
}

# UPDATE GRADES

update_grades <- function(df) {

  # Find student record
  i <- find_student(df)

  if (is.null(i)) {
    return(df)
  }

  # Accept new grades
  mid <- suppressWarnings(
    as.numeric(readline("New midterm grade: "))
  )

  exam <- suppressWarnings(
    as.numeric(readline("New final exam grade: "))
  )

  # Validate and recompute grades
  g <- tryCatch(
    compute_grades(mid, exam),
    error = function(e) {
      message(conditionMessage(e), " No changes made.")
      NULL
    }
  )

  if (is.null(g)) {
    return(df)
  }

  # Update student record
  df$MidtermGrade[i] <- mid
  df$FinalExamGrade[i] <- exam
  df$FinalAverage[i] <- g$FinalAverage
  df$Remarks[i] <- g$Remarks

  message("Grades updated.")

  # Display updated record
  print(df[i, , drop = FALSE], row.names = FALSE)

  df
}


# DELETE STUDENT RECORD

delete_record <- function(df) {

  # Find student record
  i <- find_student(df)

  if (is.null(i)) {
    return(df)
  }

  # Request confirmation
  answer <- tolower(trimws(
    readline("Delete this record? Type YES: ")
  ))

  if (answer != "yes") {
    message("Deletion cancelled.")
    return(df)
  }

  # Remove selected student
  message("Record deleted.")

  df[-i, , drop = FALSE]
}

# SEARCH/FILTER, UPDATE GRADES, DELETE RECORD, and SHARED FINALAVERAGE AND REMARKS COMPUTATION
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