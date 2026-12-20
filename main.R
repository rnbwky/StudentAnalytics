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
  if (!dir.exists(dirname(csv_path))) {
    dir.create(dirname(csv_path), recursive = TRUE)
  }
  write.csv(df, csv_path, row.names = FALSE)
  cat("Records saved to", csv_path, "\n")
}

load_records <- function() {
  if (!file.exists(csv_path)) {
    cat("No saved file found. Starting with an empty dataset.\n")
    return(create_empty_records())
  }
  df <- read.csv(csv_path, stringsAsFactors = FALSE)
  if (!nrow(df)) {
    cat("Loaded 0 records from", csv_path, "\n")
    return(create_empty_records())
  }
  df$StudentId      <- as.integer(df$StudentId)
  df$FullName       <- as.character(df$FullName)
  df$Program        <- as.character(df$Program)
  df$YearLevel      <- as.integer(df$YearLevel)
  df$MidtermGrade   <- as.numeric(df$MidtermGrade)
  df$FinalExamGrade <- as.numeric(df$FinalExamGrade)
  df$AttendanceRate <- as.numeric(df$AttendanceRate)
  df$FinalAverage   <- as.numeric(df$FinalAverage)
  df$Remarks        <- as.character(df$Remarks)
  df$DateRecorded   <- as.Date(df$DateRecorded)
  cat("Loaded", nrow(df), "records from", csv_path, "\n")
  df
}

# ADD STUDENT RECORD (CREATE)

add_record <- function(df) {

  # Auto-increment StudentId starting at 2026001
  valid_ids <- df$StudentId[!is.na(df$StudentId)]
  next_id <- if (length(valid_ids) == 0L) {
    2026001L
  } else {
    as.integer(max(2026000L, valid_ids) + 1L)
  }

  # Accept and validate full name (non-empty string)
  full_name <- trimws(readline("Full name: "))
  if (!nzchar(full_name)) {
    message("Invalid full name. Name cannot be empty. No record added.")
    return(df)
  }

  # Accept and validate degree program (non-empty string, normalized uppercase)
  program <- toupper(trimws(readline("Program (e.g., BSIT, BSCS, BSIS): ")))
  if (!nzchar(program)) {
    message("Invalid program. Program cannot be empty. No record added.")
    return(df)
  }

  # Accept and validate academic year level (integer from 1 to 4)
  year_input <- trimws(readline("Year level (1-4): "))
  year_num <- suppressWarnings(as.numeric(year_input))
  if (!nzchar(year_input) || is.na(year_num) || !is.finite(year_num) ||
      year_num != floor(year_num) || !(as.integer(year_num) %in% 1L:4L)) {
    message("Invalid year level. Must be a whole number from 1 to 4. No record added.")
    return(df)
  }
  year_level <- as.integer(year_num)

  # Accept midterm and final exam grades (0.00 to 100.00)
  mid <- suppressWarnings(
    as.numeric(trimws(readline("Midterm grade (0-100): ")))
  )
  exam <- suppressWarnings(
    as.numeric(trimws(readline("Final exam grade (0-100): ")))
  )

  # Validate grades and compute FinalAverage & Remarks via shared compute_grades()
  g <- tryCatch(
    compute_grades(mid, exam),
    error = function(e) {
      message(conditionMessage(e), " No record added.")
      NULL
    }
  )

  if (is.null(g)) {
    return(df)
  }

  # Accept and validate attendance rate (0.0 to 100.0)
  attendance <- suppressWarnings(
    as.numeric(trimws(readline("Attendance rate (0-100): ")))
  )
  if (length(attendance) != 1L || !is.finite(attendance) ||
      attendance < 0 || attendance > 100) {
    message("Invalid attendance rate. Must be a number from 0 to 100. No record added.")
    return(df)
  }

  # Build new record with auto-incremented StudentId and current Sys.Date()
  new_record <- data.frame(
    StudentId      = next_id,
    FullName       = full_name,
    Program        = program,
    YearLevel      = year_level,
    MidtermGrade   = mid,
    FinalExamGrade = exam,
    AttendanceRate = attendance,
    FinalAverage   = g$FinalAverage,
    Remarks        = g$Remarks,
    DateRecorded   = Sys.Date(),
    stringsAsFactors = FALSE
  )

  df <- rbind(df, new_record)

  message("Record added successfully.")
  print(new_record, row.names = FALSE)

  df
}


# VIEW ALL STUDENT RECORDS (READ)

view_records <- function(df) {

  # Check if dataset is empty
  if (is.null(df) || !nrow(df)) {
    message("No records available.")
    return(invisible(df))
  }

  cat(sprintf("\n--- Student Records (Total: %d) ---\n", nrow(df)))
  print(df, row.names = FALSE)

  invisible(df)
}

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

if (interactive()) {
  main_menu()
}
