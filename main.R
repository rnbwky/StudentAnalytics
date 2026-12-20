library(dplyr)
library(ggplot2)

csv_path <- "data/student_records.csv"

# EMPTY 10-COLUMN DATA FRAME INITIALIZATION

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

# CSV PERSISTENCE (SAVE AND LOAD)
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

# DESCRIPTIVE STATISTICAL SUMMARY

summary_stats <- function(df) {

  # Check if dataset is empty
  if (is.null(df) || !nrow(df)) {
    message("No records available for statistical analysis.")
    return(invisible(NULL))
  }

  # Check required values before computing statistics
  if (any(!is.finite(df$FinalAverage)) ||
      anyNA(df$Program) || any(!nzchar(trimws(df$Program))) ||
      any(!df$Remarks %in% c("Passed", "Failed"))) {
    message("Invalid student records. Check FinalAverage, Program and Remarks.")
    return(invisible(NULL))
  }

  # Compute the same descriptive statistics for overall and grouped records
  summarise_grades <- function(records) {
    records %>%
      summarise(
        Students     = n(),
        Mean         = round(mean(FinalAverage), 2),
        Median       = round(median(FinalAverage), 2),
        SD           = round(sd(FinalAverage), 2),
        Highest      = round(max(FinalAverage), 2),
        Lowest       = round(min(FinalAverage), 2),
        `PassRate (%)` = round(mean(Remarks == "Passed") * 100, 2),
        .groups = "drop"
      )
  }

  # Compute overall statistical summary
  overall <- summarise_grades(df)

  # Compute statistical summary per degree program
  per_program <- df %>%
    group_by(Program) %>%
    summarise_grades()

  # Display both summaries in the console
  cat("\n--- Overall Statistical Summary ---\n")
  print(as.data.frame(overall), row.names = FALSE)

  cat("\n--- Statistical Summary by Program ---\n")
  print(as.data.frame(per_program), row.names = FALSE)

  # Sample standard deviation is undefined for fewer than two records
  if (anyNA(overall$SD) || anyNA(per_program$SD)) {
    cat("\nNote: SD is NA for a group with only one student.\n")
  }

  invisible(list(overall = overall, per_program = per_program))
}


# GGPLOT2 DATA VISUALIZATION

generate_plots <- function(df) {

  # Check if dataset is empty
  if (is.null(df) || !nrow(df)) {
    message("No records available for visualization.")
    return(invisible(NULL))
  }

  # Check required values before generating plots
  if (any(!is.finite(df$FinalAverage)) ||
      any(!is.finite(df$AttendanceRate)) ||
      anyNA(df$Program) || any(!nzchar(trimws(df$Program))) ||
      any(!df$Remarks %in% c("Passed", "Failed"))) {
    message("Invalid student records. Check grades, attendance, program and remarks.")
    return(invisible(NULL))
  }

  # Create the plots directory if it does not exist
  if (!dir.exists("plots")) {
    dir.create("plots", recursive = TRUE)
  }

  # Corporate analytics theme with accessible outcome colors
  status_colors <- c("Passed" = "#087F83", "Failed" = "#BC593D")
  ink <- "#18334B"
  muted <- "#52677A"
  canvas <- "#F5F8FA"

  chart_theme <- theme_minimal(base_size = 12, base_family = "sans") +
    theme(
      plot.background = element_rect(fill = canvas, color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.title.position = "plot",
      plot.title = element_text(size = 20, face = "bold", color = ink,
                                margin = margin(b = 7)),
      plot.subtitle = element_text(size = 11.5, color = muted,
                                   margin = margin(b = 15)),
      plot.caption.position = "plot",
      plot.caption = element_text(size = 9, color = muted, hjust = 0,
                                  lineheight = 1.25, margin = margin(t = 14)),
      axis.title = element_text(size = 11, face = "bold", color = ink),
      axis.text = element_text(size = 10.5, color = muted),
      axis.title.x = element_text(margin = margin(t = 10)),
      axis.title.y = element_text(margin = margin(r = 10)),
      axis.line = element_line(color = "#D0DBE3", linewidth = 0.4),
      panel.grid.major = element_line(color = "#E3EAF0", linewidth = 0.45),
      panel.grid.minor = element_blank(),
      legend.position = "top",
      legend.justification = "left",
      legend.background = element_rect(fill = canvas, color = NA),
      legend.key = element_rect(fill = canvas, color = NA),
      legend.title = element_blank(),
      legend.text = element_text(size = 11, color = ink),
      legend.margin = margin(b = 5),
      plot.margin = margin(22, 26, 20, 24)
    )

  # Derive program pass rates and sort programs by performance
  program_stats <- df %>%
    group_by(Program) %>%
    summarise(
      Students = n(),
      PassRate = mean(Remarks == "Passed") * 100,
      .groups = "drop"
    ) %>%
    arrange(desc(PassRate), Program)

  program_labels <- setNames(
    sprintf("%s\n%.1f%% pass | n = %d",
            as.character(program_stats$Program), program_stats$PassRate,
            program_stats$Students),
    as.character(program_stats$Program)
  )

  plot_data <- df %>%
    mutate(
      Program = factor(Program, levels = rev(as.character(program_stats$Program))),
      Remarks = factor(Remarks, levels = c("Passed", "Failed"))
    )

  # Count both outcomes per program, including zero counts
  pass_fail_counts <- plot_data %>%
    mutate(Remarks = factor(Remarks, levels = c("Failed", "Passed"))) %>%
    count(Program, Remarks, .drop = FALSE)

  passed <- sum(df$Remarks == "Passed")
  total <- nrow(df)
  overall_pass_rate <- passed / total * 100

  # Horizontal grouped bar chart with directly labeled counts and pass rates
  bar_plot <- ggplot(pass_fail_counts, aes(x = Program, y = n, fill = Remarks)) +
    geom_col(position = position_dodge(width = 0.78), width = 0.63) +
    geom_text(
      aes(label = n),
      position = position_dodge(width = 0.78),
      hjust = -0.28, size = 4.4, fontface = "bold", color = ink
    ) +
    scale_fill_manual(values = status_colors, breaks = c("Passed", "Failed"),
                      drop = FALSE) +
    scale_x_discrete(labels = program_labels) +
    scale_y_continuous(
      breaks = function(limits) {
        ticks <- pretty(limits)
        ticks[ticks >= 0 & ticks == floor(ticks)]
      },
      limits = c(0, NA),
      expand = expansion(mult = c(0, 0.22))
    ) +
    coord_flip() +
    labs(
      title = "Passed vs. Failed Students by Program",
      subtitle = sprintf("%.1f%% overall pass rate  |  %d of %d students passed",
                         overall_pass_rate, passed, total),
      x = NULL,
      y = "Number of Students",
      fill = "Remarks",
      caption = "Pass rates show the percentage of students in each program with a final average of 75 or higher."
    ) +
    chart_theme +
    theme(
      panel.grid.major.y = element_blank(),
      axis.text.y = element_text(size = 11, face = "bold", color = ink,
                                 lineheight = 1.18, margin = margin(r = 8))
    )

  # Scatter plot: focus on observed grades and one fitted trendline
  scatter_plot <- ggplot(plot_data, aes(x = AttendanceRate, y = FinalAverage))

  trend_available <- n_distinct(df$AttendanceRate) >= 2L
  scatter_subtitle <- sprintf("%d students", total)
  scatter_caption <- "Each point represents one student."

  # Display the model fit without additional bands or benchmark overlays
  if (trend_available) {
    fit <- lm(FinalAverage ~ AttendanceRate, data = plot_data)

    if (total >= 3L && n_distinct(df$FinalAverage) >= 2L) {
      r_squared <- suppressWarnings(summary(fit)$r.squared)
      if (is.finite(r_squared)) {
        scatter_subtitle <- sprintf("R\u00b2 = %.3f  |  %d students",
                                    r_squared, total)
      }
    }

    # Draw one thin regression line behind the student observations
    scatter_plot <- scatter_plot +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                  color = "#8297A8", linewidth = 0.75)

    scatter_caption <- paste0(
      "Each point represents one student. Solid line: fitted linear regression.",
      "\nThe observed association does not imply causation."
    )
  } else {
    message("Trendline unavailable: at least two distinct attendance rates are required.")
    scatter_subtitle <- paste(scatter_subtitle, "| Trendline unavailable")
  }

  # Use smaller, uniform markers to keep the scatter plot uncluttered
  scatter_plot <- scatter_plot +
    geom_point(shape = 21, size = 3.1, fill = "#2C6282",
               color = "white", stroke = 0.4, alpha = 1) +
    scale_x_continuous(
      labels = function(x) paste0(x, "%"),
      breaks = function(limits) pretty(limits, n = 6),
      expand = expansion(mult = c(0.065, 0.065))
    ) +
    scale_y_continuous(
      breaks = function(limits) pretty(limits, n = 6),
      expand = expansion(mult = c(0.07, 0.09))
    ) +
    labs(
      title = "Attendance Rate vs. Final Average",
      subtitle = scatter_subtitle,
      x = "Attendance Rate (%)",
      y = "Final Average",
      caption = scatter_caption
    ) +
    chart_theme +
    theme(
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(color = "#E7EDF1", linewidth = 0.4),
      legend.position = "none"
    )

  # Save both required plots as high-resolution PNG files
  bar_path <- file.path("plots", "passed_failed_by_program.png")
  scatter_path <- file.path("plots", "attendance_vs_final_average.png")

  ggsave(bar_path, plot = bar_plot, width = 9.5, height = 6,
         units = "in", dpi = 300, bg = canvas)
  ggsave(scatter_path, plot = scatter_plot, width = 9.5, height = 6,
         units = "in", dpi = 300, bg = canvas)

  # Display both plots in the RStudio Plots pane
  print(bar_plot)
  print(scatter_plot)

  cat("\nCorporate-style plots saved successfully:\n")
  cat(bar_path, "\n")
  cat(scatter_path, "\n")

  invisible(list(bar_plot = bar_plot, scatter_plot = scatter_plot))
}

# MAIN MENU (INTERACTIVE CONSOLE INTERFACE)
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
