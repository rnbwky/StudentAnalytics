# StudentAnalytics

**Student Performance & Academic Analytics System**

StudentAnalytics is a console-based R application for maintaining student academic records and converting them into actionable performance summaries. It brings record management, weighted grade computation, descriptive statistics, and visual reporting together in a single workflow.

The application was developed as a final project for R Programming at the Polytechnic University of the Philippines. It is designed for local use and academic demonstration, with CSV-based persistence rather than a database or web server.

## Core capabilities

| Capability | Description |
| --- | --- |
| Student record management | Add, view, search, filter, update, and delete student records through an interactive console menu. |
| Input validation | Validate names, program values, year levels, grades, attendance rates, and student IDs before modifying records. |
| Grade computation | Calculate weighted final averages and automatically determine whether students passed or failed. |
| CSV persistence | Save the active dataset to a local CSV file and restore it when needed. |
| Descriptive analytics | Produce overall and per-program statistics for academic performance and passing rates. |
| Visual reporting | Generate a grouped pass/fail bar chart and an attendance-versus-grade scatter plot with a fitted regression trendline. |

## Getting started

### Prerequisites

- R
- RStudio (recommended)
- Git, for cloning and contributing to the repository

The application uses base R for its console workflow and CSV operations, `dplyr` for data manipulation and grouped aggregation, and `ggplot2` for visualization.

### Installation

Clone the repository and open the project directory.

```bash
git clone https://github.com/rnbwky/StudentAnalytics.git
cd StudentAnalytics
```

Install the required R packages once, using the RStudio console:

```r
install.packages(c("dplyr", "ggplot2"))
```

### Run the application

1. Open `main.R` in RStudio.
2. Set the working directory to the project root using **Session > Set Working Directory > To Source File Location**.
3. Click **Source**, or enter the following command in an interactive R session:

```r
source("main.R")
```

The system initializes an empty student dataset and displays the interactive menu. To restore the demonstration records or a previously saved dataset, select Option 7.

> Use an interactive R session. Running the script with `Rscript main.R` will not launch the menu because the entry point checks `interactive()`.

## Application workflow

| Option | Operation |
| :---: | --- |
| 1 | Add a student record |
| 2 | View all student records |
| 3 | Search or filter by program and/or remarks |
| 4 | Update a student's midterm and final exam grades |
| 5 | Delete a student record after confirmation |
| 6 | Save the active dataset to CSV |
| 7 | Load records from CSV |
| 8 | Generate the overall and per-program statistical summary |
| 9 | Generate and export the two analytical visualizations |
| 0 | Exit the application |

For a quick demonstration of the analytics module, select **7 > 8 > 9** to load the sample data, compute the statistics, and generate the PNG files.

Records are held in memory during a session. Select Option 6 before exiting to persist changes. Loading a CSV replaces the currently active dataset.

## Data model

The application uses a ten-column `student_records` data frame as its primary data structure.

| Field | R data type | Description and validation |
| --- | --- | --- |
| `StudentId` | Integer | Automatically generated record identifier, starting at 2026001. |
| `FullName` | Character | Non-empty student name. |
| `Program` | Character | Non-empty degree program; normalized to uppercase when adding records. |
| `YearLevel` | Integer | Whole number from 1 to 4. |
| `MidtermGrade` | Numeric | Midterm grade from 0 to 100. |
| `FinalExamGrade` | Numeric | Final examination grade from 0 to 100. |
| `AttendanceRate` | Numeric | Class attendance percentage from 0 to 100. |
| `FinalAverage` | Numeric | Computed weighted final grade. |
| `Remarks` | Character | Automatically assigned status: `Passed` or `Failed`. |
| `DateRecorded` | Date | Date the record was created using `Sys.Date()`. |

### Grade computation

The final average is calculated using a 40% midterm and 60% final examination weighting:

```text
Final Average = (Midterm Grade × 0.40) + (Final Exam Grade × 0.60)
```

A final average of **75.00 or higher** is classified as Passed. An average below 75.00 is classified as Failed. When grades are updated, the system recalculates both the final average and the corresponding remarks using the same computation function.

## Analytics and reporting

### Descriptive statistics

The statistical module calculates the following measures for the entire dataset and for each degree program.

| Metric | Interpretation |
| --- | --- |
| Student count | Number of records included in the summary. |
| Mean | Average final grade. |
| Median | Middle value of the ordered final grades. |
| Standard deviation | Sample measure of variation in final grades. |
| Highest and lowest grades | Maximum and minimum final averages. |
| Passing rate | Percentage of records with Passed remarks. |

Standard deviation is displayed as `NA` for a group containing only one student, rather than reporting an undefined value as zero. An empty dataset produces an informative message instead of a statistical result.

Using the included nine-record demonstration dataset, the expected overall summary is:

| Students | Mean | Median | SD | Highest | Lowest | Pass rate |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 9 | 79.62 | 80.00 | 8.37 | 92.40 | 67.40 | 66.67% |

These figures are specific to the demonstration dataset; the application recalculates them from the currently loaded records.

### Visualization outputs

Both charts are generated dynamically from the active dataset and written as 300-DPI PNG files in the `plots/` directory.

**Passed vs. Failed Students by Program**

![Grouped bar chart of passed and failed student counts by degree program](plots/passed_failed_by_program.png)

The grouped horizontal bar chart compares student outcome counts by program, with directly labeled counts and pass-rate context. Programs are ordered by their passing rate.

**Attendance Rate vs. Final Average**

![Scatter plot of attendance rate against final average with a linear regression trendline](plots/attendance_vs_final_average.png)

The scatter plot displays each student's observed attendance rate and final average. A single ordinary least-squares regression is fitted across the records when there are at least two distinct attendance rates. When sufficiently varied data are available, the chart also reports the model's R-squared value.

The regression describes an observed association and does not establish causation.

## Repository structure

```text
StudentAnalytics/
├── main.R                              # Application and analytics modules
├── data/
│   ├── student_records.csv             # Sample or saved student records
│   └── README.md                       # Demonstration data notice
├── plots/
│   ├── passed_failed_by_program.png    # Program-level outcome chart
│   └── attendance_vs_final_average.png # Attendance and grade relationship
├── .gitignore
└── README.md
```

The `data/` and `plots/` directories are created automatically when their respective save operations are executed if they do not already exist. The PNGs are regenerated when Option 9 is selected.

## Data handling

The included CSV is a synthetic demonstration dataset. Its grades, attendance rates, programs, year levels, and remarks are illustrative and must not be treated as actual academic records. Do not publish real student academic information or names without appropriate authorization.

## Contributors

**Group 3 | Polytechnic University of the Philippines**

| Contributor | Project responsibility |
| --- | --- |
| Kyla Mae C. Guanzon | Project lead, data structure, CSV persistence, and system integration |
| Joshua Allan P. Pagallaman | Create and read operations, input validation |
| Merille Janine O. Pepito | Search, filtering, update, and delete operations |
| John Carlo C. Layesa | Descriptive analytics, ggplot2 visualizations, and analytical interpretation |
| Angel Rose M. Palazo | End-to-end testing and project documentation |

Development contributions are maintained on individual branches and integrated into the main branch through GitHub pull requests.
