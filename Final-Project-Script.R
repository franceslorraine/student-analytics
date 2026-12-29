# ================================
# Initialization
# ================================

# Global variables
action <- "I"
file_name <- "student_records.csv"
in_memory_df <- NULL

# Initialize data
initialize <- function() {
  # Install and load necessary libraries
  if (!require(dplyr) || !require(ggplot2)) {
    install.packages(c("dplyr", "ggplot2"))
  }
  
  library(dplyr)
  library(ggplot2)
  
  # Data model specifications (column names)
  student_df <- data.frame(
    StudentId = integer(),
    FullName = character(),
    Program = character(),
    YearLevel = integer(),
    MidtermGrade = numeric(),
    FinalExamGrade = numeric(),
    AttendanceRate = numeric(),
    FinalAverage = numeric(),
    Remarks = character(),
    DateRecorded = as.Date(character())
  )
  
  if (!file.exists(file_name)) write.csv(student_df, file_name, row.names = FALSE)
  
  if (NROW(in_memory_df) == 0) {
    persistent_df <- load_from_csv()
    assign("in_memory_df", persistent_df, envir = globalenv())
  }
}

# Optional seeder (for faster demo)
seed_student_df <- function() {
  seeded_rows <- data.frame(
    StudentId = as.integer(c(
      2026001, 2026002, 2026003, 2026004, 2026005,
      2026006, 2026007, 2026008, 2026009, 2026010
    )),
    FullName = c(
      "Camille Santos",
      "Rafael Mendoza",
      "Bianca Cruz",
      "Marco Villanueva",
      "Sofia Reyes",
      "Gabriel Lim",
      "Denise Navarro",
      "Kenneth Tan",
      "Patricia Bautista",
      "Adrian Ramos"
    ),
    Program = c(
      rep("BSIT", 5),
      rep("BSCS", 5)
    ),
    YearLevel = as.integer(c(1, 2, 2, 3, 4, 1, 2, 3, 3, 4)),
    MidtermGrade = c(88.5, 79.0, 91.0, 72.5, 84.0, 94.0, 76.5, 85.0, 68.0, 89.5),
    FinalExamGrade = c(90.5, 76.0, 93.0, 70.5, 86.0, 96.0, 73.5, 83.0, 66.0, 91.5),
    AttendanceRate = c(96.0, 85.0, 98.0, 78.0, 92.0, 99.0, 81.0, 90.0, 72.0, 95.0),
    FinalAverage = c(89.5, 77.5, 92.0, 71.5, 85.0, 95.0, 75.0, 84.0, 67.0, 90.5),
    Remarks = c(
      "Passed", "Passed", "Passed", "Failed", "Passed",
      "Passed", "Passed", "Passed", "Failed", "Passed"
    ),
    DateRecorded = as.Date(c(
      "2026-09-14", "2026-09-15", "2026-09-16", "2026-09-17", "2026-09-18",
      "2026-09-14", "2026-09-15", "2026-09-16", "2026-09-17", "2026-09-18"
    )),
    stringsAsFactors = FALSE
  )
  
  assign("in_memory_df", seeded_rows, envir = globalenv())
}

# ================================
# Helper/Util Functions
# ================================

# Menu
show_menu <- function() {
  print("Student Performance & Academic Analytics System")
  print("Available Actions")
  print("1 - Add Record")
  print("2 - View All Records")
  print("3 - Filter or Search a Record")
  print("4 - Update Grades")
  print("5 - Delete Record")
  print("6 - Save to CSV")
  print("7 - Load from CSV (Automatic upon startup)")
  print("8 - Statistical Summary")
  print("9 - Data Visualization")
  print("Q - Quit")
}

# Unique ID generator
# Unique ID generator
generate_uuid <- function() {
  
  existing <- in_memory_df
  current_year <- format(Sys.Date(), "%Y")
  
  # Get existing Student IDs as character values
  existing_ids <- as.character(existing$StudentId)
  
  # Filter IDs generated within the current year
  current_year_ids <- existing_ids[
    startsWith(existing_ids, current_year)
  ]
  
  # Generate the next sequential number
  if (length(current_year_ids) == 0) {
    
    next_num <- 1
    
  } else {
    
    suffixes <- as.integer(
      substring(current_year_ids, 5)
    )
    
    next_num <- max(suffixes, na.rm = TRUE) + 1
    
  }
  
  # Combine year and sequential number
  return(as.integer(
    paste0(current_year, sprintf("%03d", next_num))
  ))
}

# ================================
# CSV Persistence
# ================================

# Load and read csv file
load_from_csv <- function(csv_file = file_name) {
  
  loaded_df <- read.csv(
    file = csv_file,
    stringsAsFactors = FALSE
  )
  
  # Preserve the required data types when CSV is empty
  if (nrow(loaded_df) == 0) {
    
    loaded_df <- data.frame(
      StudentId = integer(),
      FullName = character(),
      Program = character(),
      YearLevel = integer(),
      MidtermGrade = numeric(),
      FinalExamGrade = numeric(),
      AttendanceRate = numeric(),
      FinalAverage = numeric(),
      Remarks = character(),
      DateRecorded = as.Date(character())
    )
    
  } else {
    
    # Ensure columns follow the required data types
    loaded_df$StudentId <- as.integer(loaded_df$StudentId)
    loaded_df$FullName <- as.character(loaded_df$FullName)
    loaded_df$Program <- as.character(loaded_df$Program)
    loaded_df$YearLevel <- as.integer(loaded_df$YearLevel)
    loaded_df$MidtermGrade <- as.numeric(loaded_df$MidtermGrade)
    loaded_df$FinalExamGrade <- as.numeric(loaded_df$FinalExamGrade)
    loaded_df$AttendanceRate <- as.numeric(loaded_df$AttendanceRate)
    loaded_df$FinalAverage <- as.numeric(loaded_df$FinalAverage)
    loaded_df$Remarks <- as.character(loaded_df$Remarks)
    loaded_df$DateRecorded <- as.Date(
      as.character(loaded_df$DateRecorded),
      format = "%Y-%m-%d"
    )
    
  }
  
  assign("in_memory_df", loaded_df, envir = globalenv())
  
  print(sprintf("Data loaded from %s", csv_file))
  
  return(in_memory_df)
}

# Save in-memory df to csv file
save_to_csv <- function(df = in_memory_df, csv_file = file_name) {
  write.csv(df, file = csv_file, row.names = FALSE)
  print(sprintf("Data saved to %s", csv_file))
}

# ================================
# CRUD Functions
# ================================

# Add Record
add_record <- function() {
  # Get input data with validations
  print("Please fill out all necessary student data below.")
  
  full_name <- ""
  while(nchar(trimws(full_name)) == 0) {
    full_name <- readline(prompt = "Full name: ")
  }
  
  program <- ""
  while(nchar(trimws(program)) == 0) {
    program <- readline(prompt = "Program: ")
  }
  
  year_level <- NA
  while(is.na(year_level) || year_level < 1 || year_level > 4) {
    year_level <- suppressWarnings(as.integer(readline(prompt = "Year Level (1 - 4): ")))
    if (is.na(year_level) || year_level < 1 || year_level > 4) print("Invalid. Enter a whole number between 1 and 4.")
  }
  
  midterm_grade <- NA
  while(is.na(midterm_grade) || midterm_grade < 0 || midterm_grade > 100) {
    midterm_grade <- suppressWarnings(as.numeric(readline(prompt = "Midterm Grade (0.00 - 100.00): ")))
    if (is.na(midterm_grade) || midterm_grade < 0 || midterm_grade > 100) print("Invalid. Enter a number between 0 and 100.")
  }
  
  final_exam_grade <- NA
  while(is.na(final_exam_grade) || final_exam_grade < 0 || final_exam_grade > 100) {
    final_exam_grade <- suppressWarnings(as.numeric(readline(prompt = "Final Exam Grade (0.00 - 100.00): ")))
    if (is.na(final_exam_grade) || final_exam_grade < 0 || final_exam_grade > 100) print("Invalid. Enter a number between 0 and 100.")
  }
  
  attendance_rate <- NA
  while(is.na(attendance_rate) || attendance_rate < 0 || attendance_rate > 100) {
    attendance_rate <- suppressWarnings(as.numeric(readline(prompt = "Attendance Rate (0.00 - 100.00): ")))
    if (is.na(attendance_rate) || attendance_rate < 0 || attendance_rate > 100) print("Invalid. Enter a number between 0 and 100.")
  }
  
  final_average <- (midterm_grade * 0.40) + (final_exam_grade * 0.60)
  remarks <- if (final_average >= 75.00) "Passed" else "Failed"
  
  # Append to existing CSV
  new_student <- data.frame(
    StudentId = generate_uuid(),
    FullName = full_name,
    Program = program,
    YearLevel = year_level,
    MidtermGrade = midterm_grade,
    FinalExamGrade = final_exam_grade,
    AttendanceRate = attendance_rate,
    FinalAverage = final_average,
    Remarks = remarks,
    DateRecorded = Sys.Date(),
    stringsAsFactors = FALSE
  )
  
  assign("in_memory_df", rbind(in_memory_df, new_student), envir = globalenv())
}

# View All Records
view_records <- function() {
  View(in_memory_df)
}

# Search or Filter Records
search_records <- function() {
  print("Filter or Search by Program or Remarks.")
  program <- readline(prompt = "Program (optional): ")
  remarks <- readline(prompt = "Remarks (optional): ")
  
  student_df <- in_memory_df
  
  conditions <- list()
  if(nzchar(program)) conditions$Program <- rlang::expr(Program == !!program) # !! to inject user input
  if(nzchar(remarks)) conditions$Remarks <- rlang::expr(Remarks == !!remarks)
  
  filtered_student_df <- student_df |> filter(!!!unname(conditions)) # Spread the list of conditions to individual args and unname it
  View(filtered_student_df)
}

# Update Grades
update_grades <- function() {
  student_id <- NA
  while(is.na(student_id)) {
    student_id <- suppressWarnings(as.integer(readline(prompt = "Enter Student ID: ")))
    if (is.na(student_id)) print("Please enter a valid numeric Student ID.")
  }
  
  if (!student_id %in% in_memory_df$StudentId) {
    print("Student ID not found.")
    return(invisible(NULL))
  }
  
  midterm_grade <- NA
  while(is.na(midterm_grade) || midterm_grade < 0 || midterm_grade > 100) {
    midterm_grade <- suppressWarnings(as.numeric(readline(prompt = "Midterm Grade (0.00 - 100.00): ")))
    if (is.na(midterm_grade) || midterm_grade < 0 || midterm_grade > 100) print("Invalid. Enter a number between 0 and 100.")
  }
  
  final_exam_grade <- NA
  while(is.na(final_exam_grade) || final_exam_grade < 0 || final_exam_grade > 100) {
    final_exam_grade <- suppressWarnings(as.numeric(readline(prompt = "Final Exam Grade (0.00 - 100.00): ")))
    if (is.na(final_exam_grade) || final_exam_grade < 0 || final_exam_grade > 100) print("Invalid. Enter a number between 0 and 100.")
  }
  
  final_average <- (midterm_grade * 0.40) + (final_exam_grade * 0.60)
  remarks <- if (final_average >= 75.00) "Passed" else "Failed"
  
  in_memory_df$MidtermGrade[in_memory_df$StudentId == student_id] <<- midterm_grade
  in_memory_df$FinalExamGrade[in_memory_df$StudentId == student_id] <<- final_exam_grade
  in_memory_df$FinalAverage[in_memory_df$StudentId == student_id] <<- final_average
  in_memory_df$Remarks[in_memory_df$StudentId == student_id] <<- remarks
  
  print(sprintf("Student %s grades are updated.", student_id))
}

# Delete a record
delete_record <- function() {
  student_id <- NA
  while(is.na(student_id)) {
    student_id <- suppressWarnings(as.integer(readline(prompt = "Enter Student ID: ")))
    if (is.na(student_id)) print("Please enter a valid numeric Student ID.")
  }
  
  if (!student_id %in% in_memory_df$StudentId) {
    print("Student ID not found.")
    return(invisible(NULL))
  }
  
  confirmation <- ""
  while(confirmation != "Y" && confirmation != "N") {
    confirmation <- suppressWarnings(as.character(readline(prompt = sprintf("Delete record of student %s [Y/N]? ", student_id))))
    if (confirmation != "Y" && confirmation != "N") print("Enter Y or N.")
  }
  
  if (confirmation == "Y") {
    assign("in_memory_df", in_memory_df[which(in_memory_df$StudentId != student_id), , drop = FALSE], envir = globalenv())
    print(nrow(in_memory_df))
    print(sprintf("Record %s deleted. Save to CSV via 'S' action.", student_id))
  } else {
    print("Record deletion cancelled.")
  }
}

# ================================
# Statistical Summary Modules
# ================================

compute_summary_metrics <- function(df) {
  df |>
    dplyr::summarise(
      Records = dplyr::n(),
      Mean = mean(FinalAverage, na.rm = TRUE),
      Median = stats::median(FinalAverage, na.rm = TRUE),
      SD = format(round(stats::sd(FinalAverage, na.rm = TRUE), 2), nsmall = 2),
      HighestFinalAverage = max(FinalAverage, na.rm = TRUE),
      LowestFinalAverage = min(FinalAverage, na.rm = TRUE),
      PassingRate = mean(Remarks == "Passed", na.rm = TRUE) * 100
    )
}

summarize_overall <- function(df = in_memory_df) {
  if (nrow(df) == 0) {
    print("No records available for summary.")
    return(invisible(NULL))
  }
  summary_df <- compute_summary_metrics(df)
  print(summary_df)
  invisible(summary_df)
}

summarize_by_program <- function(df = in_memory_df) {
  if (nrow(df) == 0) {
    print("No records available for summary.")
    return(invisible(NULL))
  }
  
  summary_df <- df |> 
    dplyr::group_by(Program) |> 
    compute_summary_metrics() |> 
    ungroup()
  
  print(summary_df)
  invisible(summary_df)
}

statistical_summary <- function() {
  print("Statistical Summary Module")
  print("1 - Overall Summary")
  print("2 - Per-Program Summary")
  print("3 - Both")
  choice <- readline(prompt = "Select option [1/2/3]: ")
  
  switch(
    choice,
    "1" = summarize_overall(),
    "2" = summarize_by_program(),
    "3" = {
      summarize_overall()
      summarize_by_program()
    },
    print("Invalid option.")
  )
}

# ================================
# Data Visualization
# ================================

# Bar Chart: Passed vs Failed by Program
visualize_bar_chart <- function(
    df = in_memory_df,
    out_file = "passed_vs_failed_by_program.png"
) {
  
  if (nrow(df) == 0) {
    print("No records available for visualization.")
    return(invisible(NULL))
  }
  
  p <- ggplot(df, aes(x = Program, fill = Remarks)) +
    
    geom_bar(
      position = position_dodge(width = 0.85),
      width = 0.7
    ) +
    
    geom_text(
      stat = "count",
      aes(label = after_stat(count)),
      position = position_dodge(width = 0.85),
      vjust = -0.5,
      size = 4,
      fontface = "bold"
    ) +
    
    scale_fill_manual(
      values = c(
        "Failed" = "#E76F51",
        "Passed" = "#2A9D8F"
      )
    ) +
    
    scale_y_continuous(
      breaks = scales::breaks_pretty(),
      expand = expansion(mult = c(0, 0.15))
    ) +
    
    labs(
      title = "Student Performance by Academic Program",
      subtitle = "Distribution of passing and failing students",
      x = "Academic Program",
      y = "Number of Students",
      fill = "Academic Result"
    ) +
    
    theme_minimal(base_size = 12) +
    
    theme(
      plot.title = element_text(
        hjust = 0.5,
        face = "bold",
        size = 16
      ),
      plot.subtitle = element_text(
        hjust = 0.5,
        size = 10,
        color = "gray40"
      ),
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "gray25"),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(15, 20, 15, 20)
    )
  
  print(p)
  
  ggsave(
    filename = out_file,
    plot = p,
    width = 9,
    height = 6,
    dpi = 300
  )
  
  print(sprintf("Graph saved to %s", out_file))
}

# Scatter Plot: Attendance Rate vs Final Average
visualize_scatter_plot <- function(
    df = in_memory_df,
    out_file = "attendance_vs_final_average.png"
) {
  
  if (nrow(df) == 0) {
    print("No records available for visualization.")
    return(invisible(NULL))
  }
  
  p <- ggplot(
    df,
    aes(x = AttendanceRate, y = FinalAverage)
  ) +
    
    geom_point(
      color = "#2878B5",
      size = 3.5,
      alpha = 0.8
    ) +
    
    geom_smooth(
      method = "lm",
      formula = y ~ x,
      se = TRUE,
      color = "#E76F51",
      fill = "#E76F51",
      alpha = 0.15,
      linewidth = 1.2
    ) +
    
    scale_x_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20),
      labels = function(x) paste0(x, "%")
    ) +
    
    scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20)
    ) +
    
    labs(
      title = "Attendance and Academic Performance",
      subtitle = "Relationship between student attendance and final average",
      x = "Attendance Rate (%)",
      y = "Final Average",
      caption = "Each point represents one student. The line represents the linear regression trend."
    ) +
    
    theme_minimal(base_size = 12) +
    
    theme(
      plot.title = element_text(
        hjust = 0.5,
        face = "bold",
        size = 16
      ),
      plot.subtitle = element_text(
        hjust = 0.5,
        size = 10,
        color = "gray40"
      ),
      plot.caption = element_text(
        hjust = 0.5,
        size = 9,
        color = "gray50"
      ),
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "gray25"),
      panel.grid.minor = element_blank(),
      plot.margin = margin(15, 20, 15, 20)
    )
  
  print(p)
  
  ggsave(
    filename = out_file,
    plot = p,
    width = 9,
    height = 6,
    dpi = 300
  )
  
  print(sprintf("Graph saved to %s", out_file))
}NY

data_visualization <- function() {
  print("Data Visualization")
  print("1 - Bar Chart of Passed vs Failed Remarks")
  print("2 - Scatter Plot of AttendanceRate vs FinalAverage")
  print("3 - Both")
  choice <- readline(prompt = "Select option [1/2/3]: ")
  
  switch(
    choice,
    "1" = visualize_bar_chart(),
    "2" = visualize_scatter_plot(),
    "3" = {
      visualize_bar_chart()
      visualize_scatter_plot()
    },
    print("Invalid option.")
  )
}

# ================================
# Main Function
# ================================

initialize()

# Optional for faster live demo
is_seed_data <- readline(prompt = "Do you want to seed the data frame [Y/N]? ")
if (is_seed_data == "Y") seed_student_df()

while(action != "Q") {
  show_menu()
  action <- readline(prompt = "Enter your action: ")
  
  if (action == "Q") break
  
  switch(
    action,
    "1" = add_record(),
    "2" = view_records(),
    "3" = search_records(),
    "4" = update_grades(),
    "5" = delete_record(),
    "6" = save_to_csv(),
    "7" = load_from_csv(),
    "8" = statistical_summary(),
    "9" = data_visualization(),
    print(sprintf("Invalid action: %s", action))
  )
}