
################################################################################
# REPLICATION PACKAGE
# Run from the project root in a fresh R session.
################################################################################

start_time <- Sys.time()

# Select stages (1:3 for full replication)
stages <- 1:3

scripts <- c(
  "01_MEASUREMENT_MODELS.R",
  "02_EMPIRICAL_ANALYSIS.R",
  "03_DESCRIPTIVE_STATISTICS.R"
)

################################################################################
# 1. CHECK REQUIRED PACKAGES
################################################################################

packages <- list(
  c("lavaan", "semTools", "dplyr", "tibble",
    "officer", "flextable"),
  c("lavaan", "dplyr", "tidyr", "tibble",
    "officer", "flextable", "future",
    "future.apply", "nnet", "marginaleffects"),
  c("dplyr", "tidyr", "tibble",
    "officer", "flextable")
)

needed <- unique(unlist(packages[stages]))

missing <- needed[
  !vapply(needed, requireNamespace,
          logical(1), quietly = TRUE)
]

if (length(missing)) {
  stop("Missing required packages: ",
       paste(missing, collapse = ", "))
}

################################################################################
# 2. CHECK INPUT FILES
################################################################################

input_files <- c(
  file.path("Data", "emta.rds"),
  scripts[stages]
)

missing_files <- input_files[!file.exists(input_files)]

if (length(missing_files)) {
  stop("Missing input files:\n",
       paste(missing_files, collapse = "\n"))
}

dir.create("Output", showWarnings = FALSE, recursive = TRUE)

################################################################################
# 3. RUN SELECTED STAGES
################################################################################

for (i in stages) {
  
  stage_start <- Sys.time()
  
  message("\n", strrep("=", 70))
  message("Running: ", scripts[i])
  message(strrep("=", 70))
  
  tryCatch(
    source(
      scripts[i],
      local = new.env(parent = globalenv()),
      encoding = "UTF-8"
    ),
    error = function(e) {
      stop(
        "Error in ", scripts[i], ":\n",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  
  elapsed <- difftime(
    Sys.time(), stage_start, units = "mins"
  )
  
  message(
    "Completed: ", scripts[i],
    " (", round(as.numeric(elapsed), 2), " minutes)"
  )
}

################################################################################
# 4. CHECK OUTPUT FILES
################################################################################

if (identical(stages, 1:3)) {
  
  expected_files <- file.path(
    "Output",
    c(
      paste0("Table_", 1:6, ".docx"),
      paste0("Table_T", 1:22, ".docx"),
      "Tables.docx",
      "Online_Appendix_Tables.docx"
    )
  )
  
  missing_output <- expected_files[
    !file.exists(expected_files)
  ]
  
  if (length(missing_output)) {
    stop("Missing output files:\n",
         paste(missing_output, collapse = "\n"))
  }
  
  message("\nAll 28 individual tables and both ",
          "combined documents are available.")
}

################################################################################
# 5. SAVE SESSION INFORMATION
################################################################################

writeLines(
  capture.output(sessionInfo()),
  file.path("Output", "sessionInfo.txt")
)

################################################################################
# 6. COMPLETION MESSAGE
################################################################################

total_time <- difftime(
  Sys.time(), start_time, units = "mins"
)

message("\n", strrep("=", 70))
message("Selected stages completed successfully.")
message("Total execution time: ",
        round(as.numeric(total_time), 2), " minutes.")
message("Results are available in the Output folder.")
message(strrep("=", 70))
