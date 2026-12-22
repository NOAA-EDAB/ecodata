# Ingest and process Crew Survey data

# Define input path
raw.dir <- here::here("data-raw")
crew_survey_rds <- "crew_survey.rds"

get_crew_survey <- function(save_clean = F) {
  # Read in original Crew Survey data file
  crew_survey <- readRDS(file.path(raw.dir, crew_survey_rds))

  if (save_clean) {
    usethis::use_data(crew_survey, overwrite = T)
  } else {
    return(crew_survey)
  }
}
get_crew_survey(save_clean = T)
