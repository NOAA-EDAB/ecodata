# Ingest and process Crew Survey data

# Define input path
raw.dir <- here::here("data-raw")
crew_survey_xlsx <- "2012_2024_Crew Survey SOE Dataset_01052026.xlsx"
crew_survey_index_file <- system.file(
  'extdata',
  'crew_survey_key.csv',
  package = 'ecodata'
)

get_crew_survey <- function(save_clean = F) {
  # Read in original Crew Survey data file
  crew_survey_raw <- readxl::read_xlsx(
    path = file.path(raw.dir, crew_survey_xlsx)
  )

  crew_survey_key <- read.csv(crew_survey_index_file)

  missing_from_key <- setdiff(names(crew_survey_raw), crew_survey_key$var_long)
  if (length(missing_from_key) > 0) {
    warning(
      "Columns in raw Excel not found in crew_survey_key.csv: ",
      paste(missing_from_key, collapse = ", ")
    )
  }

  #Key for city to EPU region
  port_names <- sort(unique(crew_survey_raw$`Primary Port Combined`))
  port_state_names <- sapply(port_names, function(x) {
    return(strsplit(x, split = ', ')[[1]][2])
  })

  port_region_key <- data.frame(port_state = sort(unique(port_state_names))) |>
    dplyr::mutate(
      EPU = dplyr::case_when(
        port_state %in% c('MD', 'NJ', 'NY', 'VA', 'NC') ~ 'MA',
        port_state %in% c('CT', 'MA', 'ME', 'NH', 'RI') ~ 'NE',
        TRUE ~ 'Other'
      )
    )
  colnames(port_region_key) <- c('Primary port state', 'EPU')

  crew_survey <- crew_survey_raw |>
    dplyr::mutate(
      ResponseID = c(1:nrow(crew_survey_raw)),
      Time = sub("-.*", "", `Survey wave`)
    ) |>
    dplyr::select(
      -`Subject number`,
      -`Case ID...2`,
      -`Case ID...3`,
      -`Survey wave`,
      -`Primary port state`,
      -`Primary port region`
    ) |>
    tidyr::separate(
      `Primary Port Combined`,
      into = c('port.city', 'Primary port state'),
      sep = ', ',
      remove = F
    ) |>
    dplyr::select(-port.city) |>
    dplyr::left_join(port_region_key) |>
    tidyr::pivot_longer(
      cols = -c(ResponseID, Time, EPU),
      names_to = "Var",
      values_to = "Value",
      values_transform = list(Value = as.character)
    ) |>
    dplyr::left_join(crew_survey_key, by = c('Var' = 'var_long')) |>
    dplyr::filter(EPU %in% c('MA', 'NE'))

  #Loop through metric 'types' and calculate stats on state and region level
  var_todo <- crew_survey |>
    dplyr::filter(!is.na(metric)) |>
    dplyr::distinct(
      Var,
      var_short,
      plot_group,
      type,
      metric,
      binary_yes,
      binary_no,
      likehart_direction
    )

  #Likehart Key
  likehart_names <- crew_survey |>
    dplyr::filter(type == 'likehart') |>
    dplyr::pull(Value) |>
    unique()

  likehart_key <- data.frame(Value = likehart_names) |>
    dplyr::mutate(
      Value.key = dplyr::case_when(
        Value %in%
          c(
            '1',
            'Very Dissatisfied',
            'Strongly Disagree',
            'Very Difficult'
          ) ~
          1,
        Value %in% c('2', 'Dissatisfied', 'Disagree', 'Difficult') ~ 2,
        Value %in% c('3', 'Neutral', 'Neither easy nor difficult') ~ 3,
        Value %in% c('4', 'Satisfied', 'Agree', 'Easy') ~ 4,
        Value %in% c('5', 'Very Satisfied', 'Strongly Agree', 'Very Easy') ~ 5,
        TRUE ~ NA
      )
    )

  out_ls <- list()
  for (i in 1:nrow(var_todo)) {
    this_key <- var_todo[i, ]

    this_var <- crew_survey |>
      dplyr::filter(var_short == this_key$var_short)

    if (this_key$type == 'categorical') {
      out_ls[[i]] <- this_var |>
        dplyr::group_by(EPU, Time, Value) |>
        dplyr::summarise(N = dplyr::n()) |>
        dplyr::group_by(EPU, Time) |>
        dplyr::mutate(total = sum(N)) |>
        dplyr::ungroup() |>
        dplyr::rename(Var_Answer = 'Value') |>
        dplyr::mutate(
          Value = N / total,
          Units = 'proportion responses',
          Var = this_key$var_short
        ) |>
        dplyr::select(
          Time,
          EPU,
          Var,
          Var_Answer,
          Value,
          Units
        )
    } else if (this_key$type == 'binary') {
      out_ls[[i]] <- this_var |>
        dplyr::mutate(
          Value = dplyr::case_when(
            Value %in% c(this_key$binary_yes, this_key$binary_no) ~ Value,
            is.na(Value) ~ NA,
            TRUE ~ 'Unspecified'
          )
        ) |>
        dplyr::group_by(EPU, Time, Value) |>
        dplyr::summarise(N = dplyr::n()) |>
        dplyr::group_by(EPU, Time) |>
        dplyr::mutate(total = sum(N)) |>
        dplyr::ungroup() |>
        dplyr::rename(Var_Answer = 'Value') |>
        dplyr::mutate(
          Value = N / total,
          Units = 'proportion responses',
          Var = this_key$var_short,
        ) |>
        dplyr::select(
          Time,
          EPU,
          Var,
          Var_Answer,
          Value,
          Units
        )
    } else if (this_key$type == 'likehart') {
      this_var.mean <- this_var |>
        dplyr::left_join(likehart_key) |>
        dplyr::group_by(EPU, Time) |>
        dplyr::summarise(Value = mean(Value.key, na.rm = T)) |>
        dplyr::ungroup() |>
        dplyr::mutate(
          Var_Answer = 'value',
          Units = paste0('mean:', this_key$likehart_direction)
        )
      this_var_prop <- this_var |>
        dplyr::group_by(EPU, Time, Value) |>
        dplyr::summarise(N = dplyr::n()) |>
        dplyr::group_by(EPU, Time) |>
        dplyr::mutate(total = sum(N)) |>
        dplyr::ungroup() |>
        dplyr::rename(Var_Answer = 'Value') |>
        dplyr::mutate(
          Value = N / total,
          Units = 'proportion responses',
        ) |>
        dplyr::select(EPU, Time, Var_Answer, Units, Value)

      out_ls[[i]] <- this_var.mean |>
        dplyr::bind_rows(this_var_prop) |>
        dplyr::mutate(Var = this_key$var_short) |>
        dplyr::select(
          Time,
          EPU,
          Var,
          Var_Answer,
          Value,
          Units
        )
    } else if (this_key$type == 'numeric') {
      out_ls[[i]] <- this_var |>
        dplyr::mutate(Value = as.numeric(Value)) |>
        dplyr::group_by(EPU, Time) |>
        dplyr::summarise(Value = mean(Value, na.rm = T)) |>
        dplyr::ungroup() |>
        dplyr::mutate(
          Var_Answer = 'value',
          Units = 'mean response',
          Var = this_key$var_short
        ) |>
        dplyr::select(
          Time,
          EPU,
          Var,
          Var_Answer,
          Value,
          Units
        )
    } else {
      warning(
        'Variable: ',
        this_key$Var,
        ' Does not have a comformable data type. Check key.'
      )
    }
  }

  crew_survey <- dplyr::bind_rows(out_ls) |>
    dplyr::select(
      Time,
      EPU,
      Var,
      Var_Answer,
      Value,
      Units
    ) |>
    # replace NAs with "No Response"
    dplyr::mutate(
      Var_Answer = ifelse(is.na(Var_Answer), "No Response", Var_Answer)
    )
  # Unify missing/unspecified categories into a single string
  crew_survey <- crew_survey |>
    dplyr::mutate(
      Var_Answer = dplyr::case_when(
        Var_Answer %in%
          c(
            "DK/NA",
            "No Response",
            "Unspecified",
            "NA",
            "No Answer",
            "Don't Know"
          ) ~ "NA/No Response",
        is.na(Var_Answer) ~ "NA/No Response",
        TRUE ~ Var_Answer
      )
    )
  # Extract all unique response categories dynamically
  unique_responses <- unique(crew_survey$Var_Answer)

  # Build a programmatic sorting key
  response_levels <- data.frame(Var_Answer = unique_responses) |>
    dplyr::mutate(
      # Intercept text-based numeric/range boundaries to force them into the correct order
      override_val = dplyr::case_when(
        grepl("(?i)under 25", Var_Answer) ~ 24.9, # Sorts just before "25 to..."
        grepl("(?i)55 or older", Var_Answer) ~ 55.1, # Sorts just after "45 to 54"
        grepl("(?i)less than 5", Var_Answer) ~ 4.9, # Sorts just before "5 to..."
        grepl("(?i)30 or more", Var_Answer) ~ 30.1, # Sorts just after ranges ending near 30
        grepl("(?i)one owner", Var_Answer) ~ 1,
        grepl("(?i)two owners", Var_Answer) ~ 2,
        grepl("(?i)three owners", Var_Answer) ~ 3,
        grepl("(?i)four or more", Var_Answer) ~ 4,
        TRUE ~ NA_real_
      ),

      # Extract the first number in the string
      parsed_num = suppressWarnings(
        as.numeric(gsub(
          "^[^0-9]*([0-9]+).*$",
          "\\1",
          gsub(",", "", Var_Answer)
        ))
      ),

      # Combine the manual overrides with the automatically parsed numbers
      num_val = dplyr::coalesce(override_val, parsed_num),

      # Map Likert scale strings to numeric weights (now case-insensitive to catch "Very difficult")
      likert_val = dplyr::case_when(
        tolower(Var_Answer) %in%
          c(
            '1',
            'very dissatisfied',
            'strongly disagree',
            'very difficult'
          ) ~ 1,
        tolower(Var_Answer) %in%
          c('2', 'dissatisfied', 'disagree', 'difficult') ~ 2,
        tolower(Var_Answer) %in%
          c('3', 'neutral', 'neither easy nor difficult') ~ 3,
        tolower(Var_Answer) %in% c('4', 'satisfied', 'agree', 'easy') ~ 4,
        tolower(Var_Answer) %in%
          c('5', 'very satisfied', 'strongly agree', 'very easy') ~ 5,
        TRUE ~ NA_real_
      ),

      # Group into sorting tiers
      sort_tier = dplyr::case_when(
        Var_Answer == "NA/No Response" ~ 5, # Pinned to the absolute end
        Var_Answer == "Other" ~ 4, # Pinned just before NA/No Response
        !is.na(likert_val) ~ 2, # Likert scales second
        !is.na(num_val) ~ 1, # Numeric values/ranges first
        TRUE ~ 3 # Standard characters third
      ),

      # Create unified columns for within-tier sorting
      sort_num = dplyr::coalesce(num_val, likert_val),
      sort_char = ifelse(sort_tier %in% c(1, 3), Var_Answer, "")
    ) |>
    # Sort by tier hierarchy -> numeric value -> alphabetical
    dplyr::arrange(sort_tier, sort_num, sort_char) |>
    dplyr::pull(Var_Answer)

  # Apply the programmatically sorted levels
  crew_survey$Var_Answer <- factor(
    crew_survey$Var_Answer,
    levels = response_levels
  )

  if (save_clean) {
    usethis::use_data(crew_survey, overwrite = T)
  } else {
    return(crew_survey)
  }
}
get_crew_survey(save_clean = T)
