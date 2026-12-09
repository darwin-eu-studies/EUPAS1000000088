# Copyright 2026 European Medicines Agency
#
# This software is developed by the DARWIN EU Coordination Centre
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# This study code contains unmodified open source dependencies. 

#' plotAll
#'
#' Writes PNG,- and RDS-file for the plot
#'
#' @noRd
#'
#' @param patients_all (`data.frame()`)
#' @param outputDir (`character(1)`)
#'
#' @return `NULL`
plotAll <- function(patients_all, outputDir) {
  # Histograms age at diagnosis
  p <- ggplot2::ggplot(patients_all, ggplot2::aes(x = age)) +
    ggplot2::geom_histogram(binwidth = 1) +
    ggplot2::facet_grid(cohort_name ~ ., scales = "free_y")
  ggplot2::ggsave(filename = file.path(outputDir, "/age_all.png"), plot = p)
  saveRDS(object = p, file = file.path(outputDir, "age_all.rds"))
  return(invisible(NULL))
}

#' plotRestr
#'
#' Writes PNG,- and RDS-file for the plot
#'
#' @noRd
#'
#' @param patients_all_restr (`data.frame()`)
#' @param outputDir (`character(1)`)
#'
#' @return `NULL`
plotRestr <- function(patients_all_restr, outputDir) {
  p <- ggplot2::ggplot(patients_all_restr, ggplot2::aes(x = age)) +
    ggplot2::geom_histogram(binwidth = 1) +
    ggplot2::facet_grid(cohort_name~., scales = "free_y")
  ggplot2::ggsave(filename = file.path(outputDir, "/age_restr.png"), plot = p)
  saveRDS(object = p, file = file.path(outputDir, "age_restr.rds"))
  return(invisible(NULL))
}

#' computeStats
#'
#' @noRd
#'
#' @param data (`data.frame()`)
#'
#' @return `data.frame()`
computeStats <- function(data) {
  data %>%
    dplyr::filter(.data$death == TRUE) %>%
    dplyr::mutate(years = round(.data$time_to_death / 365.25,1)) %>%
    dplyr::group_by(.data$cohort_definition_id, .data$cohort_name) %>%
    dplyr::summarise(n = n(),
                     min = min(.data$time_to_death),
                     p05 = stats::quantile(.data$time_to_death, 0.05),
                     p25 = stats::quantile(.data$time_to_death, 0.25),
                     median = stats::median(.data$time_to_death),
                     p75 = stats::quantile(.data$time_to_death, 0.75),
                     p95 = stats::quantile(.data$time_to_death, 0.95),
                     max = max(.data$time_to_death),
                     median_yr = stats::median(.data$years),
                     max_yr = max(.data$years),
                     .groups = "drop"
    ) %>%
    dplyr::collect()
}


#' runDiagnostics
#'
#' @param outputDir (`character(1)`) Path to output directory.
#' @param cdm (`CDM`) CDM-reference object.
#'
#' @return `NULL`
#' @export
#'
#' @examples
#' \dontrun{
#' library(CDMConnector)
#'
#' withr::local_envvar(
#'   EUNOMIA_DATA_FOLDER = Sys.getenv("EUNOMIA_DATA_FOLDER", unset = tempfile())
#' )
#'
#' downloadEunomiaData(overwrite = TRUE)
#'
#' con <- DBI::dbConnect(duckdb::duckdb(), dbdir = eunomia_dir())
#' cdm <- cdmFromCon(con, cdmSchema = "main", writeSchema = "main")
#'
#' runDiagnostics(outputDir = "./output", cdm = cdm)
#'
#' DBI::dbDisconnect(con, shutdown = TRUE)
#'}
runDiagnostics <- function(outputDir, cdm) {
  assertions <- checkmate::makeAssertCollection()
  if (!dir.exists(outputDir)) dir.create(outputDir)
  checkmate::assertDirectory(outputDir, access = "rwx", add = assertions)
  CDMConnector::assertWriteSchema(cdm, add = assertions)
  checkmate::assertClass(cdm, classes = "cdm_reference")
  checkmate::reportAssertions(assertions)
  
  logger <- log4r::logger(
    threshold = "INFO",
    appenders = list(
      log4r::file_appender(file = file.path(outputDir, "log.txt")),
      log4r::console_appender()
    )
  )
  
  log4r::info(logger, "Creating cohorts")

  # Create cohort with all deaths using json file
  cohortDefinition <- CDMConnector::readCohortSet(
    path = system.file(package = "EUPAS1000000088", "mortality")
  )

  cdm <- CDMConnector::generateCohortSet(
    cdm = cdm,
    cohortDefinition,
    name = "tmp_all_cause_mortality",
    computeAttrition = TRUE,
    overwrite = TRUE
  )

  # Rename cohort_start_date to date_death, remove cohort_end_date and cohort_definition_id
  cdm$tmp_all_cause_mortality <- cdm$tmp_all_cause_mortality %>%
    dplyr::rename(death_date = "cohort_start_date") %>%
    dplyr::select(-"cohort_end_date", -"cohort_definition_id")

  #  Read concepts sets diseases
  diseaseFiles <- list.files(
    path = system.file(package = "EUPAS1000000088", "diseases"),
    full.names = TRUE
  )

  log4r::info(logger, "Creating subject set all")
  # Generated cohort table allowing diagnoses before observation time
  # Start with empty dataframe
  patients_all <- data.frame(
    person_id = integer(), 
    age = integer(),
    cohort_definition_id = integer(),
    condition_start_date = character()
  )

  cohort_names <- data.frame(
    cohort_definition_id = integer(),
    cohort_name = character()
  )

  cohort_id <- 1
  # Generate from all json files
  for (filename in diseaseFiles) {
    # Read concept ids and disease name
    allConceptIds <- read.csv(filename) %>%
      dplyr::pull(.data$concept_id)

    cdm$tmp_all_concept_ids_to_include <- NULL
    cdm$tmp_all_concept_ids_to_include <- cdm$concept_ancestor %>%
      dplyr::filter(.data$ancestor_concept_id  %in% allConceptIds) %>%
      dplyr::compute()
    
    disease_name <- gsub(".csv", "", basename(filename))
    # select patients
    patients <- cdm$condition_occurrence %>%
      dplyr::inner_join(cdm$tmp_all_concept_ids_to_include, by = dplyr::join_by(condition_concept_id == descendant_concept_id)) %>%
      PatientProfiles::addAge(indexDate = "condition_start_date") %>%
      # For pancreatic_cancer remove diagnoses before age 18
      {if (disease_name == "pancreatic_cancer") dplyr::filter(., age >= 18) else .} %>%
      # occurrence date should be before observation period end date
      dplyr::left_join(cdm$observation_period, by = "person_id") %>%
      dplyr::filter(.data$condition_start_date <= .data$observation_period_end_date) %>%
      # first occurrence of condition
      dplyr::group_by(.data$person_id) %>%
      dbplyr::window_order(.data$condition_start_date) %>%
      dplyr::filter(row_number() == 1) %>%
      dplyr::ungroup() %>%
      # time to observation start
      dplyr::mutate(
        time_from_obs_start = .data$condition_start_date - .data$observation_period_start_date,
        before_obs = .data$time_from_obs_start < 0,
        cohort_definition_id = cohort_id
      ) %>%
      dplyr::rename(
        subject_id = "person_id",
        cohort_start_date = "condition_start_date",
        cohort_end_date = "observation_period_end_date"
      ) %>%
      dplyr::select(
        "cohort_definition_id", "subject_id", "cohort_start_date",
        "cohort_end_date", "age", "time_from_obs_start", "before_obs"
      ) %>%
      # Add time to death or to end of observation, death status
      dplyr::left_join(cdm$tmp_all_cause_mortality, by = "subject_id") %>%
      dplyr::mutate(
        death = !is.na(.data$death_date),
        time_to_death = .data$cohort_end_date - .data$cohort_start_date,
        death10y = case_when(
          time_to_death > 3650 ~ FALSE,
          TRUE ~ death
        ),
        time_to_death10y = case_when(
          time_to_death > 3650 ~ 3650,
          TRUE ~ time_to_death)
      ) %>%
      dplyr::collect()
    # Collect all
    patients_all <- rbind(patients_all,patients)
    cohort_name <- data.frame(cohort_definition_id = cohort_id, 
                              cohort_name = disease_name)
    cohort_names <- rbind(cohort_names, cohort_name)

    cohort_id <- cohort_id + 1
  }

  log4r::info(logger, "Creating subject set in observation")
  # Generated cohort table restricting to observation time.
  # Start with empty dataframe
  patients_all_restr <- data.frame(
    person_id = integer(),
    age = integer(),
    cohort_definition_id = integer(),
    condition_start_date = character()
  )

  cohort_id <- 1
  # Generate from all json files
  for (filename in diseaseFiles) {
    # Read concept ids and disease name
    allConceptIds <- read.csv(filename) %>%
      dplyr::pull(.data$concept_id)

    cdm$tmp_all_concept_ids_to_include <- NULL
    cdm$tmp_all_concept_ids_to_include <- cdm$concept_ancestor %>%
      dplyr::filter(.data$ancestor_concept_id %in% allConceptIds) %>%
      dplyr::compute()
    
    disease_name <- gsub(".csv", "", basename(filename))
    # select patients
    patients <- cdm$condition_occurrence %>%
      dplyr::inner_join(cdm$tmp_all_concept_ids_to_include, by = dplyr::join_by(condition_concept_id == descendant_concept_id)) %>%
      PatientProfiles::addAge(indexDate = "condition_start_date") %>%
      # For pancreatic_cancer remove diagnoses before age 18
      {if (disease_name == "pancreatic_cancer") dplyr::filter(., .data$age >= 18) else .} %>%
      # occurrence date should be after observation period start date and before observation period end date
      dplyr::left_join(cdm$observation_period,by = c("person_id")) %>%
      dplyr::filter(.data$condition_start_date >= .data$observation_period_start_date & .data$condition_start_date <= .data$observation_period_end_date) %>%
      # first occurrence of condition
      dplyr::group_by(.data$person_id) %>%
      dbplyr::window_order(.data$condition_start_date) %>%
      dplyr::filter(row_number() == 1) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(cohort_definition_id = cohort_id) %>%
      dplyr::rename(subject_id = "person_id",
                    cohort_start_date = "condition_start_date",
                    cohort_end_date = "observation_period_end_date") %>%
      dplyr::select("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date", "age") %>%
      # Add time to death or to end of observation, death status
      dplyr::left_join(cdm$tmp_all_cause_mortality, by = "subject_id") %>%
      dplyr::mutate(death = !is.na(.data$death_date),
                    time_to_death = .data$cohort_end_date - .data$cohort_start_date,
                    death10y = case_when(time_to_death > 3650 ~ FALSE,
                                         TRUE ~ death),
                    time_to_death10y = case_when(time_to_death > 3650 ~ 3650,
                                                 TRUE ~ time_to_death)) %>%
      dplyr::collect()
    # Collect all
    patients_all_restr <- rbind(patients_all_restr,patients)
    cohort_id <- cohort_id + 1
  }

  # Merge cohort names
  patients_all <- patients_all %>%
    dplyr::left_join(cohort_names, by = "cohort_definition_id")

  patients_all_restr <- patients_all_restr %>%
    dplyr::left_join(cohort_names, by = "cohort_definition_id")

  log4r::info(logger, "Compute counts")
  # Counts
  counts1 <- patients_all_restr %>% 
    dplyr::group_by(.data$cohort_definition_id, .data$cohort_name) %>% 
    dplyr::count(name = "n") %>% 
    dplyr::rename(restr = "n")
  counts2 <- patients_all %>% 
    dplyr::group_by(.data$cohort_name) %>% 
    dplyr::count(name = "n") %>% 
    dplyr::rename(all = "n")
  counts3 <- patients_all %>% 
    dplyr::filter(.data$before_obs) %>% 
    dplyr::group_by(.data$cohort_name) %>% 
    dplyr::count(name = "n") %>% 
    dplyr::rename(before_obs = "n")
  counts4 <- patients_all %>% 
    dplyr::filter(!.data$before_obs) %>% 
    dplyr::group_by(.data$cohort_name) %>% 
    dplyr::count(name = "n") %>% 
    dplyr::rename(within = "n")

  counts <- counts1 %>%
    dplyr::left_join(counts2, by = "cohort_name") %>%
    dplyr::left_join(counts3, by = "cohort_name") %>%
    dplyr::left_join(counts4, by = "cohort_name")

  
  log4r::info(logger, "Make and export plots")
  plotAll(patients_all = patients_all, outputDir = outputDir)
  plotRestr(patients_all_restr = patients_all_restr, outputDir = outputDir)

  # Summary of time_to_deaths for patients with event
  surv_descr_all <- computeStats(patients_all)
  surv_descr_restr <- computeStats(patients_all_restr)

  log4r::info(logger, "export csv-files")
  # Write output
  write.csv(
    x = counts,
    file = file.path(outputDir, "counts.csv"),
    row.names = FALSE
  )

  write.csv(
    x = surv_descr_all,
    file = file.path(outputDir, "surv_descr_all.csv"),
    row.names = FALSE
  )

  write.csv(
    x = surv_descr_restr,
    file = file.path(outputDir, "surv_descr_restr.csv"),
    row.names = FALSE
  )

  cdm <- CDMConnector::dropTable(cdm, name = dplyr::starts_with("tmp"))

  log4r::info(logger, "Thank you for running the study!")
  log4r::info(logger, sprintf("The results are availible here:\n%s", normalizePath(outputDir, winslash = "/")))
  return(invisible(NULL))
}
