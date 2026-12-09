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

createCohorts <- function(cdm, outputDir, logger, all) {
  attrDir <- file.path(outputDir, "attrition")
  if (!dir.exists(attrDir)) dir.create(attrDir)
  log4r::info(logger, "\tRead in cohort set.")
  cohortDefinition <- CDMConnector::readCohortSet(
    path = system.file(package = "EUPAS1000000088", "mortality")
  )

  log4r::info(logger, "\tGenerate cohort set.")
  cdm <- CDMConnector::generateCohortSet(
    cdm = cdm,
    cohortDefinition,
    name = "all_cause_mortality",
    computeAttrition = TRUE,
    overwrite = TRUE
  )
  
  mortality_attr <- CDMConnector::cohortAttrition(x = cdm$all_cause_mortality)
  write.csv(mortality_attr, file.path(attrDir, "mortality_attrition.csv"))

  diseaseFiles <- list.files(
    path = system.file(package = "EUPAS1000000088", "diseases"),
    full.names = TRUE
  )
  
  cdm$all_cause_mortality <- cdm$all_cause_mortality %>%
    dplyr::rename(death_date = "cohort_start_date") %>%
    dplyr::select(-"cohort_end_date", -"cohort_definition_id")
  
  
  patients_all <- data.frame(person_id = integer(), age = integer(), cohort_definition_id = integer(), condition_start_date = character())
  cohort_names <- data.frame(cohort_definition_id = integer(), cohort_name = character())
  if (all) {
    log4r::info(logger, "\tMake all cohort.")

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
        PatientProfiles::addAge(cdm = cdm, indexDate = "condition_start_date") %>%
        {if (disease_name == "pancreatic_cancer") filter(., age >= 18) else .} %>%
        dplyr::group_by(.data$person_id) %>%
        dbplyr::window_order(.data$condition_start_date) %>%
        dplyr::filter(dplyr::row_number() == 1) %>%
        dplyr::ungroup() %>%
        left_join(cdm$observation_period, by = "person_id") %>%
        dplyr::filter(.data$condition_start_date <= .data$observation_period_end_date) %>%
        dplyr::mutate(cohort_definition_id = cohort_id) %>%
        dplyr::rename(
          subject_id = "person_id",
          cohort_start_date = "condition_start_date",
          cohort_end_date = "observation_period_end_date"
        ) %>%
        dplyr::select("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date", "age") %>%
        # Add time to death or to end of observation, death status
        dplyr::left_join(cdm$all_cause_mortality, by = "subject_id") %>%
        dplyr::mutate(
          death = !is.na(.data$death_date),
          time_to_death = .data$cohort_end_date - .data$cohort_start_date,
          death10y = case_when(
            time_to_death > 3650 ~ FALSE,
            TRUE ~ death),
          time_to_death10y = case_when(
            time_to_death > 3650 ~ 3650,
            TRUE ~ time_to_death)
        ) %>%
        dplyr::collect()
      
      patients <- 
      
      patients_all <- rbind(patients_all, patients)
      
      cohort_name <- data.frame(
        cohort_definition_id = cohort_id,
        cohort_name = disease_name
      )
      
      cohort_names <- rbind(cohort_names, cohort_name)
      cohort_id <- cohort_id + 1
    }
    
    cdm$tmp_patients_all <- NULL
    cdm <- CDMConnector::insertTable(
      cdm = cdm,
      name = "tmp_patients_all",
      table = patients_all
    )
    
    cdm$tmp_patients_all <- CDMConnector::newGeneratedCohortSet(
      cohortRef = cdm$tmp_patients_all,
      overwrite = TRUE
    )
    
    person_all_attr <- CDMConnector::cohortAttrition(cdm$tmp_patients_all) %>%
      dplyr::collect()
    
    write.csv(person_all_attr, file.path(attrDir, "all_attrition.csv"))
  } else {
    log4r::info(logger, "\tSkipped making all cohorts.")
  }
  
  log4r::info(logger, "\tMake restricted cohorts.")
  patients_all_2 <- data.frame(person_id = integer(), age = integer(), cohort_definition_id = integer(), condition_start_date = character())
  cohort_names_2 <- data.frame(cohort_definition_id = integer(), cohort_name = character())
  cohort_id <- 101

  for (filename in diseaseFiles) {
    allConceptIds <- read.csv(filename) %>%
      dplyr::pull(.data$concept_id)

    cdm$tmp_all_concept_ids_to_include <- NULL
    cdm$tmp_all_concept_ids_to_include <- cdm$concept_ancestor %>%
      dplyr::filter(.data$ancestor_concept_id %in% allConceptIds) %>%
      dplyr::compute()

    disease_name <- gsub(".csv", "", basename(filename))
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
      dplyr::left_join(cdm$all_cause_mortality, by = "subject_id") %>%
      dplyr::mutate(death = !is.na(.data$death_date),
                    time_to_death = .data$cohort_end_date - .data$cohort_start_date,
                    death10y = case_when(time_to_death > 3650 ~ FALSE,
                                         TRUE ~ death),
                    time_to_death10y = case_when(time_to_death > 3650 ~ 3650,
                                                 TRUE ~ time_to_death)) %>%
      dplyr::collect()
    
    patients_all_2 <- rbind(patients_all_2, patients)

    cohort_name <- data.frame(
      cohort_definition_id = cohort_id,
      cohort_name = paste0(disease_name, "_restr")
    )

    cohort_names_2 <- rbind(cohort_names_2, cohort_name)
    cohort_id <- cohort_id + 1
  }
  cdm$tmp_patients_restr <- NULL
  cdm <- CDMConnector::insertTable(
    cdm = cdm,
    name = "tmp_patients_restr",
    table = patients_all_2
  )
  
  cdm$tmp_patients_restr <- CDMConnector::newGeneratedCohortSet(
    cohortRef = cdm$tmp_patients_restr,
    overwrite = TRUE
  )
  
  person_restr_attr <- CDMConnector::cohortAttrition(cdm$tmp_patients_restr) %>%
    dplyr::collect()

  # In observation
  startDate <- as.Date("2010-01-01")
  endDate <- as.Date("2022-12-31")
  subjectsObs <- cdm$observation_period %>%
    dplyr::filter(
      .data$observation_period_start_date <= endDate,
      .data$observation_period_end_date >= startDate
    ) %>%
    dplyr::group_by(.data$person_id) %>%
    dplyr::summarise(n = dplyr::n()) %>%
    dplyr::pull(.data$n)
  
  nRecordsObs <- sum(subjectsObs)
  nSubjectsObs <- length(subjectsObs)
  
  # total
  subjectsTot <- cdm$person %>%
    dplyr::group_by(.data$person_id) %>%
    dplyr::summarise(n = dplyr::n()) %>%
    dplyr::pull(.data$n)
  
  nRecordsTot <- sum(subjectsTot)
  nSubjectsTot <- length(subjectsTot)
  
  subjectCounts <- data.frame(
    type = c("Total", "In Study"),
    number_record = c(nRecordsTot, nRecordsObs),
    number_subject = c(nSubjectsTot, nSubjectsObs)
  )
  
  write.csv(x = subjectCounts, file = file.path(attrDir, "subject_counts.csv"))
  write.csv(person_restr_attr, file.path(attrDir, "restricted_attrition.csv"))
  
  log4r::info(logger, "\tCombine cohorts.")
  patients_all <- rbind(patients_all, patients_all_2)
  cohort_names <-  rbind(cohort_names, cohort_names_2)

  pediatric <- patients_all %>%
    dplyr::filter(.data$age < 18) %>%
    dplyr::mutate(cohort_definition_id = .data$cohort_definition_id + 10)

  adult <- patients_all %>%
    dplyr::filter(.data$age > 17) %>%
    dplyr::mutate(cohort_definition_id = .data$cohort_definition_id + 20)
  
  cohort_names_pediatric <- cohort_names %>%
    dplyr::mutate(
      cohort_definition_id = .data$cohort_definition_id + 10,
      cohort_name = paste0(cohort_name,"_pedia")
    )

  cohort_names_adult <- cohort_names %>%
    dplyr::mutate(
      cohort_definition_id = .data$cohort_definition_id + 20,
      cohort_name = paste0(cohort_name,"_adult")
    )
  
  patients_cohort <- rbind(patients_all, pediatric, adult)
  cohort_names <- rbind(cohort_names, cohort_names_pediatric, cohort_names_adult)
  
  p2_c1_013_cohort <- patients_cohort %>%
    dplyr::compute()

  log4r::info(logger, "\tMake cohort table from generic table.")

  try(
    expr = {
      CDMConnector::dropTable(
        cdm = cdm,
        name = "p2_c1_013_cohort",
        verbose = FALSE
      )
    },
    silent = TRUE
  )

  cdm <- CDMConnector::insertTable(
    cdm = cdm,
    name = "p2_c1_013_cohort",
    table = p2_c1_013_cohort
  )
  
  cdm$p2_c1_013_cohort <- CDMConnector::new_generated_cohort_set(
    cohort_ref = cdm$p2_c1_013_cohort,
    cohort_set_ref = cohort_names,
    overwrite = TRUE
  )
  log4r::info(logger, "\tCohorts created.")
  return(cdm)
}
