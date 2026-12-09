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

runSurvival <- function(cdm, outputDir, logger) {
  dbName <- getDbName(cdm)
  
  log4r::info(logger, "\tSetup survival output directory.")
  outputDirSurv <- file.path(outputDir, "survival")
  if (!dir.exists(outputDirSurv)) dir.create(outputDirSurv)

  log4r::info(logger, "\tSummarise characteristics.")
  descr <- PatientProfiles::summariseCharacteristics(
    cohort = cdm$p2_c1_013_cohort,
    minCellCount = 5
  )

  log4r::info(logger, "\tCompute statistics.")
  surv_descr <- cdm$p2_c1_013_cohort %>%
    dplyr::filter(.data$death == TRUE) %>%
    dplyr::mutate(years = round(.data$time_to_death / 365.25, 1)) %>%
    dplyr::group_by(.data$cohort_definition_id) %>%
    dplyr::summarise(
      n = dplyr::n(),
      min = min(.data$time_to_death, na.rm = TRUE),
      p05 = quantile(.data$time_to_death, 0.05, na.rm = TRUE),
      p25 = quantile(.data$time_to_death, 0.25, na.rm = TRUE),
      median = median(.data$time_to_death, na.rm = TRUE),
      p75 = quantile(.data$time_to_death, 0.75, na.rm = TRUE),
      p95 = quantile(.data$time_to_death, 0.95, na.rm = TRUE),
      max = max(.data$time_to_death, na.rm = TRUE),
      median_yr = median(.data$years, na.rm = TRUE),
      max_yr = max(.data$years, na.rm = TRUE)
    ) %>%
    dplyr::collect() %>%
    dplyr::mutate(cdm_name = dbName)

  cohort_ids <- CDMConnector::cohort_count(cdm$p2_c1_013_cohort) %>%
    dplyr::filter(.data$number_subjects > 0) %>%
    dplyr::pull(.data$cohort_definition_id)

  median_surv <- data.frame(
    cohort_definition_id = integer(),
    median = numeric(),
    lower = numeric(),
    upper = numeric()
  )

  for (i in cohort_ids) {
    ana <- cdm$p2_c1_013_cohort %>%
      dplyr::filter(.data$cohort_definition_id == i) %>%
      dplyr::collect()
    
    # Analysis survival
    log4r::info(logger, sprintf("\tCompute overal survival model for cohort id: %s", i))
    overall <- survival::survfit(survival::Surv(time_to_death,death) ~ cohort_definition_id, data = ana)

    log4r::info(logger, sprintf("\tSave overal survival model for cohort id: %s", i))
    saveRDS(overall, file.path(outputDirSurv, paste0("survival_curve_cohort_", i ,".rds")))
  
    median <- as.data.frame(quantile(overall, probs = .5, na.rm = TRUE))
    median <- median %>%
      dplyr::mutate(
        median = quantile / 365,
        lower = .data$lower / 365,
        upper = .data$upper / 365,
        cohort_definition_id = i
      ) %>%
      dplyr::select(-"quantile")

    median_value <- median %>%
      dplyr::pull(.data$median)
    
    if (!is.na(median_value) & median_value < 5) {
      log4r::info(logger, sprintf("\tSave 10y survival model for cohort id: %s", i))
      overall10y <- survival::survfit(survival::Surv(time_to_death10y, death10y) ~ cohort_definition_id, data = ana)
      grDevices::png(filename = file.path(outputDirSurv, paste0("survival_curve_10y_cohort_", i, ".png")), width = 1000, height = 700)

      saveRDS(overall10y, file.path(outputDirSurv, paste0("survival_curve_10y_cohort_", i, ".rds")))

      graphics::plot(
        overall10y,
        xlab = "Days since first diagnosis)",
        ylab = "Survival probability",
        xaxt = "n"
      )

      graphics::axis(1, at = 365 * c(0:10))
      graphics::abline(h = .5)
      graphics::grid(nx = 0, ny = NULL)
      grDevices::dev.off()
    } else {
      grDevices::png(filename = file.path(outputDirSurv, paste0("/survival_curve_cohort_", i ,".png")), width = 1000, height = 700)
      graphics::plot(
        overall,
        xlab = "Days since first diagnosis)",
        ylab = "Survival probability",
        xaxt = "n"
      )

      graphics::axis(1, at = 365*c(0:30))
      graphics::abline(h = .5)
      graphics::grid(nx = 0, ny = NULL)
      grDevices::dev.off()
    }
    median_surv <- rbind(median_surv, median)
  }
  
  median_surv <- median_surv %>%
    dplyr::mutate(cdm_name = dbName)

  surv_descr <- surv_descr %>%
    mutate(n = case_when(
      .data$n < 5 ~ -1L,
      .default = as.integer(.data$n)
    ))
  
  log4r::info(logger, "\tWrite csv-files.")
  write.csv(descr, file.path(outputDirSurv, "descr.csv"))
  write.csv(surv_descr, file.path(outputDirSurv, "surv_descr.csv"))
  write.csv(median_surv, file.path(outputDirSurv, "median_surv.csv"))
}
