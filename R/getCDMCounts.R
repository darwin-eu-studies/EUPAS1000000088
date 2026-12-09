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

#' getCDMCounts
#'
#' @param outputDir (`character(1)`) output directory to save results to.
#' @param cdm (`cdm`) CDM-reference object.
#'
#' @return `NULL`
#' @export
#'
#' @examples
#' con <- DBI::dbConnect(duckdb::duckdb(), CDMConnector::eunomia_dir())
#' cdm <- CDMConnector::cdmFromCon(con)
#'
#' P2C1013DirectIndirectPrevalence::getCDMCounts(cdm = cdm, outputDir = "./")
getCDMCounts <- function(outputDir, cdm) {
  if (!dir.exists(outputDir)) {
    dir.create(outputDir)
  }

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
  
  subjectCounts <- subjectCounts %>%
    dplyr::mutate(cdm_name = getDbName(cdm))
  
  write.csv(
    x = subjectCounts,
    file = file.path(outputDir, "subject_counts.csv"),
    row.names = FALSE
  )

  observationPeriodCount <- dplyr::tally(cdm$observation_period, name = "n") %>%
    dplyr::pull(.data$n)

  df <- data.frame(
    n = observationPeriodCount
  )

  write.csv(
    x = df,
    file = file.path(outputDir, "observation_period_count.csv"),
    row.names = FALSE
  )

  observationPeriodRange <- cdm$observation_period %>%
    dplyr::summarise(
      min = min(.data$observation_period_start_date, na.rm = TRUE),
      max = max(.data$observation_period_end_date, na.rm = TRUE)
    ) %>%
    dplyr::collect()
  
  write.csv(
    x = observationPeriodRange,
    file = file.path(outputDir, "observation_period_range.csv"),
    row.names = FALSE
  )
}
