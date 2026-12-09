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

getDbName <- function(cdm) {
  dbName <- cdm$cdm_source %>%
    dplyr::pull(.data$cdm_source_name)
  
  if (length(dbName) == 0) {
    dbName <- ""
  }
  return(dbName)
}

#' runAnalysis
#' 
#' Runs the analysis part of the EUPAS1000000088 study.
#'
#' @param outputDir (`character(1)`) output directory to save results to.
#' @param cdm (`cdm`) CDM-reference object.
#' @param all (`logical(1)`) `TRUE`: Run analysis for `all` and `restricted`
#' cohorts. `FALSE`: Run analyis for `restricted` cohorts.
#'
#' @return `NULL`
#' @export
#'
#' @examples
#' \dontrun{
#' tempDir <- file.path(tempdir(), "output")
#'
#' cdm <- TestGenerator::patientsCDM(
#'   pathJson = system.file(package = "EUPAS1000000088", "testCases"),
#'   testName = "test"
#' )
#' 
#' runAnalysis(outputDir = tempDir, cdm = cdm)
#' }
runAnalysis <- function(outputDir, cdm, all = FALSE) {
  assertions <- checkmate::makeAssertCollection()
  checkmate::assertCharacter(outputDir, len = 1, add = assertions)
  checkmate::assertClass(cdm, classes = "cdm_reference", add = assertions)
  checkmate::assertLogical(all, len = 1, add = assertions)
  checkmate::reportAssertions(assertions)
  
  if (!dir.exists(outputDir)) {
    dir.create(outputDir)
  }

  logger <- log4r::logger(
    threshold = "INFO",
    appenders = list(
      log4r::file_appender(file = file.path(outputDir, "log.txt")),
      log4r::console_appender()
    )
  )

  log4r::info(logger, "Creating cohorts")
  cdm <- createCohorts(cdm, outputDir, logger, all)

  log4r::info(logger, "Running Survival")
  runSurvival(cdm, outputDir, logger)

  log4r::info(logger, "Running Incidence Prevalence")
  runIncidencePrevalence(cdm, outputDir, logger)
  
  log4r::info(logger, "Thank you for running the study!")
  log4r::info(logger, sprintf("The results are availible here:\n%s", normalizePath(outputDir, winslash = "/")))
}
