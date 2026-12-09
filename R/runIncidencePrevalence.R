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

runIncidencePrevalence <- function(cdm, outputDir, logger) {
  log4r::info(logger, "\tSetup incidence prevalence output directory.")
  outputDirIncPrev <- file.path(outputDir, "IncPrev")
  if (!dir.exists(outputDirIncPrev)) dir.create(outputDirIncPrev)

  log4r::info(logger, "\tGenerate denominator cohort set.")
  cdm <- IncidencePrevalence::generateDenominatorCohortSet(
    cdm = cdm,
    name = "denominator",
    cohortDateRange = c(as.Date("2010-01-01"), as.Date("2022-12-31")),
    ageGroup = list(c(0, 150)),
    sex = "Both",
    daysPriorObservation = 0
  )

  log4r::info(logger, "\tCompute incidence estimates.")
  inc <- IncidencePrevalence::estimateIncidence(
    cdm = cdm,
    denominatorTable = "denominator",
    outcomeTable = "p2_c1_013_cohort",
    interval = c("years", "overall"),
    outcomeWashout = Inf,
    repeatedEvents = FALSE,
    minCellCount = 5,
    temporary = TRUE,
    returnParticipants = FALSE
  )

  log4r::info(logger, "\tCompute point prevalence estimates.")
  prev <- IncidencePrevalence::estimatePointPrevalence(
    cdm = cdm,
    denominatorTable = "denominator",
    outcomeTable = "p2_c1_013_cohort",
    interval = "years",
    timePoint = "start",
    minCellCount = 5,
    temporary = TRUE,
    returnParticipants = FALSE
  )

  log4r::info(logger, "\tWrite incidence and prevalence results.")
  write.csv(inc, file.path(outputDirIncPrev, "incidence.csv"))
  saveRDS(inc, file.path(outputDirIncPrev, "incidence.rds"))
  write.csv(prev, file.path(outputDirIncPrev, "prevalence.csv"))
  saveRDS(prev, file.path(outputDirIncPrev, "prevalence.rds"))
}
