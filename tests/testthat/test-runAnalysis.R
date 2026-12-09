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

library(testthat)
library(EUPAS1000000088)
library(dplyr)

test_that("runAnalysis: all", {
  cdm <- TestGenerator::patientsCDM(
    pathJson = system.file(package = "EUPAS1000000088", "testCases"),
    testName = "test"
  )

  tempDir <- file.path(tempdir(), "all")

  runAnalysis(
    outputDir = tempDir,
    cdm = cdm,
    all = TRUE
  )
  
  ##Incidence ----
  inc <- readRDS(file.path(tempDir, "IncPrev", "incidence.rds"))
  expect_identical(
    as.integer(length(grep(pattern = "restr", x = inc$outcome_cohort_name)) * 2),
    nrow(inc)
  )
  
  ## Prevalence ----
  prev <- readRDS(file.path(tempDir, "IncPrev", "prevalence.rds"))
  expect_identical(
    as.integer(length(grep(pattern = "restr", x = prev$outcome_cohort_name)) * 2),
    nrow(prev)
  )
  
  
  ## Survival: descr ----
  surv <- read.csv(file.path(tempDir, "survival", "descr.csv"))[-1]
  expect_identical(
    as.integer(length(grep(pattern = "restr", x = surv$group_level)) * 2),
    nrow(surv)
  )
  
  ## Survival: median_surv ----
  median_surv <- read.csv(file.path(tempDir, "survival", "median_surv.csv"))[-1]
  expect_true(all(
    median_surv$cohort_definition_id %in% c(1L, 4L, 11L, 24L, 101L, 104L, 111L, 124L)
  ))
  
  ## Survival: surv_descr ----
  surv_descr <- read.csv(file.path(tempDir, "survival", "surv_descr.csv"))[-1]
  expect_true(all(
    surv_descr$cohort_definition_id %in% c(1L, 4L, 11L, 24L, 101L, 104L, 111L, 124L)
  ))
  
  ## Attrition ----
  #expect_true(length(list.files(file.path(tempDir, "attrition"))) == 3)

  CDMConnector::cdmDisconnect(cdm)
})


test_that("runAnalysis: restricted", {
  cdm <- TestGenerator::patientsCDM(
    pathJson = system.file(package = "EUPAS1000000088", "testCases"),
    testName = "test"
  )

  tempDir <- file.path(tempdir(), "restricted")
  runAnalysis(
    outputDir = tempDir,
    cdm = cdm,
    all = FALSE
  )

  ##Incidence ----
  inc <- readRDS(file.path(tempDir, "IncPrev", "incidence.rds"))
  expect_identical(
    length(grep(pattern = "restr", x = inc$outcome_cohort_name)),
    nrow(inc)
  )
  
  ## Prevalence ----
  prev <- readRDS(file.path(tempDir, "IncPrev", "prevalence.rds"))
  expect_identical(
    length(grep(pattern = "restr", x = prev$outcome_cohort_name)),
    nrow(prev)
  )
  
  
  ## Survival: descr ----
  surv <- read.csv(file.path(tempDir, "survival", "descr.csv"))[-1]
  expect_identical(
    length(grep(pattern = "restr", x = surv$group_level)),
    nrow(surv)
  )

  ## Survival: median_surv ----
  median_surv <- read.csv(file.path(tempDir, "survival", "median_surv.csv"))[-1]
  expect_true(all(
    median_surv$cohort_definition_id %in% c(101L, 104L, 111L, 124L)
  ))
  
  ## Survival: surv_descr ----
  surv_descr <- read.csv(file.path(tempDir, "survival", "surv_descr.csv"))[-1]
  expect_true(all(
    surv_descr$cohort_definition_id %in% c(101L, 104L, 111L, 124L)
  ))
  
  ## Attrition ----
  #expect_true(length(list.files(file.path(tempDir, "attrition"))) == 2)

  CDMConnector::cdmDisconnect(cdm)
})
