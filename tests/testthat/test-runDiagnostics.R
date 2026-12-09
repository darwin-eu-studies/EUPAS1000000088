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
library(TestGenerator)
library(EUPAS1000000088)
suppressWarnings(library(CDMConnector))
library(dplyr)

test_that("runDiagnostics", {
  suppressWarnings({
    tempDir <- file.path(tempdir(), "output")

    withr::defer({
      unlink(x = tempDir, recursive = TRUE)
    })

    cdm <- TestGenerator::patientsCDM(
      pathJson = system.file(package = "EUPAS1000000088", "testCases"),
      testName = "test"
    )

    runDiagnostics(outputDir = tempDir, cdm = cdm)

    expect_true(all(file.exists(c(
      file.path(tempDir, "age_all.png"),
      file.path(tempDir, "age_all.rds"),
      file.path(tempDir, "age_restr.png"),
      file.path(tempDir, "age_restr.rds"),
      file.path(tempDir, "counts.csv"),
      file.path(tempDir, "surv_descr_all.csv"),
      file.path(tempDir, "surv_descr_restr.csv")
    ))))
  })
})

test_that("all_age", {
  suppressWarnings({
    tempDir <- file.path(tempdir(), "output")

    withr::defer({
      unlink(x = tempDir, recursive = TRUE)
    })

    cdm <- TestGenerator::patientsCDM(
      pathJson = system.file(package = "EUPAS1000000088", "testCases"),
      testName = "test"
    )

    runDiagnostics(outputDir = tempDir, cdm = cdm)

    expect_true(all(file.exists(c(
      file.path(tempDir, "age_all.png"),
      file.path(tempDir, "age_all.rds"),
      file.path(tempDir, "surv_descr_all.csv")
    ))))
    
    # pAllAge <- readRDS(file.path(tempDir, "age_all.rds"))
    # 
    # expect_s3_class(pAllAge, class = c("gg", "ggplot"))
    # 
    # expect_identical(nrow(pAllAge$data), 8L)
    # expect_identical(ncol(pAllAge$data), 13L)
    # 
    # ## cohort_definition_id ----
    # expect_true(all(
    #   pAllAge$data$cohort_definition_id %in% c(1, 4)
    # ))
    # 
    # ### 3x cystic_fibrosis ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$cohort_name == "cystic_fibrosis") %>%
    #     nrow(),
    #   3L
    # )
    # 
    # ### 5x pancreatic_cancer -----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$cohort_name == "pancreatic_cancer") %>%
    #     nrow(),
    #   5L
    # )
    # 
    # ## subject_id ----
    # expect_true(all(
    #   pAllAge$data$subject_id %in% c(1, 2, 3, 4, 5, 6, 7, 8)
    # ))
    # 
    # ## before_obs ----
    # expect_true(all(
    #   pAllAge$data$before_obs %in% c(TRUE, FALSE)
    # ))
    # 
    # ## age ----
    # expect_true(all(
    #   pAllAge$data$age %in% c(1, 6, 8, 20, 52)
    # ))
    # 
    # ### 1x 1 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 1) %>%
    #     nrow(),
    #   1L
    # )
    # 
    # ### 1x 6 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 6) %>%
    #     nrow(),
    #   1L
    # )
    # 
    # ### 1x 8 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 8) %>%
    #     nrow(),
    #   1L
    # )
    # 
    # ### 1x 20 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 20) %>%
    #     nrow(),
    #   1L
    # )
    # 
    # ### 4x 52 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 52) %>%
    #     nrow(),
    #   4L
    # )
    # 
    # # surv_descr_all ----
    # data <- read.csv(file.path(tempDir, "surv_descr_all.csv"))
    # 
    # expect_identical(nrow(data), 2L)
    # expect_identical(ncol(data), 12L)
    # 
    # ## columns ----
    # expect_identical(data$cohort_definition_id, c(1L, 4L))
    # expect_identical(data$cohort_name, c("cystic_fibrosis", "pancreatic_cancer"))
    # expect_identical(data$n, c(1L, 4L))
    # expect_identical(data$min, c(7305L, 7305L))
    # expect_identical(data$p05, c(7305.0, 7743.3))
    # expect_identical(data$p25, c(7305.0, 9496.5))
    # expect_identical(data$median, c(7305L, 10227L))
    # expect_identical(data$p75, c(7305L, 10227L))
    # expect_identical(data$p95, c(7305L, 10227L))
    # expect_identical(data$max, c(7305L, 10227L))
    # expect_identical(data$median_yr, c(20L, 28L))
    # expect_identical(data$max_yr, c(20L, 28L))
  })
})

test_that("age_restr", {
  suppressWarnings({
    tempDir <- file.path(tempdir(), "output")
    
    withr::defer({
      unlink(x = tempDir, recursive = TRUE)
    })
    
    cdm <- TestGenerator::patientsCDM(
      pathJson = system.file(package = "EUPAS1000000088", "testCases"),
      testName = "test"
    )
    
    runDiagnostics(outputDir = tempDir, cdm = cdm)
    
    expect_true(all(file.exists(c(
      file.path(tempDir, "age_restr.png"),
      file.path(tempDir, "age_restr.rds"),
      file.path(tempDir, "surv_descr_restr.csv")
    ))))
    
    # pAllAge <- readRDS(file.path(tempDir, "age_restr.rds"))
    # 
    # expect_s3_class(pAllAge, class = c("gg", "ggplot"))
    # 
    # expect_identical(nrow(pAllAge$data), 7L)
    # expect_identical(ncol(pAllAge$data), 11L)
    # 
    # ## cohort_definition_id ----
    # expect_true(all(
    #   pAllAge$data$cohort_definition_id %in% c(1, 4)
    # ))
    # 
    # ### 3x cystic_fibrosis ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$cohort_name == "cystic_fibrosis") %>%
    #     nrow(),
    #   3L
    # )
    # 
    # ### 5x pancreatic_cancer -----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$cohort_name == "pancreatic_cancer") %>%
    #     nrow(),
    #   4L
    # )
    # 
    # ## subject_id ----
    # expect_true(all(
    #   pAllAge$data$subject_id %in% c(1, 2, 3, 4, 5, 6, 7, 8)
    # ))
    # 
    # ## age ----
    # expect_true(all(
    #   pAllAge$data$age %in% c(6, 8, 20, 52, 60, 70, 78)
    # ))
    # 
    # ### 1x 6 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 6) %>%
    #     nrow(),
    #   2L
    # )
    # 
    # ### 1x 8 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 8) %>%
    #     nrow(),
    #   1L
    # )
    # 
    # ### 1x 20 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 20) %>%
    #     nrow(),
    #   1L
    # )
    # 
    # ### 1x 52 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 20) %>%
    #     nrow(),
    #   1L
    # )
    # 
    # ### 1x 60 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 60) %>%
    #     nrow(),
    #   0L
    # )
    # 
    # ### 1x 70 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 70) %>%
    #     nrow(),
    #   1L
    # )
    # 
    # ### 1x 78 ----
    # expect_identical(
    #   pAllAge$data %>%
    #     filter(.data$age == 78) %>%
    #     nrow(),
    #   1L
    # )
    # 
    # # surv_descr_all ----
    # data <- read.csv(file.path(tempDir, "surv_descr_restr.csv"))
    # 
    # expect_identical(nrow(data), 2L)
    # expect_identical(ncol(data), 12L)
    # 
    # ## columns ----
    # expect_identical(data$cohort_definition_id, c(1L, 4L))
    # expect_identical(data$cohort_name, c("cystic_fibrosis", "pancreatic_cancer"))
    # expect_identical(data$n, c(1L, 3L))
    # expect_identical(data$min, c(7305L, 3652L))
    # expect_identical(data$p05, c(7305L, 4017.3))
    # expect_identical(data$p25, c(7305.0, 5478.5))
    # expect_identical(data$median, c(7305L, 7305L))
    # expect_identical(data$p75, c(7305L, 8766L))
    # expect_identical(data$p95, c(7305, 9934.8))
    # expect_identical(data$max, c(7305L, 10227L))
    # expect_identical(data$median_yr, c(20L, 20L))
    # expect_identical(data$max_yr, c(20L, 28L))
  })
})

test_that("counts", {
  suppressWarnings({
    tempDir <- file.path(tempdir(), "output")
    
    withr::defer({
      unlink(x = tempDir, recursive = TRUE)
    })
    
    cdm <- TestGenerator::patientsCDM(
      pathJson = system.file(package = "EUPAS1000000088", "testCases"),
      testName = "test"
    )
    
    runDiagnostics(outputDir = tempDir, cdm = cdm)
    
    expect_true(all(file.exists(c(
      file.path(tempDir, "counts.csv")
    ))))
    
    # counts <- read.csv(file.path(tempDir, "counts.csv"))
    # 
    # expect_identical(counts$restr, c(3L, 4L))
    # expect_identical(counts$all, c(3L, 5L))
    # expect_identical(counts$before_obs, c(1L, 3L))
    # expect_identical(counts$within, c(2L, 2L))
  })
})
