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

# *******************************************************
# -----------------INSTRUCTIONS -------------------------
# *******************************************************
#
# This CodeToRun.R is the code to open, edit and run the study.
#
# Below you will find 2 sections: the 1st is for installing the study package and its dependencies,
# the 2nd for running the package. In section 2, you will also need to update the code to use your
# site specific values. Please scroll down for specific instructions.
#
#
# *******************************************************
# SECTION 1: Installing
# *******************************************************
#
# 1. See the instructions at https://ohdsi.github.io/Hades/rSetup.html for configuring your R environment, including Java and RStudio.
#
# 2. Install renv package
install.packages("renv")
#
# 3. Build the local library. This may take a while:
renv::restore()
#
# 4. Build the R package in the Build menu  -> Install (devtools::install())

# *******************************************************
# SECTION 2: Running the package -------------------------------------------------------------------------------
# *******************************************************

library(EUPAS1000000088)

# Edit the variables below to the correct values for your environment:
outputDir <- "./output/"

# Connection
# See https://darwin-eu.github.io/CDMConnector/articles/a04_DBI_connection_examples.html for examples
con <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = "...",
  port = "...",
  dbname = "...",
  user = "...",
  password = "..."
)

# Create CDM
cdm <- CDMConnector::cdmFromCon(
  con,
  # The schema where the OMOP CDM tables are located. Defaults to NULL.
  cdmSchema = "...",

  # An optional schema in the CDM database that the user has write access to.
  writeSchema = "..."
)

diagnostics <- FALSE
analysis <- FALSE
cdmCounts <- TRUE

# This statement instatiates the cohorts, performs the diagnostics, and writes the results to
# a zip file containing CSV files. This will probaby take a long time to run:

if (diagnostics) {
  EUPAS1000000088::runDiagnostics(outputDir, cdm)
} else if (analysis) {
  EUPAS1000000088::runAnalysis(
    outputDir = outputDir,
    cdm = cdm,
    all = FALSE
  )
} else if (cdmCounts) {
  EUPAS1000000088::getCDMCounts(
    outputDir = outputDir,
    cdm = cdm
  )
}

DBI::dbDisconnect(con)

# *******************************************************
# SECTION 3: Reviewing results --------------------------
# *******************************************************
launchResultsExplorer(outputDir)
