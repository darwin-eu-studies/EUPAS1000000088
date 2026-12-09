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

#' @keywords internal
"_PACKAGE"

#' @import checkmate
#' @import dplyr
#' @import ggplot2
#' @import utils
#' @import PatientProfiles
#' @import log4r
#' @import shiny
#' @import shinydashboard
#' @import R6
#' @import survival
#' @import IncidencePrevalence
#' @import grDevices
#' @importFrom graphics plot axis abline grid
#' @importFrom plotly ggplotly
#' @importFrom stats median quantile
#' @importFrom CDMConnector readCohortSet generateCohortSet dropTable
#' @importFrom dbplyr window_order

utils::globalVariables(c(
  "age",
  ".",
  "condition_concept_id",
  "descendant_concept_id"
))
