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

ShinyApp <- R6::R6Class(
  classname = "ShinyApp",

  # Public ----
  public = list(
    ## Override ----
    initialize = function(resultPath) {
      private$.resultPath <- resultPath
      #self$validate()
      private$.plotAgeAll <- private$readFile(file.path(private$.resultPath, "age_all.rds"), readRDS)
      private$.plotAgeRestr <- private$readFile(file.path(private$.resultPath, "age_restr.rds"), readRDS)
      private$.counts <- private$readFile(file.path(private$.resultPath, "counts.csv"), read.csv)
      private$.survDescrAll <- private$readFile(file.path(private$.resultPath, "surv_descr_all.csv"), read.csv)
      private$.survDescrRestr <- private$readFile(file.path(private$.resultPath, "surv_descr_restr.csv"), read.csv)
      private$.survDescr <- private$readFile(file.path(private$.resultPath, "survival", "descr.csv"), read.csv)[-1]
      private$.incidence <- private$readFile(file.path(private$.resultPath, "IncPrev", "incidence.rds"), readRDS)
      private$.prevalence <- private$readFile(file.path(private$.resultPath, "IncPrev", "prevalence.rds"), readRDS)
    },

    validate = function() {
      assertions <- checkmate::makeAssertCollection()
      checkmate::assertDirectory(.var.name = "resultPath", private$.resultPath, access = "rx", add = assertions)
      checkmate::assertFileExists(.var.name = "age_all.rds", file.path(private$.resultPath, "age_all.rds"), access = "rx", add = assertions)
      checkmate::assertFileExists(.var.name = "age_restr.rds", file.path(private$.resultPath, "age_restr.rds"), access = "rx", add = assertions)
      checkmate::assertFileExists(.var.name = "counts.csv", file.path(private$.resultPath, "counts.csv"), access = "rx", add = assertions)
      checkmate::assertFileExists(.var.name = "surv_descr_all.csv", file.path(private$.resultPath, "surv_descr_all.csv"), access = "rx", add = assertions)
      checkmate::assertFileExists(.var.name = "surv_descr_restr.csv", file.path(private$.resultPath, "surv_descr_restr.csv"), access = "rx", add = assertions)
      checkmate::assertFileExists(.var.name = "descr.csv", file.path(private$.resultPath, "survival", "descr.csv"), access = "rx", add = assertions)
      checkmate::assertFileExists(.var.name = "incidence.rds", file.path(private$.resultPath, "IncPrev", "incidence.rds"), access = "rx", add = assertions)
      checkmate::assertFileExists(.var.name = "prevalence.rds", file.path(private$.resultPath, "IncPrev", "prevalence.rds"), access = "rx", add = assertions)
      checkmate::reportAssertions(assertions)
    },

    ## Methods ----
    ui = function() {
      shinydashboard::dashboardPage(
        private$uiHeader(),
        private$uiSidebar(),
        private$uiBody()
      )
    },

    server = function(input, output, session) {
      private$serverPopulation(output)
      private$serverSurvival(output)
      private$serverCounts(output)
      private$serverSurvivalA(output)
      private$serverIncidence(output)
      private$serverPrevalence(output)
    }
  ),

  # Private ----
  private = list(
    ## Fields ----
    .resultPath = "",
    .plotAgeAll = NULL,
    .plotAgeRestr = NULL,
    .counts = NULL,
    .survDescrAll = NULL,
    .survDescrRestr = NULL,
    .survDescr = NULL,
    .incidence = NULL,
    .prevalence = NULL,

    ## Override ----
    finalize = function() {},

    readFile = function(path, method) {
      tryCatch({
        method(path)
      }, error = function(e) {
        NULL
      })
    },
    
    ## Methods ----
    uiHeader = function() {
      shinydashboard::dashboardHeader(
        title = "EUPAS1000000088", titleWidth = "100%"
      )
    },
    
    uiSidebar = function() {
      shinydashboard::dashboardSidebar(
        shinydashboard::sidebarMenu(
          shinydashboard::menuItem(
            text = "Diagnostics",
            shinydashboard::menuSubItem(text = "Population", tabName = "population"),
            shinydashboard::menuSubItem(text = "Survival", tabName = "survival"),
            shinydashboard::menuSubItem(text = "Counts", tabName = "counts")
          ),
          shinydashboard::menuItem(
            text = "Analysis",
            shinydashboard::menuSubItem(text = "Survival", tabName = "survivalA"),
            shinydashboard::menuSubItem(text = "Incidence", tabName = "incidence"),
            shinydashboard::menuSubItem(text = "Prevalence", tabName = "prevalence")
          )
        )
      )
    },
    
    uiBody = function() {
      shinydashboard::dashboardBody(
        shinydashboard::tabItems(
          shinydashboard::tabItem(tabName = "population", private$uiPopulation()),
          shinydashboard::tabItem(tabName = "survival", private$uiSurvival()),
          shinydashboard::tabItem(tabName = "counts", private$uiCounts()),
          shinydashboard::tabItem(tabName = "survivalA", private$uiSurvivalA()),
          shinydashboard::tabItem(tabName = "incidence", private$uiIncidence()),
          shinydashboard::tabItem(tabName = "prevalence", private$uiPrevalence())
        )
      )
    },
    
    ### Population ----
    uiPopulation = function() {
      shiny::tagList(
        shiny::uiOutput(outputId = "populationAll"),
        shiny::uiOutput(outputId = "populationRestr")
      )
    },
    
    serverPopulation = function(output) {
      if (!all(c(is.null(private$.plotAgeAll), is.null(private$.plotAgeRestr)))) {
        roof <- max(c(private$.plotAgeAll$data$age, private$.plotAgeRestr$data$age))
        
        output$populationAll <- shiny::renderUI({
          plotly::ggplotly(
            p = private$.plotAgeAll +
              ggplot2::labs(title = "All") +
              ggplot2::xlim(0, roof)
          )
        })
        
        output$populationRestr <- shiny::renderUI({
          plotly::ggplotly(
            p = private$.plotAgeRestr +
              ggplot2::labs(title = "Within Observation Period") +
              ggplot2::xlim(0, roof)
          )
        })
      }
    },

    ### Survival ----
    uiSurvival = function(output) {
      shiny::tagList(
        shiny::h2("All"),
        DT::DTOutput(outputId = "survivalAll"),
        shiny::h2("Within Observation Period"),
        DT::DTOutput(outputId = "survivalRestr")
      )
    },
    
    serverSurvival = function(output) {
      if (!all(c(is.null(private$.survDescrAll), is.null(private$.survDescrRestr)))) {
        output$survivalAll <- DT::renderDataTable({
          private$.survDescrAll
        }, filter = "top")
        
        output$survivalRestr <- DT::renderDataTable({
          private$.survDescrRestr
        }, filter = "top")
      }
    },

    ### Counts ----
    uiCounts = function() {
      shiny::tagList(
        DT::DTOutput(outputId = "counts")
      )
    },

    serverCounts = function(output) {
      if (!is.null(private$.counts)) {
        output$counts <- DT::renderDataTable({
          private$.counts
        }, filter = "top")
      }
    },
    
    ### Survival Analysis ----
    uiSurvivalA = function() {
      shiny::tagList(
        DT::DTOutput(outputId = "survivalA")
      )
    },

    serverSurvivalA = function(output) {
      if (!is.null(private$.survDescr)) {
        output$survivalA <- DT::renderDataTable({
          private$.survDescr
        }, filter = "top", options = list(scrollX = TRUE))
      }
    },

    ### Incidence ----
    uiIncidence = function() {
      shiny::tagList(
        shiny::uiOutput(outputId = "incidencePlot"),
        DT::DTOutput(outputId = "incidenceTable")
      )
    },

    serverIncidence = function(output) {
      if (!is.null(private$.incidence)) {
        private$.incidence <- private$addGroup(private$.incidence)

        output$incidencePlot <- shiny::renderUI({
          plotly::ggplotly(
            IncidencePrevalence::plotIncidence(private$.incidence) +
              ggplot2::facet_grid(.~group)
          )
        })
        
        output$incidenceTable <- DT::renderDataTable({
          private$.incidence
        }, filter = "top", options = list(scrollX = TRUE))
      }
    },

    ### Prevalence ----
    uiPrevalence = function() {
      shiny::tagList(
        shiny::uiOutput(outputId = "prevalencePlot"),
        DT::DTOutput(outputId = "prevalenceTable")
      )
    },

    addGroup = function(df) {
      labels <- unlist(strsplit(
        list.files(system.file(package = "EUPAS1000000088", "diseases")),
        split = "\\..+"
      ))

      df <- df %>%
        mutate(
          group = as.numeric(substr(
            as.character(df$outcome_cohort_id),
            start = nchar(as.character(df$outcome_cohort_id)),
            stop = as.character(df$outcome_cohort_id)
          )))

      x <- data.frame(id = unique(df$group), label = labels)

      df <- df %>%
        left_join(x, by = join_by(group == id))

      df
    },
    
    serverPrevalence = function(output) {
      if (!is.null(private$.prevalence)) {
        private$.prevalence <- private$addGroup(private$.prevalence)

        output$prevalencePlot <- shiny::renderUI({
          plotly::ggplotly(
            IncidencePrevalence::plotPrevalence(private$.prevalence) +
              ggplot2::facet_grid(.~group)
          )
        })
        
        output$prevalenceTable <- DT::renderDataTable({
          private$.prevalence
        }, filter = "top", options = list(scrollX = TRUE))
      }
    }
  ),
  
  # Active ----
  active = list(
    resultPath = function() return(private$.resultPath),
    plotAgeAll = function() return(private$.plotAgeAll),
    plotAgeRestr = function() return(private$.plotRestr),
    counts = function() return(private$.counts),
    survDescrAll = function() return(private$.survDescrAll),
    survDescrRestr = function() return(private$.survDescrRestr)
  )
)

#' launchResultsExplorer
#' 
#' Launches the shiny results explorer
#'
#' @param resultPath Path to folder where the output files of the study reside.
#'
#' @return NULL
#' @export
#'
#' @examples
#' if (interactive()) {
#'   launchResultsExplorer("./output/")
#' }
launchResultsExplorer <- function(resultPath) {
  shinyApp <- ShinyApp$new(resultPath)
  shiny::shinyApp(ui = shinyApp$ui, server = shinyApp$server)
}
