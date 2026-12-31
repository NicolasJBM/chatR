#' @name chat_ui
#' @title Edit functions
#' @author Nicolas Mangin
#' @description Module facilitating the use of local AI to write documents.
#' @param id Character. ID of the module to connect the user interface to the appropriate server side.
#' @return Save the new or modified function in the appropriate function, template, or edition folder.
#' @importFrom shiny NS
#' @importFrom shiny actionButton
#' @importFrom shiny column
#' @importFrom shiny fluidRow
#' @importFrom shiny icon
#' @importFrom shiny textAreaInput
#' @importFrom shiny uiOutput
#' @importFrom shinyWidgets radioGroupButtons
#' @importFrom shinydashboard box
#' @export


chat_ui <- function(id){
  ns <- shiny::NS(id)
  base::list(
    shiny::fluidRow(
      shiny::column(
        6,
        shinyWidgets::radioGroupButtons(
          inputId = ns("taskai"),
          label = "Task:",
          choices = c(
            "Ask",
            "Support","Challenge","Extend","Correct",
            "Augment","Create",
            "Edit","Proofread","Translate"
          ),
          justified = TRUE,
          checkIcon = base::list(yes = shiny::icon("ok", lib = "glyphicon")),
          direction = "horizontal",
          status = "success",
          width = "100%"
        ),
        shiny::tags$hr(),
        shiny::textAreaInput(
          ns("textin"), "Prompt:", width = "100%",
          placeholder = "Write here the question, sentence, or paragraph to be processed.", rows = 15, autoresize = TRUE
        ),
        shiny::tags$hr(),
        shiny::uiOutput(ns("optionsai")),
        shiny::tags$hr(),
        shiny::actionButton(
          ns("processtext"), "Process text",
          icon = shiny::icon(""),
          style = "background-color:#660000;color:#FFF;width:100%;margin-bottom:10px;"
        )
      ),
      shiny::column(
        6,
        shinydashboard::box(
          title = "AI answer",
          status = "danger",
          solidHeader = TRUE,
          width = "100%",
          collapsible = FALSE,
          collapsed = FALSE,
          shiny::uiOutput(ns("outputai"))
        )
        
        
      )
    )
  )
}

