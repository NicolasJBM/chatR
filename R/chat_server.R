#' @name chat_server
#' @title Edit functions, templates, and styles
#' @author Nicolas Mangin
#' @description Module facilitating the quick creation or modification of functions, templates, or stylesheets used as or on documents.
#' @param id Character. ID of the module to connect the user interface to the appropriate server side.
#' @param course_data Reactive. Function containing all the course data loaded with the course.
#' @param course_paths Reactive. Function containing a list of paths to the different folders and databases on local disk.
#' @return Save the new or modified function in the appropriate function, template, or edition folder.
#' @importFrom diffmatchpatch diff_make
#' @importFrom diffmatchpatch diff_to_html
#' @importFrom kableExtra kable_styling
#' @importFrom kableExtra kbl
#' @importFrom knitr knit2html
#' @importFrom readxl read_excel
#' @importFrom shiny HTML
#' @importFrom shiny NS
#' @importFrom shiny column
#' @importFrom shiny eventReactive
#' @importFrom shiny fluidRow
#' @importFrom shiny icon
#' @importFrom shiny isolate
#' @importFrom shiny moduleServer
#' @importFrom shiny reactive
#' @importFrom shiny renderUI
#' @importFrom shiny req
#' @importFrom shiny tagList
#' @importFrom shiny uiOutput
#' @importFrom shiny withMathJax
#' @importFrom shinyWidgets materialSwitch
#' @importFrom shinyWidgets radioGroupButtons
#' @export


chat_server <- function(id, course_data, course_paths){
  ns <- shiny::NS(id)
  shiny::moduleServer(id, function(input, output, session) {
    
    
    ############################################################################
    # Load and prepare
    
    text <- NULL
    language <- NULL
    outcome <- NULL
    label <- NULL
    
    definitions <- shiny::reactive({
      readxl::read_excel(base::paste0(course_paths()$subfolders$databases, "/definitions.xlsx"))
    })
    
    
    
    ############################################################################
    # Input interface
    
    output$slctlanguagefrom <- shiny::renderUI({
      shiny::req(!base::is.null(course_data()$languages))
      shinyWidgets::radioGroupButtons(
        inputId = ns("slctexamlangfrom"), label = "From:",
        choiceNames = base::lapply(
          base::seq_along(course_data()$languages$langiso), 
          function(i) shiny::tagList(
            shiny::tags$img(src = course_data()$languages$flag[i], width = 20, height = 15),
            course_data()$languages$language[i]
          )
        ),
        choiceValues = course_data()$languages$langiso,
        selected = course_data()$languages$langiso[1],
        status = "primary",
        justified = TRUE,
        size = "sm",
        direction = "horizontal",
        checkIcon = base::list(yes = shiny::icon("check"))
      )
    })
    
    output$slctlanguageto <- shiny::renderUI({
      shiny::req(!base::is.null(course_data()$languages))
      shinyWidgets::radioGroupButtons(
        inputId = ns("slctexamlangto"), label = "To:",
        choiceNames = base::lapply(
          base::seq_along(course_data()$languages$langiso), 
          function(i) shiny::tagList(
            shiny::tags$img(src = course_data()$languages$flag[i], width = 20, height = 15),
            course_data()$languages$language[i]
          )
        ),
        choiceValues = course_data()$languages$langiso,
        selected = course_data()$languages$langiso[base::min(2, base::length(course_data()$languages$langiso))],
        status = "primary",
        justified = TRUE,
        size = "sm",
        direction = "horizontal",
        checkIcon = base::list(yes = shiny::icon("check"))
      )
    })
    
    output$optionsai <- shiny::renderUI({
      if (input$taskai == "Create") {
        
        outcomes <- course_data()$outcomes |>
          dplyr::left_join(
            dplyr::filter(course_data()$outlabels, language == "US"),
            by = "outcome"
          ) |>
          dplyr::select(outcome, order, label) |>
          dplyr::arrange(order)
        outcomes <- outcomes$label |>
          stringr::str_replace_all("_", " ") |>
          base::tolower()
        
        base::list(
          shiny::fluidRow(
            shiny::column(
              4,
              shiny::selectInput(
                ns("slctoutcome"), "Select outcomes:",
                choices = outcomes,
                selected = outcomes[1],
                multiple = TRUE,
                width = "100%"
              ),
              shiny::selectInput(
                ns("slctlevel"), "Select level:",
                choices = c("Remember","Understand","Apply","Analyze","Synthesize","Evaluate","Create"),
                selected = "Remember",
                width = "100%"
              )
            ),
            shiny::column(
              4,
              shiny::selectInput(
                ns("slcttype"), "Select type:",
                choices = c("Statements","Alternatives","Computation","Essay","Problem"),
                selected = "Statements",
                width = "100%"
              ),
              shiny::selectInput(
                ns("setdiff"), "Select difficulty:",
                choices = c("low","moderate","high"),
                selected = "low",
                width = "100%"
              )
            ),
            shiny::column(
              4,
              shiny::numericInput(
                ns("defnumber"), "Number of instances:",
                value = 10, min = 1, max = 20, step = 1
              ),
              shiny::numericInput(
                ns("defduration"), "Number of minutes:",
                value = 5, min = 1, max = 120, step = 1
              )
            )
          )
        )
        
      } else if (input$taskai == "Augment") {
        base::list(
          shiny::tags$hr(),
          shiny::fluidRow(
            shiny::column(
              3,
              shiny::selectInput(
                ns("slctintensity"),
                "Intensity:",
                choices = c("restrained", "moderate", "bold"),
                selected = "moderate",
                width = "100%"
              )
            ),
            shiny::column(
              3,
              shiny::selectInput(
                ns("slctstyle"),
                "Style:",
                choices = c("literary", "poetic", "philosophical", "academic", "narrative", "eloquent", "humorous"),
                selected = "academic",
                width = "100%"
              )
            ),
            shiny::column(
              3,
              shinyWidgets::materialSwitch(
                inputId = ns("explainaugment"),
                label = "Explain changes", 
                status = "primary",
                right = TRUE,
                value = TRUE
              )
            ),
            shiny::column(
              3,
              shiny::selectInput(
                ns("slctoutput"),
                "Style:",
                choices = c("json", "markdown", "xml"),
                selected = "json",
                width = "100%"
              )
            )
          )
        )
      } else if (input$taskai == "Edit") {
        base::list(shiny::uiOutput(ns("slctlanguagefrom")))
        
      } else if (input$taskai == "Proofread") {
        base::list(
          shiny::uiOutput(ns("slctlanguagefrom")),
          shiny::tags$hr(),
          shiny::fluidRow(
            shiny::column(
              4,
              shinyWidgets::materialSwitch(
                inputId = ns("proofkeepstyle"),
                label = "Preserve style", 
                status = "primary",
                right = TRUE,
                value = TRUE
              )
            ),
            shiny::column(
              4,
              shinyWidgets::materialSwitch(
                inputId = ns("proofforceterms"),
                label = "Force terminology", 
                status = "primary",
                right = TRUE,
                value = TRUE
              )
            ),
            shiny::column(
              4,
              shinyWidgets::materialSwitch(
                inputId = ns("proofreport"),
                label = "Report corrections", 
                status = "primary",
                right = TRUE,
                value = TRUE
              )
            )
          )
        )
        
      }  else if (input$taskai == "Translate") {
        shiny::isolate({
          base::list(
            shiny::fluidRow(
              shiny::column(
                5,
                shiny::uiOutput(ns("slctlanguagefrom"))
              ),
              shiny::column(
                5,
                shiny::uiOutput(ns("slctlanguageto"))
              ),
              shiny::column(
                2,
                shinyWidgets::materialSwitch(
                  inputId = ns("translatestrict"),
                  label = "Force terms", 
                  status = "primary",
                  right = TRUE,
                  value = TRUE
                )
              )
            )
          )
        })
      } else {
        base::list(
          shinyWidgets::materialSwitch(
            inputId = ns("renderRMD"),
            label = "Render RMD", 
            status = "primary",
            right = TRUE,
            value = TRUE
          )
        )
      }
    })
    
    
    
    ############################################################################
    # Process request
    
    answerAI <- shiny::eventReactive(input$processtext, {
      
      shiny::req(base::nchar(input$textin) > 10)
      
      shinybusy::show_modal_spinner(
        spin = "orbit",
        text = "Preparing the answer."
      )
      
      if (input$taskai == "Create") {
        
        answer <- chatR::design_questions(
          outcome = input$slctoutcome,
          level = input$slctlevel,
          type = input$slcttype,
          number = input$defnumber,
          duration = input$defduration,
          difficulty = input$setdiff,
          constraints = input$textin,
          model = "creating"
        )
        
      } else if (input$taskai == "Augment") {
        
        answer <- chatR::augment_text(
          text = input$textin,
          intensity = input$slctintensity,
          style = input$slctstyle,
          explain = input$explainaugment,
          output = input$slctoutput
        )
        
      } else if (input$taskai == "Edit") {
        
        answer <- chatR::edit_text(
          text = input$textin,
          language = input$slctexamlangfrom,
          model = "editing"
        )
        
      } else if (input$taskai == "Proofread") {
        
        if (input$proofkeepstyle){
          keep <- TRUE
          improve <- FALSE
        } else {
          keep <- FALSE
          improve <- TRUE
        }
        
        if (input$proofreport){
          explain <- TRUE
        } else {
          explain <- FALSE
        }
        
        answer <- chatR::proofread_text(
          text = input$textin,
          language = input$slctexamlangfrom,
          definitions = definitions(),
          model = "proofreading",
          preserve_style = keep,
          improve_style = improve,
          explain = explain,
          strict_terminology = input$proofforceterms,
          report = input$proofreport
        )
        
      }  else if (input$taskai == "Translate") {
        
        answer <- chatR::translate_text(
          text = input$textin,
          from = input$slctexamlangfrom,
          to = input$slctexamlangto,
          definitions = definitions(),
          model = "translating",
          strict_terminology = input$translatestrict
        )
        
      } else {
        
        answer <- chatR::analyze_text(text = input$textin, task = input$taskai)
        
      }
      
      shinybusy::remove_modal_spinner()
      shinyalert::shinyalert(
        "Answer generated", "You can now consult the answer in your interface.",
        type = "success"
      )
      
      answer
    })
    
    
    
    ############################################################################
    # Display response
    
    output$outputai <- shiny::renderUI({
      
      shiny::req(!base::is.null(answerAI()))
      
      if (input$taskai == "Create") {
        
        base::suppressWarnings(
          shiny::withMathJax(shiny::HTML(knitr::knit2html(
            text = answerAI(), quiet = TRUE, template = FALSE
          )))
        )
        
      } else if (input$taskai == "Augment") {
        
        if (input$explainaugment){
          
          if (input$slctoutput == "markdown"){
            shiny::HTML(answerAI())
          } else {
            
            shiny::req("corrected_text" %in% base::names(answerAI()))
            
            base::list(
              shiny::fluidRow(
                shiny::HTML(answerAI()$corrected_text),
                shiny::tags$br(),
                kableExtra::kbl(answerAI()$literary_techniques) |>
                  kableExtra::kable_styling("striped") |>
                  shiny::HTML()
              )
            )
          }
        } else {
          
          shiny::req("corrected_text" %in% base::names(answerAI()))
          
          base::list(
            shiny::HTML(answerAI()$corrected_text)
          )
        }
        
      } else if (input$taskai == "Edit") {
        
        base::suppressWarnings(
          shiny::withMathJax(shiny::HTML(knitr::knit2html(
            text = answerAI(), quiet = TRUE, template = FALSE
          )))
        )
        
      } else if (input$taskai == "Proofread") {
        
        shiny::req("corrected_text" %in% base::names(answerAI()))
        
        if (input$proofreport & "original_text" %in% base::names(answerAI())){
          
          differences <- diffmatchpatch::diff_make(
            answerAI()$original_text,
            answerAI()$corrected_text
          ) |>
            diffmatchpatch::diff_to_html() |>
            shiny::HTML()
          
          base::list(
            shiny::fluidRow(
              differences,
              shiny::tags$br(),
              kableExtra::kbl(answerAI()$changes) |> kableExtra::kable_styling("striped") |> shiny::HTML(),
              shiny::tags$br(),
              shiny::tags$hr(),
              kableExtra::kbl(answerAI()$terminology_issues) |> kableExtra::kable_styling("striped") |> shiny::HTML(),
              shiny::tags$hr(),
              kableExtra::kbl(answerAI()$glossary_used) |> kableExtra::kable_styling("striped") |> shiny::HTML()
            )
          )
          
        } else {
          
          answerAI()$corrected_text
          
        }
        
      }  else if (input$taskai == "Translate") {
        
        shiny::req(base::is.character(answerAI()) & base::length(answerAI()) == 1)
        
        base::suppressWarnings(
          shiny::withMathJax(shiny::HTML(knitr::knit2html(
            text = answerAI(), quiet = TRUE, template = FALSE
          )))
        )
        
      } else {
        
        if (input$renderRMD){
          
          base::suppressWarnings(
            shiny::withMathJax(shiny::HTML(knitr::knit2html(
              text = answerAI(), quiet = TRUE, template = FALSE
            )))
          )
          
        } else {
          
          answerAI()
          
        }
        
      }
      
    })
    
  })
}

